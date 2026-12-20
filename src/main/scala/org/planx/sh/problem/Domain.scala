package org.planx.sh.problem

import org.planx.sh.problem
import org.planx.sh.solving.{Bindable, Binding, ConditionOrder, State}
import org.planx.sh.utility.DomainRequirements
import org.planx.sh.solving.{Expression, ExpressionAnd, ExpressionAtomic, ExpressionComparison, ExpressionExists, ExpressionForall, ExpressionImply, ExpressionNil, ExpressionNot, ExpressionOr, Function, InstanceUnifier, TaskUnifier}

case class DomainMethod(name: String = "", precondition: Expression, tasks: TaskList)
case class DomainTask(name: String, parameters: List[Term])
case class DomainOperator(name: String, parameters: List[Term], precondition: Expression, add: List[Effect], delete: List[Effect], assignment: List[Assignment], cost: Double)
case class DomainType(name: String, supertype: String)

case class Domain(name: String,
                  requirements: List[String],
                  types: List[DomainType],
                  predicates: List[Predicate],
                  functions: List[Function],
                  _operators: List[DomainOperator],
                  uncoupledTasks: List[(DomainTask, List[DomainMethod])],
                  axioms: List[Axiom],
                  constants: List[ProblemObject] = Nil) {
  private var coupled: List[Task] = List()

  val operators: List[Operator] = _operators map (o => new Operator(){
    _name = o.name
    parameters = o.parameters
    precondition = ConditionOrder.pushFilters(o.precondition)
    add = o.add
    delete = o.delete
    assignment = o.assignment
    cost = o.cost
  })
  val tasks: List[Task] = {
    coupled = coupleUncoupledTasks(uncoupledTasks)
    coupled
  }
  // Validate predicates used throughout the domain (preconditions and effects)
  validatePredicates()

  /** Creates complete methods for each task.
    * Once the domain is completely processed, that is, all operators and tasks are known,
    * methods can contain compete templates of operators and tasks.
    */
  private def coupleUncoupledTasks(uncoupledTasks: List[(DomainTask, List[DomainMethod])]): List[Task] = {
    uncoupledTasks map (ut => {
      val task = new Task(){
        _name = ut._1.name
        parameters = ut._1.parameters
      }
      ut._2 foreach (method => {
        task.addMethod(Method(method.name, ConditionOrder.pushFilters(checkPreconditionsForAxioms(method.precondition)), method.tasks))
      })
      task
    }
      )
  }

  /** A condition as SH evaluates it: derived predicates replaced by their axioms, filters moved forward. */
  def prepareCondition(condition: Expression): Expression = ConditionOrder.pushFilters(checkPreconditionsForAxioms(condition))

  private def checkPreconditionsForAxioms(precondition: Expression): Expression = {
    precondition match {
      case atomic: ExpressionAtomic => iterateAxioms(atomic)
      case and: ExpressionAnd => ExpressionAnd(checkPreconditionsForAxioms(and.left), checkPreconditionsForAxioms(and.right))
      case not: ExpressionNot => ExpressionNot(checkPreconditionsForAxioms(not.precond))
      case or: ExpressionOr => ExpressionOr(checkPreconditionsForAxioms(or.left), checkPreconditionsForAxioms(or.right))
      case imply: ExpressionImply => ExpressionImply(checkPreconditionsForAxioms(imply.first), checkPreconditionsForAxioms(imply.second))
      case comparison: ExpressionComparison => comparison
      case forall: ExpressionForall => ExpressionForall(forall.params, checkPreconditionsForAxioms(forall.firstExpr), checkPreconditionsForAxioms(forall.secondExpr))
      case exists: ExpressionExists => ExpressionExists(exists.params, checkPreconditionsForAxioms(exists.expr))
      case nil: ExpressionNil => nil
    }
  }

  /** Replace an atom whose predicate is derived by the axiom applied to the atom's arguments.
    * Several axioms for the same predicate are alternatives and are combined with `or`. */
  /** The root type every object belongs to, declared or not. */
  final val RootType = "object"

  /** Declared types, the supertypes they name, and the root type. */
  def typeNames: Set[String] =
    (types.map(_.name) ++ types.map(_.supertype).filter(_ != DomainRequirements.NOTYPE)).toSet + RootType

  /** The supertypes of a type, ending with the root type: all types reachable through the declared
    * (type, supertype) pairs, nearest first. A type can have several supertypes. */
  def supertypesOf(typeName: String): List[String] = {
    val parents: Map[String, List[String]] = types.groupBy(_.name).map { case (n, ts) => n -> ts.map(_.supertype).distinct }
    val found = scala.collection.mutable.LinkedHashSet[String]()
    var frontier = List(typeName)
    while (frontier.nonEmpty) {
      val next = frontier.flatMap(t => parents.getOrElse(t, Nil))
        .filter(st => st != DomainRequirements.NOTYPE && st != RootType && st != typeName && !found.contains(st)).distinct
      found ++= next
      frontier = next
    }
    if (typeName == RootType) Nil else found.toList :+ RootType
  }

  /** Add the domain's constants to the state, as objects of their types, and make every object an
    * instance of all its supertypes and of the root type: an object of type t
    * is represented by the atom (t o), and (s o) is added for each supertype s of t. Returns the state. */
  def withTypeAtoms(state: State): State = {
    for (c <- constants) state.add(c._type, Array(Constant(c._value)))
    val x = Var(Symbol("?object"))
    for (t <- typeNames + DomainRequirements.NOTYPE; supertypes = supertypesOf(t) if supertypes.nonEmpty) {
      val objects = state.getBindings(t, Bindable(List(x)), Binding()).flatMap(_.get(x)).toList
      for (o <- objects; s <- supertypes) state.add(s, Array(o))
    }
    state
  }

  private def iterateAxioms(atomic: ExpressionAtomic): Expression =
    axioms.filter(_.n.equals(atomic.predicateName)).map(_.apply(atomic.blueprint): Expression) match {
      case Nil          => atomic
      case first :: rest => rest.foldLeft(first)((acc, axiom) => ExpressionOr(acc, axiom))
    }

  private def findTask(p: Predicate) =  tasks.filter(task => task._name.equals(p.name) & task.parameters.size == p.arguments.size)

  private def findOperator(p: Predicate) = operators.filter(o => o._name.equals(p.name) & o.parameters.size == p.arguments.size)

  def preprocessGoalTaskList(goalTaskList: TaskList): List[List[InstanceUnifier]] = {
    val goalPredicates = translateToPredicates(goalTaskList)
    goalPredicates map (gp => gp map (p => findTask(p) match {
      case List() => findOperator(p) match {
        case List() => throw new RuntimeException("The goal task " + p + " cannot be found in the domain specification.")
        // FIX: findOperator returns a List[Operator], so `case o: Operator` could never match it and a
        //      goal task naming an operator (the bk-goal-* checks appended to rover/rover-ext goals)
        //      threw scala.MatchError. Take the first operator, as the task branch below takes l.head.
        case o :: _ => o(p.arguments)
      }
      case l => /*fillTask(l.head)*/l.head(p.arguments)
    }))
  }

  private def translateToPredicates(tl: TaskList): List[List[Predicate]] = {
    tl.ordering match {
      case "sequence" => handlePSequence(tl.tasks)
      case "unordered" => handlePUnordered(tl.tasks)
    }
  }

  private def handlePSequence(tasks: List[TaskUnifier]): List[List[Predicate]] = {
    /** Check if all members of tasks are of type InstanceUnifier **/
    val allInstances = tasks filter (t => t.isInstanceOf[TaskList])
    var list: List[List[Predicate]] = List()
    if(allInstances.isEmpty) List(tasks map (t => t.asInstanceOf[Predicate]))
    else {
      for (t <- tasks) t match {
        case ti: InstanceUnifier => list = predicateHandler(problem.Predicate(ti.name, ti.arguments), list) // TODO: check the Predicate, not tested
        case ntl: TaskList => list = pTaskListHandler(ntl, list)
      }
      list
    }
  }

  private def handlePUnordered(tasks: List[TaskUnifier]): List[List[Predicate]] = {
    /** Check if all members of tasks are of type InstanceUnifier **/
    val allInstances = tasks filter (t => t.isInstanceOf[TaskList])
    var finalList: List[List[Predicate]] = List()
    var list: List[List[Predicate]] = List()
    if(allInstances.isEmpty) perm(tasks.size, tasks map (t => t.asInstanceOf[Predicate]))
    else {
      val permutations = perm(tasks.size, tasks)
      for (pTasks <- permutations){
        finalList = finalList ::: list
        list = List()
        for (pTask <- pTasks) pTask match {
          case ti: InstanceUnifier => list = predicateHandler(problem.Predicate(ti.name, ti.arguments), list) // TODO: check the Predicate, not tested
          case ntl: TaskList => list = pTaskListHandler(ntl, list)
        }
      }
      finalList = finalList ::: list
      finalList
    }
  }

  private def predicateHandler(p: Predicate, list: List[List[Predicate]]): List[List[Predicate]] = {
    if(list.isEmpty) list :+ List(p)
    else for {ll <- list} yield ll :+ p
  }

  private def pTaskListHandler(tl: TaskList, list: List[List[Predicate]]): List[List[Predicate]] = {
    val tmpTasks = translateToPredicates(tl)
    if(list.isEmpty) tmpTasks
    else for {
      tmpTask <- tmpTasks
      ll <- list
    } yield ll ::: tmpTask
  }

  private def perm[T](n: Int, l: List[T]): List[List[T]] =  n match {
    case 0 => List(List())
    case _ => for ((el, i) <- l.zipWithIndex; sl <- perm(n - 1, l.patch(i, Nil, 1))) yield el :: sl
  }

  /** Validates that every atomic predicate used in operator preconditions/effects,
    * method preconditions, and task lists is declared in the domain predicates,
    * domain functions, axioms, or declared types used as unary type guards.
    * Throws a RuntimeException with a detailed location message when an
    * undefined predicate is found.
    */
  private def validatePredicates(): Unit = {
    val validNames: Set[String] = (
      predicates.map(_.name) ++
      functions.map(_.name) ++
      axioms.map(_.n) ++
      typeNames
    ).toSet

    val validTaskRefs: Set[String] = (tasks.map(_._name) ++ operators.map(_._name)).toSet

    def check(name: String, location: String): Unit = {
      if (!validNames.contains(name))
        throw new RuntimeException("Undefined predicate found in " + location + ": '" + name + "'")
    }

    def visitExpression(expr: Expression, location: String): Unit = expr match {
      case atomic: ExpressionAtomic => check(atomic.predicateName, location)
      case and: ExpressionAnd => { visitExpression(and.left, location); visitExpression(and.right, location) }
      case not: ExpressionNot => visitExpression(not.precond, location)
      case or: ExpressionOr => { visitExpression(or.left, location); visitExpression(or.right, location) }
      case imply: ExpressionImply => { visitExpression(imply.first, location); visitExpression(imply.second, location) }
      case _: ExpressionComparison => // comparisons don't refer to atomic predicates
      case forall: ExpressionForall => { visitExpression(forall.firstExpr, location); visitExpression(forall.secondExpr, location) }
      case exists: ExpressionExists => visitExpression(exists.expr, location)
      case _: ExpressionNil => // nothing to check
      case _: Axiom => // a derived predicate substituted for an atom; its name is declared by the axiom itself
    }

    def visitEffect(e: Effect, location: String): Unit = e match {
      case Add(atom) => check(atom.name, location)
      case Delete(atom) => check(atom.name, location)
      case ForallEffect(expr, predicates, _) => { visitExpression(expr, location); predicates.foreach(pe => visitEffect(pe, location)) }
      case _ => // NumericAssignment, ObjectAssignment, EmptyEffect don't contain atomic predicate names to validate here
    }

    // Check operators: preconditions and effects
    for (op <- operators) {
      visitExpression(op.precondition, "the precondition of operator '" + op._name + "'")
      op.add.foreach(e => visitEffect(e, "the effect of operator '" + op._name + "'"))
      op.delete.foreach(e => visitEffect(e, "the effect of operator '" + op._name + "'"))
    }

    // Check methods (preconditions and their task lists) for every task
    for (t <- tasks) {
      for (m <- t.methods) {
        visitExpression(m.precondition, "the precondition of method '" + m.name + "' of task '" + t._name + "'")

        def visitTaskList(tl: TaskList, location: String): Unit = {
          tl.tasks.foreach {
            case p: Predicate =>
              if (!validTaskRefs.contains(p.name))
                throw new RuntimeException("Undefined task found in " + location + ": '" + p.name + "'")
            case ntl: TaskList => visitTaskList(ntl, location)
            case _ => // other TaskUnifier types (InstanceUnifier etc.) are not atomic predicate declarations here
          }
        }

        visitTaskList(m.taskList, "the task list of method '" + m.name + "' of task '" + t._name + "'")
      }
    }
  }

  override def toString = "Domain:\n" +
    "name: " + name + "\n" +
    "requirements: " + requirements + "\n" +
    "types: " + types + "\n" +
    "predicates: " + predicates + "\n" +
    "functions: " + functions + "\n" +
    "operators" + operators + "\n" +
    "tasks: " + tasks + "\n"

}