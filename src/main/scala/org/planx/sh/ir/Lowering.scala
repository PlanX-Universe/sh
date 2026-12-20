package org.planx.sh.ir

import org.planx.sh.{problem => sp, solving => ss}
import org.planx.sh.utility.DomainRequirements

import scala.collection.mutable

/** Options for the lowering.
  * @param guardsFirst    put the type guards of parameters before the precondition instead of after it
  * @param untypedGuards  give untyped parameters a guard of type "notype", as SH's HPDL parser did; such a
  *                       guard never holds, because no object has that type */
final case class LoweringOptions(guardsFirst: Boolean = true, untypedGuards: Boolean = false)

/** Builds SH's Domain and Problem from the IR. The only part of the IR pipeline that knows SH's model. */
object Lowering {

  /** SH's internal codes for the requirement names it knows; other names are kept as written. */
  private val RequirementCodes = Map(
    ":strips" -> "S", ":typing" -> "T", ":negative-preconditions" -> "NP", ":disjunctive-preconditions" -> "DP",
    ":equality" -> "E", ":universal-preconditions" -> "UP", ":fluents" -> "F", ":numeric-fluents" -> "NF",
    ":conditional-effects" -> "CE", ":derived-predicates" -> "DRP")

  def requirementCodes(names: List[String]): List[String] = names.map(n => RequirementCodes.getOrElse(n, n))

  // ── Expressions ──────────────────────────────────────────────────────────────

  def and(es: List[ss.Expression]): ss.Expression = es match {
    case e1 :: e2 :: rest => ss.ExpressionAnd(e1, and(e2 :: rest))
    case e :: Nil         => e
    case Nil              => ss.ExpressionNil()
  }

  def or(es: List[ss.Expression]): ss.Expression = es match {
    case e1 :: e2 :: rest => ss.ExpressionOr(e1, or(e2 :: rest))
    case e :: Nil         => e
    case Nil              => ss.ExpressionNil()
  }

  private def atomic(pred: String, args: List[sp.Term]): ss.Expression = ss.ExpressionAtomic(pred, ss.Bindable(args))

  private def shVar(v: TypedVar): sp.Var = sp.Var(Symbol(v.name), v.typ.getOrElse(DomainRequirements.NOTYPE))

  /** Variables in scope, by name. */
  private type Env = Map[String, sp.Var]

  private def bind(env: Env, vars: List[sp.Var]): Env = env ++ vars.map(v => v.name.name -> v)

  /** Lowers the parts of one domain; keeps the declared functions, which function terms need. */
  private class Context(val functions: List[ss.Function], val opts: LoweringOptions) {

    private var renamed = 0

    def guard(v: sp.Var): ss.Expression = atomic(v._type, List(v))

    def guards(vars: List[sp.Var]): List[ss.Expression] =
      vars.filter(v => opts.untypedGuards || v._type != DomainRequirements.NOTYPE).map(guard)

    def term(t: Term, env: Env): sp.Term = t match {
      case Var(n)     => env.getOrElse(n, sp.Var(Symbol(n)))
      case Const(c)   => sp.Constant(c)
      case Num(n)     => sp.Number(n)
      case f: FunTerm => function(f, env)
      case a: Arith   => throw IrException("arithmetic is allowed only in comparisons and numeric effects", a.pos)
    }

    def fexp(t: Term, env: Env): ss.FunExpression = t match {
      case Arith(op, args) => ss.Operation(op, args.map(fexp(_, env)))
      case other => term(other, env) match {
        case fe: ss.FunExpression => fe
        case x => throw IrException(s"not a numeric expression: $x", t.pos)
      }
    }

    def function(f: FunTerm, env: Env): ss.Function = {
      val args = f.args.map(term(_, env))
      val decl = functions.find(d => d.name == f.name && d.args.size == args.size)
        .getOrElse(throw IrException(s"undeclared function '${f.name}' with ${args.size} argument(s)", f.pos))
      if (args.isEmpty) ss.Function(f.name, Nil, decl.returnType)
      else {
        var typeExpr: List[ss.Expression] = Nil
        for (arg <- decl.args) arg match {
          case a: sp.Var =>
            for (tm <- args) if (decl.args.indexOf(arg) == args.indexOf(tm)) typeExpr = atomic(a._type, List(tm)) :: typeExpr
          case _ =>
        }
        ss.Function(f.name, args, decl.returnType, typeExpr)
      }
    }

    def formula(f: Formula, env: Env): ss.Expression = f match {
      case Top()             => ss.ExpressionNil()
      case Atom(p, args)     => atomic(p, args.map(term(_, env)))
      case Equal(l, r)       => ss.ExpressionComparison(ss.Comparison("=", List(fexp(l, env), fexp(r, env))))
      case Compare(op, l, r) => ss.ExpressionComparison(ss.Comparison(op, List(fexp(l, env), fexp(r, env))))
      case Not(g)            => ss.ExpressionNot(formula(g, env))
      case And(gs)           => and(gs.map(formula(_, env)))
      case Or(gs)            => or(gs.map(formula(_, env)))
      case Imply(l, r)       => ss.ExpressionImply(formula(l, env), formula(r, env))
      case Forall(vs, g)     =>
        val vars = vs.map(shVar)
        ss.ExpressionForall(vars, and(vars.map(guard)), formula(g, bind(env, vars)))
      case Exists(vs, g)     =>
        // renamed apart, so that the quantified variables cannot be confused with variables outside
        val vars = vs.map { v => renamed += 1; sp.Var(Symbol(s"${v.name}#$renamed"), v.typ.getOrElse(DomainRequirements.NOTYPE)) }
        ss.ExpressionExists(vars, and(formula(g, env ++ vs.map(_.name).zip(vars)) :: guards(vars)))
    }

    /** A precondition with the type guards of the given variables, before or after it. */
    def withGuards(pre: ss.Expression, vars: List[sp.Var]): ss.Expression = {
      val gs = guards(vars)
      pre match {
        case _: ss.ExpressionNil => and(gs)
        case _ if opts.guardsFirst => and(gs :+ pre)
        case _ => and(pre :: gs)
      }
    }

    def atom(a: Atom, env: Env): sp.Predicate = sp.Predicate(a.pred, a.args.map(term(_, env)))

    /** Lowers conditional effects (forall, when) to SH's ForallEffect: one for the added atoms and one
      * for the deleted atoms of each condition. Nested conditions are combined with `and`. */
    def conditional(e: Effect, outer: Option[ss.Expression], env: Env): List[sp.ForallEffect] = {
      val (cond, inner, innerEnv) = e match {
        case ForallEffect(vs, es) =>
          val vars = vs.map(shVar)
          val g = and(vars.map(guard))
          (outer.map(ss.ExpressionAnd(_, g)).getOrElse(g), es, bind(env, vars))
        case When(c, es) =>
          val cl = formula(c, env)
          (outer.map(ss.ExpressionAnd(_, cl)).getOrElse(cl), es, env)
        case other => throw new IllegalArgumentException(other.toString)
      }
      // forall (vars) (when c e) is written as one condition: the guards and c
      val (expr, leaves) = inner match {
        case List(When(c, es)) if e.isInstanceOf[ForallEffect] => (ss.ExpressionAnd(cond, formula(c, innerEnv)), es)
        case _ => (cond, inner)
      }
      val adds = mutable.ListBuffer[sp.Effect]()
      val dels = mutable.ListBuffer[sp.Effect]()
      val nested = mutable.ListBuffer[sp.ForallEffect]()
      leaves.foreach {
        case Add(a)                 => adds += sp.Add(atom(a, innerEnv))
        case Delete(a)              => dels += sp.Delete(atom(a, innerEnv))
        case NumericEffect(op, f, v) => adds += sp.NumericAssignment(op, function(f, innerEnv), fexp(v, innerEnv))
        case o: ObjectAssign        => throw IrException("object assignment is not supported in conditional effects", o.pos)
        case c                      => nested ++= conditional(c, Some(expr), innerEnv)
      }
      (if (adds.nonEmpty) List(sp.ForallEffect(expr, adds.toList, addList = true)) else Nil) ++
        (if (dels.nonEmpty) List(sp.ForallEffect(expr, dels.toList, addList = false)) else Nil) ++ nested
    }

    def action(a: Action): sp.DomainOperator = {
      val params = a.params.map(shVar)
      val env = bind(Map.empty, params)
      val pre = withGuards(formula(a.precondition, env), params)
      var add: List[sp.Effect] = Nil
      var del: List[sp.Effect] = Nil
      var assignment: List[sp.Assignment] = Nil
      a.effects.foreach {
        case Add(at)                 => add = sp.Add(atom(at, env)) :: add
        case Delete(at)              => del = sp.Delete(atom(at, env)) :: del
        case NumericEffect(op, f, v) => assignment = sp.NumericAssignment(op, function(f, env), fexp(v, env)) :: assignment
        case ObjectAssign(f, v)      => assignment = sp.ObjectAssignment(function(f, env), term(v, env)) :: assignment
        case c => conditional(c, None, env).foreach(fe => if (fe.addList) add = fe :: add else del = fe :: del)
      }
      val cost = a.cost match {
        case None         => 0.0
        case Some(Num(n)) => n
        case Some(other)  => throw IrException("the cost of an action must be a number", other.pos)
      }
      sp.DomainOperator(a.name, params, pre, add, del, assignment, cost)
    }

    def network(tn: TaskNetwork, env: Env): sp.TaskList = tn match {
      case Ordered(items)   => sp.TaskList("sequence", items.map(item(_, env)))
      case Unordered(items) => sp.TaskList("unordered", items.map(item(_, env)))
      case call: TaskCall   => sp.TaskList("sequence", List(item(call, env)))
    }

    private def item(tn: TaskNetwork, env: Env): ss.TaskUnifier = tn match {
      case TaskCall(n, args) => sp.Predicate(n, args.map(term(_, env)))
      case other             => network(other, env)
    }

    def task(t: TaskDecl): (sp.DomainTask, List[sp.DomainMethod]) = {
      val params = t.params.map(shVar)
      val env = bind(Map.empty, params)
      (sp.DomainTask(t.name, params), t.methods.map { m =>
        val vars = m.vars.map(shVar)
        val menv = bind(env, vars.filter(_._type != DomainRequirements.NOTYPE))
        val typedVars = vars.filter(_._type != DomainRequirements.NOTYPE)
        sp.DomainMethod(m.name, withGuards(formula(m.precondition, menv), params ++ typedVars), network(m.body, menv))
      })
    }

    def derived(d: Derived): sp.Axiom = {
      val params = d.params.map(shVar)
      val env = bind(Map.empty, params)
      val gs = params.filter(_._type != DomainRequirements.NOTYPE).map(guard)
      val bodies = d.bodies.map(b => and(formula(b, env) :: gs))
      new sp.Axiom(d.name, ss.Bindable(params)) {
        bodies.foreach(b => test(b))
      }
    }
  }

  // ── Domain ───────────────────────────────────────────────────────────────────

  /** All (type, supertype) pairs, closed under transitivity, as SH's HPDL parser computes them. */
  private def typeClosure(base: List[sp.DomainType], derived: List[sp.DomainType]): List[sp.DomainType] =
    if (derived.isEmpty) base
    else {
      val t = for (t1 <- base; t2 <- derived if t1.supertype == t2.name) yield sp.DomainType(t1.name, t2.supertype)
      typeClosure(base ::: t, t)
    }

  def domain(d: Domain, opts: LoweringOptions = LoweringOptions()): sp.Domain = {
    val declared = d.types.flatMap(t =>
      if (t.supertypes.isEmpty) List(sp.DomainType(t.name, DomainRequirements.NOTYPE))
      else t.supertypes.map(st => sp.DomainType(t.name, st)))
    val types = typeClosure(declared, declared)

    val predicates = d.predicates.map { p =>
      val args = p.params.map(shVar)
      val argsTypes = mutable.Set[(Int, String)]()
      for (arg <- args) {
        argsTypes += ((args.indexOf(arg), arg._type))
        for (t <- types) if (arg._type == t.supertype) argsTypes += ((args.indexOf(arg), t.name))
      }
      sp.Predicate(p.name, args, argsTypes)
    }

    val functions = d.functions.map { f =>
      val args = f.params.map(shVar)
      var typeExpr: List[ss.Expression] = Nil
      for (arg <- args) typeExpr = atomic(arg._type, List(arg)) :: typeExpr
      ss.Function(f.name, args, f.result, typeExpr)
    }

    val ctx = new Context(functions, opts)
    val domain = sp.Domain(d.name, requirementCodes(d.requirements), types, predicates, functions,
      d.actions.map(ctx.action), d.tasks.map(ctx.task), d.derived.map(ctx.derived),
      d.constants.map(c => sp.ProblemObject(c.typ, c.name)))
    // only the tasks that can repeat themselves without an action need the left loop check
    val leftRecursive = Preprocessing.leftRecursiveTasks(d)
    domain.tasks.foreach(t => t.mayBeLeftRecursive = leftRecursive.contains((t._name, t.parameters.size)))
    domain
  }

  // ── Problem ──────────────────────────────────────────────────────────────────

  def problem(p: Problem, opts: LoweringOptions = LoweringOptions()): sp.Problem = {
    val state = new ss.State
    val ctx = new Context(Nil, opts)
    def value(t: Term): sp.Term = t match {
      case Const(c) => sp.Constant(c)
      case Num(n)   => sp.Number(n)
      case other    => throw IrException("only objects and numbers are allowed in the initial state", other.pos)
    }
    p.init.foreach(a => state.add(a.pred, a.args.map(value).toArray))
    p.fluents.foreach { case (f, v) => state.add(f.name, (f.args.map(value) :+ value(v)).toArray) }
    val variables = p.params.map(shVar)
    val env = bind(Map.empty, variables)
    val objects = p.objects
    objects.foreach(o => state.add(o.typ, Array(sp.Constant(o.name))))
    sp.Problem(p.name, p.domainName, requirementCodes(p.requirements),
      sp.Objects(objects.map(o => sp.ProblemObject(o.typ, o.name))), state, ctx.network(p.tasks, env),
      p.goal.map(g => ctx.formula(g, Map.empty)), variables)
  }
}
