package org.planx.sh.problem

import org.planx.sh.solving._

trait TaskInstance {
  /** Whether the task may repeat itself as its own first subtask; loop detection checks only such tasks. */
  def mayBeLeftRecursive: Boolean
}

abstract class Task() {
  var _name = ""
  var parameters: List[Term] = List()
  var methods: List[Method] = List()
  /** Whether this task may repeat itself among its own descendants without an action in between. The
    * domain analysis (ir.Preprocessing) sets it; a task created otherwise is assumed to (left loop detection
    * then checks it). */
  var mayBeLeftRecursive: Boolean = true

  def addMethod(m: Method) = methods = methods :+ m

  def apply(_args: List[Term]) = new Instance {
    val blueprint = Bindable(parameters)
    var arguments = _args
    val name = _name
  }

  override def toString = _name + "(" + parameters.mkString(",") + methods +")"

  protected trait Instance extends TaskInstance with InstanceUnifier {
    override def mayBeLeftRecursive: Boolean = Task.this.mayBeLeftRecursive

    /** Return an iterator over the decompositions of every method, in declaration order, pairing
      * each decomposition with the name of the method that produced it. Unlike SH, a method that
      * binds does not hide the methods declared after it: once its bindings are exhausted the next
      * method is tried.
      *
      * The iterator is lazy: a method's precondition is evaluated only when the search asks for
      * that method's first decomposition, and each method's own bindings are produced lazily too.
      * That matters because a failing branch may run for a long time before the next method is
      * reached. */
    override def decompose(state: State, domainTasks: List[Task], domainOperators: List[Operator]): Iterator[(String, TaskList)] =
      methods.iterator.flatMap(m =>
        m.precondition.getBindings(state, binding).map(b =>
          (m.name, instantiateTaskList(b, deepCloneTaskList(m.taskList, domainTasks, domainOperators)))))

    override def decompose2(state: State) = Iterator.empty

    override def toString = name + "(" + arguments.mkString(",") + ")"

    private def instantiateTaskList(b: Binding, tl: TaskList): TaskList = {
      TaskList(tl.ordering, tl.tasks map ({
        case ti: InstanceUnifier => instantiateTask(b, ti)
        case ntl: TaskList => instantiateTaskList(b, ntl)
      }))
    }

    private def instantiateTask(b: Binding, t: InstanceUnifier): InstanceUnifier = {
      t.assignValues(b)
      t
    }

    private def deepCloneTaskList(tl: TaskList, domainTasks: List[Task], domainOperators: List[Operator]): TaskList = {
      TaskList(tl.ordering, tl.tasks map ({
        case p: Predicate => fillTask(p, domainTasks, domainOperators)
        case ntl: TaskList => deepCloneTaskList(ntl, domainTasks, domainOperators)
      }))
    }

    private def fillTask(p: Predicate, domainTasks: List[Task], domainOperators: List[Operator]): InstanceUnifier = {
      val ff = (domainTasks filter (c => c._name.equals(p.name)))
      if (ff.isEmpty) {
        try {
          val f = (domainOperators filter (c => c._name.equals(p.name))).head
          f(p.arguments)
        } catch {
          case _: NoSuchElementException => throw new RuntimeException("No operator for " + p.name)
        }
      } else {
        val fa = ff.head
        fa(p.arguments)
      }
    }
  }
}

case class Method(name: String = "", precondition: Expression, taskList: TaskList)
case class TaskList(ordering: String, tasks: List[TaskUnifier]) extends TaskUnifier {
  def isEmpty = ordering.equals("") & tasks.isEmpty
}