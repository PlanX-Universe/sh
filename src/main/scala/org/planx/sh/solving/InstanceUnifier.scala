package org.planx.sh.solving

import org.planx.sh.problem.{Operator, Task, TaskList, Term}
import org.planx.sh.utility.Messaging

trait InstanceUnifier extends TaskUnifier {
  val name: String
  val blueprint: Bindable
  var arguments: List[Term]// = List()

  lazy val binding = blueprint.unify(arguments, Binding()) match {
      case Some(binding) => binding
      case None => throw new Exception(Messaging.printPlanningSystemComponentMessage("Task") + "No binding in: " + toString)
    }

  // Needs to be implemented for introspection.
  def toString: String

  /** Returns an iterator of possible decompositions. */
  def decompose2(state: State): Iterator[Binding]

  /** Returns an iterator over the decompositions of this task; each decomposition is paired
    * with the name of the method that produced it. */
  def decompose(state: State, domainTasks: List[Task], domainOperators: List[Operator]): Iterator[(String, TaskList)]

  /** Methods to "execute" or "undo" a task to/from the state.
    * This is generally only overridden in the OperatorTemplate subclass, because
    * that has an actual effect on the state. */
  /** The task this instance was created by when decomposing it (null for goal tasks), and the number of
    * actions executed on the current search path when this instance itself was decomposed (-1 if not yet).
    * Used by loop detection. */
  var parent: InstanceUnifier = null
  var decomposedAtAction: Long = -1L

  def execute(state: State, binding: Binding): Unit = ()
  def undo(state: State): Unit = ()

  /** Method 'assignValues' assigns actual values to the task parameters
    * given a particular binding and mementos. It is used when the task is a part
    * of a decomposition and needs to be instantiated. */
  def assignValues(b: Binding) = this.arguments = Bindable(this.arguments).apply(b)
}

/** Unifies a Template, TaskList and InstanceUnifier */
trait TaskUnifier