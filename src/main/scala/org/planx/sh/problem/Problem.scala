package org.planx.sh.problem

import org.planx.sh.solving.{Expression, State}

/** A planning problem. `goal` is the optional state goal: a condition that must hold after the plan.
  * `variables` are variables of the goal tasks (HDDL `:htn :parameters`), bound by the search. */
case class Problem(name: String, domainName: String, requirements: List[String], objects: Objects, state: State,
                   goalTaskList: TaskList, goal: Option[Expression] = None, variables: List[Var] = Nil) {}

case class ProblemObject(_type: String, _value: String)

case class Objects(objects: List[ProblemObject] = List()) {
  def print(): Unit = {
    objects foreach(o => println(o))
  }
}