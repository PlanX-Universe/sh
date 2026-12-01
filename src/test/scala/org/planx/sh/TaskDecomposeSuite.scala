package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.problem.{Constant, Method, Operator, Predicate, Task, TaskList, Var}
import org.planx.sh.solving.{Bindable, ExpressionAtomic, ExpressionNil, ExpressionNot, InstanceUnifier, State}

/** 5.4(a): decompose pairs every decomposition with the method that produced it. */
class TaskDecomposeSuite {

  private val emptyList = TaskList("sequence", List())

  /** A hand-built operator, so a method can name a subtask that actually exists in the domain. */
  private val operatorP = {
    val o = new Operator {
      _name = "p"
    }
    o.parameters = List(Var('x))
    o
  }

  private def instanceWith(methods: Method*): InstanceUnifier = {
    val t = new Task {
      _name = "t"
    }
    methods.foreach(t.addMethod)
    t(List())
  }

  @Test def verifyNamesFirstMethodWhosePreconditionBinds(): Unit = {
    val inst = instanceWith(
      Method("first", ExpressionNil(), emptyList),
      Method("second", ExpressionNil(), emptyList))
    assertEquals(List(("first", emptyList)), inst.decompose(new State, List(), List()).toList)
  }

  @Test def verifySkipsMethodWhosePreconditionFails(): Unit = {
    val inst = instanceWith(
      Method("never", ExpressionNot(ExpressionNil()), emptyList),
      Method("binds", ExpressionNil(), emptyList))
    assertEquals(List(("binds", emptyList)), inst.decompose(new State, List(), List()).toList)
  }

  @Test def verifyOneDecompositionPerBindingCarriesTheNameAndItsOwnSubtasks(): Unit = {
    val s = new State
    s.add("p", Array(Constant("a")))
    s.add("p", Array(Constant("b")))
    val inst = instanceWith(
      Method("m", ExpressionAtomic("p", Bindable(List(Var('x)))),
        TaskList("sequence", List(Predicate("p", List(Var('x)))))))
    val result = inst.decompose(s, List(), List(operatorP)).toList
    assertEquals(2, result.size)
    assertEquals(List("m", "m"), result.map { case (name, _) => name })
    // A Set, not a List: the order the two facts come back in is an internal detail of
    // ArgumentsContainer (`byarity` prepends — State.scala:107-117), not part of the contract.
    assertEquals(Set("p(a)", "p(b)"), result.map { case (_, tl) => tl.tasks.head.toString }.toSet)
  }

  /** The first method that *binds* is the third one declared; the fourth also binds and must be ignored. */
  @Test def verifyNamesTheThirdMethodWhenEarlierOnesFail(): Unit = {
    val inst = instanceWith(
      Method("no1", ExpressionNot(ExpressionNil()), emptyList),
      Method("no2", ExpressionNot(ExpressionNil()), emptyList),
      Method("yes3", ExpressionNot(ExpressionNil()), emptyList),
      Method("yes4", ExpressionNil(), emptyList),
      Method("no5", ExpressionNot(ExpressionNil()), emptyList))
    assertEquals(List(("yes4", emptyList)), inst.decompose(new State, List(), List()).toList)
  }

  /** Characterization test: an inapplicable task yields nothing today — it does not throw.
    * The search sees "no decomposition" and fails that branch; the user sees "no plan". */
  @Test def verifyYieldsNothingWhenNoMethodBinds(): Unit = {
    val inst = instanceWith(
      Method("never1", ExpressionNot(ExpressionNil()), emptyList),
      Method("never2", ExpressionNot(ExpressionNil()), emptyList))
    assertTrue(inst.decompose(new State, List(), List()).isEmpty)
    // A task with no methods at all takes the same path (`.find` over an empty iterator),
    // so it is asserted here rather than given its own test.
    assertTrue(instanceWith().decompose(new State, List(), List()).isEmpty)
  }
}
