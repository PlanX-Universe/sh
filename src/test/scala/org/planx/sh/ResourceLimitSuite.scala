package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.client.Client
import org.planx.sh.problem.Operator
import org.planx.sh.solving.{Binding, Expression, PlanGeneration, State}
import org.planx.sh.utility.Statistics

/** Running out of memory during the search is reported as such, not as "no plan". */
class ResourceLimitSuite {

  /** An operator whose precondition throws, standing in for a search that exhausts the heap. */
  private def operatorThrowing(error: Throwable): Operator = {
    val o = new Operator { _name = "op" }
    o.precondition = new Expression {
      def getBindings(state: State, binding: Binding): Iterator[Binding] = throw error
    }
    o
  }

  @Test def verifyOutOfMemoryDuringSearchIsReported(): Unit = {
    Statistics.status = ""
    val o = operatorThrowing(new OutOfMemoryError("test"))
    val plans = PlanGeneration(new State, List(), List(o)).process(List(List(o(List()))), 1)
    assertEquals(None, plans)
    assertEquals("out of memory", Statistics.status)
    Statistics.status = ""
  }

  @Test def verifyResourceLimitHasItsOwnOutcome(): Unit = {
    assertEquals(5, Client.ResourceLimit.code)
    assertEquals("resource limit", Client.ResourceLimit.status)
    assertNotEquals(Client.NoPlan.code, Client.ResourceLimit.code)
  }
}
