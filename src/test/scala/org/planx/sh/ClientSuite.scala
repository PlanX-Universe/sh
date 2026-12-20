package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.client.Client

class ClientSuite {

  @Test def verifyOutcomeStatusAndCode(): Unit = {
    assertEquals("solved", Client.Solved.status)
    assertEquals(0, Client.Solved.code)
    assertEquals("no plan", Client.NoPlan.status)
    assertEquals(1, Client.NoPlan.code)
    assertEquals("error", Client.BadUsage.status)
    assertEquals(2, Client.BadUsage.code)
    assertEquals("domain mismatch", Client.Mismatch.status)
    assertEquals(3, Client.Mismatch.code)
    assertEquals("error", Client.Failure.status)
    assertEquals(4, Client.Failure.code)
    assertEquals("loops pruned", Client.LoopsPruned.status)
    assertEquals(6, Client.LoopsPruned.code)
  }

  @Test def verifyOnlyUsageAndFailureShareStatus(): Unit = {
    val all = List(Client.Solved, Client.NoPlan, Client.BadUsage, Client.Mismatch, Client.Failure, Client.ResourceLimit, Client.LoopsPruned)
    val shared = all.groupBy(_.status).filter { case (_, os) => os.size > 1 }
    assertEquals(Set("error"), shared.keySet)
  }
}
