package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.problem.{Constant, Term, Var}
import org.planx.sh.solving._

import scala.util.Random

/** Filters (conditions that bind nothing and give at most one result) are checked as soon as their
  * variables are bound; the bindings of the whole condition, and their order, stay the same. */
class ConditionOrderSuite {
  private def c(s: String) = Constant(s)
  private def v(s: String) = Var(Symbol(s))
  private def atom(name: String, args: Term*) = ExpressionAtomic(name, Bindable(args.toList))
  private def and(es: Expression*): Expression = es.reduceRight(ExpressionAnd(_, _))

  @Test def verifyFilterMovesToWhereItsVariablesAreBound(): Unit = {
    val original = and(atom("p", v("x")), atom("q", v("y")), ExpressionNot(atom("r", v("x"))))
    assertEquals(and(atom("p", v("x")), ExpressionNot(atom("r", v("x"))), atom("q", v("y"))),
      ConditionOrder.pushFilters(original))
  }

  @Test def verifyOrAndUnboundFiltersStay(): Unit = {
    val withOr = and(atom("p", v("x")), atom("q", v("y")), ExpressionOr(atom("r", v("x")), atom("s", v("x"))))
    assertEquals(withOr, ConditionOrder.pushFilters(withOr))
    val unbound = and(atom("p", v("x")), atom("q", v("y")), ExpressionNot(atom("r", v("z"))))
    assertEquals(unbound, ConditionOrder.pushFilters(unbound))
  }

  @Test def verifySameBindingsInTheSameOrder(): Unit = {
    val rnd = new Random(20261220)
    val consts = List("a", "b", "c").map(c)
    val vars = List("x", "y", "z").map(v)
    def term(): Term = if (rnd.nextInt(4) == 0) consts(rnd.nextInt(3)) else vars(rnd.nextInt(3))
    def conjunct(): Expression = rnd.nextInt(6) match {
      case 0 => ExpressionNot(atom("q", term()))
      case 1 => ExpressionComparison(Comparison("=", List(vars(rnd.nextInt(3)), consts(rnd.nextInt(3)))))
      case 2 => atom("q", term())
      case _ => atom("p", term(), term())
    }
    var moved = 0
    for (round <- 1 to 500) {
      val state = new State
      for (_ <- 1 to 6) state.add("p", Array(consts(rnd.nextInt(3)), consts(rnd.nextInt(3))))
      for (_ <- 1 to 2) state.add("q", Array(consts(rnd.nextInt(3))))
      val original = and(List.fill(2 + rnd.nextInt(4))(conjunct()): _*)
      val reordered = ConditionOrder.pushFilters(original)
      if (reordered != original) moved += 1
      assertEquals(s"round $round: $original vs $reordered",
        original.getBindings(state, Binding()).toList, reordered.getBindings(state, Binding()).toList)
    }
    assertTrue("the random conditions should exercise reordering, moved " + moved, moved > 50)
  }
}
