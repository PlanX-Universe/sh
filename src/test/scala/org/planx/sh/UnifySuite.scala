package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.problem.{Constant, Number, Var}
import org.planx.sh.solving.{Bindable, Binding}

/** Unification of a blueprint (terms with variables) against stored arguments, and substitution. */
class UnifySuite {
  private val x = Var(Symbol("x")); private val y = Var(Symbol("y"))
  private val a = Constant("a"); private val b = Constant("b")

  @Test def verifyBindsVariables(): Unit =
    assertEquals(Some(Binding((x, a), (y, b))), Bindable(List(x, y)).unify(List(a, b), Binding()))

  @Test def verifyRepeatedVariableMustMatch(): Unit = {
    assertEquals(Some(Binding((x, a))), Bindable(List(x, x)).unify(List(a, a), Binding()))
    assertEquals(None, Bindable(List(x, x)).unify(List(a, b), Binding()))
  }

  @Test def verifyRespectsIncomingBinding(): Unit = {
    assertEquals(None, Bindable(List(x)).unify(List(b), Binding((x, a))))
    assertEquals(Some(Binding((x, a))), Bindable(List(x)).unify(List(a), Binding((x, a))))
  }

  @Test def verifyConstantsMustBeEqual(): Unit = {
    assertEquals(Some(Binding()), Bindable(List(a, Number(2))).unify(List(a, Number(2)), Binding()))
    assertEquals(None, Bindable(List(a)).unify(List(b), Binding()))
  }

  @Test def verifyLengthMismatchFails(): Unit = {
    assertEquals(None, Bindable(List(x)).unify(List(a, b), Binding()))
    assertEquals(None, Bindable(List(x, y)).unify(List(a), Binding()))
  }

  @Test def verifyNonTermValueDoesNotBind(): Unit =
    assertEquals(None, Bindable(List(x)).unify(List("raw"), Binding()))

  @Test def verifySubstitution(): Unit = {
    assertEquals(List(a, y), Bindable(List(x, y)).apply(Binding((x, a))))
    val ground = List(a, b)
    assertSame("no variables: the list itself", ground, Bindable(ground).apply(Binding((x, a))))
    val open = List(x, y)
    assertSame("empty binding: the list itself", open, Bindable(open).apply(Binding()))
  }
}
