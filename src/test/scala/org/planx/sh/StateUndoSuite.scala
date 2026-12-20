package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.problem.{Add, Constant, Delete, Effect, ForallEffect, NumericAssignment, Number, Operator, Predicate, Term, Var}
import org.planx.sh.solving.{Bindable, Binding, ExpressionAtomic, ExpressionNil, Function, State}

/** State updates and their undo. Backtracking relies on `undo` returning the state to exactly
  * what it was before `execute`; every test here applies an operator (or a state change) and
  * checks the state afterwards. All fixtures are hand-built. */
class StateUndoSuite {

  private def a(c: String) = Constant(c)

  /** Number of atoms `name(args)` in the state, found through the state's own lookup. */
  private def count(state: State, name: String, args: Term*): Int =
    state.getBindings(name, Bindable(args.toList), Binding()).size

  private def operator(params: List[Term] = List(),
                       add: List[Effect] = List(),
                       delete: List[Effect] = List(),
                       assign: List[NumericAssignment] = List()): Operator = {
    val o = new Operator { _name = "op" }
    o.precondition = ExpressionNil()
    o.parameters = params
    o.add = add
    o.delete = delete
    o.assignment = assign
    o
  }

  private def executeAndUndo(o: Operator, args: List[Term], state: State): Unit = {
    val inst = o(args)
    inst.execute(state, Binding())
    inst.undo(state)
  }

  // ---------------------------------------------------------------- State.remove

  /** Removing an atom that is not in the state must not remove another atom of the same
    * predicate. Fails when exactly one atom of that predicate and arity is left. */
  @Test def verifyRemovingAnAbsentAtomKeepsTheOtherAtom(): Unit = {
    val state = new State
    state.add("p", Array(a("a")))
    state.remove("p", Array(a("b")))
    assertEquals(1, count(state, "p", a("a")))
  }

  // ---------------------------------------------------------------- execute followed by undo

  /** An add effect for an atom that is already true must leave it true after undo. */
  @Test def verifyUndoKeepsAnAtomThatWasAlreadyTrue(): Unit = {
    val state = new State
    state.add("p", Array(a("a")))
    executeAndUndo(operator(List(Var(Symbol("x"))), add = List(Add(Predicate("p", List(Var(Symbol("x"))))))), List(a("a")), state)
    assertEquals(1, count(state, "p", a("a")))
  }

  /** A delete effect for an atom that is not true must leave it false after undo. */
  @Test def verifyUndoDoesNotAddAnAtomThatWasFalse(): Unit = {
    val state = new State
    executeAndUndo(operator(List(Var(Symbol("x"))), delete = List(Delete(Predicate("p", List(Var(Symbol("x"))))))), List(a("a")), state)
    assertEquals(0, count(state, "p", a("a")))
  }

  /** Deleting and adding the same atom (as `move` in dwr does with `occupied`) from a state where
    * it is false must leave it false after undo. */
  @Test def verifyUndoOfDeleteAndAddOfTheSameAtom(): Unit = {
    val state = new State
    val p = Predicate("p", List(Var(Symbol("x"))))
    executeAndUndo(operator(List(Var(Symbol("x"))), add = List(Add(p)), delete = List(Delete(p))), List(a("a")), state)
    assertEquals(0, count(state, "p", a("a")))
  }

  /** A forall delete effect must be undone with the atoms it actually deleted. */
  @Test def verifyUndoOfForallDelete(): Unit = {
    val state = new State
    state.add("q", Array(a("a")))
    state.add("q", Array(a("b")))
    val forall = ForallEffect(ExpressionAtomic("q", Bindable(List(Var(Symbol("y"))))),
                              List(Delete(Predicate("q", List(Var(Symbol("y")))))), addList = false)
    val inst = operator(delete = List(forall))(List())
    inst.execute(state, Binding())
    assertEquals("execute deletes every q", 0, count(state, "q", Var(Symbol("z"))))
    inst.undo(state)
    assertEquals(1, count(state, "q", a("a")))
    assertEquals(1, count(state, "q", a("b")))
  }

  /** Undo of a numeric increase must restore the old value, with a single atom for the fluent. */
  @Test def verifyUndoOfNumericIncrease(): Unit = {
    val state = new State
    state.add("fuel", Array(a("t"), Number(5)))
    val increase = NumericAssignment("increase", Function("fuel", List(Var(Symbol("x")))), Number(3))
    val inst = operator(List(Var(Symbol("x"))), assign = List(increase))(List(a("t")))
    inst.execute(state, Binding())
    assertEquals("execute increases the value", Number(8), state.evaluate("fuel", List(a("t")), Binding()))
    inst.undo(state)
    assertEquals(Number(5), state.evaluate("fuel", List(a("t")), Binding()))
    assertEquals(1, state.size("fuel"))
  }

  // ---------------------------------------------------------------- State.update

  /** After updating two of three fluents that shared a value, each must be found by its new value. */
  @Test def verifyUpdatedFluentsAreFoundByTheirNewValue(): Unit = {
    val state = new State
    for (t <- List("t1", "t2", "t3")) state.add("fuel", Array(a(t), Number(5)))
    state.update("fuel", Array(a("t1"), Number(5)), Number(8))
    state.update("fuel", Array(a("t2"), Number(5)), Number(8))
    assertEquals(2, count(state, "fuel", Var(Symbol("x")), Number(8)))
    assertEquals(1, count(state, "fuel", Var(Symbol("x")), Number(5)))
  }
}
