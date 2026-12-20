package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.problem.{Constant, Delete, Effect, Method, Operator, Predicate, Task, TaskList, Term, Var}
import org.planx.sh.solving.{Bindable, Binding, Expression, ExpressionAtomic, ExpressionNil, InstanceUnifier, PlanGeneration, State}

import java.util.concurrent.atomic.AtomicInteger

/** 5.7 (SH-MB): `decompose` yields the decompositions of *every* method of a task, in declaration
  * order, each with all of its own bindings — instead of stopping at the first method that binds.
  *
  * Every fixture here is hand-built, so the suite has no `data/` dependency and runs on any
  * checkout (CodingGuidelines §7). These expectations are `sh-mb`-only: a JUnit test must never
  * branch on "am I SH or SH-MB" at runtime, so the branch itself is the only signal.
  */
class ShMbBacktrackingSuite {

  private val emptyList = TaskList("sequence", List())

  /** A hand-built operator. Effects may only mention constant or parameter arguments: an
    * operator's effect variables are resolved from its own parameter blueprint
    * (`Operator.valuesToDelete`), not from the precondition's binding. */
  private def operator(name: String,
                       pre: Expression,
                       parameters: List[Term] = List(),
                       delete: List[Effect] = List(),
                       add: List[Effect] = List()): Operator = {
    val o = new Operator { _name = name }
    o.precondition = pre
    o.parameters = parameters
    o.delete = delete
    o.add = add
    o
  }

  /** A zero-argument operator that is applicable whenever `pre` binds. */
  private def nullary(name: String, pre: Expression = ExpressionNil()): Operator = operator(name, pre)

  private def instanceWith(methods: Method*): InstanceUnifier = {
    val t = new Task { _name = "t" }
    methods.foreach(t.addMethod)
    t(List())
  }

  /** An `Expression` that records how often the search asks it for bindings. */
  private class CountingExpression(inner: Expression, counter: AtomicInteger) extends Expression {
    override def getBindings(state: State, binding: Binding): Iterator[Binding] = {
      counter.incrementAndGet()
      inner.getBindings(state, binding)
    }
  }

  // ---------------------------------------------------------------- all methods, in order

  /** TC-001: two methods that both bind are both yielded, in declaration order, each carrying its
    * own subtask list. On the `sh` branch the same call returns only `m1` (`Task.scala` used
    * `.find(_.nonEmpty)`). */
  @Test def verifyYieldsEveryMethodOfTheTaskInDeclarationOrder(): Unit = {
    val firstBody = TaskList("sequence", List(Predicate("ok1", List())))
    val secondBody = TaskList("sequence", List(Predicate("ok2", List())))
    val inst = instanceWith(
      Method("m1", ExpressionNil(), firstBody),
      Method("m2", ExpressionNil(), secondBody))

    val result = inst.decompose(new State, List(), List(nullary("ok1"), nullary("ok2"))).toList

    assertEquals(List("m1", "m2"), result.map { case (name, _) => name })
    assertEquals(List("ok1()", "ok2()"), result.map { case (_, tl) => tl.tasks.head.toString })
  }

  /** TC-013: all bindings of `m1` are produced before `m2` is reached. Within-method binding order
    * is not asserted — it is an internal detail of `ArgumentsContainer` (`byarity` prepends). */
  @Test def verifyAllBindingsOfOneMethodComeBeforeTheNextMethod(): Unit = {
    val state = new State
    state.add("p", Array(Constant("a")))
    state.add("p", Array(Constant("b")))
    state.add("r", Array(Constant("c")))

    val inst = instanceWith(
      Method("m1", ExpressionAtomic("p", Bindable(List(Var(Symbol("x"))))),
        TaskList("sequence", List(Predicate("p", List(Var(Symbol("x"))))))),
      Method("m2", ExpressionAtomic("r", Bindable(List(Var(Symbol("y"))))),
        TaskList("sequence", List(Predicate("r", List(Var(Symbol("y"))))))))

    val ops = List(
      operator("p", ExpressionNil(), List(Var(Symbol("x")))),
      operator("r", ExpressionNil(), List(Var(Symbol("y")))))

    val result = inst.decompose(state, List(), ops).toList

    assertEquals(List("m1", "m1", "m2"), result.map { case (name, _) => name })
    assertEquals(Set("p(a)", "p(b)"),
      result.take(2).map { case (_, tl) => tl.tasks.head.toString }.toSet)
    assertEquals("r(c)", result.last._2.tasks.head.toString)
  }

  /** TC-014: one method with three bindings yields three *distinct* decompositions and no
    * duplicates — an accidental `++` instead of `flatMap` would multiply the subtree per binding. */
  @Test def verifyOneMethodWithManyBindingsYieldsNoDuplicates(): Unit = {
    val state = new State
    Seq("a", "b", "c").foreach(v => state.add("p", Array(Constant(v))))

    val inst = instanceWith(
      Method("m", ExpressionAtomic("p", Bindable(List(Var(Symbol("x"))))),
        TaskList("sequence", List(Predicate("p", List(Var(Symbol("x"))))))))

    val result = inst.decompose(state, List(), List(operator("p", ExpressionNil(), List(Var(Symbol("x")))))).toList

    assertEquals(3, result.size)
    assertEquals(List("m", "m", "m"), result.map { case (name, _) => name })
    val bodies = result.map { case (_, tl) => tl.tasks.head.toString }
    assertEquals(3, bodies.toSet.size)
    assertEquals(Set("p(a)", "p(b)", "p(c)"), bodies.toSet)
  }

  // ---------------------------------------------------------------- laziness

  /** TC-017: the flatMap must stay lazy. If `decompose` eagerly instantiated every method's
    * subtree before the search consumed the first decomposition, the 24 blocksworld problems
    * SH-MB cannot solve would each pay the full cost of every method before giving up. */
  @Test def verifyLaterMethodsAreNotEvaluatedUntilTheEarlierOnesAreExhausted(): Unit = {
    val state = new State
    state.add("p", Array(Constant("a")))
    state.add("p", Array(Constant("b")))
    val counter = new AtomicInteger(0)

    val inst = instanceWith(
      Method("m1", ExpressionAtomic("p", Bindable(List(Var(Symbol("x"))))),
        TaskList("sequence", List(Predicate("p", List(Var(Symbol("x"))))))),
      Method("m2", new CountingExpression(ExpressionNil(), counter), emptyList))

    val it = inst.decompose(state, List(), List(operator("p", ExpressionNil(), List(Var(Symbol("x"))))))

    it.next()
    assertTrue("m2 was evaluated while producing m1's first decomposition", counter.get() == 0)
    it.next()
    assertTrue("m2 was evaluated while producing m1's second binding", counter.get() == 0)
    it.next()
    assertEquals(1, counter.get())
    assertFalse(it.hasNext)
  }

  // ---------------------------------------------------------------- edge cases

  /** TC-015: an empty subtask list is one decomposition with no subtasks, not zero decompositions. */
  @Test def verifyMethodWithAnEmptySubtaskListYieldsOneEmptyDecomposition(): Unit = {
    val result = instanceWith(Method("m", ExpressionNil(), emptyList))
      .decompose(new State, List(), List()).toList

    assertEquals(1, result.size)
    assertEquals("m", result.head._1)
    assertTrue(result.head._2.tasks.isEmpty)
  }

  /** TC-015 followed through the search: an empty task list is a finished branch, so the plan
    * exists and has no actions. */
  @Test def verifyAnEmptySubtaskListIsAPlanWithNoActions(): Unit = {
    val t = new Task { _name = "t" }
    t.addMethod(Method("m", ExpressionNil(), emptyList))

    val plans = PlanGeneration(new State, List(), List()).process(List(List(t(List()))), 1)

    assertTrue("a decomposition with no subtasks should finish the search", plans.isDefined)
    assertEquals(0, plans.get.head.length)
  }

  /** TC-016: nested task lists are deep-cloned per decomposition, so `decompose` is repeatable and
    * the domain definition is never mutated by instantiating a binding. */
  @Test def verifyNestedTaskListsAreClonedAndDecomposeIsRepeatable(): Unit = {
    val nested = TaskList("sequence", List(Predicate("p", List(Var(Symbol("x"))))))
    val body = TaskList("sequence", List(Predicate("p", List(Var(Symbol("x")))), nested))
    val inst = instanceWith(Method("m", ExpressionAtomic("p", Bindable(List(Var(Symbol("x"))))), body))

    val state = new State
    state.add("p", Array(Constant("a")))
    val ops = List(operator("p", ExpressionNil(), List(Var(Symbol("x")))))

    val first = inst.decompose(state, List(), ops).toList
    val second = inst.decompose(state, List(), ops).toList

    assertEquals(1, first.size)
    assertEquals(first.map { case (_, tl) => tl.toString }, second.map { case (_, tl) => tl.toString })

    val tl = first.head._2
    assertEquals(2, tl.tasks.size)
    assertEquals("p(a)", tl.tasks.head.toString)
    tl.tasks(1) match {
      case inner: TaskList =>
        assertEquals("sequence", inner.ordering)
        assertEquals(List("p(a)"), inner.tasks.map(_.toString))
      case other => fail("expected a nested TaskList, got " + other)
    }
  }

  // ---------------------------------------------------------------- state restoration

  /** TC-002 — the state-restoration proof.
    *
    * `m1` = [del, dead]. `del` needs `q` and deletes it; `dead` needs `q` too, so once `del` has
    * run the rest of `m1` must fail. `m2` needs `q` as well, and its body is [ok].
    *
    * A plan can therefore only come from `m2`, and only if `PlanGeneration`'s `o.undo(state)`
    * (called on backtrack) put `q` back before the search moved on to `m2`. Two independent facts
    * are pinned by this one assertion:
    *   - if `undo` did not restore `q`, nothing would bind and there would be no plan at all
    *     (see `verifyTheRestorationFixtureFindsNoPlanWithoutQ`);
    *   - if `del` had never executed, `dead` would have bound and `m1` would have produced the
    *     plan, so the recorded method name would be `m1`, not `m2`.
    */
  @Test def verifyTheStateIsRestoredBeforeTheNextMethodIsTried(): Unit = {
    val plans = runRestorationFixture(withQ = true)

    assertTrue("a plan must exist; only m2 can supply one", plans.isDefined)
    val plan = plans.get.head
    assertEquals("the plan must come from m2, not m1",
      List("m2"), plan.decompositions.map { case (_, name, _) => name })
    assertEquals("   1) ok()", plan.toSimpleText)
  }

  /** The same fixture without `q`: no method binds, so there is no plan. This pins that the
    * fixture is not trivially solvable and that `q` is what separates the two runs. */
  @Test def verifyTheRestorationFixtureFindsNoPlanWithoutQ(): Unit = {
    assertFalse(runRestorationFixture(withQ = false).isDefined)
  }

  private def runRestorationFixture(withQ: Boolean) = {
    val state = new State
    if (withQ) state.add("q", Array(Constant("a")))

    val del = operator("del", ExpressionAtomic("q", Bindable(List(Var(Symbol("x"))))),
      delete = List(Delete(Predicate("q", List(Constant("a"))))))
    val dead = operator("dead", ExpressionAtomic("q", Bindable(List(Var(Symbol("x"))))))
    val ok = operator("ok", ExpressionNil())

    val t = new Task { _name = "t" }
    t.addMethod(Method("m1", ExpressionNil(),
      TaskList("sequence", List(Predicate("del", List()), Predicate("dead", List())))))
    t.addMethod(Method("m2", ExpressionAtomic("q", Bindable(List(Var(Symbol("x"))))),
      TaskList("sequence", List(Predicate("ok", List())))))

    PlanGeneration(state, List(), List(del, dead, ok)).process(List(List(t(List()))), 1)
  }
}
