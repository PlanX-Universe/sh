package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.ir.Pipeline
import org.planx.sh.problem.{Constant, Var}
import org.planx.sh.services.PlanningServices
import org.planx.sh.solving.{Bindable, Binding, Expression, ExpressionAtomic, ExpressionForall, ExpressionNil, ExpressionOr, State}

import java.io.ByteArrayOutputStream
import java.util.concurrent.atomic.AtomicInteger

/** Goal task lists, axioms in method preconditions, disjunctive preconditions and unification.
  * Domains and problems are small HPDL strings written for the test. */
class DomainPreprocessingSuite {

  private val domain =
    """(define (domain d)
      | (:requirements :strips :typing :derived-predicates)
      | (:types thing stone)
      | (:predicates (have ?t - thing))
      | (:derived (held ?t - thing) (have ?t))
      | (:action pickup :parameters (?p - thing) :precondition () :effect (have ?p))
      | (:action drop :parameters (?d - thing) :precondition (have ?d) :effect (not (have ?d)))
      | (:task release
      |   :parameters (?x - thing)
      |   (:method m :precondition (held ?x) :tasks (sequence (drop ?x))))
      | (:task release_any
      |   :parameters ()
      |   (:method m :precondition (held ?y) :tasks (sequence (drop ?y))))
      |)""".stripMargin

  private def problem(init: String, goal: String) =
    s"""(define (problem p) (:domain d) (:requirements :strips)
       | (:objects kiwi - thing rock - stone) (:init $init) (:goal-tasks $goal))""".stripMargin

  /** The plan's actions, one per line, or None when no plan is found. */
  private def plan(problemText: String): Option[List[String]] = {
    val d = Pipeline.domainFromString(domain)
    val p = Pipeline.problemFromString(problemText)
    PlanningServices.planWithParsedDomainAndProblem(d, p, 1)
      .map(_.head.toSimpleText.split("\n").toList.map(_.trim).filter(_.nonEmpty))
  }

  /** Two equal tasks in an unordered goal list are two tasks, not one or none. */
  @Test def verifyUnorderedGoalKeepsEqualTasks(): Unit = {
    val result = plan(problem("", "(unordered (pickup kiwi) (pickup kiwi))"))
    assertEquals(Some(2), result.map(_.length))
  }

  /** A derived predicate in a method precondition is evaluated for the method's arguments. */
  @Test def verifyAxiomInMethodPrecondition(): Unit = {
    val result = plan(problem("(have kiwi)", "(sequence (release kiwi))"))
    assertEquals(Some(List("1) drop(kiwi)")), result)
  }

  /** A derived predicate binds a variable the method has not bound yet. */
  @Test def verifyAxiomBindsAnUnboundVariable(): Unit = {
    val result = plan(problem("(have kiwi)", "(sequence (release_any))"))
    assertEquals(Some(List("1) drop(kiwi)")), result)
  }

  /** The type of a parameter of a derived predicate restricts the values it holds for. */
  @Test def verifyTypedAxiomParameterIsChecked(): Unit = {
    assertEquals(None, plan(problem("(have rock)", "(sequence (release_any))")))
  }

  /** The body of a forall sees the variables bound outside it: with ?t bound to t1, "every
    * package is in ?t" is false when the only package is in t2. */
  @Test def verifyForallKeepsTheOuterBinding(): Unit = {
    val state = new State
    state.add("package", Array(Constant("p1")))
    state.add("in", Array(Constant("p1"), Constant("t2")))
    val forall = ExpressionForall(List(Var(Symbol("z"))),
      ExpressionAtomic("package", Bindable(List(Var(Symbol("z"))))),
      ExpressionAtomic("in", Bindable(List(Var(Symbol("z")), Var(Symbol("t"))))))
    assertFalse(forall.getBindings(state, Binding((Var(Symbol("t")), Constant("t1")))).hasNext)
    assertTrue(forall.getBindings(state, Binding((Var(Symbol("t")), Constant("t2")))).hasNext)
  }

  /** `or` asks its left operand for bindings once. */
  @Test def verifyOrEvaluatesItsLeftOperandOnce(): Unit = {
    val counter = new AtomicInteger
    val left = new Expression {
      def getBindings(state: State, binding: Binding): Iterator[Binding] = {
        counter.incrementAndGet(); Iterator.single(binding)
      }
    }
    ExpressionOr(left, ExpressionNil()).getBindings(new State, Binding()).toList
    assertEquals(1, counter.get)
  }

  /** A failed match of a constant prints nothing. */
  @Test def verifyFailedUnificationPrintsNothing(): Unit = {
    val out = new ByteArrayOutputStream
    Console.withOut(out) {
      assertEquals(None, Bindable(List(Constant("a"))).unify(List(Constant("b")), Binding()))
    }
    assertEquals("", out.toString)
  }
}
