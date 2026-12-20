package org.planx.sh.ir

import org.junit._
import org.junit.Assert._
import org.planx.sh.services.PlanningServices
import org.planx.sh.utility.Statistics

/** The HPDL front end, the lowering, and the language features added with the IR. */
class HpdlIrSuite {

  private def plan(domain: String, problem: String, goalCheck: Boolean = true): Option[List[String]] = {
    val d = Lowering.domain(HpdlFrontEnd.parseDomain(domain))
    val p = Lowering.problem(HpdlFrontEnd.parseProblem(problem))
    PlanningServices.planWithParsedDomainAndProblem(d, p, 1, goalCheck = goalCheck)
      .map(_.head.toSimpleText.split("\n").toList.map(_.trim).filter(_.nonEmpty))
  }

  private def problem(objects: String, init: String, tasks: String, goal: String = "") =
    s"(define (problem p) (:domain d) (:requirements :strips) (:objects $objects) (:init $init) (:goal-tasks $tasks) $goal)"

  /** A syntax error reports its line and column. */
  @Test def verifySyntaxErrorHasPosition(): Unit = {
    try {
      HpdlFrontEnd.parseDomain("(define (domain d)\n  (:requirements :strips)\n  (:action a :parameters (?x) :precondition (p ?x) :effect (q ?x)")
      fail("expected a parse error")
    } catch {
      case e: IrException => assertEquals(3, e.pos.line)
    }
  }

  /** The position of a node is kept but does not count in comparisons. */
  @Test def verifyPositionsDoNotCountInEquality(): Unit = {
    val a = HpdlFrontEnd.parseDomain("(define (domain d) (:predicates (p ?x) (q ?x)) (:action a :parameters (?x) :precondition (p ?x) :effect (q ?x)))")
    val b = HpdlFrontEnd.parseDomain("(define (domain d) (:predicates (p ?x) (q ?x))\n\n   (:action a :parameters (?x)\n :precondition (p ?x) :effect (q ?x)))")
    assertEquals(a, b)
    assertNotEquals(a.actions.head.pos, b.actions.head.pos)
  }

  /** A method without a name gets one from its task and position. */
  @Test def verifyUnnamedMethodIsNamed(): Unit = {
    val d = HpdlFrontEnd.parseDomain(
      """(define (domain d) (:requirements :strips)
        | (:task t :parameters () (:method m1 :precondition () :tasks ()) (:method :precondition () :tasks ())))""".stripMargin)
    assertEquals(List("m1", "t-2"), d.tasks.head.methods.map(_.name))
  }

  /** Variables of a method that are not parameters of its task are kept, untyped, in order of first use. */
  @Test def verifyMethodVariables(): Unit = {
    val d = HpdlFrontEnd.parseDomain(
      """(define (domain d) (:requirements :strips)
        | (:predicates (p ?x ?y) (q ?x) (r ?x))
        | (:task t :parameters (?x) (:method m :precondition (and (p ?x ?y) (forall (?z) (q ?z)) (r ?w)) :tasks (sequence (t ?y) (t ?v)))))""".stripMargin)
    assertEquals(List(TypedVar("y", None)(), TypedVar("w", None)(), TypedVar("v", None)()), d.tasks.head.methods.head.vars)
  }

  /** A declared requirement that SH does not support stops the parse. */
  @Test def verifyUnsupportedRequirementIsRejected(): Unit = {
    try {
      HpdlFrontEnd.parseDomain("(define (domain d) (:requirements :strips :durative-actions) (:action a :parameters () :effect ()))")
      fail("expected an error")
    } catch {
      case e: IrException => assertTrue(e.getMessage, e.getMessage.contains(":durative-actions"))
    }
  }

  /** A feature used without its requirement gives a warning naming the requirement. */
  @Test def verifyUndeclaredFeatureWarning(): Unit = {
    val d = HpdlFrontEnd.parseDomain(
      "(define (domain d) (:requirements :strips) (:predicates (p ?x)) (:action a :parameters (?x) :precondition (not (p ?x)) :effect ()))")
    val warnings = Checks.undeclaredFeatures(d)
    assertEquals(1, warnings.size)
    assertTrue(warnings.head, warnings.head.contains(":negative-preconditions"))
    val adl = HpdlFrontEnd.parseDomain(
      "(define (domain d) (:requirements :adl :negative-preconditions) (:predicates (p ?x)) (:action a :parameters (?x) :precondition (or (not (p ?x)) (exists (?y) (p ?y))) :effect ()))")
    assertEquals(Nil, Checks.undeclaredFeatures(adl))
  }

  /** Constants of the domain are objects of their types in every problem. */
  @Test def verifyConstants(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips :typing)
        | (:types room) (:constants hall - room)
        | (:predicates (cleaned ?r - room))
        | (:action clean :parameters (?r - room) :precondition () :effect (cleaned ?r))
        | (:task clean-all :parameters () (:method m :precondition (room ?r) :tasks (sequence (clean ?r)))))""".stripMargin
    assertEquals(Some(List("1) clean(hall)")), plan(domain, problem("", "", "(sequence (clean-all))")))
  }

  /** `exists` holds when its body has a solution, binds nothing outside, and works under `not`. */
  @Test def verifyExists(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips :existential-preconditions :negative-preconditions)
        | (:predicates (on ?x ?y) (free ?x) (done ?x))
        | (:action mark :parameters (?x) :precondition (exists (?y) (on ?x ?y)) :effect (done ?x))
        | (:action mark-free :parameters (?x) :precondition (not (exists (?y) (on ?y ?x))) :effect (free ?x))
        | (:task t :parameters () (:method m :precondition (and (done ?x) (exists (?x) (free ?x))) :tasks ())))""".stripMargin
    assertEquals(Some(List("1) mark(a)")), plan(domain, problem("a b", "(on a b)", "(sequence (mark a))")))
    assertEquals(None, plan(domain, problem("a b", "(on a b)", "(sequence (mark b))")))
    assertEquals(Some(List("1) mark-free(a)")), plan(domain, problem("a b", "(on a b)", "(sequence (mark-free a))")))
    assertEquals(None, plan(domain, problem("a b", "(on a b)", "(sequence (mark-free b))")))
    // the quantified ?x is not the method's ?x: done(a) and free(b) both hold
    assertEquals(Some(Nil), plan(domain, problem("a b", "(done a) (free b)", "(sequence (t))")))
  }

  /** `when` can appear at the top of an effect, and a conditional effect can add and delete atoms. */
  @Test def verifyWhenAnywhere(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips :conditional-effects)
        | (:predicates (light ?x) (dark ?x) (powered ?x) (switched ?x))
        | (:action switch :parameters (?x) :precondition ()
        |   :effect (and (switched ?x) (when (powered ?x) (and (light ?x) (not (dark ?x))))))
        | (:action check-light :parameters (?x) :precondition (and (light ?x) (switched ?x) (not (dark ?x))) :effect ()))""".stripMargin
    assertEquals(Some(List("1) switch(a)", "2) check-light(a)")),
      plan(domain, problem("a", "(dark a) (powered a)", "(sequence (switch a) (check-light a))")))
    assertEquals(None, plan(domain, problem("a", "(dark a)", "(sequence (switch a) (check-light a))")))
  }

  /** An untyped parameter accepts any object. */
  @Test def verifyUntypedParameterHasNoGuard(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips)
        | (:predicates (seen ?x))
        | (:action look :parameters (?x) :precondition () :effect (seen ?x)))""".stripMargin
    assertEquals(Some(List("1) look(a)")), plan(domain, problem("a", "", "(sequence (look a))")))
  }

  /** The state goal is checked after the plan, unless the check is switched off. */
  @Test def verifyGoalCheck(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips)
        | (:types place) (:predicates (at ?x) (visited ?x))
        | (:action go :parameters (?x) :precondition () :effect (and (at ?x) (visited ?x)))
        | (:task tour :parameters ()
        |   (:method one :precondition (and (place ?x)) :tasks (sequence (go ?x)))))""".stripMargin
    val withGoal = problem("a b - place", "", "(sequence (tour))", "(:goal (at a))")
    // the first binding of the method visits b; only a reaches the goal, so the check makes the search backtrack
    assertEquals(Some(List("1) go(a)")), plan(domain, withGoal))
    assertEquals("on", Statistics.goalCheck)
    assertEquals(Some(List("1) go(b)")), plan(domain, withGoal, goalCheck = false))
    assertEquals("off", Statistics.goalCheck)
    assertEquals(Some(List("1) go(b)")), plan(domain, problem("a b - place", "", "(sequence (tour))")))
    assertEquals("none", Statistics.goalCheck)
  }

  /** Type guards come before the precondition, so that they are checked first. */
  @Test def verifyGuardsFirst(): Unit = {
    val d = Lowering.domain(HpdlFrontEnd.parseDomain(
      """(define (domain d) (:requirements :strips :typing) (:types b) (:predicates (p ?x - b))
        | (:action a :parameters (?x - b) :precondition (p ?x) :effect ()))""".stripMargin))
    val pre = d._operators.head.precondition.toString
    assertTrue(pre, pre.indexOf("ExpressionAtomic(b,") < pre.indexOf("ExpressionAtomic(p,"))
  }

  private def errorOf(domain: String): IrException =
    try { HpdlFrontEnd.parseDomain(domain); throw new AssertionError("expected an error") }
    catch { case e: IrException => e }

  private val base =
    """(define (domain d) (:requirements :strips)
      | (:predicates (p ?x) (q ?x))
      | (:action a :parameters (?x) :precondition (p ?x) :effect (q ?x))
      | (:task t :parameters (?x) (:method m :precondition (p ?x) :tasks (sequence (a ?x)))))""".stripMargin

  /** A misspelled keyword is reported where it is, with the closest keyword. */
  @Test def verifyMisspelledKeyword(): Unit = {
    val e = errorOf(base.replace(":predicates", ":pedicates"))
    assertEquals((2, 3), (e.pos.line, e.pos.column))
    assertTrue(e.getMessage, e.getMessage.contains("did you mean ':predicates'"))
    val f = errorOf(base.replace(":precondition (p ?x) :effect", ":preconditon (p ?x) :effect"))
    assertEquals(3, f.pos.line)
    assertTrue(f.getMessage, f.getMessage.contains("did you mean ':precondition'"))
  }

  /** Undeclared predicates and tasks, and wrong numbers of arguments, are reported with their position. */
  @Test def verifyUndefinedSymbols(): Unit = {
    val e = errorOf(base.replace(":precondition (p ?x) :effect", ":precondition (r ?x) :effect"))
    assertEquals((3, 44), (e.pos.line, e.pos.column))
    assertTrue(e.getMessage, e.getMessage.contains("undefined predicate 'r'"))
    assertTrue(errorOf(base.replace("(sequence (a ?x))", "(sequence (b ?x))")).getMessage.contains("undefined task 'b'"))
    assertTrue(errorOf(base.replace("(sequence (a ?x))", "(sequence (a ?x ?x))")).getMessage.contains("called with 2"))
    assertTrue(errorOf(base.replace(":effect (q ?x)", ":effect (q ?x ?x)")).getMessage.contains("used with 2"))
  }

  /** A predicate may be declared with several numbers of arguments. */
  @Test def verifyPredicateOverloadedByArity(): Unit = {
    HpdlFrontEnd.parseDomain(base.replace("(:predicates (p ?x) (q ?x))", "(:predicates (p ?x) (q ?x) (q ?x ?y))").replace(":effect (q ?x)", ":effect (q ?x ?x)"))
  }

  /** The conditions of conditional effects are evaluated in the state before the action. */
  @Test def verifyConditionsBeforeTheAction(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips :conditional-effects :negative-preconditions)
        | (:predicates (light ?x) (dark ?x))
        | (:action switch :parameters (?x) :precondition ()
        |   :effect (when (dark ?x) (and (light ?x) (not (dark ?x)))))
        | (:action check-light :parameters (?x) :precondition (and (light ?x) (not (dark ?x))) :effect ()))""".stripMargin
    assertEquals(Some(List("1) switch(a)", "2) check-light(a)")),
      plan(domain, problem("a", "(dark a)", "(sequence (switch a) (check-light a))")))
  }

  /** An atom that an action both deletes and adds holds afterwards. */
  @Test def verifyAddAfterDelete(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips)
        | (:predicates (on ?x))
        | (:action toggle :parameters (?x) :precondition () :effect (and (not (on ?x)) (on ?x)))
        | (:action check :parameters (?x) :precondition (on ?x) :effect ()))""".stripMargin
    assertEquals(Some(List("1) toggle(a)", "2) check(a)")), plan(domain, problem("a", "(on a)", "(sequence (toggle a) (check a))")))
  }
}
