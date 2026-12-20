package org.planx.sh.ir

import org.junit._
import org.junit.Assert._
import org.planx.sh.services.PlanningServices

/** The HDDL front end: method heads, ordering, the initial task network, names. */
class HddlSuite {

  private def plan(domain: String, problem: String, goalCheck: Boolean = true) = {
    val d = Lowering.domain(HddlFrontEnd.parseDomain(domain))
    val p = Lowering.problem(HddlFrontEnd.parseProblem(problem))
    PlanningServices.planWithParsedDomainAndProblem(d, p, 1, goalCheck = goalCheck).map(_.head)
  }

  private def actions(domain: String, problem: String) =
    plan(domain, problem).map(_.toSimpleText.split("\n").toList.map(_.trim).filter(_.nonEmpty))

  private def error(f: => Any): IrException = try { f; throw new AssertionError("expected an error") } catch { case e: IrException => e }

  private val domain =
    """(define (domain Move)
      | (:requirements :hierarchy :typing :method-preconditions :negative-preconditions)
      | (:types place - object room - place)
      | (:predicates (at ?p - place) (link ?a - place ?b - place))
      | (:task goTo :parameters (?to - place))
      | (:method m-here :parameters (?p - place) :task (goTo ?p) :precondition (at ?p) :ordered-subtasks ())
      | (:method m-step :parameters (?from - place ?mid - place ?to - place) :task (goTo ?to)
      |   :precondition (and (at ?from) (link ?from ?mid))
      |   :subtasks (and (t2 (goTo ?to)) (t1 (Move ?from ?mid)))
      |   :ordering (and (< t1 t2)))
      | (:action Move :parameters (?from - place ?to - place) :precondition (at ?from)
      |   :effect (and (not (at ?from)) (at ?to))))""".stripMargin

  private def problem(htn: String, goal: String = "") =
    s"""(define (problem p) (:domain Move)
       | (:objects A B C - room)
       | (:htn $htn)
       | (:init (at A) (link A B) (link B C))
       | $goal)""".stripMargin

  /** Names keep their case, so that plans can be checked against the domain. */
  @Test def verifyNamesKeepTheirCase(): Unit = {
    val d = HddlFrontEnd.parseDomain(domain)
    assertEquals("Move", d.name)
    assertEquals(List("goTo"), d.tasks.map(_.name))
  }

  /** An ordering is turned into a sequence: t1 comes before t2 although it is listed after it. */
  @Test def verifyOrdering(): Unit = {
    assertEquals(Some(List("1) Move(A,B)", "2) Move(B,C)")), actions(domain, problem(":ordered-subtasks (goTo C)")))
  }

  /** The method head is mapped onto the task's parameters. */
  @Test def verifyMethodHead(): Unit = {
    val step = HddlFrontEnd.parseDomain(domain).tasks.head.methods(1)
    assertEquals(List(TypedVar("from", Some("place"))(), TypedVar("mid", Some("place"))()), step.vars)
    assertEquals(Ordered(List(TaskCall("Move", List(Var("from")(), Var("mid")()))(), TaskCall("goTo", List(Var("to")()))()))(), step.body)
  }

  /** A constant or a repeated variable in the head becomes an equality; a narrower type, a type condition;
    * a method variable named like a task parameter is renamed. */
  @Test def verifyHeadConditions(): Unit = {
    val d = HddlFrontEnd.parseDomain(
      """(define (domain d) (:requirements :hierarchy :typing)
        | (:types place - object room - place)
        | (:constants Hall - room)
        | (:predicates (p ?x - place ?y - place))
        | (:task t :parameters (?x - place ?y - place))
        | (:method m1 :parameters (?a - room) :task (t ?a ?a) :ordered-subtasks ())
        | (:method m2 :parameters (?y - place ?x - place) :task (t Hall ?x) :precondition (p ?x ?y) :ordered-subtasks ()))""".stripMargin)
    val m1 = d.tasks.head.methods(0)
    val m2 = d.tasks.head.methods(1)
    assertEquals(And(List(Atom("room", List(Var("x")()))(), Equal(Var("y")(), Var("x")())()))(), m1.precondition)
    assertEquals(Nil, m1.vars)
    // ?x of the head becomes ?y; the method's own ?y is renamed apart
    assertEquals(List(TypedVar("y#1", Some("place"))()), m2.vars)
    assertEquals(And(List(Equal(Var("x")(), Const("Hall")())(), Atom("p", List(Var("y")(), Var("y#1")()))()))(), m2.precondition)
  }

  /** Subtasks that are not totally ordered are rejected. */
  @Test def verifyPartialOrderIsRejected(): Unit = {
    val partial = domain.replace(":ordering (and (< t1 t2))", "")
    val e = error(HddlFrontEnd.parseDomain(partial))
    assertTrue(e.getMessage, e.getMessage.contains("not totally ordered"))
    val cycle = domain.replace(":ordering (and (< t1 t2))", ":ordering (and (< t1 t2) (< t2 t1))")
    assertTrue(error(HddlFrontEnd.parseDomain(cycle)).getMessage.contains("cycle"))
  }

  /** Variables of the initial task network are bound by the search; the plan's roots are still the goal tasks. */
  @Test def verifyInitialTaskNetworkWithParameters(): Unit = {
    val result = plan(domain, problem(":parameters (?r - room) :ordered-subtasks (and (goTo ?r))", "(:goal (at C))"))
    assertEquals(List("1) Move(A,B)", "2) Move(B,C)"), result.get.toSimpleText.split("\n").toList.map(_.trim))
    val ipc = result.get.toIPC
    assertTrue(ipc, ipc.contains("root 0\n0 goTo C -> m-step"))
    assertFalse(ipc, ipc.contains("bk-"))
  }

  /** `:constraints` of a method are part of its precondition. */
  @Test def verifyConstraints(): Unit = {
    val d = HddlFrontEnd.parseDomain(domain.replace(":ordering (and (< t1 t2)))", ":ordering (and (< t1 t2)) :constraints (not (= ?from ?mid)))"))
    assertTrue(d.tasks.head.methods(1).precondition.toString, d.tasks.head.methods(1).precondition.toString.contains("Not(Equal"))
  }

  /** A method for an undeclared task, or with the wrong number of arguments for its task, is an error. */
  @Test def verifyMethodErrors(): Unit = {
    assertTrue(error(HddlFrontEnd.parseDomain(domain.replace(":task (goTo ?p)", ":task (goto ?p)"))).getMessage.contains("not declared"))
    assertTrue(error(HddlFrontEnd.parseDomain(domain.replace(":task (goTo ?p)", ":task (goTo ?p ?p)"))).getMessage.contains("1 parameter"))
  }
}
