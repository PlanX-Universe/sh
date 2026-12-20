package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.ir.Pipeline
import org.planx.sh.services.PlanningServices
import org.planx.sh.solving.LoopDetection
import org.planx.sh.utility.Statistics

/** Loop detection: pruning of repeated nodes on the current path (`path`) and of a task that repeats
  * itself with no action in between (`left`, with iterative deepening on the number of repetitions).
  * Each search runs in its own thread with a time limit, because without loop detection these
  * problems do not terminate. */
class LoopDetectionSuite {

  /** The actions of the first plan, or None; fails the test if the search does not finish in time. */
  private def plan(domain: String, problem: String, loops: LoopDetection): Option[List[String]] = {
    @volatile var result: Option[Option[List[String]]] = None
    val worker = new Thread(null, () => {
      val d = Pipeline.domainFromString(domain)
      val p = Pipeline.problemFromString(problem)
      result = Some(PlanningServices.planWithParsedDomainAndProblem(d, p, 1, loops)
        .map(_.head.toSimpleText.split("\n").toList.map(_.trim.replaceAll("^\\d+\\) ", "")).filter(_.nonEmpty)))
    }, "loop-test", 256L * 1024 * 1024)
    worker.setDaemon(true); worker.start(); worker.join(20000)
    result.getOrElse { fail("the search did not finish within 20 s"); None }
  }

  private val transport =
    """(define (domain roads) (:requirements :strips :typing)
      | (:types vehicle location)
      | (:predicates (at ?v - vehicle ?l - location) (road ?a - location ?b - location))
      | (:action drive :parameters (?v - vehicle ?from - location ?to - location)
      |   :precondition (and (at ?v ?from) (road ?from ?to))
      |   :effect (and (not (at ?v ?from)) (at ?v ?to)))
      | (:task get_to :parameters (?v - vehicle ?l - location)
      |   (:method there :precondition (at ?v ?l) :tasks ())
      |   (:method direct :precondition (and (at ?v ?l1) (road ?l1 ?l)) :tasks (sequence (drive ?v ?l1 ?l)))
      |   (:method via :precondition (road ?l2 ?l) :tasks (sequence (get_to ?v ?l2) (drive ?v ?l2 ?l)))))""".stripMargin

  /** The road c -> b is the newest fact, so the search first tries get_to(c) -> get_to(b) -> get_to(c) ...,
    * a cycle without any action that never ends without loop detection. */
  private val transportProblem =
    """(define (problem p) (:domain roads) (:requirements :strips)
      | (:objects t - vehicle a b c d - location)
      | (:init (at t a) (road a d) (road d b) (road b c) (road c b))
      | (:goal-tasks (sequence (get_to t c))))""".stripMargin

  @Test def verifyLeftEscapesTheCycle(): Unit = {
    assertEquals(Some(List("drive(t,a,d)", "drive(t,d,b)", "drive(t,b,c)")),
      plan(transport, transportProblem, LoopDetection(left = true)))
    assertTrue(Statistics.loopPrunedLeft > 0)
  }

  private val counting =
    """(define (domain counting) (:requirements :strips)
      | (:predicates (p) (q) (done))
      | (:action a :parameters () :precondition () :effect (p))
      | (:action b :parameters () :precondition (p) :effect (q))
      | (:action check :parameters () :precondition (q) :effect (done))
      | (:task t :parameters ()
      |   (:method once :precondition () :tasks (sequence (a)))
      |   (:method again :precondition () :tasks (sequence (t) (b)))))""".stripMargin

  private val countingProblem =
    """(define (problem p) (:domain counting) (:requirements :strips)
      | (:init) (:goal-tasks (sequence (t) (check))))""".stripMargin

  /** The only plan needs the left recursion t -> t b once: the first pass (no repetition) fails after
    * pruning, the second pass finds it. */
  @Test def verifyDeepeningFindsAPlanThatNeedsARepetition(): Unit = {
    assertEquals(Some(List("a()", "b()", "check()")), plan(counting, countingProblem, LoopDetection(left = true)))
    assertEquals(2, Statistics.deepeningPasses)
    assertEquals(1, Statistics.finalRepetitions)
  }

  @Test def verifyMaxRepetitionsReportsLoopsPruned(): Unit = {
    assertEquals(None, plan(counting, countingProblem, LoopDetection(left = true, maxRepetitions = 0)))
    assertEquals("loops pruned", Statistics.status)
  }

  /** Two equal tasks one after the other are siblings, not a repetition: nothing is pruned. */
  @Test def verifyEqualSiblingsAreNotPruned(): Unit = {
    val domain =
      """(define (domain siblings) (:requirements :strips)
        | (:predicates (p))
        | (:action a :parameters () :precondition () :effect (p))
        | (:task t :parameters () (:method nothing :precondition () :tasks ())))""".stripMargin
    val problem =
      """(define (problem p) (:domain siblings) (:requirements :strips)
        | (:init) (:goal-tasks (sequence (t) (t) (a))))""".stripMargin
    assertEquals(Some(List("a()")), plan(domain, problem, LoopDetection(left = true, maxRepetitions = 0)))
    assertEquals(0L, Statistics.loopPrunedLeft)
    assertEquals(1, Statistics.deepeningPasses)
  }

  /** u -> (on, off, u) returns to the same state and the same task network after two actions:
    * `path` prunes the repetition and the second method is used. */
  @Test def verifyPathPrunesAnExactCycle(): Unit = {
    val domain =
      """(define (domain lamp) (:requirements :strips)
        | (:predicates (lamp) (p))
        | (:action on :parameters () :precondition () :effect (lamp))
        | (:action off :parameters () :precondition (lamp) :effect (not (lamp)))
        | (:action a :parameters () :precondition () :effect (p))
        | (:task u :parameters ()
        |   (:method cycle :precondition () :tasks (sequence (on) (off) (u)))
        |   (:method finish :precondition () :tasks (sequence (a)))))""".stripMargin
    val problem =
      """(define (problem p) (:domain lamp) (:requirements :strips)
        | (:init) (:goal-tasks (sequence (u))))""".stripMargin
    assertEquals(Some(List("a()")), plan(domain, problem, LoopDetection(path = true)))
    assertTrue(Statistics.loopPrunedPath > 0)
  }

  /** Without loops and without a plan, the outcome is "no plan" after a single pass. */
  @Test def verifyNoPlanWithoutLoops(): Unit = {
    val problem =
      """(define (problem p) (:domain counting) (:requirements :strips)
        | (:init) (:goal-tasks (sequence (b))))""".stripMargin
    assertEquals(None, plan(counting, problem, LoopDetection(path = true, left = true)))
    assertEquals(1, Statistics.deepeningPasses)
    assertNotEquals("loops pruned", Statistics.status)
  }

  @Test def verifyParseOfSettings(): Unit = {
    assertEquals(Some(LoopDetection()), LoopDetection.parse("off", -1))
    assertEquals(Some(LoopDetection(path = true)), LoopDetection.parse("path", -1))
    assertEquals(Some(LoopDetection(left = true, maxRepetitions = 3)), LoopDetection.parse("left", 3))
    assertEquals(Some(LoopDetection(path = true, left = true)), LoopDetection.parse("both", -1))
    assertEquals(None, LoopDetection.parse("sometimes", -1))
  }
}
