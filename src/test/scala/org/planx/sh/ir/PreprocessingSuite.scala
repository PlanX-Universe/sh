package org.planx.sh.ir

import org.junit._
import org.junit.Assert._

/** The analysis of tasks that can repeat themselves without an action in between. */
class PreprocessingSuite {

  private val domain = HpdlFrontEnd.parseDomain(
    """(define (domain d) (:requirements :strips)
      | (:predicates (p ?x))
      | (:action a :parameters () :precondition () :effect ())
      | (:task self :parameters (?x) (:method m :precondition () :tasks (sequence (self ?x) (a))))
      | (:task after-action :parameters () (:method m :precondition () :tasks (sequence (a) (after-action))))
      | (:task empty :parameters () (:method m :precondition () :tasks ()))
      | (:task after-empty :parameters () (:method m :precondition () :tasks (sequence (empty) (after-empty))))
      | (:task ping :parameters () (:method m :precondition () :tasks (sequence (pong))))
      | (:task pong :parameters () (:method m1 :precondition () :tasks (sequence (a)))
      |                             (:method m2 :precondition () :tasks (sequence (ping))))
      | (:task loose :parameters () (:method m :precondition () :tasks (unordered (a) (loose)))))""".stripMargin)

  @Test def verifyLeftRecursiveTasks(): Unit = {
    assertEquals(Set("self", "after-empty", "ping", "pong", "loose"), Preprocessing.leftRecursiveTasks(domain).map(_._1))
  }

  /** The lowering marks only those tasks for the left loop check. */
  @Test def verifyTasksAreMarked(): Unit = {
    val marked = Lowering.domain(domain).tasks.filter(_.mayBeLeftRecursive).map(_._name).toSet
    assertEquals(Set("self", "after-empty", "ping", "pong", "loose"), marked)
  }
}
