package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.ir.Pipeline
import org.planx.sh.services.PlanningServices

/** Objects belong to their declared type, to every supertype, and to the root type `object`. */
class TypingSuite {

  private def plan(domain: String, problem: String): Option[List[String]] = {
    val d = Pipeline.domainFromString(domain)
    val p = Pipeline.problemFromString(problem)
    PlanningServices.planWithParsedDomainAndProblem(d, p, 1)
      .map(_.head.toSimpleText.split("\n").toList.map(_.trim).filter(_.nonEmpty))
  }

  /** A parameter typed with a supertype accepts an object of a subtype. */
  @Test def verifyObjectBelongsToItsSupertype(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips :typing)
        | (:types truck - vehicle)
        | (:predicates (moved ?v - vehicle))
        | (:action drive :parameters (?v - vehicle) :precondition () :effect (moved ?v)))""".stripMargin
    val problem =
      """(define (problem p) (:domain d) (:requirements :strips)
        | (:objects t1 - truck) (:init) (:goal-tasks (sequence (drive t1))))""".stripMargin
    assertEquals(Some(List("1) drive(t1)")), plan(domain, problem))
  }

  /** `object` is the root type: it need not be declared and every object belongs to it. */
  @Test def verifyEveryObjectBelongsToTheRootType(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips :typing)
        | (:types box)
        | (:predicates (touched ?o - object))
        | (:action touch :parameters (?o - object) :precondition () :effect (touched ?o)))""".stripMargin
    val problem =
      """(define (problem p) (:domain d) (:requirements :strips)
        | (:objects b1 - box) (:init) (:goal-tasks (sequence (touch b1))))""".stripMargin
    assertEquals(Some(List("1) touch(b1)")), plan(domain, problem))
  }

  /** Supertypes are found through several levels: a pallet is a surface, a surface a locatable. */
  @Test def verifySupertypesThroughSeveralLevels(): Unit = {
    val domain =
      """(define (domain d) (:requirements :strips :typing)
        | (:types locatable - object surface - locatable pallet - surface)
        | (:predicates (cleared ?x - locatable))
        | (:action clear :parameters (?x - locatable) :precondition () :effect (cleared ?x)))""".stripMargin
    val problem =
      """(define (problem p) (:domain d) (:requirements :strips)
        | (:objects p1 - pallet) (:init) (:goal-tasks (sequence (clear p1))))""".stripMargin
    assertEquals(Some(List("1) clear(p1)")), plan(domain, problem))
  }
}
