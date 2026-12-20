package org.planx.sh.solving

/** Loop detection in the search.
  *
  * @param path           prune a node whose state and task network are equal to those of an ancestor on
  *                       the current path. This loses no plan (a derivation through a repeated node can be
  *                       shortened), but with several plans requested it omits plans that contain such a cycle.
  * @param left           prune the decomposition of a task when an ancestor of it in the decomposition is
  *                       the same ground task and no action has been executed since that ancestor was
  *                       decomposed (left recursion without progress; the state is then the same). At most
  *                       `k` such repetitions are allowed on a chain; the search is repeated with
  *                       k = 0, 1, 2, ... while it prunes and finds no plan (iterative deepening), so no
  *                       plan is lost.
  * @param maxRepetitions the largest k tried; -1 means no limit. When the limit is reached without a plan
  *                       and the last pass pruned, the outcome is "loops pruned".
  */
case class LoopDetection(path: Boolean = false, left: Boolean = false, maxRepetitions: Int = -1) {
  def enabled: Boolean = path || left
  def name: String = (path, left) match {
    case (false, false) => "off"
    case (true, false)  => "path"
    case (false, true)  => "left"
    case (true, true)   => "both"
  }
}

object LoopDetection {
  val Off: LoopDetection = LoopDetection()

  def parse(setting: String, maxRepetitions: Int): Option[LoopDetection] = setting match {
    case "off"  => Some(LoopDetection(maxRepetitions = maxRepetitions))
    case "path" => Some(LoopDetection(path = true, maxRepetitions = maxRepetitions))
    case "left" => Some(LoopDetection(left = true, maxRepetitions = maxRepetitions))
    case "both" => Some(LoopDetection(path = true, left = true, maxRepetitions = maxRepetitions))
    case _      => None
  }
}
