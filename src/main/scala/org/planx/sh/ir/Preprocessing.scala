package org.planx.sh.ir

/** Analyses of a domain in the IR that do not depend on the input language and are used by the search. */
object Preprocessing {

  /** A task by name and number of parameters; tasks with the same name and different numbers are different. */
  type Key = (String, Int)

  /** The compound tasks that can occur again among their own descendants before any action is executed.
    *
    * A task can be followed, without an action in between, by the first subtask of each of its methods, and
    * by the next subtask whenever the ones before it can be decomposed without any action (an empty method,
    * or subtasks that are all of that kind). A task can repeat itself without an action exactly when it lies
    * on a cycle of this relation. Only such tasks need the `left` loop check: for any other task the check
    * finds no repetition. The analysis ignores preconditions, so it may include tasks that never repeat, but
    * never leaves out one that does. In an unordered task network, every subtask is taken to come first. */
  def leftRecursiveTasks(d: Domain): Set[Key] = {
    val compound: Map[Key, TaskDecl] = d.tasks.map(t => (t.name, t.params.size) -> t).toMap

    /** Tasks that can come first in a network, and whether the network can be done without an action. */
    def firsts(tn: TaskNetwork, nullable: Set[Key]): (Set[Key], Boolean) = tn match {
      case TaskCall(n, args) =>
        val key = (n, args.size)
        if (compound.contains(key)) (Set(key), nullable.contains(key)) else (Set.empty, false)
      case Ordered(items) =>
        var found = Set.empty[Key]
        var rest = items
        var allNullable = true
        while (rest.nonEmpty && allNullable) {
          val (f, n) = firsts(rest.head, nullable)
          found ++= f
          allNullable = n
          rest = rest.tail
        }
        (found, allNullable)
      case Unordered(items) =>
        val parts = items.map(firsts(_, nullable))
        (parts.flatMap(_._1).toSet, parts.forall(_._2))
    }

    // tasks that can be decomposed without any action, as a fixpoint
    var nullable = Set.empty[Key]
    var changed = true
    while (changed) {
      val next = compound.collect { case (k, t) if t.methods.exists(m => firsts(m.body, nullable)._2) => k }.toSet
      changed = next != nullable
      nullable = next
    }

    val next: Map[Key, Set[Key]] = compound.map { case (k, t) => k -> t.methods.flatMap(m => firsts(m.body, nullable)._1).toSet }

    def reachable(from: Key): Set[Key] = {
      var seen = Set.empty[Key]
      var frontier = next.getOrElse(from, Set.empty)
      while (frontier.nonEmpty) {
        seen ++= frontier
        frontier = frontier.flatMap(k => next.getOrElse(k, Set.empty)) -- seen
      }
      seen
    }

    compound.keySet.filter(k => reachable(k).contains(k))
  }
}
