package org.planx.sh.solution

import org.planx.sh.solving.InstanceUnifier

/** Beware: the traversable includes a null element at the end. See the
  * implementation of PlanGeneration for more information.
  *
  * `decompositions` is the decomposition path (task, method name, subtasks) in push
  * order for the recorded plan; `roots` is the ordered goal task list.
  */
case class Plan(p: Iterable[InstanceUnifier],
                decompositions: List[(InstanceUnifier, String, List[InstanceUnifier])] = Nil,
                roots: List[InstanceUnifier] = Nil) {
  private val steps = p.toList
  val length: Int = steps.length

  def toSimpleText: String =
    steps.reverse.zipWithIndex
      .map { case (op, i) => "%4d) ".format(i + 1) + op.name + "(" + op.arguments.mkString(",") + ")" }
      .mkString("\n")

  def print(): Unit = println(toSimpleText)

  override def toString: String = {
    var result = ""
    for ((op, i) <- steps.reverse.zipWithIndex)
      result += s"${i + 1}. " + op.name + "(" + op.arguments.mkString(",") + ")" + "\n"
    result
  }

  /** The plan in the task's IPC format: `==>` … `<==`, one action line per step (plan order),
    * a `root` line, then one line per recorded decomposition. `bk-` bookkeeping tasks are omitted
    * everywhere; a bookkeeping root is replaced by its subtasks. Ids are assigned roots first, then decomposition entries in push order, giving a
    * subtask an id as it is first met. LF only, and the text ends with a newline.
    */
  def toIPC: String = {
    // Boxed on purpose: a missing key must come back as null, not an unboxed 0.
    val ids = new java.util.IdentityHashMap[InstanceUnifier, java.lang.Integer]()
    var next = 0
    def idOf(task: InstanceUnifier): Int = {
      val known = ids.get(task)
      if (known != null) known.intValue
      else { ids.put(task, java.lang.Integer.valueOf(next)); next += 1; next - 1 }
    }

    // a bookkeeping task among the roots (the task binding the goal tasks' variables) stands for its subtasks
    def expand(task: InstanceUnifier): List[InstanceUnifier] =
      if (!isBookkeeping(task)) List(task)
      else decompositions.find(_._1 eq task).map(_._3.flatMap(expand)).getOrElse(Nil)
    val rootTasks = roots.flatMap(expand)
    rootTasks.foreach(idOf)
    for ((task, _, subtasks) <- decompositions) {
      idOf(task)
      subtasks.filterNot(isBookkeeping).foreach(idOf)
    }

    val actionLines = steps.reverse.filterNot(isBookkeeping).map(t => render(idOf(t), t))
    val rootLine    = "root" + rootTasks.map(t => " " + idOf(t)).mkString
    val decompLines = decompositions.filterNot(e => isBookkeeping(e._1)).map { case (task, method, subtasks) =>
      render(idOf(task), task) + " -> " + method + subtasks.filterNot(isBookkeeping).map(t => " " + idOf(t)).mkString
    }

    ("==>" :: actionLines ::: rootLine :: decompLines ::: List("<==")).mkString("\n") + "\n"
  }

  private def isBookkeeping(task: InstanceUnifier): Boolean = task.name.startsWith("bk-")

  private def render(id: Int, task: InstanceUnifier): String =
    s"$id " + task.name + (if (task.arguments.isEmpty) "" else " " + task.arguments.mkString(" "))
}