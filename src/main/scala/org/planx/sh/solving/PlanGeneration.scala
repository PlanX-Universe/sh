package org.planx.sh.solving

import grizzled.slf4j.Logging
import org.planx.sh.problem.{Operator, OperatorInstance, Task, TaskInstance, TaskList}
import org.planx.sh.utility.{Measurement, Messaging, Statistics}
import org.planx.sh.solution.Plan

import scala.collection.mutable._
import management._

case class PlanGeneration(_state: State, domainTasks: List[Task], domainOperators: List[Operator],
                          loops: LoopDetection = LoopDetection.Off) extends Logging {
  private var nPlans = 0
  var plans = ListBuffer[Plan]()
  private val d = new Stack[(InstanceUnifier, String, List[InstanceUnifier])]

  /** Loop detection state of the current pass: actions executed on the current path (count and
    * instances, in order), the nodes on the current path by task network (for `path`), the number of
    * repetitions allowed (for `left`) and whether this pass pruned a repetition. */
  private var actions = 0L
  private val executed = ArrayBuffer[OperatorInstance]()
  private val pathIndex = HashMap[(List[List[(String, List[Any])]], List[List[(String, List[Any])]]), List[Int]]()
  private var allowedRepetitions = 0
  private var prunedLeftThisPass = false

  info(Messaging.printPlanningSystemMessage + "Starting the plan-generation process.")

  def process(goalTaskList: List[List[InstanceUnifier]], numPlans: Int): Option[ListBuffer[Plan]] = {
    nPlans = numPlans
    Statistics.status = ""   // set again below if the search stops on a resource limit
    Statistics.resetSearchCounters()
    Statistics.loopDetection = loops.name
    Statistics.maxRepetitions = loops.maxRepetitions
    val roots = goalTaskList.flatten

    val measuring = Measurement.start()

    try {
      /** One pass for each number of allowed repetitions k = 0, 1, 2, ...: a further pass is needed only
        * when `left` pruned a repetition and no plan was found. Without `left` there is a single pass. */
      var k = 0
      var done = false
      while (!done) {
        plans = ListBuffer[Plan](); d.clear(); executed.clear(); pathIndex.clear()
        actions = 0L; allowedRepetitions = k; prunedLeftThisPass = false
        for (g <- roots) { g.parent = null; g.decomposedAtAction = -1L }
        Statistics.deepeningPasses += 1
        Statistics.finalRepetitions = k
        search(goalTaskList, List(), this._state.clone, new Stack[InstanceUnifier], roots)
        if (plans.nonEmpty || !loops.left || !prunedLeftThisPass) done = true
        else if (loops.maxRepetitions >= 0 && k >= loops.maxRepetitions) { done = true; Statistics.status = "loops pruned" }
        else k += 1
      }

      Statistics.recordPlanning(measuring.stop(), ManagementFactory.getMemoryMXBean.getHeapMemoryUsage.getUsed)
      Statistics.numberOfPlans = plans.size

      if(plans.isEmpty) None
      else {
        Statistics.planLength = plans.reverse.head.length
        info(Messaging.printPlanningSystemMessage + "Finished the plan-generation process.")
        info(Messaging.printPlanningSystemMessage + "Found plan(s).")
        Some(plans)
      }
    } catch {
      case _: OutOfMemoryError => error(Messaging.printPlanningSystemMessage + " Could not find a plan: out of memory.")
        Statistics.status = "out of memory"
        Statistics.recordPlanning(measuring.stop(), ManagementFactory.getMemoryMXBean.getHeapMemoryUsage.getUsed)
        Statistics.numberOfPlans = plans.size
        None
      case _: StackOverflowError => error(Messaging.printPlanningSystemMessage + " Could not find a plan due to stack overflow.")
        Statistics.status = "stack overflow"
        Statistics.recordPlanning(measuring.stop(), ManagementFactory.getMemoryMXBean.getHeapMemoryUsage.getUsed)
        Statistics.numberOfPlans = plans.size
      None
    }
  }

  private def search(l: List[List[InstanceUnifier]], r: List[List[InstanceUnifier]], state: State, s: Stack[InstanceUnifier], roots: List[InstanceUnifier]): Unit = {
    /** Whether the state now equals the state after the first `start` executed actions: the changes
      * recorded since then cancel out atom by atom. */
    def sameStateSince(start: Int): Boolean = {
      val net = HashMap[(String, List[Any]), Int]()
      var i = start
      while (i < executed.length) {
        for ((added, name, arguments) <- executed(i).lastChanges) {
          val atom = (name, arguments)
          net.update(atom, net.getOrElse(atom, 0) + (if (added) 1 else -1))
        }
        i += 1
      }
      net.valuesIterator.forall(_ == 0)
    }

    /** How often the task appears among its ancestors in the decomposition since the last executed action. */
    def repetitions(task: InstanceUnifier): Int = {
      var count = 0
      var p = task.parent
      while (p != null && p.decomposedAtAction == actions) {
        if (p.name == task.name && p.arguments == task.arguments) count += 1
        p = p.parent
      }
      count
    }

    def networkKey(left: List[List[InstanceUnifier]], right: List[List[InstanceUnifier]]) =
      (left.filter(_.nonEmpty).map(_.map(i => (i.name, i.arguments: List[Any]))),
       right.filter(_.nonEmpty).map(_.map(i => (i.name, i.arguments: List[Any]))))

    def helper(left: List[List[InstanceUnifier]], right: List[List[InstanceUnifier]]): Boolean = {
      Statistics.numberOfRecursiveCalls += 1
      if (!loops.path) node(left, right)
      else {
        val key = networkKey(left, right)
        val ancestors = pathIndex.getOrElse(key, Nil)
        if (ancestors.exists(sameStateSince)) { Statistics.loopPrunedPath += 1; return false }
        pathIndex.update(key, executed.length :: ancestors)
        try node(left, right)
        finally pathIndex(key) match {
          case _ :: Nil  => pathIndex.remove(key)
          case _ :: rest => pathIndex.update(key, rest)
          case Nil       => pathIndex.remove(key)
        }
      }
    }

    // A plan found deep in the search returns through the loops over decompositions; Scala implements such a
    // return with an exception, which is thrown once per found plan, so it costs nothing in the search itself.
    @annotation.nowarn("msg=return statement uses an exception")
    def node(left: List[List[InstanceUnifier]], right: List[List[InstanceUnifier]]): Boolean = {
      (left.head.isEmpty, right.isEmpty) match {
        case (true, false) => return helper(List(right.head), right.tail)
        case (true, true) => 
          plans += Plan(s, d.toList.reverse, roots)
          return !(plans.size < nPlans)
        case (_, _) =>
          left.head.head match {
            case (t: TaskInstance) =>
              val task = left.head.head
              Statistics.numberOfEvaluatedStates += 1
              if (loops.left && t.mayBeLeftRecursive && repetitions(task) > allowedRepetitions) {
                Statistics.loopPrunedLeft += 1
                prunedLeftThisPass = true
                return false
              }
              task.decomposedAtAction = actions
              for ((mName, tl) <- t.decompose(state, domainTasks, domainOperators)) {
                Statistics.numberOfDecomposedTasks += 1
                val instanceList = translateToInstances(tl)
                for (sequence <- instanceList; subtask <- sequence) subtask.parent = task
                d.push((left.head.head, mName, instanceList.flatten))
                if(instanceList.nonEmpty) {
                  for (instance <- instanceList) {
                    if(helper(List(List(instance.head)), ((instance.tail :::  left.head.tail) :: left.tail ::: right) filter (_ != Nil))) return true
                  }
                } else {
                  if (helper(List(left.head.tail) ++ left.tail, right)) return true
                }
                d.pop()
              }
              false
            case (o: OperatorInstance) =>
              val temp = o.decompose2(state)
              Statistics.numberOfEvaluatedStates += 1
              if(temp.hasNext){
                val nextBinding = temp.next()
                o.execute(state, nextBinding)
                actions += 1
                executed += o
                if(!o.name.startsWith("bk-")) s.push(o)
                (left.head.tail.isEmpty, right.isEmpty) match {
                  case (false, false) =>
                    if(helper(List(left.head.tail) ++ left.tail, right)) return true
                    for (r <- right) {
                      if(helper(List(r), List(left.head.tail) ++ left.tail ++ right diff List(r))) return true
                    }
                  case (true, false) =>
                    for (r <- right) {
                      if(helper(List(r), right diff List(r))) return true
                    }
                  case (_, _) => if(helper(List(left.head.tail) ++ left.tail, List())) return true
                }
                o.undo(state)
                actions -= 1
                executed.remove(executed.length - 1)
                if(!o.name.startsWith("bk-")) s.pop()
                return false
              } else return false
          }
      }
    }
    helper(l, r)
  }

  def flatten(taskList: TaskList): List[List[InstanceUnifier]] = {
    taskList.ordering match {
      case "sequence" => {
        var temp = List[List[InstanceUnifier]]()
        for (t <- taskList.tasks) {
          t match {
            case unifier: InstanceUnifier =>
              if (temp.isEmpty) temp = List(List(unifier))
              else temp = temp map (e => e :+ unifier)
            case _ =>
              val r = flatten(t.asInstanceOf[TaskList])
              if (temp.isEmpty) temp = r
              else temp = r.flatMap(e => temp map (t => t ::: e))
          }
        }
        temp
      }
    }
  }

  private def translateToInstances(tl: TaskList): List[List[InstanceUnifier]] = {
    tl.ordering match {
      case "sequence" =>  handleSequence(tl.tasks) match {
        case Nil => List()
        case a => List(a)
      }
      // TODO: case "unordered" => handleUnordered(tl.tasks)
    }
  }

  private def handleSequence(tasks: List[TaskUnifier]): List[InstanceUnifier] = tasks match {
    case Nil => List()
    case head :: Nil => List(head.asInstanceOf[InstanceUnifier])
    case head :: tail => head match {
      case ti: InstanceUnifier => ti :: handleSequence(tail)
    }
  }
}