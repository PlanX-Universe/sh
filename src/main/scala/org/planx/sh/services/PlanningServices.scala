package org.planx.sh.services

import org.planx.sh.ir.Pipeline
import org.planx.sh.problem.{Domain, Method, Operator, Problem, Task}
import org.planx.sh.solution.Plan
import org.planx.sh.utility.{Measurement, Messaging, Resources, Statistics}
import org.planx.sh.solving.{Bindable, Expression, ExpressionAnd, ExpressionAtomic, InstanceUnifier, LoopDetection, PlanGeneration}
import org.planx.sh.storing.ResourceStorer

import scala.collection.mutable.ListBuffer

object PlanningServices {
  def planWithProvidedProblemInString(problemToBeSolved: String, numberOfPlans: Int = 1): String = {
    val problem = Pipeline.problemFromString(problemToBeSolved)
    val domain = Pipeline.domainFromFile(Resources.getDomainPath(problem.domainName))
    val plans = planWithParsedDomainAndProblem(domain, problem, numberOfPlans)
    var result = ""
    for ((p, _) <- plans.zipWithIndex) {
      result = p.toString
    }
    result
  }

  def storeProvidedDomainAndProblemInString(domainToBeSolved: String, problemToBeSolved: String): String = {
    val problem = Pipeline.problemFromString(problemToBeSolved)
    val domain = Pipeline.domainFromString(domainToBeSolved)
    var result = ""
    if (ResourceStorer.storeDomainFileInRepository(domain.name, domainToBeSolved)) {
      if (ResourceStorer.storeProblemFileInRepository(domain.name, problem.name, problemToBeSolved)) {
        result = "Domain and problem stored successfully."
      } else {
        result = "Failed to store the problem. Domain stored successfully. Make sure problem name and domain name are different."
      }
    } else {
      result = "Failed to store the domain."
    }
    result
  }

  def planWithProvidedDomainAndProblemInString(domainToBeSolved: String, problemToBeSolved: String, numberOfPlans: Int = 1): String = {
    val problem = Pipeline.problemFromString(problemToBeSolved)
    val domain = Pipeline.domainFromString(domainToBeSolved)
    val plans = planWithParsedDomainAndProblem(domain, problem, numberOfPlans)
    var result = ""
    for ((p, _) <- plans.zipWithIndex) {
      result = p.toString
    }
    result
  }

  def checkProvidedProblemInString(problemToBeChecked: String): String = {
    try {
      Pipeline.problemFromString(problemToBeChecked)
      "The problem specification is correctly formulated."
    } catch {
      case e: RuntimeException =>
        Option(e.getMessage).filter(_.nonEmpty).getOrElse(
          "Processing failed. Please fix the problem string according to the HPDL syntax"
        )
    }
  }

  def checkProvidedDomainInString(domainToBeChecked: String): String = {
    try {
      Pipeline.domainFromString(domainToBeChecked)
      "The domain specification is correctly formulated."
    } catch {
      case e: RuntimeException =>
        Option(e.getMessage).filter(_.nonEmpty).getOrElse(
          "Processing failed. Please fix the domain string according to the HPDL syntax"
        )
    }
  }

  def planWithGivenDomainAndProblemNameReturnString(domainName: String, problemName: String, numberOfPlans: Int = 1): String = {
    val domain = Pipeline.domainFromFile(Resources.getDomainPath(domainName))
    val problem = Pipeline.problemFromFile(Resources.getProblemPath(domainName, problemName))
    val plans = planWithParsedDomainAndProblem(domain, problem, numberOfPlans)
    var result = ""
    for ((p, _) <- plans.zipWithIndex) {
      result = p.toString
    }
    result
  }

  def planWithGivenDomainObjectAndProblemPathReturnPlan(domain: Domain, domainName: String, problemPath: String, numberOfPlans: Int = 1): Option[ListBuffer[Plan]] = {
    val problem = Pipeline.problemFromFile(problemPath)
    planWithParsedDomainAndProblem(domain, problem, numberOfPlans)
  }

  def parseDomainAndProblem(domainPath: String, problemPath: String): (Domain, Problem) = {
    val measuring = Measurement.start()
    val domain = Pipeline.domainFromFile(domainPath)
    val problem = Pipeline.problemFromFile(problemPath)
    Statistics.recordParsing(measuring.stop())
    (domain, problem)
  }

  def planWithParsedDomainAndProblem(domain: Domain, problem: Problem,
                                     numberOfPlans: Int = 1,
                                     loops: LoopDetection = LoopDetection.Off,
                                     goalCheck: Boolean = true): Option[ListBuffer[Plan]] = {
    val (goalTasks, tasks) = withTaskVariables(domain, problem)
    val (goal, operators) = withGoalCheck(domain, problem, goalTasks, goalCheck)
    PlanGeneration(domain.withTypeAtoms(problem.state), tasks, operators, loops).process(goal, numberOfPlans)
  }

  /** The name of the generated task that binds the variables of the goal tasks. */
  val VariablesTask = "bk-htn"

  /** When the goal tasks contain variables (HDDL `:htn :parameters`), they become the subtasks of a generated
    * task with one method whose variables they are; the method's precondition is the variables' types. The
    * `bk-` prefix keeps the task out of the plan, so the goal tasks are still the roots of the decomposition.
    * Returns the goal tasks and the tasks to plan with. */
  def withTaskVariables(domain: Domain, problem: Problem): (List[List[InstanceUnifier]], List[Task]) =
    if (problem.variables.isEmpty) (domain.preprocessGoalTaskList(problem.goalTaskList), domain.tasks)
    else {
      val guards: List[Expression] = problem.variables.map(v => ExpressionAtomic(v._type, Bindable(List(v))))
      val task = new Task() { _name = VariablesTask }
      task.addMethod(Method(VariablesTask, domain.prepareCondition(guards.reduceRight(ExpressionAnd(_, _))), problem.goalTaskList))
      (List(List(task(Nil))), domain.tasks :+ task)
    }

  /** The name of the generated operator that checks the state goal; the `bk-` prefix keeps it out of the plan. */
  val GoalOperator = "bk-goal"

  /** When the problem has a state goal and the check is on, appends an operator whose precondition is the
    * goal to the end of every ordering of the goal tasks, so that a plan exists only if the goal holds after
    * it. Returns the goal tasks and the operators to plan with. */
  def withGoalCheck(domain: Domain, problem: Problem, goal: List[List[InstanceUnifier]],
                    check: Boolean): (List[List[InstanceUnifier]], List[Operator]) =
    problem.goal match {
      case Some(condition) if check =>
        Statistics.goalCheck = "on"
        val operator = new Operator() {
          _name = GoalOperator
          precondition = domain.prepareCondition(condition)
        }
        (goal.map(tasks => tasks :+ operator(Nil)), domain.operators :+ operator)
      case Some(_) =>
        Statistics.goalCheck = "off"
        Console.err.println(Messaging.printPlanningSystemMessage +
          "Warning: the problem has a state goal that is not checked (--goal off); a plan may not reach it.")
        (goal, domain.operators)
      case None =>
        Statistics.goalCheck = "none"
        (goal, domain.operators)
    }

  def planWithGivenDomainAndProblemNamePrintPlans(domainName: String, problemName: String, numberOfPlans: Int = 1): Unit = {
    val domainPath = Resources.getDomainPath(domainName)

    val measuring = Measurement.start()
    val domain = Pipeline.domainFromFile(domainPath)
    val problem = Pipeline.problemFromFile(Resources.getProblemPath(domainName, problemName))
    Statistics.recordParsing(measuring.stop())

    planWithParsedDomainAndProblem(domain, problem, numberOfPlans) match {
      case Some(plans) =>
        for ((p, i) <- plans.reverse.zipWithIndex) {
          println("Plan %d:".format(i + 1))
          p.print()
          println()
        }
      case None => "Planning process failed to deliver result."
    }
    Statistics.print()
  }
}