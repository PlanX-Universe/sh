package org.planx.sh.parsing.hpdl

import grizzled.slf4j.Logging
import org.planx.sh
import org.planx.sh.problem.{Constant, Number, Objects, Predicate, Problem, ProblemObject, Term, Var}
import org.planx.sh.solving.State
import org.planx.sh.utility.{DomainRequirements, Messaging}

import scala.collection.mutable.ListBuffer
import scala.io.Source

class HPDLProblemParser extends HPDLParser with Logging {

  domain_parser_on = false
  dvars = new ListBuffer[Var]()

  lazy val problem = "(" ~> "define" ~> problem_name ~ domain_name ~ require_def ~ objects_dec ~ init ~ goal_tasks <~ ")" ^^ {
    case pn ~ dn ~ rd ~ od ~ i ~ gt =>
      for (o <- od.objects) i.add(o._type, Array(Constant(o._value)))
      sh.problem.Problem(pn, dn, rd, od, i, gt)
  }

  lazy val problem_name = "(" ~> "problem" ~> name <~ ")"
  lazy val domain_name = "(" ~> ":domain" ~> name <~ ")"

  lazy val objects_dec = opt(objects_def_helper) ^^ {
    case Some(odh) => Objects(odh.flatten)
    case None => Objects()
  }

  lazy val objects_def_helper = "(" ~> ":objects" ~> rep(objects_list) <~ ")"
  lazy val objects_list = rep1(name) ~ opt(supertype) ^^ {
    case objectNames ~ Some (st) => objectNames map (on => ProblemObject(st, on))
    case objectNames ~ None => objectNames map (on => ProblemObject(DomainRequirements.OBJECT, on))
  }

  lazy val init: Parser[State] = "(" ~> ":init" ~> rep(init_elements) <~ ")" ^^ {
    case facts =>  {
      val s = new State
      facts foreach (fact => s.add(fact.name, fact.arguments.toArray))
      s
    }
  }

  lazy val init_elements: Parser[Predicate] = simple_predicate| proper_predicate | init_fluent
  lazy val init_fluent = "(" ~> "=" ~> basic_function_term ~ fluent_value <~ ")" ^^ {
    case bft ~ fv => if(bft._2.isEmpty) Predicate(bft._1, List(fv))
    else Predicate(bft._1, bft._2 ::: List(fv))
  }
  lazy val basic_function_term: Parser[(String, List[Term])] = function_symbol ^^ {case fs => (fs, List())} | "(" ~> function_symbol ~ rep(name) <~ ")" ^^ {case fs ~ ns => (fs, ns map (n => Constant(n)))}
  lazy val fluent_value: Parser[Term] = number ^^ {n => Number(n.toDouble)} | name ^^ {n => Constant(n)}

  lazy val goal_tasks = "(" ~> ":goal-tasks" ~> task_list <~ ")"
}

object HPDLProblemParser extends HPDLProblemParser {

  // FIX: explicit return type (was inferred as Any because Failure/Error
  //      branches returned Unit).  Now throws HPDLParseException so line
  //      and column are never discarded.
  private def parseStringToObject(input: String): Problem = {
    info(Messaging.printPlanningSystemMessage + "Processing the problem specification.")
    val phrase_problem = phrase(problem)
    val scan_phrased_problem = phrase_problem (new lexical.Scanner(input))
    scan_phrased_problem match {
      case Success(result, _) =>
        info(Messaging.printPlanningSystemMessage + "The problem specification is correctly processed.")
        result
      // FIX: was `error(...)` which logged and returned Unit; callers then
      //      threw a generic RuntimeException with no position.  Now we throw
      //      directly with line + column embedded in the message.
      case Failure(msg, next) =>
        throw HPDLParseException(msg, next.pos.line, next.pos.column, "Failure")
      case Error(msg, next) =>
        throw HPDLParseException(msg, next.pos.line, next.pos.column, "Error")
    }
  }

  // FIX: explicit encoding + resource close (was `fromFile(f).mkString` with
  //      the platform default charset and no close(), leaking the file handle).
  private def readFile(file: String): String = {
    val src = Source.fromFile(file, "UTF-8")
    try src.mkString finally src.close()
  }

  private def parseFileToObject(file: String): Problem = parseStringToObject(readFile(file))

  def processProblemFileToObject(file: String): Problem = parseFileToObject(file)

  def processProblemStringToObject(problemString: String): Problem = parseStringToObject(problemString)

  def checkProblemStringSyntax(input: String): Unit = {
    info(Messaging.printPlanningSystemMessage + "Processing the problem specification.")
    phrase(problem)(new lexical.Scanner(input)) match {
      case Success(result, _) => info(Messaging.printPlanningSystemMessage + "The problem specification is correctly formulated.")
      case Failure(msg, next) => throw HPDLParseException(msg, next.pos.line, next.pos.column, "Failure")
      case Error(msg, next) => throw HPDLParseException(msg, next.pos.line, next.pos.column, "Error")
    }
  }

  def checkProblemFileSyntax(file: String): Unit = checkProblemStringSyntax(readFile(file))
}