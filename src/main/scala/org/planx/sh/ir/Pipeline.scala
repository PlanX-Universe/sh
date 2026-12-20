package org.planx.sh.ir

import org.planx.sh.{problem => sp}

/** Reads HPDL and HDDL domains and problems into SH's Domain and Problem through the IR. Files are read
  * as HDDL when their name ends with `.hddl`, otherwise as HPDL; text given as a string is HPDL unless
  * HDDL is asked for. */
object Pipeline {
  var options: LoweringOptions = LoweringOptions()

  def isHddl(path: String): Boolean = path.toLowerCase.endsWith(".hddl")

  def domainFromFile(path: String): sp.Domain = Lowering.domain(
    if (isHddl(path)) HddlFrontEnd.parseDomainFile(path) else HpdlFrontEnd.parseDomainFile(path), options)

  def domainFromString(text: String, language: Language = HPDL): sp.Domain = Lowering.domain(
    if (language == HDDL) HddlFrontEnd.parseDomain(text) else HpdlFrontEnd.parseDomain(text), options)

  def problemFromFile(path: String): sp.Problem = Lowering.problem(
    if (isHddl(path)) HddlFrontEnd.parseProblemFile(path) else HpdlFrontEnd.parseProblemFile(path), options)

  def problemFromString(text: String, language: Language = HPDL): sp.Problem = Lowering.problem(
    if (language == HDDL) HddlFrontEnd.parseProblem(text) else HpdlFrontEnd.parseProblem(text), options)
}
