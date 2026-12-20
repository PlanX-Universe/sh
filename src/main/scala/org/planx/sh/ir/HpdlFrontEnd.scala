package org.planx.sh.ir

import grizzled.slf4j.Logging


/** Parses HPDL domains and problems into the IR. A UTF-8 byte order mark at the start of the text is ignored. */
object HpdlFrontEnd extends Logging {

  /** Words that cannot be used as names. */
  val Reserved: Set[String] = Set("and", "assign", "increase", "decrease", "scale-up", "scale-down", "define",
    "domain", "problem", "forall", "exists", "imply", "member", "not", "or", "sequence", "unordered", "when")

  def parseDomain(text: String, file: String = ""): Domain = {
    val p = new HpdlFrontEnd(file)
    val d = p.run(p.domain, text.stripPrefix("\uFEFF"))
    Checks.undefinedSymbols(d)
    (p.warnings ++ Checks.undeclaredFeatures(d)).foreach(w => warn(w))
    d
  }

  def parseProblem(text: String, file: String = ""): Problem = {
    val p = new HpdlFrontEnd(file)
    val pr = p.run(p.problem, text.stripPrefix("\uFEFF"))
    p.warnings.foreach(w => warn(w))
    pr
  }

  val DomainKeywords: List[String] =
    List(":requirements", ":types", ":constants", ":predicates", ":functions", ":action", ":task", ":derived")
  val ProblemKeywords: List[String] = List(":requirements", ":objects", ":init", ":goal-tasks", ":goal")

  def parseDomainFile(path: String): Domain = parseDomain(read(path), path)
  def parseProblemFile(path: String): Problem = parseProblem(read(path), path)

  private def read(path: String): String = FrontEnd.read(path)
}

class HpdlFrontEnd(file: String) extends FrontEnd(file) {
  def reserved: Set[String] = HpdlFrontEnd.Reserved
  def normalize(name: String): String = name.toLowerCase

  // ── Task networks ────────────────────────────────────────────────────────────

  def taskNetwork: Parser[TaskNetwork] = at ~ ("(" ~> (
      ")" ^^^ ((p: Pos) => Ordered(Nil)(p): TaskNetwork)
    | kw("sequence") ~> commit(rep(taskItem) <~ ")") ^^ (items => (p: Pos) => Ordered(items)(p): TaskNetwork)
    | kw("unordered") ~> commit(rep(taskItem) <~ ")") ^^ (items => (p: Pos) => Unordered(items)(p): TaskNetwork)
    )) ^^ { case p ~ f => f(p) }

  def taskCall: Parser[TaskNetwork] = at ~ ("(" ~> name ~ rep(term) <~ ")") ^^ { case p ~ (n ~ args) => TaskCall(n, args)(p) }

  def taskItem: Parser[TaskNetwork] = taskNetwork | taskCall

  // ── Domain ───────────────────────────────────────────────────────────────────

  private sealed trait Section
  private case class Requirements(names: List[String]) extends Section
  private case class Types(types: List[TypeDecl]) extends Section
  private case class Constants(names: List[TypedName]) extends Section
  private case class Predicates(preds: List[PredicateDecl]) extends Section
  private case class Functions(funs: List[FunctionDecl]) extends Section

  private def domainSection: Parser[Section] = (
      requirements ^^ Requirements
    | "(" ~> sec(":types") ~> commit(rep(rep1(at ~ name) ~ opt("-" ~> name)) <~ ")") ^^ (groups => Types(groups.flatMap {
        case ns ~ t => ns.map { case p ~ n => TypeDecl(n, t.toList)(p) }
      }))
    | "(" ~> sec(":constants") ~> commit(typedNames("object") <~ ")") ^^ Constants
    | "(" ~> sec(":predicates") ~> commit(rep(at ~ ("(" ~> name ~ typedVars <~ ")")) <~ ")") ^^ (ps => Predicates(ps.map {
        case p ~ (n ~ params) => PredicateDecl(n, params)(p)
      }))
    | "(" ~> sec(":functions") ~> commit(rep(rep1(at ~ ("(" ~> name ~ typedVars <~ ")")) ~ opt("-" ~> name)) <~ ")") ^^ (groups =>
        Functions(groups.flatMap { case fs ~ t => fs.map { case p ~ (n ~ params) => FunctionDecl(n, params, t.getOrElse("number"))(p) } }))
    )

  def action: Parser[Action] = at ~ ("(" ~> sec(":action") ~> commit(name ~
      opt(sec(":parameters") ~> "(" ~> typedVars <~ ")") ~
      opt(sec(":precondition") ~> formula) ~
      opt(sec(":effect") ~> effect) ~
      opt(at ~ number) <~ close(List(":parameters", ":precondition", ":effect")))) ^^ {
    case p ~ (n ~ params ~ pre ~ eff ~ cost) =>
      Action(n, params.getOrElse(Nil), pre.getOrElse(Top()(p)), eff.getOrElse(Nil),
        cost.map { case cp ~ c => Num(c)(cp) })(p)
  }

  def method: Parser[(Option[String], Formula, TaskNetwork, Pos)] = at ~ ("(" ~> sec(":method") ~> commit(opt(name) ~
      opt(sec(":precondition") ~> formula) ~ ((sec(":tasks") | unexpectedKeyword(List(":precondition", ":tasks"))) ~> taskNetwork) <~
      close(List(":precondition", ":tasks")))) ^^ {
    case p ~ (n ~ pre ~ tn) => (n, pre.getOrElse(Top()(p)), tn, p)
  }

  def task: Parser[TaskDecl] = at ~ ("(" ~> sec(":task") ~> commit(name ~
      ((sec(":parameters") | unexpectedKeyword(List(":parameters"))) ~> "(" ~> typedVars <~ ")") ~ rep1(method) <~
      (")" | "(" ~> unexpectedKeyword(List(":method"))))) ^^ {
    case p ~ (n ~ params ~ methods) =>
      val named = methods.zipWithIndex.map { case ((mn, pre, tn, mp), i) =>
        val methodName = mn.getOrElse {
          val generated = s"$n-${i + 1}"
          warnings += s"${mp}: method ${i + 1} of task '$n' has no name; it is named '$generated'"
          generated
        }
        val vars = FreeVariables.of(pre, tn, params.map(_.name).toSet).map(v => TypedVar(v._1, None)(v._2))
        Method(methodName, vars, pre, tn)(mp)
      }
      TaskDecl(n, params, named)(p)
  }

  def derived: Parser[Derived] = at ~ ("(" ~> sec(":derived") ~> commit(("(" ~> name ~ typedVars <~ ")") ~ rep1(formula) <~ ")")) ^^ {
    case p ~ ((n ~ params) ~ bodies) => Derived(n, params, bodies)(p)
  }

  def domain: Parser[Domain] = at ~ ("(" ~> kw("define") ~> ("(" ~> kw("domain") ~> name <~ ")") ~
      rep(domainSection) ~ rep(action | task | derived) <~ (")" | "(" ~> unexpectedKeyword(HpdlFrontEnd.DomainKeywords)).withFailureMessage("')' expected")) ^^ {
    case p ~ (n ~ sections ~ elements) =>
      Domain(n, HPDL,
        sections.collect { case Requirements(r) => r }.flatten,
        sections.collect { case Types(t) => t }.flatten,
        sections.collect { case Constants(c) => c }.flatten,
        sections.collect { case Predicates(ps) => ps }.flatten,
        sections.collect { case Functions(fs) => fs }.flatten,
        elements.collect { case d: Derived => d },
        elements.collect { case t: TaskDecl => t },
        elements.collect { case a: Action => a })(p)
  }

  // ── Problem ──────────────────────────────────────────────────────────────────

  private case class Objects(objects: List[TypedName]) extends Section
  private case class Init(atoms: List[Atom], fluents: List[(FunTerm, Term)]) extends Section
  private case class GoalTasks(tn: TaskNetwork) extends Section
  private case class Goal(f: Formula) extends Section

  private def initElement: Parser[Either[Atom, (FunTerm, Term)]] = at ~ ("(" ~> (
      "=" ~> (at ~ name ^^ { case p ~ f => FunTerm(f, Nil)(p) } | funTerm) ~
        (at ~ number ^^ { case p ~ n => Num(n)(p): Term } | at ~ name ^^ { case p ~ c => Const(c)(p): Term }) ^^ {
          case f ~ v => (_: Pos) => Right((f, v)): Either[Atom, (FunTerm, Term)]
        }
    | name ~ rep(term) ^^ { case n ~ args => (p: Pos) => Left(Atom(n, args)(p)): Either[Atom, (FunTerm, Term)] }
    ) <~ ")") ^^ { case p ~ f => f(p) }

  private def problemSection: Parser[Section] = (
      requirements ^^ Requirements
    | "(" ~> sec(":objects") ~> commit(typedNames("object") <~ ")") ^^ Objects
    | "(" ~> sec(":init") ~> commit(rep(initElement) <~ ")") ^^ (es => Init(es.collect { case Left(a) => a }, es.collect { case Right(f) => f }))
    | "(" ~> sec(":goal-tasks") ~> commit(taskNetwork <~ ")") ^^ GoalTasks
    | "(" ~> sec(":goal") ~> commit(formula <~ ")") ^^ Goal
    )

  def problem: Parser[Problem] = at ~ ("(" ~> kw("define") ~> ("(" ~> kw("problem") ~> name <~ ")") ~
      ("(" ~> sec(":domain") ~> name <~ ")") ~ rep(problemSection) <~ (")" | "(" ~> unexpectedKeyword(HpdlFrontEnd.ProblemKeywords)).withFailureMessage("')' expected")) ^^ {
    case p ~ (n ~ dn ~ sections) =>
      val tasks = sections.collect { case GoalTasks(tn) => tn } match {
        case List(tn) => tn
        case Nil => throw IrException("the problem has no :goal-tasks", p)
        case _ => throw IrException("the problem has more than one :goal-tasks", p)
      }
      val goal = sections.collect { case Goal(g) => g } match {
        case Nil => None
        case List(g) => Some(g)
        case _ => throw IrException("the problem has more than one :goal", p)
      }
      Problem(n, dn, HPDL,
        sections.collect { case Requirements(r) => r }.flatten,
        sections.collect { case Objects(o) => o }.flatten,
        sections.collect { case Init(a, _) => a }.flatten,
        sections.collect { case Init(_, f) => f }.flatten,
        Nil, tasks, goal)(p)
  }
}
