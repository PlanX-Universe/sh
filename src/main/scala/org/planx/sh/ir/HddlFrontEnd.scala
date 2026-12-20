package org.planx.sh.ir

import grizzled.slf4j.Logging

import scala.collection.mutable
import scala.collection.mutable.ListBuffer

/** Parses HDDL domains and problems (total order) into the IR. A UTF-8 byte order mark at the start of
  * the text is ignored.
  *
  * The IR follows SH's model, so the front end groups each method under its task, in file order, and maps
  * the method head onto the task's parameters: a variable of the head is renamed to the task parameter at
  * its position; a constant, or a variable that occurs again, becomes an equality condition; a head
  * variable whose declared type differs from the task parameter's type gets a type condition. These
  * conditions come first in the method's precondition, followed by the precondition and the method's
  * `:constraints`. The method's other parameters are its variables, renamed where their names would
  * clash with the task's parameters. An ordering of subtasks is turned into a sequence; one that is not a
  * total order is rejected, as SH supports total order only. */
object HddlFrontEnd extends Logging {

  val Reserved: Set[String] = Set("and", "or", "not", "imply", "forall", "exists", "when", "define", "domain", "problem", "either")

  val DomainKeywords: List[String] = List(":requirements", ":types", ":constants", ":predicates", ":task", ":method", ":action")
  val ProblemKeywords: List[String] = List(":requirements", ":objects", ":htn", ":init", ":goal")
  val NetworkKeywords: List[String] = List(":ordered-subtasks", ":ordered-tasks", ":subtasks", ":tasks", ":ordering", ":constraints")

  def parseDomain(text: String, file: String = ""): Domain = {
    val p = new HddlFrontEnd(file)
    val raw = p.run(p.domain, text.stripPrefix("\uFEFF"))
    Checks.undefinedSymbols(raw.domain)
    val warnings = p.warnings.toList ++ Checks.undeclaredFeatures(raw.domain)
    val d = raw.mapped
    warnings.foreach(w => warn(w))
    d
  }

  def parseProblem(text: String, file: String = ""): Problem = {
    val p = new HddlFrontEnd(file)
    val pr = p.run(p.problem, text.stripPrefix("\uFEFF"))
    p.warnings.foreach(w => warn(w))
    pr
  }

  def parseDomainFile(path: String): Domain = parseDomain(FrontEnd.read(path), path)
  def parseProblemFile(path: String): Problem = parseProblem(FrontEnd.read(path), path)
}

class HddlFrontEnd(file: String) extends FrontEnd(file) {
  import HddlFrontEnd._

  def reserved: Set[String] = Reserved
  def normalize(name: String): String = name

  // ── Task networks ────────────────────────────────────────────────────────────

  private case class Subtask(id: Option[String], call: TaskCall)

  private def subtask: Parser[Subtask] = at ~ ("(" ~> name ~ (
      (at ~ ("(" ~> name ~ rep(term) <~ ")")) ^^ { case p ~ (t ~ args) => Left((p, t, args)) }
    | rep(term) ^^ (args => Right(args))
    ) <~ ")") ^^ {
    case _ ~ (id ~ Left((cp, t, args))) => Subtask(Some(id), TaskCall(t, args)(cp))
    case p ~ (t ~ Right(args)) => Subtask(None, TaskCall(t, args)(p))
  }

  private def listOf[T](item: Parser[T]): Parser[List[T]] =
    "(" ~ ")" ^^^ Nil | ("(" ~ kw("and")) ~> commit(rep(item) <~ ")") | item ^^ (List(_))

  private def orderPair: Parser[(String, String, Pos)] = at ~ ("(" ~> ("<" | ">") ~ name ~ name <~ ")") ^^ {
    case p ~ ("<" ~ a ~ b) => (a, b, p)
    case p ~ (_ ~ a ~ b) => (b, a, p)
  }

  private sealed trait NetworkPart
  private case class Subtasks(ordered: Boolean, subs: List[Subtask]) extends NetworkPart
  private case class Ordering(pairs: List[(String, String, Pos)]) extends NetworkPart
  private case class Constraints(fs: List[Formula]) extends NetworkPart

  private def networkPart: Parser[NetworkPart] = (
      (sec(":ordered-subtasks") | sec(":ordered-tasks")) ~> commit(listOf(subtask)) ^^ (s => Subtasks(true, s))
    | (sec(":subtasks") | sec(":tasks")) ~> commit(listOf(subtask)) ^^ (s => Subtasks(false, s))
    | sec(":ordering") ~> commit(listOf(orderPair)) ^^ Ordering
    | sec(":constraints") ~> commit(listOf(formula)) ^^ Constraints
    )

  /** The subtasks in their order, and the constraints. */
  private def network(parts: List[NetworkPart], p: Pos, what: String): (Ordered, List[Formula]) = {
    val subtaskParts = parts.collect { case s: Subtasks => s }
    if (subtaskParts.size > 1) throw IrException(s"$what has more than one list of subtasks", p)
    val (ordered, subs) = subtaskParts.headOption.map(s => (s.ordered, s.subs)).getOrElse((true, Nil))
    val pairs = parts.collect { case Ordering(ps) => ps }.flatten
    val constraints = parts.collect { case Constraints(fs) => fs }.flatten.filterNot(_.isInstanceOf[Top])
    val sequence =
      if (ordered || subs.size <= 1) subs
      else {
        val ids = subs.flatMap(_.id)
        if (ids.size != subs.size || ids.distinct.size != ids.size)
          throw IrException(s"$what orders its subtasks but not every subtask has its own id", p)
        for ((a, b, op) <- pairs; id <- List(a, b) if !ids.contains(id))
          throw IrException(s"unknown subtask id '$id' in the ordering of $what", op)
        // the ordering is total if each step leaves exactly one subtask without unplaced predecessors
        var remaining = subs
        val placed = ListBuffer[Subtask]()
        while (remaining.nonEmpty) {
          val left = remaining.flatMap(_.id).toSet
          val free = remaining.filter(s => !pairs.exists { case (a, b, _) => b == s.id.get && left.contains(a) })
          if (free.size != 1)
            throw IrException(s"the subtasks of $what are not totally ordered" +
              (if (free.isEmpty) " (the ordering has a cycle)" else s" (${free.flatMap(_.id).mkString(", ")} are unordered)") +
              "; SH supports total order only", p)
          placed += free.head
          remaining = remaining.filterNot(_ eq free.head)
        }
        placed.toList
      }
    (Ordered(sequence.map(_.call))(p), constraints)
  }

  // ── Domain ───────────────────────────────────────────────────────────────────

  private sealed trait Element
  private case class RawTask(decl: TaskDecl) extends Element
  private case class RawMethod(name: String, params: List[TypedVar], task: String, head: List[Term], headPos: Pos,
                               pre: Formula, body: Ordered, constraints: List[Formula], pos: Pos) extends Element
  private case class RawAction(a: Action) extends Element

  private def parameters: Parser[List[TypedVar]] = sec(":parameters") ~> commit("(" ~> typedVars <~ ")")

  private def task: Parser[Element] = at ~ ("(" ~> sec(":task") ~> commit(name ~ opt(parameters) <~ close(List(":parameters")))) ^^ {
    case p ~ (n ~ params) => RawTask(TaskDecl(n, params.getOrElse(Nil), Nil)(p))
  }

  private def method: Parser[Element] = at ~ ("(" ~> sec(":method") ~> commit(name ~ opt(parameters) ~
      ((sec(":task") | unexpectedKeyword(List(":parameters", ":task"))) ~> at ~ ("(" ~> name ~ rep(term) <~ ")")) ~
      opt(sec(":precondition") ~> formula) ~ rep(networkPart) <~
      close(List(":parameters", ":task", ":precondition") ++ NetworkKeywords))) ^^ {
    case p ~ (n ~ params ~ (hp ~ (t ~ head)) ~ pre ~ parts) =>
      val (body, constraints) = network(parts, p, s"method '$n'")
      RawMethod(n, params.getOrElse(Nil), t, head, hp, pre.getOrElse(Top()(p)), body, constraints, p)
  }

  private def action: Parser[Element] = at ~ ("(" ~> sec(":action") ~> commit(name ~ opt(parameters) ~
      opt(sec(":precondition") ~> formula) ~ opt(sec(":effect") ~> effect) <~
      close(List(":parameters", ":precondition", ":effect")))) ^^ {
    case p ~ (n ~ params ~ pre ~ eff) => RawAction(Action(n, params.getOrElse(Nil), pre.getOrElse(Top()(p)), eff.getOrElse(Nil), None)(p))
  }

  private sealed trait Section
  private case class Requirements(names: List[String]) extends Section
  private case class Types(types: List[TypeDecl]) extends Section
  private case class Constants(names: List[TypedName]) extends Section
  private case class Predicates(preds: List[PredicateDecl]) extends Section

  private def domainSection: Parser[Section] = (
      requirements ^^ Requirements
    | "(" ~> sec(":types") ~> commit(rep(rep1(at ~ name) ~ opt("-" ~> name)) <~ ")") ^^ (groups => Types(groups.flatMap {
        case ns ~ t => ns.map { case p ~ n => TypeDecl(n, t.toList)(p) }
      }))
    | "(" ~> sec(":constants") ~> commit(typedNames("object") <~ ")") ^^ Constants
    | "(" ~> sec(":predicates") ~> commit(rep(at ~ ("(" ~> name ~ typedVars <~ ")")) <~ ")") ^^ (ps => Predicates(ps.map {
        case p ~ (n ~ params) => PredicateDecl(n, params)(p)
      }))
    )

  /** A domain as written (methods with their own heads, for the checks) and as the IR represents it. */
  case class ParsedDomain(domain: Domain, mapped: Domain)

  def domain: Parser[ParsedDomain] = at ~ ("(" ~> kw("define") ~> ("(" ~> kw("domain") ~> name <~ ")") ~
      rep(domainSection) ~ rep(task | method | action) <~
      (")" | "(" ~> unexpectedKeyword(DomainKeywords)).withFailureMessage("')' expected")) ^^ {
    case p ~ (n ~ sections ~ elements) =>
      val tasks = elements.collect { case RawTask(t) => t }
      val methods = elements.collect { case m: RawMethod => m }
      for (m <- methods if !tasks.exists(_.name == m.task))
        throw IrException(s"method '${m.name}' is for task '${m.task}', which is not declared", m.headPos)
      def build(withMethods: TaskDecl => List[Method]) = Domain(n, HDDL,
        sections.collect { case Requirements(r) => r }.flatten,
        sections.collect { case Types(t) => t }.flatten,
        sections.collect { case Constants(c) => c }.flatten,
        sections.collect { case Predicates(ps) => ps }.flatten,
        Nil, Nil,
        tasks.map(t => TaskDecl(t.name, t.params, withMethods(t))(t.pos)),
        elements.collect { case RawAction(a) => a })(p)
      val asWritten = build(t => methods.filter(_.task == t.name).map(m =>
        Method(m.name, m.params, ((m.pre :: m.constraints).filterNot(_.isInstanceOf[Top]) match {
          case Nil => Top()(m.pos)
          case List(single) => single
          case several => And(several)(m.pos)
        }), m.body)(m.pos)))
      ParsedDomain(asWritten, build(t => methods.filter(_.task == t.name).map(m => mapMethod(m, t))))
  }

  /** Maps the method head onto the task's parameters (see the object's description). */
  private def mapMethod(m: RawMethod, t: TaskDecl): Method = {
    if (m.head.size != t.params.size)
      throw IrException(s"method '${m.name}' calls task '${t.name}' with ${m.head.size} argument(s), but it has ${t.params.size} parameter(s)", m.headPos)
    val declared = m.params.map(v => v.name -> v.typ).toMap
    val subst = mutable.LinkedHashMap[String, Term]()
    val conditions = ListBuffer[Formula]()
    for ((arg, i) <- m.head.zipWithIndex) {
      val target = Var(t.params(i).name)(arg.pos)
      arg match {
        case v: Var => subst.get(v.name) match {
          case None =>
            subst(v.name) = target
            (declared.getOrElse(v.name, None), t.params(i).typ) match {
              case (Some(mt), tt) if !tt.contains(mt) => conditions += Atom(mt, List(target))(v.pos)
              case _ =>
            }
          case Some(earlier) => conditions += Equal(target, earlier)(v.pos)
        }
        case c => conditions += Equal(target, c)(c.pos)
      }
    }
    val taken = t.params.map(_.name).toSet
    var counter = 0
    def fresh(name: String): String = { counter += 1; s"$name#$counter" }
    val vars = m.params.filterNot(v => subst.contains(v.name)).map { v =>
      val n = if (taken.contains(v.name)) fresh(v.name) else v.name
      subst(v.name) = Var(n)(v.pos)
      TypedVar(n, v.typ)(v.pos)
    }
    val s = subst.toMap
    val parts = (conditions.toList :+ Substitution.formula(m.pre, s, taken, fresh)) ++
      m.constraints.map(Substitution.formula(_, s, taken, fresh))
    val pre = parts.filterNot(_.isInstanceOf[Top]) match {
      case Nil => Top()(m.pos)
      case List(single) => single
      case several => And(several)(m.pos)
    }
    Method(m.name, vars, pre, Substitution.network(m.body, s))(m.pos)
  }

  // ── Problem ──────────────────────────────────────────────────────────────────

  private case class Objects(objects: List[TypedName]) extends Section
  private case class Htn(params: List[TypedVar], tasks: Ordered, constraints: List[Formula]) extends Section
  private case class Init(atoms: List[Atom]) extends Section
  private case class Goal(f: Formula) extends Section

  private def problemSection: Parser[Section] = (
      requirements ^^ Requirements
    | "(" ~> sec(":objects") ~> commit(typedNames("object") <~ ")") ^^ Objects
    | at ~ ("(" ~> sec(":htn") ~> commit(opt(parameters) ~ rep(networkPart) <~ close(":parameters" :: NetworkKeywords))) ^^ {
        case p ~ (params ~ parts) =>
          val (tn, constraints) = network(parts, p, "the initial task network")
          Htn(params.getOrElse(Nil), tn, constraints)
      }
    | "(" ~> sec(":init") ~> commit(rep(at ~ ("(" ~> name ~ rep(term) <~ ")")) <~ ")") ^^ (as => Init(as.map {
        case p ~ (n ~ args) => Atom(n, args)(p)
      }))
    | "(" ~> sec(":goal") ~> commit(formula <~ ")") ^^ Goal
    )

  def problem: Parser[Problem] = at ~ ("(" ~> kw("define") ~> ("(" ~> kw("problem") ~> name <~ ")") ~
      ("(" ~> sec(":domain") ~> name <~ ")") ~ rep(problemSection) <~
      (")" | "(" ~> unexpectedKeyword(ProblemKeywords)).withFailureMessage("')' expected")) ^^ {
    case p ~ (n ~ dn ~ sections) =>
      val htn = sections.collect { case h: Htn => h } match {
        case Nil => Htn(Nil, Ordered(Nil)(p), Nil)
        case List(h) => h
        case _ => throw IrException("the problem has more than one :htn", p)
      }
      if (htn.constraints.nonEmpty) throw IrException("constraints in the initial task network are not supported", p)
      val goal = sections.collect { case Goal(g) => g } match {
        case Nil => None
        case List(g) => Some(g)
        case _ => throw IrException("the problem has more than one :goal", p)
      }
      Problem(n, dn, HDDL,
        sections.collect { case Requirements(r) => r }.flatten,
        sections.collect { case Objects(o) => o }.flatten,
        sections.collect { case Init(a) => a }.flatten,
        Nil, htn.params, htn.tasks, goal)(p)
  }
}

/** Renaming of variables in the IR, without capturing quantified variables. */
object Substitution {
  def term(t: Term, s: Map[String, Term]): Term = t match {
    case v: Var => s.getOrElse(v.name, v)
    case f @ FunTerm(n, args) => FunTerm(n, args.map(term(_, s)))(f.pos)
    case a @ Arith(op, args) => Arith(op, args.map(term(_, s)))(a.pos)
    case other => other
  }

  /** `avoid`: names a quantified variable must not keep, because the renaming introduces them. */
  def formula(f: Formula, s: Map[String, Term], avoid: Set[String], fresh: String => String): Formula = {
    def quantified(vs: List[TypedVar], inner: Formula): (List[TypedVar], Formula) = {
      val clash = avoid ++ s.values.collect { case v: Var => v.name }
      val renamed = vs.map(v => if (clash.contains(v.name)) v -> Some(fresh(v.name)) else v -> None)
      val s2 = s -- vs.map(_.name) ++ renamed.collect { case (v, Some(n)) => v.name -> (Var(n)(v.pos): Term) }
      (renamed.map { case (v, n) => TypedVar(n.getOrElse(v.name), v.typ)(v.pos) }, formula(inner, s2, avoid, fresh))
    }
    f match {
      case a @ Atom(p, args) => Atom(p, args.map(term(_, s)))(a.pos)
      case e @ Equal(l, r) => Equal(term(l, s), term(r, s))(e.pos)
      case c @ Compare(op, l, r) => Compare(op, term(l, s), term(r, s))(c.pos)
      case n @ Not(g) => Not(formula(g, s, avoid, fresh))(n.pos)
      case a @ And(gs) => And(gs.map(formula(_, s, avoid, fresh)))(a.pos)
      case o @ Or(gs) => Or(gs.map(formula(_, s, avoid, fresh)))(o.pos)
      case i @ Imply(l, r) => Imply(formula(l, s, avoid, fresh), formula(r, s, avoid, fresh))(i.pos)
      case q @ Forall(vs, g) => val (vs2, g2) = quantified(vs, g); Forall(vs2, g2)(q.pos)
      case q @ Exists(vs, g) => val (vs2, g2) = quantified(vs, g); Exists(vs2, g2)(q.pos)
      case top: Top => top
    }
  }

  def network(tn: Ordered, s: Map[String, Term]): Ordered =
    Ordered(tn.items.map {
      case c @ TaskCall(n, args) => TaskCall(n, args.map(term(_, s)))(c.pos)
      case other => other
    })(tn.pos)
}
