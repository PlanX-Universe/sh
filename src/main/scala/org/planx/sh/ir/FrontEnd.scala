package org.planx.sh.ir

import scala.collection.mutable.ListBuffer
import scala.io.Source
import scala.util.parsing.combinator.RegexParsers

/** What the HPDL and HDDL front ends share: tokens, typed lists, terms, conditions, effects, requirements.
  *
  * Each parse uses a new instance, so nothing is kept between parses. Errors,
  * syntax errors included, are reported as [[IrException]] with file, line and column. */
abstract class FrontEnd(file: String) extends RegexParsers {
  /** Words that cannot be used as names. */
  def reserved: Set[String]
  
  /** Warnings found while parsing, in the order found. */
  val warnings: ListBuffer[String] = ListBuffer()

  override val whiteSpace = """(\s|;[^\n\r]*|/\*(?s:.*?)\*/)+""".r

  def run[T](p: Parser[T], text: String): T = parseAll(p, text) match {
    case Success(result, _) => result
    case ns: NoSuccess => throw IrException(ns.msg, Pos(file, ns.next.pos.line, ns.next.pos.column))
  }

  /** The position of the next token. */
  def at: Parser[Pos] = Parser { in =>
    val start = handleWhiteSpace(in.source, in.offset)
    val rest = in.drop(start - in.offset)
    Success(Pos(file, rest.pos.line, rest.pos.column), rest)
  }

  // ── Tokens ───────────────────────────────────────────────────────────────────

  /** How names are stored: HPDL lowercases them; HDDL keeps them as written, because plans are checked
    * against the domain by name. Keywords and variables are compared without regard to case. */
  def normalize(name: String): String

  def ident: Parser[String] = """[a-zA-Z_][a-zA-Z0-9_\-!?]*""".r
  def kw(word: String): Parser[String] = ident.filter(_.toLowerCase == word).withFailureMessage(s"'$word' expected")
  def name: Parser[String] = ident.filter(n => !reserved.contains(n.toLowerCase)).withFailureMessage("name expected") ^^ normalize
  def sec(keyword: String): Parser[String] =
    (""":[a-zA-Z][a-zA-Z0-9_\-]*""".r ^^ (_.toLowerCase)).filter(_ == keyword).withFailureMessage(s"'$keyword' expected")
  def anyKeyword: Parser[String] = """:[a-zA-Z][a-zA-Z0-9_\-]*""".r ^^ (_.toLowerCase)

  /** Stops the parse at a keyword that is not expected here, suggesting the closest expected one. */
  def unexpectedKeyword(expected: List[String]): Parser[Nothing] = (at ~ anyKeyword).withFailureMessage(
      s"${expected.mkString(" or ")} expected") ^^ { case p ~ k =>
    if (expected.contains(k)) throw IrException(s"'$k' is not expected here", p)
    val closest = expected.minBy(e => FrontEnd.distance(k, e))
    val hint = if (FrontEnd.distance(k, closest) <= 3) s"; did you mean '$closest'?" else s"; expected one of ${expected.mkString(", ")}"
    throw IrException(s"unknown keyword '$k'$hint", p)
  }

  /** The closing parenthesis of an element, or an error naming an unexpected keyword. */
  def close(expected: List[String]): Parser[String] = (")" | unexpectedKeyword(expected)).withFailureMessage("')' expected")
  def variable: Parser[String] = """\?[a-zA-Z0-9_\-!?]*""".r ^^ (_.toLowerCase.substring(1))
  def number: Parser[Double] =
    """[+-]?([0-9]+(\.[0-9]*)?([eE][+-]?[0-9]+)?|\.[0-9]+([eE][+-]?[0-9]+)?)""".r ^^ (_.toDouble)

  // ── Typed lists ──────────────────────────────────────────────────────────────

  def typedVars: Parser[List[TypedVar]] =
    rep(rep1(at ~ variable) ~ opt("-" ~> name)) ^^ (groups => groups.flatMap {
      case vs ~ t => vs.map { case p ~ v => TypedVar(v, t)(p) }
    })

  def typedNames(default: String): Parser[List[TypedName]] =
    rep(rep1(at ~ name) ~ opt("-" ~> name)) ^^ (groups => groups.flatMap {
      case ns ~ t => ns.map { case p ~ n => TypedName(n, t.getOrElse(default))(p) }
    })

  // ── Terms ────────────────────────────────────────────────────────────────────

  def term: Parser[Term] = at ~ (
      variable ^^ (v => (p: Pos) => Var(v)(p): Term)
    | number ^^ (n => (p: Pos) => Num(n)(p): Term)
    | name ^^ (c => (p: Pos) => Const(c)(p): Term)
    | "(" ~> (("+" | "-" | "*" | "/") ~ rep1(term)) <~ ")" ^^ { case op ~ args => (p: Pos) => Arith(op, args)(p): Term }
    | "(" ~> (name ~ rep(term)) <~ ")" ^^ { case f ~ args => (p: Pos) => FunTerm(f, args)(p): Term }
    ) ^^ { case p ~ f => f(p) }

  def funTerm: Parser[FunTerm] = at ~ ("(" ~> name ~ rep(term) <~ ")") ^^ { case p ~ (f ~ args) => FunTerm(f, args)(p) }

  // ── Formulas ─────────────────────────────────────────────────────────────────

  def formula: Parser[Formula] = at ~ ("(" ~> formulaBody) ^^ { case p ~ f => f(p) }

  private def simple(t: Term): Boolean = t.isInstanceOf[Var] || t.isInstanceOf[Const]

  def formulaBody: Parser[Pos => Formula] = (
      ")" ^^^ ((p: Pos) => Top()(p): Formula)
    | kw("and") ~> commit(rep(formula) <~ ")") ^^ (fs => (p: Pos) => And(fs)(p))
    | kw("or") ~> commit(rep(formula) <~ ")") ^^ (fs => (p: Pos) => Or(fs)(p))
    | kw("not") ~> commit(formula <~ ")") ^^ (f => (p: Pos) => Not(f)(p))
    | kw("imply") ~> commit(formula ~ formula <~ ")") ^^ { case a ~ b => (p: Pos) => Imply(a, b)(p) }
    | kw("forall") ~> commit(("(" ~> typedVars <~ ")") ~ formula <~ ")") ^^ { case vs ~ f => (p: Pos) => Forall(vs, f)(p) }
    | kw("exists") ~> commit(("(" ~> typedVars <~ ")") ~ formula <~ ")") ^^ { case vs ~ f => (p: Pos) => Exists(vs, f)(p) }
    | ("<=" | ">=" | "<" | ">" | "=") ~ commit(term ~ term <~ ")") ^^ {
        case "=" ~ (l ~ r) if simple(l) && simple(r) => (p: Pos) => Equal(l, r)(p)
        case op ~ (l ~ r) => (p: Pos) => Compare(op, l, r)(p)
      }
    | name ~ commit(rep(term) <~ ")") ^^ { case n ~ args => (p: Pos) => Atom(n, args)(p) }
    )

  // ── Effects ──────────────────────────────────────────────────────────────────

  def effect: Parser[List[Effect]] = at ~ ("(" ~> effectBody) ^^ { case p ~ f => f(p) }

  def effectBody: Parser[Pos => List[Effect]] = (
      ")" ^^^ ((_: Pos) => Nil)
    | kw("and") ~> commit(rep(effect) <~ ")") ^^ (es => (_: Pos) => es.flatten)
    | kw("not") ~> commit((at ~ ("(" ~> name ~ rep(term) <~ ")")) <~ ")") ^^ {
        case ap ~ (n ~ args) => (p: Pos) => List(Delete(Atom(n, args)(ap))(p))
      }
    | kw("forall") ~> commit(("(" ~> typedVars <~ ")") ~ effect <~ ")") ^^ { case vs ~ es => (p: Pos) => List(ForallEffect(vs, es)(p)) }
    | kw("when") ~> commit(formula ~ effect <~ ")") ^^ { case c ~ es => (p: Pos) => List(When(c, es)(p)) }
    | (kw("assign") | kw("increase") | kw("decrease") | kw("scale-up") | kw("scale-down")) ~ commit(funTerm ~ term <~ ")") ^^ {
        case op ~ (f ~ v) => (p: Pos) => List(NumericEffect(op, f, v)(p))
      }
    | name ~ commit(rep(term) <~ ")") ^^ { case n ~ args => (p: Pos) => List(Add(Atom(n, args)(p))(p)) }
    )


  // ── Requirements ─────────────────────────────────────────────────────────────

  /** Requirements are checked as soon as they are read, so an unsupported one stops the parse. */
  def requirements: Parser[List[String]] = at ~ ("(" ~> sec(":requirements") ~> commit(rep(anyKeyword) <~ ")")) ^^ {
    case p ~ names => Checks.checkDeclared(names, p); names
  }

}

object FrontEnd {
  /** Edit distance, for suggesting a keyword. */
  def distance(a: String, b: String): Int = {
    val d = Array.tabulate(a.length + 1, b.length + 1)((i, j) => if (i == 0) j else if (j == 0) i else 0)
    for (i <- 1 to a.length; j <- 1 to b.length)
      d(i)(j) = List(d(i - 1)(j) + 1, d(i)(j - 1) + 1, d(i - 1)(j - 1) + (if (a(i - 1) == b(j - 1)) 0 else 1)).min
    d(a.length)(b.length)
  }

  /** Reads a file as UTF-8. */
  def read(path: String): String = {
    val src = Source.fromFile(path, "UTF-8")
    try src.mkString finally src.close()
  }
}

/** Free variables of a method: variables in its precondition and subtasks that are neither task
  * parameters nor bound by a quantifier, in order of first occurrence. */
object FreeVariables {
  def of(pre: Formula, body: TaskNetwork, bound: Set[String]): List[(String, Pos)] = {
    val found = ListBuffer[(String, Pos)]()
    def add(name: String, p: Pos, b: Set[String]): Unit =
      if (!b.contains(name) && !found.exists(_._1 == name)) found += ((name, p))
    def term(t: Term, b: Set[String]): Unit = t match {
      case v: Var => add(v.name, v.pos, b)
      case FunTerm(_, args) => args.foreach(term(_, b))
      case Arith(_, args) => args.foreach(term(_, b))
      case _ =>
    }
    def formula(f: Formula, b: Set[String]): Unit = f match {
      case Atom(_, args) => args.foreach(term(_, b))
      case Equal(l, r) => term(l, b); term(r, b)
      case Compare(_, l, r) => term(l, b); term(r, b)
      case Not(g) => formula(g, b)
      case And(gs) => gs.foreach(formula(_, b))
      case Or(gs) => gs.foreach(formula(_, b))
      case Imply(l, r) => formula(l, b); formula(r, b)
      case Forall(vs, g) => formula(g, b ++ vs.map(_.name))
      case Exists(vs, g) => formula(g, b ++ vs.map(_.name))
      case Top() =>
    }
    def network(tn: TaskNetwork): Unit = tn match {
      case TaskCall(_, args) => args.foreach(term(_, bound))
      case Ordered(items) => items.foreach(network)
      case Unordered(items) => items.foreach(network)
    }
    formula(pre, bound)
    network(body)
    found.toList
  }
}

