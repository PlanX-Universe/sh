package org.planx.sh.ir

/** Intermediate representation of planning domains and problems, shared by the HPDL and HDDL front ends.
  *
  * The IR follows SH's model: a task holds its methods, task networks are ordered or unordered.
  * All types are immutable. Every node carries its source position in a second parameter list, so
  * two IRs with the same content are equal even when they come from different files. */

/** A position in a source file; lines and columns start at 1. */
final case class Pos(file: String, line: Int, column: Int) {
  override def toString: String = (if (file.isEmpty) "" else file + ", ") + s"line $line, column $column"
}

object Pos {
  val none: Pos = Pos("", 0, 0)
}

sealed trait Language
case object HPDL extends Language
case object HDDL extends Language

// ── Terms ──────────────────────────────────────────────────────────────────────

sealed trait Term { def pos: Pos }
/** A variable, named without the leading '?'. */
final case class Var(name: String)(val pos: Pos = Pos.none) extends Term
/** An object or a constant. */
final case class Const(name: String)(val pos: Pos = Pos.none) extends Term
/** A number (HPDL). */
final case class Num(value: Double)(val pos: Pos = Pos.none) extends Term
/** A function term (HPDL fluent). */
final case class FunTerm(name: String, args: List[Term])(val pos: Pos = Pos.none) extends Term
/** An arithmetic expression (HPDL): + - * / with two or more arguments, or unary -. */
final case class Arith(op: String, args: List[Term])(val pos: Pos = Pos.none) extends Term

/** A declared variable; the type is None for a variable that HPDL leaves untyped. */
final case class TypedVar(name: String, typ: Option[String])(val pos: Pos = Pos.none)
/** A declared object or constant. */
final case class TypedName(name: String, typ: String)(val pos: Pos = Pos.none)

// ── Formulas ───────────────────────────────────────────────────────────────────

sealed trait Formula { def pos: Pos }
/** The empty condition, which always holds. */
final case class Top()(val pos: Pos = Pos.none) extends Formula
final case class Atom(pred: String, args: List[Term])(val pos: Pos = Pos.none) extends Formula
final case class Equal(left: Term, right: Term)(val pos: Pos = Pos.none) extends Formula
/** Numeric comparison (HPDL): = < <= > >=. */
final case class Compare(op: String, left: Term, right: Term)(val pos: Pos = Pos.none) extends Formula
final case class Not(f: Formula)(val pos: Pos = Pos.none) extends Formula
final case class And(fs: List[Formula])(val pos: Pos = Pos.none) extends Formula
final case class Or(fs: List[Formula])(val pos: Pos = Pos.none) extends Formula
final case class Imply(left: Formula, right: Formula)(val pos: Pos = Pos.none) extends Formula
final case class Forall(vars: List[TypedVar], f: Formula)(val pos: Pos = Pos.none) extends Formula
final case class Exists(vars: List[TypedVar], f: Formula)(val pos: Pos = Pos.none) extends Formula

// ── Effects ────────────────────────────────────────────────────────────────────

sealed trait Effect { def pos: Pos }
final case class Add(atom: Atom)(val pos: Pos = Pos.none) extends Effect
final case class Delete(atom: Atom)(val pos: Pos = Pos.none) extends Effect
final case class ForallEffect(vars: List[TypedVar], effects: List[Effect])(val pos: Pos = Pos.none) extends Effect
final case class When(condition: Formula, effects: List[Effect])(val pos: Pos = Pos.none) extends Effect
/** assign, increase, decrease, scale-up, scale-down (HPDL). */
final case class NumericEffect(op: String, f: FunTerm, value: Term)(val pos: Pos = Pos.none) extends Effect
/** Assignment of an object, or of `undefined`, to an object function (HPDL). */
final case class ObjectAssign(f: FunTerm, value: Term)(val pos: Pos = Pos.none) extends Effect

// ── Task networks ──────────────────────────────────────────────────────────────

sealed trait TaskNetwork { def pos: Pos }
final case class TaskCall(task: String, args: List[Term])(val pos: Pos = Pos.none) extends TaskNetwork
final case class Ordered(items: List[TaskNetwork])(val pos: Pos = Pos.none) extends TaskNetwork
final case class Unordered(items: List[TaskNetwork])(val pos: Pos = Pos.none) extends TaskNetwork

// ── Domain ─────────────────────────────────────────────────────────────────────

/** A type and its direct supertypes; an empty list means the root type. */
final case class TypeDecl(name: String, supertypes: List[String])(val pos: Pos = Pos.none)
final case class PredicateDecl(name: String, params: List[TypedVar])(val pos: Pos = Pos.none)
/** A function; the result is "number" or a type. */
final case class FunctionDecl(name: String, params: List[TypedVar], result: String)(val pos: Pos = Pos.none)
/** A derived predicate; the bodies are alternatives. */
final case class Derived(name: String, params: List[TypedVar], bodies: List[Formula])(val pos: Pos = Pos.none)
/** A method of a task. It refers to the task's parameters by name; `vars` are its other variables. */
final case class Method(name: String, vars: List[TypedVar], precondition: Formula, body: TaskNetwork)(val pos: Pos = Pos.none)
/** A compound task with its methods, in the order in which they are tried. */
final case class TaskDecl(name: String, params: List[TypedVar], methods: List[Method])(val pos: Pos = Pos.none)
final case class Action(name: String, params: List[TypedVar], precondition: Formula,
                        effects: List[Effect], cost: Option[Term])(val pos: Pos = Pos.none)

final case class Domain(name: String, language: Language, requirements: List[String],
                        types: List[TypeDecl], constants: List[TypedName],
                        predicates: List[PredicateDecl], functions: List[FunctionDecl],
                        derived: List[Derived], tasks: List[TaskDecl], actions: List[Action])(val pos: Pos = Pos.none)

// ── Problem ────────────────────────────────────────────────────────────────────

final case class Problem(name: String, domainName: String, language: Language,
                         requirements: List[String], objects: List[TypedName],
                         init: List[Atom], fluents: List[(FunTerm, Term)],
                         params: List[TypedVar], tasks: TaskNetwork, goal: Option[Formula])(val pos: Pos = Pos.none)

/** A problem in the input, reported with its source position. */
final case class IrException(message: String, pos: Pos)
  extends RuntimeException(if (pos == Pos.none) message else s"$pos: $message")
