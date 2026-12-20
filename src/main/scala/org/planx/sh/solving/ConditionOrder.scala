package org.planx.sh.solving

import org.planx.sh.problem.{Axiom, Var}

import scala.collection.mutable.ArrayBuffer

/** Reorders the conjuncts of a precondition so that filters are checked as early as possible.
  *
  * A filter is a conjunct that binds no variable and gives at most one result: an atom whose variables
  * are all bound, a negation, a comparison, a forall, or a derived predicate whose arguments are all bound.
  * A filter is moved to just after the earliest conjunct from which on all its variables are bound, counting
  * only variables bound by atoms of the same conjunction (which holds however the task was called).
  *
  * The bindings of the whole conjunction, and their order, do not change: at its new place the filter sees
  * the same values for its variables as at its old place, the conjuncts it jumps over do not change those
  * values, and it removes a binding before rather than after the bindings that the jumped-over conjuncts
  * would derive from it. Disjunctions and implications are never moved, because they can return the
  * same binding more than once. */
object ConditionOrder {

  def pushFilters(precondition: Expression): Expression = {
    val conjuncts = flatten(precondition)
    if (conjuncts.length < 2) return precondition

    /** placed(k) = (conjunct, is a filter, variables bound after it) */
    val placed = ArrayBuffer[(Expression, Boolean, Set[Var])]()
    def boundBefore(k: Int): Set[Var] = if (k == 0) Set.empty else placed(k - 1)._3
    for (conjunct <- conjuncts) {
      val bound = boundBefore(placed.length)
      variables(conjunct) match {
        case Some(vs) if isFilter(conjunct) && vs.subsetOf(bound) =>
          var k = 0
          while (!vs.subsetOf(boundBefore(k))) k += 1
          while (k < placed.length && placed(k)._2) k += 1   // keep filters in their original relative order
          placed.insert(k, (conjunct, true, boundBefore(k)))
        case _ =>
          placed.append((conjunct, false, bound ++ binds(conjunct)))
      }
    }
    placed.map(_._1).toList.reduceRight(ExpressionAnd(_, _))
  }

  private def flatten(e: Expression): List[Expression] = e match {
    case ExpressionAnd(left, right) => flatten(left) ++ flatten(right)
    case other => List(other)
  }

  /** Conditions that bind nothing and give at most one result once their variables are bound. */
  private def isFilter(e: Expression): Boolean = e match {
    case _: ExpressionAtomic | _: ExpressionNot | _: ExpressionComparison | _: ExpressionForall | _: ExpressionExists | _: ExpressionNil | _: Axiom => true
    case _ => false
  }

  /** Variables an atom binds; other conditions are treated as binding nothing, which only makes the reordering more cautious. */
  private def binds(e: Expression): Set[Var] = e match {
    case ExpressionAtomic(_, blueprint) => blueprint.arguments.collect { case v: Var => v }.toSet
    case _ => Set.empty
  }

  /** The free variables of a condition, or None when they cannot be determined (then it is not moved). */
  private def variables(e: Expression): Option[Set[Var]] = e match {
    case ExpressionAtomic(_, blueprint) => Some(blueprint.arguments.collect { case v: Var => v }.toSet)
    case ExpressionNot(p) => variables(p)
    case ExpressionAnd(l, r) => for (a <- variables(l); b <- variables(r)) yield a ++ b
    case ExpressionOr(l, r) => for (a <- variables(l); b <- variables(r)) yield a ++ b
    case ExpressionImply(l, r) => for (a <- variables(l); b <- variables(r)) yield a ++ b
    case ExpressionComparison(comparison) => all(comparison.arguments.map(funVariables))
    case ExpressionForall(params, first, second) =>
      for (a <- variables(first); b <- variables(second)) yield (a ++ b) -- params.collect { case v: Var => v }
    case ExpressionExists(params, inner) => variables(inner).map(_ -- params.collect { case v: Var => v })
    case ExpressionNil() => Some(Set.empty)
    case axiom: Axiom if axiom.specificArguments != null => Some(axiom.specificArguments.arguments.collect { case v: Var => v }.toSet)
    case _ => None
  }

  private def funVariables(f: Any): Option[Set[Var]] = f match {
    case v: Var => Some(Set(v))
    case Function(_, args, _, _) => all(args.map(funVariables))
    case Operation(_, args) => all(args.map(funVariables))
    case Member(element, list) => all((element :: list).map(funVariables))
    case _: org.planx.sh.problem.Number | _: org.planx.sh.problem.Constant => Some(Set.empty)
    case _ => None
  }

  private def all(parts: List[Option[Set[Var]]]): Option[Set[Var]] =
    if (parts.exists(_.isEmpty)) None else Some(parts.flatten.foldLeft(Set.empty[Var])(_ ++ _))
}
