package org.planx.sh.problem

import org.planx.sh.utility.Messaging
import org.planx.sh.solving._

abstract class Axiom(name: String, generalArguments: Bindable) extends Expression with ExpressionConversions {
  var n = name
  val specificArguments: Bindable = null
  protected var preconds: List[Expression] = List()
  def preconditions = preconds

  def getBindings(state: State, binding: Binding): Iterator[Binding] = {
    /** Check that generalArguments override the specificArguments. */
    if (specificArguments == null) throw new RuntimeException(Messaging.printPlanningSystemComponentMessage("Axiom") + "Cannot use axiom without #apply!")

    /** The caller's arguments under its binding: values, or variables the caller has not bound yet ("open"). */
    val actual = specificArguments.apply(binding)
    if (actual.length != generalArguments.arguments.length) return Iterator.empty
    val (open, given) = generalArguments.arguments.zip(actual).partition(_._2.isInstanceOf[Var])

    /** Bind the axiom's own parameters to the values the caller gives. */
    Bindable(given.map(_._1)).unify(given.map(_._2), Binding()) match {
      case None => Iterator.empty
      case Some(inner) if open.isEmpty =>
        /** Nothing to bind for the caller: the axiom only checks. */
        if (preconditions.exists(pre => pre.getBindings(state, inner).hasNext)) Iterator.single(binding)
        else Iterator.empty
      case Some(inner) =>
        /** Each distinct way the axiom holds binds the caller's open variables once. */
        val seen = scala.collection.mutable.Set[List[Term]]()
        preconditions.iterator.flatMap(pre => pre.getBindings(state, inner)).flatMap { b =>
          val values = open.map { case (general, _) => general match {
            case v: Var => b.get(v)
            case value  => Some(value)
          }}
          if (values.exists(_.isEmpty) || !seen.add(values.map(_.get))) None
          else open.map(_._2.asInstanceOf[Var]).zip(values.map(_.get))
            .foldLeft(Option(binding)) {
              case (Some(acc), (v, value)) => acc.bind(v, value)
              case (None, _)               => None
            }
        }
    }
  }

  def test(expr: Expression) = preconds :+= expr

  def apply(specArguments: Bindable) = {
    val parent = this
    new Axiom(this.n, generalArguments) {
      override val specificArguments: Bindable = specArguments
      override def preconditions = parent.preconds
    }
  }

  def apply(t1: Term): Axiom = apply(Bindable(List(t1)))
  def apply(t1: Term, t2: Term): Axiom = apply(Bindable(List(t1, t2)))
  def apply(t1: Term, t2: Term, t3: Term): Axiom = apply(Bindable(List(t1, t2, t3)))
  def apply(t1: Term, t2: Term, t3: Term, t4: Term): Axiom = apply(Bindable(List(t1, t2, t3, t4)))
}