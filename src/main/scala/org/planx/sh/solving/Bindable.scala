package org.planx.sh.solving

import org.planx.sh.problem.{Term, Var}
import org.planx.sh.utility.Statistics

import scala.annotation.tailrec
import scala.collection.immutable._
import scala.language.implicitConversions

case class Bindable(arguments: List[Term]) {
  val arity = arguments.length

  /** Whether any argument is a variable; when not, substitution returns the arguments themselves. */
  val hasVars: Boolean = arguments.exists(_.isInstanceOf[Var])

  /** Unifies the parameters with actual values: walks both lists once, without intermediate collections. */
  def unify(other: List[Any], in: Binding): Option[Binding] = {
    Statistics.unificationCalls += 1
    @tailrec
    def loop(params: List[Term], values: List[Any], binding: Binding): Option[Binding] = (params, values) match {
      case (Nil, Nil) => Some(binding)
      case (param :: restParams, value :: restValues) =>
        val next = (param, value) match {
          case (variable: Var, term: Term) => binding.bind(variable, term)
          /** For non-variables in the bindable list, the argument to unify with should match the bindable argument. */
          case _ => if (param == value) Some(binding) else None
        }
        next match {
          case Some(b) => loop(restParams, restValues, b)
          case None    => None
        }
      /** Impossible to unify when the lists have unequal length. */
      case _ => None
    }
    val result = loop(arguments, other, in)
    if (result.isDefined) Statistics.unificationSuccesses += 1
    result
  }

  def isGround = arguments forall ({
    case v: Var => v.value != null
    case _ => true
  })

  def apply(binding: Binding): List[Term] =
    if (!hasVars || binding.isEmpty) arguments
    else arguments.map {
      case v: Var => binding.get(v) match {
        case Some(value) => value
        case None => v
      }
      case value => value
    }
}

/** This object is called whenever Bindable('something) is created */
object Bindable {
  def apply(vars: Var*): Bindable = Bindable(vars.toList)
}

trait BindableConversions {
  implicit def symbolToBindable(t: Term): Bindable = Bindable(List(t))

  private def flatProduct(product: Product): Iterator[Term] = product.productIterator.flatMap {
    case t: Term => Iterator(t)
    case p: Product => flatProduct(p)
  }

  implicit def tuple2ToBindable(t: (Term, Term)): Bindable = Bindable(flatProduct(t).toList)
  implicit def tuple3ToBindable(t: (Term, Term, Term)): Bindable = Bindable(flatProduct(t).toList)
  implicit def tuple4ToBindable(t: (Term, Term, Term, Term)): Bindable = Bindable(flatProduct(t).toList)
  implicit def tuple5ToBindable(t: (Term, Term, Term, Term, Term)): Bindable = Bindable(flatProduct(t).toList)
  implicit def tuple6ToBindable(t: (Term, Term, Term, Term, Term, Term)): Bindable = Bindable(flatProduct(t).toList)
}