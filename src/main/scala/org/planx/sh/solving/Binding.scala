package org.planx.sh.solving

import org.planx.sh.problem.{Term, Var}
import scala.collection.immutable._

/** Binding - a process of assigning something to something: a name and a value to a variable */
case class Binding(self: Map[Var, Term]) extends Map[Var, Term] {
  def bind(v: Var, value: Term): Option[Binding] = {
    self.get(v) match {
      /** If the variable is already bound to a value, then the new bound value should be equal to the value that was already bound. */
      case Some(_value) => if (_value == value) Option(this) else None
      /** The variable is not yet bound, bind it. */
      case None => Option(Binding(self.updated(v, value)))
    }
  }
  def update(v: Var, value: Term): Option[Binding] = self.get(v) match {
    /** If the variable is already bound to a value, then the new bound value should be equal to the value that was already bound. */
    case Some(_value) => if (_value == value) Option(this) else Option(Binding(self.updated(v, value)))
    /** The variable is not yet bound, bind it. */
    case None => Option(Binding(self.updated(v, value)))
  }

  def filter(names: List[Var]): Binding = Binding(self.filter(kv => names contains kv._1))

  override def get(key: Var): Option[Term] = self.get(key)
  override def iterator: Iterator[(Var, Term)] = self.iterator
  override def isEmpty: Boolean = self.isEmpty
  override def size: Int = self.size
  override def removed(key: Var): Binding = Binding(self.removed(key))
  override def updated[V1 >: Term](key: Var, value: V1): Map[Var, V1] = self.updated(key, value)
}

/** Notice the companion object pattern to circumvent the lack for elaborate overloaded constructor bodies in Scala. */
object Binding {
  def apply(tuples: (Var, Term)*): Binding = Binding(Map() ++ tuples)
}