package org.planx.sh.solving

import org.planx.sh.problem
import org.planx.sh.problem.{Term, Var}
import org.planx.sh.utility.Statistics

import scala.collection.immutable.{HashMap, TreeMap}
import scala.collection.mutable

/** The class representing the state of the world manipulated by the planner.
  * The state can consist of predicates and (numeric) fluents. Numeric fluents are represented as predicates
  * where the last argument of the fluent is the value of the numeric fluent.
  */
case class State(atoms: mutable.Map[String, ArgumentsContainer] = mutable.Map()) {
  override def clone: State = State(for ((atomName, atomContainer) <- atoms) yield (atomName, atomContainer.clone))

  def getContainer(atomName: String): ArgumentsContainer = atoms.get(atomName) match {
    case Some(argumentsContainer) => argumentsContainer
    case None =>
      val argumentsContainer = ArgumentsContainer()
      atoms.update(atomName, argumentsContainer)
      argumentsContainer
  }

  /** Add an atom; returns false when the atom was already in the state (the state is unchanged). */
  def add[T <: Any](predicateName: String, arguments: Array[T]): Boolean = getContainer(predicateName).addAtom(arguments.toList)

  /** Remove an atom; returns false when the atom was not in the state (the state is unchanged). */
  def remove[T <: Any](predicateName: String, arguments: Array[T]): Boolean = getContainer(predicateName).removeAtom(arguments.toList)

  def update[T <: Any](functionName: String, arguments: Array[T], value: Any) = {
    getContainer(functionName).update(arguments.toList, value)
  }

  /** Return number of atoms for a given atom name. */
  def size(atomName: String): Int = getContainer(atomName).size

  /** The bindings that make `predicateName(blueprint)` true in this state, extending `binding`.
    * Facts are visited newest first. The lookup works on a snapshot: later changes to the state do
    * not affect an iterator that has already been returned. */
  def getBindings(predicateName: String, blueprint: Bindable, binding: Binding): Iterator[Binding] = {
    val container = getContainer(predicateName)
    val applied = blueprint.apply(binding)
    val known = knownPositions(applied)
    val profile = if (Statistics.profiling) Some(Statistics.predicateProfile(predicateName)) else None

    if (known == allPositions(applied.length)) {
      /** Every argument is known: the atom is either in the state or not; no unification is needed. */
      val holds = container.contains(applied)
      profile.foreach { p => p(0) += 1; if (holds) { p(1) += 1; p(2) += 1 } }
      if (holds) Iterator.single(binding) else Iterator.empty
    } else {
      val candidates = container.candidates(applied.length, known, ArgumentsContainer.valuesAt(applied, known))
      profile.foreach { p => p(0) += 1; p(1) += candidates.size }
      candidates.valuesIterator.flatMap { atom =>
        val result = blueprint.unify(atom, binding)
        if (result.isDefined) profile.foreach(p => p(2) += 1)
        result
      }
    }
  }

  def evaluate(functionName: String, arguments: List[Term], binding: Binding): problem.Number = {
    val applied = Bindable(arguments).apply(binding)
    val known = knownPositions(applied)
    val candidates = getContainer(functionName).candidates(arguments.length + 1, known, ArgumentsContainer.valuesAt(applied, known))
    candidates.headOption match {
      case None => throw new RuntimeException("The function cannot associate a value for the given parameters." + (functionName, arguments, binding))
      case Some((_, atom)) => atom.last.asInstanceOf[problem.Number]
    }
  }

  /** The positions of the arguments that are not variables, as a bit mask (bit i for position i). A loop
    * instead of collections, because it runs for every fact lookup. */
  private def knownPositions(arguments: List[Term]): Int = {
    var m = 0
    var i = 0
    var rest = arguments
    while (rest.nonEmpty) {
      if (!rest.head.isInstanceOf[Var]) m |= 1 << i
      i += 1
      rest = rest.tail
    }
    m
  }

  private def allPositions(arity: Int): Int = (1 << arity) - 1
}

/** The atoms of one predicate (or numeric function, whose last argument is the value), indexed for lookups.
  *
  * Each atom gets an insertion number when it is added; an atom that is removed and added again gets a
  * new number. `members` maps every atom to its number, per arity; it answers membership and is the
  * only structure that every change updates.
  *
  * A lookup binds some positions of the atom (possibly none). For each combination of bound positions
  * that is actually looked up, an index groups the atoms by their values at those positions, each group
  * ordered by insertion number, newest first. Such an index is built on first use and kept up to date
  * from then on, so changes to the state only pay for the indexes the search uses. All indices are
  * immutable values: a lookup iterates a snapshot, and cloning the container only copies references.
  */
class ArgumentsContainer private (
    private var members: HashMap[Int, HashMap[List[Any], Long]],
    private var indexes: HashMap[Int, HashMap[Int, HashMap[List[Any], TreeMap[Long, List[Any]]]]],
    private var next: Long) {

  private type Facts = TreeMap[Long, List[Any]]
  private type Index = HashMap[List[Any], Facts]
  private def noFacts: Facts = TreeMap.empty[Long, List[Any]]

  /** Return the number of atoms contained. */
  def size: Int = members.valuesIterator.map(_.size).sum

  /** Return an independent copy; the indices are immutable, so only references are copied. */
  override def clone: ArgumentsContainer = new ArgumentsContainer(members, indexes, next)

  /** Whether the atom is in the container. */
  def contains(arguments: List[Any]): Boolean =
    members.get(arguments.length).exists(_.contains(arguments))

  /** The atoms of the given arity whose values at the positions in mask `m` are `values`, newest first. */
  def candidates(arity: Int, m: Int, values: List[Any]): Facts = {
    val index = indexes.get(arity).flatMap(_.get(m)).getOrElse(buildIndex(arity, m))
    index.getOrElse(values, noFacts)
  }

  /** Add an atom. The container is a set: adding an atom that is already present changes nothing.
    * Returns whether the atom was added. */
  def addAtom(arguments: List[Any]): Boolean =
    if (contains(arguments)) false
    else {
      val arity = arguments.length
      val number = next; next += 1
      members = members.updated(arity, members.getOrElse(arity, HashMap.empty[List[Any], Long]).updated(arguments, number))
      indexes.get(arity).foreach { byMask =>
        indexes = indexes.updated(arity, byMask.map { case (m, index) =>
          val values = ArgumentsContainer.valuesAt(arguments, m)
          m -> index.updated(values, index.getOrElse(values, noFacts).updated(-number, arguments))
        })
      }
      true
    }

  /** Remove exactly this atom. Returns whether it was present. */
  def removeAtom(arguments: List[Any]): Boolean = {
    val arity = arguments.length
    members.get(arity).flatMap(_.get(arguments)) match {
      case None => false
      case Some(number) =>
        members = members.updated(arity, members(arity).removed(arguments))
        indexes.get(arity).foreach { byMask =>
          indexes = indexes.updated(arity, byMask.map { case (m, index) =>
            val values = ArgumentsContainer.valuesAt(arguments, m)
            val rest = index.getOrElse(values, noFacts).removed(-number)
            m -> (if (rest.isEmpty) index.removed(values) else index.updated(values, rest))
          })
        }
        true
    }
  }

  def +=(arguments: List[Any]): ArgumentsContainer = { addAtom(arguments); this }

  def -=(arguments: List[Any]): ArgumentsContainer = { removeAtom(arguments); this }

  /** Replace the value of a function. `arguments` is the stored atom, whose last argument is the
    * current value; it is replaced by the same atom with `value` as its last argument. */
  def update(arguments: List[Any], value: Any): ArgumentsContainer = {
    removeAtom(arguments)
    addAtom(arguments.dropRight(1) :+ value)
    this
  }


  /** Group the atoms of an arity by their values at the positions in `m`, and keep the index up to date from now on. */
  private def buildIndex(arity: Int, m: Int): Index = {
    var index = HashMap.empty[List[Any], Facts]
    for ((atom, number) <- members.getOrElse(arity, HashMap.empty[List[Any], Long])) {
      val values = ArgumentsContainer.valuesAt(atom, m)
      index = index.updated(values, index.getOrElse(values, noFacts).updated(-number, atom))
    }
    indexes = indexes.updated(arity, indexes.getOrElse(arity, HashMap.empty[Int, Index]).updated(m, index))
    index
  }

  def mkString: String = members.toString
}

object ArgumentsContainer {
  def apply(): ArgumentsContainer = new ArgumentsContainer(HashMap.empty, HashMap.empty, 0L)

  /** The arguments at the positions in mask `m`, in order. A loop instead of collections, because it runs
    * for every lookup and every change of an indexed predicate. */
  def valuesAt(arguments: List[Any], m: Int): List[Any] =
    if (m == 0) Nil
    else {
      val values = scala.collection.mutable.ListBuffer[Any]()
      var i = 0
      var rest = arguments
      while (rest.nonEmpty) {
        if ((m & (1 << i)) != 0) values += rest.head
        i += 1
        rest = rest.tail
      }
      values.toList
    }
}
