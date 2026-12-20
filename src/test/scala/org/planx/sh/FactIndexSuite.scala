package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.problem.{Constant, Term, Var}
import org.planx.sh.solving.{Bindable, Binding, State}

import scala.util.Random

/** Fact lookups: which facts are found, in which order, and that a lookup is a snapshot.
  * The order is newest first, and a fact that is removed and added again counts as new. */
class FactIndexSuite {
  private def c(s: String) = Constant(s)
  private def v(s: String) = Var(Symbol(s))

  /** The values bound to `vars` by each binding of a lookup, in the order of the lookup. */
  private def lookup(state: State, name: String, pattern: List[Term], vars: List[Var]): List[List[Term]] =
    state.getBindings(name, Bindable(pattern), Binding()).toList.map(b => vars.map(x => b(x)))

  @Test def verifyNewestFirstAndReaddedFactsCountAsNew(): Unit = {
    val s = new State
    for (x <- List("a", "b", "c")) s.add("p", Array(c(x)))
    assertEquals(List("c", "b", "a").map(x => List(c(x))), lookup(s, "p", List(v("x")), List(v("x"))))
    s.remove("p", Array(c("b"))); s.add("p", Array(c("b")))
    assertEquals(List("b", "c", "a").map(x => List(c(x))), lookup(s, "p", List(v("x")), List(v("x"))))
  }

  @Test def verifyLookupIsASnapshot(): Unit = {
    val s = new State
    for (x <- List("a", "b", "c")) s.add("p", Array(c(x)))
    val it = s.getBindings("p", Bindable(List(v("x"))), Binding())
    s.remove("p", Array(c("b"))); s.add("p", Array(c("d")))
    assertEquals(List("c", "b", "a").map(c), it.toList.map(_(v("x"))))
  }

  @Test def verifyGroundLookup(): Unit = {
    val s = new State
    s.add("q", Array(c("a"), c("1"))); s.add("q", Array(c("a"), c("2")))
    assertEquals(1, s.getBindings("q", Bindable(List(c("a"), c("2"))), Binding()).size)
    assertEquals(1, s.getBindings("q", Bindable(List(v("x"), v("y"))), Binding((v("x"), c("a")), (v("y"), c("1")))).size)
    assertEquals(0, s.getBindings("q", Bindable(List(c("b"), c("2"))), Binding()).size)
    s.remove("q", Array(c("a"), c("2")))
    assertEquals(0, s.getBindings("q", Bindable(List(c("a"), c("2"))), Binding()).size)
  }

  /** Random adds and removes on predicates of arity 1 to 3, checked after every step against a plain
    * newest-first list, for lookups with every combination of bound positions. */
  @Test def verifyAgainstReferenceLists(): Unit = {
    val rnd = new Random(20261220)
    val values = List("a", "b", "c", "d").map(c)
    for (arity <- 1 to 3) {
      val s = new State
      var reference: List[List[Term]] = Nil
      val vars = (0 until arity).map(i => v("x" + i)).toList
      for (step <- 1 to 400) {
        val atom = List.fill(arity)(values(rnd.nextInt(values.length)))
        if (rnd.nextInt(3) == 0) {
          s.remove("r", atom.toArray); reference = reference.filterNot(_ == atom)
        } else if (!reference.contains(atom)) {
          s.add("r", atom.toArray); reference = atom :: reference
        } else s.add("r", atom.toArray)
        for (mask <- 0 until (1 << arity)) {
          val probe = List.fill(arity)(values(rnd.nextInt(values.length)))
          val pattern = vars.indices.map(i => if ((mask & (1 << i)) != 0) probe(i) else vars(i)).toList
          val expected = reference.filter(a => a.indices.forall(i => (mask & (1 << i)) == 0 || a(i) == probe(i)))
          val free = vars.indices.filter(i => (mask & (1 << i)) == 0).map(vars).toList
          val found = lookup(s, "r", pattern, free)
          assertEquals(s"arity $arity step $step mask $mask", expected.map(a => free.map(x => a(vars.indexOf(x)))), found)
        }
        assertEquals(reference.length, s.size("r"))
      }
    }
  }
}
