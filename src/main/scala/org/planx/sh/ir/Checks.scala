package org.planx.sh.ir

/** Checks on the IR that do not depend on the input language. */
object Checks {

  /** The requirements SH supports, with the flags each one implies. */
  private val Implies: Map[String, Set[String]] = Map(
    ":strips" -> Set(),
    ":typing" -> Set(),
    ":negative-preconditions" -> Set(),
    ":disjunctive-preconditions" -> Set(),
    ":equality" -> Set(),
    ":universal-preconditions" -> Set(),
    ":existential-preconditions" -> Set(),
    ":quantified-preconditions" -> Set(":universal-preconditions", ":existential-preconditions"),
    ":conditional-effects" -> Set(),
    ":fluents" -> Set(":numeric-fluents"),
    ":numeric-fluents" -> Set(":fluents"),
    ":derived-predicates" -> Set(),
    ":adl" -> Set(":strips", ":typing", ":disjunctive-preconditions", ":equality", ":quantified-preconditions",
      ":universal-preconditions", ":existential-preconditions", ":conditional-effects"),
    // HDDL; the IPC files and the HDDL paper use different names for the same flags
    ":hierarchy" -> Set(":htn"),
    ":htn" -> Set(":hierarchy"),
    ":method-preconditions" -> Set(":htn-method-prec"),
    ":htn-method-prec" -> Set(":method-preconditions"))

  val Supported: Set[String] = Implies.keySet

  /** Throws for declared requirements that SH does not support. */
  def checkDeclared(names: List[String], pos: Pos): Unit = {
    val unsupported = names.filterNot(Supported.contains).distinct
    if (unsupported.nonEmpty)
      throw IrException(s"SH does not support the requirement${if (unsupported.size > 1) "s" else ""} " +
        unsupported.mkString(", "), pos)
  }

  private def closure(names: List[String]): Set[String] = names.toSet.flatMap((n: String) => Implies.getOrElse(n, Set()) + n)

  /** Warnings for features a domain uses without declaring the requirement for them. Each feature is
    * reported once, at its first use. */
  def undeclaredFeatures(d: Domain): List[String] = {
    val declared = closure(d.requirements)
    val used = scala.collection.mutable.LinkedHashMap[String, (String, Pos)]()
    def use(flag: String, feature: String, pos: Pos): Unit = if (!used.contains(flag)) used(flag) = (feature, pos)

    def formula(f: Formula): Unit = f match {
      case Not(g) => use(":negative-preconditions", "a negated condition", f.pos); formula(g)
      case Or(gs) => use(":disjunctive-preconditions", "a disjunction", f.pos); gs.foreach(formula)
      case Imply(l, r) => use(":disjunctive-preconditions", "an implication", f.pos); formula(l); formula(r)
      case Equal(_, _) => use(":equality", "an equality", f.pos)
      case Compare(_, _, _) => use(":numeric-fluents", "a numeric comparison", f.pos)
      case Forall(vs, g) => use(":universal-preconditions", "a universally quantified condition", f.pos); vars(vs); formula(g)
      case Exists(vs, g) => use(":existential-preconditions", "an existentially quantified condition", f.pos); vars(vs); formula(g)
      case And(gs) => gs.foreach(formula)
      case Atom(_, _) | Top() =>
    }
    def vars(vs: List[TypedVar]): Unit = vs.find(_.typ.isDefined).foreach(v => use(":typing", "a typed variable", v.pos))
    def effect(e: Effect): Unit = e match {
      case ForallEffect(vs, es) => use(":conditional-effects", "a universally quantified effect", e.pos); vars(vs); es.foreach(effect)
      case When(c, es) => use(":conditional-effects", "a conditional effect", e.pos); formula(c); es.foreach(effect)
      case NumericEffect(_, _, _) => use(":numeric-fluents", "a numeric effect", e.pos)
      case _ =>
    }

    d.types.headOption.foreach(t => use(":typing", "types", t.pos))
    d.predicates.foreach(p => vars(p.params))
    d.functions.headOption.foreach(f => use(":numeric-fluents", "functions", f.pos))
    d.derived.headOption.foreach(x => use(":derived-predicates", "derived predicates", x.pos))
    d.derived.foreach(x => { vars(x.params); x.bodies.foreach(formula) })
    d.actions.foreach(a => { vars(a.params); formula(a.precondition); a.effects.foreach(effect) })
    d.tasks.foreach(t => { vars(t.params); t.methods.foreach(m => {
      if (d.language == HDDL && !m.precondition.isInstanceOf[Top])
        use(":method-preconditions", "a method precondition", m.precondition.pos)
      vars(m.vars); formula(m.precondition)
    }) })

    used.toList.filterNot(u => declared.contains(u._1)).map { case (flag, (feature, pos)) =>
      s"$pos: the domain uses $feature but does not declare the requirement $flag"
    }
  }

  /** Throws, with its position, at the first use of a predicate or task that the domain does not declare,
    * or that is declared with another number of arguments. Types count as unary predicates. A name may be
    * declared with several numbers of arguments; SH keeps them apart. */
  def undefinedSymbols(d: Domain): Unit = {
    def byName(pairs: List[(String, Int)]): Map[String, Set[Int]] = pairs.groupBy(_._1).map { case (n, ps) => n -> ps.map(_._2).toSet }
    val arity = byName(d.types.flatMap(t => (t.name :: t.supertypes).map(_ -> 1)) ++ List("object" -> 1) ++
      d.predicates.map(p => p.name -> p.params.size) ++ d.derived.map(x => x.name -> x.params.size))
    val functions = d.functions.map(_.name).toSet
    val tasks = byName(d.tasks.map(t => t.name -> t.params.size) ++ d.actions.map(a => a.name -> a.params.size))

    def atom(a: Atom, where: String): Unit =
      if (!functions.contains(a.pred)) arity.get(a.pred) match {
        case None => throw IrException(s"undefined predicate '${a.pred}' in $where", a.pos)
        case Some(ns) if !ns.contains(a.args.size) =>
          throw IrException(s"predicate '${a.pred}' is declared with ${ns.toList.sorted.mkString(" or ")} argument(s) but used with ${a.args.size} in $where", a.pos)
        case _ =>
      }
    def formula(f: Formula, where: String): Unit = f match {
      case a: Atom => atom(a, where)
      case Not(g) => formula(g, where)
      case And(gs) => gs.foreach(formula(_, where))
      case Or(gs) => gs.foreach(formula(_, where))
      case Imply(l, r) => formula(l, where); formula(r, where)
      case Forall(_, g) => formula(g, where)
      case Exists(_, g) => formula(g, where)
      case _ =>
    }
    def effect(e: Effect, where: String): Unit = e match {
      case Add(a) => atom(a, where)
      case Delete(a) => atom(a, where)
      case ForallEffect(_, es) => es.foreach(effect(_, where))
      case When(c, es) => formula(c, where); es.foreach(effect(_, where))
      case _ =>
    }
    def network(tn: TaskNetwork, where: String): Unit = tn match {
      case c @ TaskCall(n, args) => tasks.get(n) match {
        case None => throw IrException(s"undefined task '$n' in $where", c.pos)
        case Some(ks) if !ks.contains(args.size) =>
          throw IrException(s"task '$n' is declared with ${ks.toList.sorted.mkString(" or ")} parameter(s) but called with ${args.size} in $where", c.pos)
        case _ =>
      }
      case Ordered(items) => items.foreach(network(_, where))
      case Unordered(items) => items.foreach(network(_, where))
    }

    d.actions.foreach { a =>
      formula(a.precondition, s"the precondition of action '${a.name}'")
      a.effects.foreach(effect(_, s"the effect of action '${a.name}'"))
    }
    d.tasks.foreach(t => t.methods.foreach { m =>
      formula(m.precondition, s"the precondition of method '${m.name}' of task '${t.name}'")
      network(m.body, s"the subtasks of method '${m.name}' of task '${t.name}'")
    })
    d.derived.foreach(x => x.bodies.foreach(formula(_, s"derived predicate '${x.name}'")))
  }
}
