package genus

import adjuvant.AdjFunSuite
import genus.RandomType.{interestingValues, randomType}

class GenusProverTest extends AdjFunSuite {

  // disjoint, subtypep, and inhabited all ask about emptiness, so two determinate answers must agree:
  //   a and b are disjoint   iff  (and a b) is not inhabited
  //   a is a subtype of b    iff  (and a (not b)) is not inhabited
  test("predicates are consistent") {
    val failures = for {depth <- 0 to 3
                        _ <- 1 to num_random_tests / 2
                        a = randomType(depth)
                        b = randomType(depth)
                        (name, answer, witness) <- List(("disjoint", a.disjoint(b), SAnd(a, b)),
                                                        ("subtypep", a.subtypep(b), SAnd(a, SNot(b))))
                        inhabited = witness.inhabited
                        if answer.isDefined && answer == inhabited}
    yield s"a=$a b=$b a.$name(b)=$answer but $witness.inhabited=$inhabited"
    assert(failures.isEmpty, s"${failures.size} contradictions, shortest: ${failures.minByOption(_.length)}")
  }

  // Regression test: java.io.Serializable and Throwable were once declared empty.  The rule is that of
  // "predicates are consistent", on every pair of types which the random generator lacks.
  test("predicates are consistent on awkward types") {
    val string = SAtomic(classOf[String])
    val int = SAtomic(classOf[Integer])
    val never = SSatisfies((_: Any) => false, "never")
    val pool: List[SimpleTypeD] = List(
      STop, SEmpty, SOr(SEmpty, SEmpty), SAnd(int, SNot(int)), SAnd(string, int), string, int,
      SAtomic(classOf[Number]), SAtomic(classOf[Object]), SNot(SAtomic(classOf[Object])),
      SAtomic(classOf[java.lang.Comparable[?]]), SAtomic(classOf[java.io.Serializable]), SAtomic(classOf[Throwable]),
      SAtomic(classOf[java.lang.Boolean]), SMember(1, 2), SEql("a"), SNot(SMember(1, 2)), never, SNot(never))
    val failures = for {a <- pool
                        b <- pool
                        (name, answer, witness) <- List(("disjoint", a.disjoint(b), SAnd(a, b)),
                                                        ("subtypep", a.subtypep(b), SAnd(a, SNot(b))))
                        inhabited = witness.inhabited
                        if answer.isDefined && answer == inhabited}
    yield s"a=$a b=$b a.$name(b)=$answer but $witness.inhabited=$inhabited"
    assert(failures.isEmpty, s"${failures.size} contradictions, shortest: ${failures.minByOption(_.length)}")
  }

  test("supertypes of the class which represents Nothing are inhabited") {
    assert(SAtomic(classOf[java.io.Serializable]).inhabited.contains(true))
    assert(SAtomic(classOf[Throwable]).inhabited.contains(true))
    assert(SAtomic(classOf[Nothing]).inhabited.contains(false))
  }

  // If A is a subtype of M, and B is a subtype of (not M), then A and B are disjoint.  A and B are built so that
  // such an M exists by construction.  "Don't know" is allowed; a claim of overlap is not.
  // The proofs need Boolean reasoning and at most one class link, so a pass says little about harder facts.
  test("separated types are disjoint") {
    val string = SAtomic(classOf[String])
    val int = SAtomic(classOf[Integer])
    val awkward: Vector[SimpleTypeD] = Vector(
      STop, SEmpty, SAnd(string, int), string, int, SAtomic(classOf[Number]), SAtomic(classOf[Object]),
      SAtomic(classOf[java.lang.Comparable[?]]), SAtomic(classOf[java.io.Serializable]), SAtomic(classOf[Throwable]),
      SAtomic(classOf[java.lang.Boolean]), SMember(1, 2), SEql("a"), SSatisfies((_: Any) => false, "never"))

    // Links (m, n) with m a subtype of n, according to the host language rather than to genus.  With them the two
    // sides name different types, so a proof cannot be found by matching terms.
    val classes: List[(Class[?], Class[?])] = List(
      (classOf[Integer], classOf[Number]), (classOf[java.lang.Long], classOf[Number]),
      (classOf[Number], classOf[java.io.Serializable]), (classOf[String], classOf[CharSequence]),
      (classOf[String], classOf[java.lang.Comparable[?]]), (classOf[java.lang.Boolean], classOf[java.io.Serializable]),
      (classOf[RuntimeException], classOf[Exception]), (classOf[Exception], classOf[Throwable]),
      (classOf[Throwable], classOf[java.io.Serializable]))
    for ((sub, sup) <- classes) assert(sup.isAssignableFrom(sub), s"$sub $sup")
    var links: List[(SimpleTypeD, SimpleTypeD)] =
      classes.map { case (sub, sup) => (SAtomic(sub), SAtomic(sup)) } ++ List((SMember(1, 2), int), (SEql("a"), string))
    for (_ <- 1 to 3) // chains of links: a subtype of b and b of c gives a subtype of c
      links = (links ++ (for {(a, b) <- links; (c, d) <- links if b == c} yield (a, d))).distinct

    val random = new scala.util.Random

    def choose[T](xs: Seq[T]): T = xs(random.nextInt(xs.size))

    def part(): SimpleTypeD =
      if (random.nextInt(10) < 3) choose(awkward) else randomType(random.nextInt(3))

    // same M on both sides
    def separated(): (SimpleTypeD, SimpleTypeD) = {
      val m = part()
      val p = part()
      val q = part()
      val x = part()
      val y = part()
      val z = part()
      choose(List[(SimpleTypeD, SimpleTypeD)](
        (SAnd(m, x), SAnd(SNot(m), y)),
        (p, SAnd(SNot(SOr(p, x)), y)), // M = (or p x)
        (SAnd(m, x), SNot(SOr(m, y))),
        (SOr(SAnd(m, x), SAnd(m, z)), SAnd(SNot(m), y)),
        (SOr(p, q), SAnd(z, SNot(p), SNot(q))))) // M = (or p q)
    }

    // A lies within m, B outside n, where m is a subtype of n
    def chained(): (SimpleTypeD, SimpleTypeD) = {
      val (m, n) = choose(links)
      val x = part()
      val y = part()
      val z = part()
      (choose(List[SimpleTypeD](m, SAnd(m, x), SOr(SAnd(m, x), SAnd(m, z)))),
        choose(List[SimpleTypeD](SNot(n), SAnd(SNot(n), y))))
    }

    val forms: List[(String, SimpleTypeD => SimpleTypeD)] = List(
      ("as built", t => t),
      ("canonical", t => t.canonicalize()),
      ("dnf", t => t.canonicalize(Some(NormalForm.Dnf))),
      ("cnf", t => t.canonicalize(Some(NormalForm.Cnf))))
    val failures = scala.collection.mutable.ListBuffer[String]()
    val wanted = num_random_tests / 2
    for ((family, draw) <- List(("separated", () => separated()), ("chained", () => chained()))) {
      var checked = 0
      var attempts = 0
      while (checked < wanted && attempts < 20 * num_random_tests) {
        attempts += 1
        val (a, b) = draw()
        // an empty type is trivially disjoint from every type
        if (!a.inhabited.contains(false) && !b.inhabited.contains(false)) {
          checked += 1
          val (formA, rewriteA) = choose(forms)
          val (formB, rewriteB) = choose(forms)
          val a1 = rewriteA(a)
          val b1 = rewriteB(b)
          val d12 = a1.disjoint(b1)
          val d21 = b1.disjoint(a1)
          val inhabited = SAnd(a1, b1).inhabited
          if (d12.contains(false) || d21.contains(false) || inhabited.contains(true))
            failures += s"$family a($formA)=$a1 b($formB)=$b1 disjoint=$d12 reversed=$d21 inhabited=$inhabited"
        }
      }
      assert(checked == wanted, s"too few non-empty pairs: $family")
    }
    assert(failures.isEmpty, s"${failures.size} failures, shortest: ${failures.minByOption(_.length)}")
  }

  // Rewriting a type does not change which values belong to it.  So membership of the sample values must not change,
  // and no determinate answer of subtypep, disjoint, or inhabited may become the opposite one.
  test("answers agree across forms") {
    val string = SAtomic(classOf[String])
    val int = SAtomic(classOf[Integer])
    val awkward: Vector[SimpleTypeD] = Vector(
      STop, SEmpty, SAnd(string, int), string, int, SAtomic(classOf[Number]), SAtomic(classOf[Object]),
      SAtomic(classOf[java.lang.Comparable[?]]), SAtomic(classOf[java.io.Serializable]), SAtomic(classOf[Throwable]),
      SAtomic(classOf[java.lang.Boolean]), SMember(1, 2), SEql("a"), SSatisfies((_: Any) => false, "never"))
    val random = new scala.util.Random

    def choose[T](xs: Seq[T]): T = xs(random.nextInt(xs.size))

    def part(): SimpleTypeD =
      if (random.nextInt(10) < 3) choose(awkward) else randomType(random.nextInt(3))

    def compound(): SimpleTypeD = random.nextInt(5) match {
      case 0 => part()
      case 1 => SAnd(part(), part())
      case 2 => SOr(part(), part())
      case 3 => SNot(part())
      case _ => SAnd(part(), SNot(part()))
    }

    val forms: List[(String, SimpleTypeD => SimpleTypeD)] = List(
      ("as built", t => t),
      ("canonical", t => t.canonicalize()),
      ("dnf", t => t.canonicalize(Some(NormalForm.Dnf))),
      ("cnf", t => t.canonicalize(Some(NormalForm.Cnf))))
    val questions: List[(String, (SimpleTypeD, SimpleTypeD) => Option[Boolean])] = List(
      ("subtypep(a, b)", (a, b) => a.subtypep(b)),
      ("subtypep(b, a)", (a, b) => b.subtypep(a)),
      ("disjoint(a, b)", (a, b) => a.disjoint(b)),
      ("inhabited(a)", (a, _) => a.inhabited))
    val worst = scala.collection.mutable.Map[String, String]()

    def report(claim: String, message: String): Unit =
      if (!worst.contains(claim) || message.length < worst(claim).length)
        worst(claim) = message

    for (_ <- 1 to num_random_tests) {
      val a = compound()
      val b = compound()
      val (formA, rewriteA) = choose(forms)
      val (formB, rewriteB) = choose(forms.tail)
      val a1 = rewriteA(a)
      val b1 = rewriteB(b)
      def context: String = s"a=$a b=$b rewritten($formA, $formB) a1=$a1 b1=$b1"
      for (v <- interestingValues if a.typep(v) != a1.typep(v) || b.typep(v) != b1.typep(v))
        report("membership", s"v=$v $context")
      for ((name, ask) <- questions) {
        val before = ask(a, b)
        val after = ask(a1, b1)
        if (before.isDefined && after.isDefined && before != after)
          report(name, s"$before became $after: $context")
      }
    }
    assert(worst.isEmpty, worst.map { case (k, m) => s"\n$k: $m" }.mkString)
  }

  // ported from t-prover-agrees-with-membership in clojure-rte: an answer true or false of disjoint, subtypep,
  // typeEquivalent, or inhabited is never contradicted by a value.  None is always allowed.
  test("prover agrees with membership") {
    for {depth <- 0 to 3
         _ <- 1 to num_random_tests / 10} {
      val t1 = randomType(depth)
      val t2 = randomType(depth)
      val disjoint = t1.disjoint(t2)
      val subtype = t1.subtypep(t2)
      val equivalent = t1.typeEquivalent(t2)
      val inhabited = t1.inhabited
      val t1Canonical = t1.canonicalize()
      val t2Canonical = t2.canonicalize()
      for (v <- interestingValues) {
        val in1 = t1.typep(v)
        val in2 = t2.typep(v)
        def context: String =
          s"\nvalue=$v (${v.getClass.getName}) in t1: $in1 in t2: $in2\nt1=$t1\nt2=$t2\n" +
            s"disjoint=$disjoint subtypep=$subtype typeEquivalent=$equivalent inhabited=$inhabited"

        assert(in1 == t1Canonical.typep(v), "canonicalization changed t1" + context)
        assert(in2 == t2Canonical.typep(v), "canonicalization changed t2" + context)
        if (disjoint.contains(true))
          assert(!(in1 && in2), "disjoint, but the value is in both" + context)
        if (subtype.contains(true))
          assert(!in1 || in2, "subtypep, but not a member of t2" + context)
        if (equivalent.contains(true))
          assert(in1 == in2, "equivalent, but memberships differ" + context)
        if (inhabited.contains(false))
          assert(!in1, "not inhabited, but has a member" + context)
      }
    }
  }
}
