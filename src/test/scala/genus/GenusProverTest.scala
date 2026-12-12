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

  // Combinations sort their operands, so that two ways of writing a type become identical.  So the comparison must
  // be a strict total order, and the order of the operands must not show in the canonical forms.
  test("type ordering") {
    val never: Any => Boolean = _ => false
    val always: Any => Boolean = _ => true
    val basic: List[SimpleTypeD] = List(
      STop, SEmpty, SAtomic(classOf[Integer]), SAtomic(classOf[java.lang.Long]), SAtomic(classOf[String]),
      SAtomic(classOf[java.util.Date]), SAtomic(classOf[java.sql.Date]), SEql(1), SEql(1L), SEql(1.0), SEql(true),
      SEql('1'), SEql("1"), SMember(1, 2), SMember(1L, 2), SMember(1.0, 2), SSatisfies(never, "same"),
      SSatisfies(always, "same"))
    class Alike { // different values which print alike
      override def toString: String = "alike"
    }
    val alike1 = new Alike
    val alike2 = new Alike
    val tricky = basic ++ List(SNot(SEql(1)), SNot(SEql(1L)), SNot(SAtomic(classOf[java.util.Date])),
                               SNot(SAtomic(classOf[java.sql.Date])), SEql(alike1), SEql(alike2),
                               SMember(alike1, 2), SMember(alike2, 2))
    val random = new scala.util.Random
    val sample: Vector[SimpleTypeD] = (tricky ++ List.fill(40)(randomType(random.nextInt(4)))).toVector
    val values: Seq[Any] = interestingValues.toSeq ++
      Seq[Any](1, 1L, 1.0, true, '1', "1", 2, new java.util.Date(0), new java.sql.Date(0), alike1, alike2)
    val worst = scala.collection.mutable.Map[String, String]()

    def report(claim: String, message: String): Unit =
      if (!worst.contains(claim) || message.length < worst(claim).length)
        worst(claim) = message

    def less(a: SimpleTypeD, b: SimpleTypeD): Boolean = genus.Types.cmpTypeDesignators(a, b)

    for (a <- sample; b <- sample)
      if (a == b) {
        if (values.exists(v => a.typep(v) != b.typep(v)))
          report("equal types have the same members", s"$a == $b")
      } else {
        if (less(a, b) && less(b, a)) report("not ordered both ways", s"$a <> $b")
        if (!less(a, b) && !less(b, a)) report("different types are not tied", s"$a ~ $b")
        if (less(a, b))
          for (c <- sample if less(b, c) && !less(a, c))
            report("transitive", s"$a < $b < $c")
      }
    // found by shrinking a random failure: in DNF, one order merged the lists of values before (member false true)
    // was rewritten to Boolean, and the other order after
    val values1 = SOr(SMember(false, true), SEql("c"))
    val values2 = SOr(SEql("c"), SMember(false, true))
    assert(SAnd(SOr(STop), values1).canonicalize(Some(NormalForm.Dnf)) ==
             SAnd(values2, SOr(STop)).canonicalize(Some(NormalForm.Dnf)))
    val boolean = List[SimpleTypeD](SAtomic(classOf[java.lang.Boolean]), SMember(false, true), SEql(5))
    for (i <- 1 to num_random_tests) {
      val operands =
        if (i == 1) boolean else List.fill(2 + random.nextInt(3))(sample(random.nextInt(sample.size)))
      val shuffled = if (i == 1) boolean.reverse else random.shuffle(operands)
      for ((t1, t2) <- List((SAnd(operands *), SAnd(shuffled *)), (SOr(operands *), SOr(shuffled *)));
           (form, nf) <- List(("canonical", None), ("dnf", Some(NormalForm.Dnf)), ("cnf", Some(NormalForm.Cnf)))) {
        val c1 = t1.canonicalize(nf)
        val c2 = t2.canonicalize(nf)
        if (c1 != c2)
          report(s"shuffled operands, same $form form", s"$t1 gives $c1 but $t2 gives $c2")
      }
    }
    assert(worst.isEmpty, worst.map { case (k, m) => s"\n$k: $m" }.mkString)
  }

  // Boolean and (member false true) are the same set, however it is written.
  test("Boolean has two values") {
    val b = SAtomic(classOf[java.lang.Boolean])
    val tf = SMember(false, true)
    val listed = SMember(false, true, "c")
    val joined = SOr(b, SEql("c"))
    val notListed = SAnd(b, SNot(tf))
    assert(b.subtypep(tf).contains(true))
    assert(tf.subtypep(b).contains(true))
    assert(notListed.inhabited.contains(false))
    assert(b.disjoint(SNot(tf)).contains(true))
    assert(SNot(tf).disjoint(b).contains(true))
    assert(joined.subtypep(listed).contains(true))
    assert(listed.subtypep(joined).contains(true))
    assert(b.subtypep(SMember(false, true, 5)).contains(true))
    assert(!b.subtypep(SEql(true)).contains(true))
    for (nf <- List(None, Some(NormalForm.Dnf), Some(NormalForm.Cnf))) {
      assert(tf.canonicalize(nf) == b)
      assert(SOr(SEql(true), SEql(false)).canonicalize(nf) == b)
      assert(listed.canonicalize(nf) == joined.canonicalize(nf))
      assert(SAnd(b, SNot(SEql(true))).canonicalize(nf) == SEql(false))
      assert(notListed.canonicalize(nf) == SEmpty)
    }
    val numbers01 = SMember(0, 1)
    assert(numbers01.canonicalize() == numbers01)
    assert(!b.subtypep(numbers01).contains(true))
  }

  // Found by shrinking a random failure in pyrte: the inner and is empty, but in one order the CNF was distributed
  // before the operands were simplified.
  test("CNF does not depend on operand order") {
    val even: Any => Boolean = {
      case i: Integer => i % 2 == 0
      case _ => false
    }
    val e = SSatisfies(even, "even")
    val x = SEql(3.14)
    val i = SAtomic(classOf[Integer])
    val t1 = SOr(SAnd(e, SAnd(x, i)), e)
    val t2 = SOr(e, SAnd(SAnd(i, x), e))
    for (nf <- List(None, Some(NormalForm.Dnf), Some(NormalForm.Cnf))) {
      assert(t1.canonicalize(nf) == e, s"$nf")
      assert(t2.canonicalize(nf) == e, s"$nf")
    }
  }

  // Boolean has two values, so subtypep and inhabited can settle a question by asking about each of them
  test("finite type in subtypep and inhabited") {
    val boolean: SimpleTypeD = SAtomic(classOf[java.lang.Boolean])
    val t: SimpleTypeD = SEql(true)
    val f: SimpleTypeD = SEql(false)
    val onlyTrue: SimpleTypeD = SSatisfies((a: Any) => a == true, "onlyTrue")
    val onlyFalse: SimpleTypeD = SSatisfies((a: Any) => a == false, "onlyFalse")
    val both: SimpleTypeD = SMember(true, false)
    val cases: List[(Option[Boolean], Option[Boolean])] = List(
      (boolean.subtypep(SOr(t, f)), Some(true)), (boolean.subtypep(t), Some(false)),
      (SAnd(boolean, SNot(t)).subtypep(f), Some(true)), (SAnd(boolean, SNot(onlyTrue)).subtypep(f), Some(true)),
      (SAnd(boolean, onlyTrue).subtypep(t), Some(true)), (SAnd(boolean, onlyTrue).subtypep(f), Some(false)),
      (SAnd(boolean, SNot(both)).inhabited, Some(false)), (SAnd(boolean, SNot(t)).inhabited, Some(true)),
      (SAnd(boolean, SNot(onlyTrue)).inhabited, Some(true)), (SAnd(boolean, onlyTrue, onlyFalse).inhabited, Some(false)),
      (SAnd(boolean, SNot(onlyTrue), SNot(onlyFalse)).inhabited, Some(false)))
    assert(cases.map(_._1) == cases.map(_._2))
  }

  // (or (not A) B) is everything if A is within B, however (not A) is written and whatever else is in the or;
  // dually (and A (not B)) is empty
  test("complement of a subtype in any company") {
    val b: SimpleTypeD = SAtomic(classOf[java.lang.Byte])
    val i: SimpleTypeD = SAtomic(classOf[Integer])
    val comparable: SimpleTypeD = SAtomic(classOf[Comparable[?]])
    val number: SimpleTypeD = SAtomic(classOf[Number])
    val extras: List[SimpleTypeD] = List(SAtomic(classOf[String]), SEql(5), SMember("a", "b"))
    val inOr: List[SimpleTypeD] = List(SNot(SOr(b, i)), SAnd(SNot(b), SNot(i)))
    val inAnd: List[SimpleTypeD] = List(SNot(SAnd(number, comparable)), SOr(SNot(number), SNot(comparable)))
    val wanted: Map[String, (SimpleTypeD, SimpleTypeD)] = (
      inOr.zipWithIndex.flatMap { case (w, k) => List(
        s"or $k" -> (SOr(w, comparable), STop), s"or $k X Y Z" -> (SOr(w :: comparable :: extras *), STop),
        s"or $k X Y Z in front" -> (SOr(extras ++ List(comparable, w) *), STop)) } ++
      inAnd.zipWithIndex.flatMap { case (w, k) => List(
        s"and $k" -> (SAnd(w, i), SEmpty), s"and $k X Y Z" -> (SAnd(w :: i :: extras *), SEmpty),
        s"and $k X Y Z in front" -> (SAnd(extras ++ List(i, w) *), SEmpty)) }).toMap
    for (nf <- List(None, Some(NormalForm.Dnf), Some(NormalForm.Cnf)))
      assert(wanted.filter { case (_, (td, expected)) => td.canonicalize(nf) != expected }.keySet.isEmpty, s"$nf")
  }

  test("caching can be turned off") {
    var calls = 0
    SCombination.ruleOrder.withValue(rules => { calls += 1; rules }) {
      val td = SAnd(SAtomic(classOf[String]), SNot(SEql("a")))
      td.canonicalize()
      calls = 0
      td.canonicalize()
      assert(calls == 0 || !Caching.enabled, "the answer is remembered")
      calls = 0
      Caching.disabled(td.canonicalize())
      assert(calls > 0, "the answer is computed again")
    }
  }

  // The order of the rules may change the simplified form, but never which values belong to the type, and
  // simplification must end whatever the order.  Distribution stays last.
  test("rules in any order") {
    val p: SimpleTypeD = SSatisfies((a: Any) => a == true || a == "a" || a == 1.5, "p")
    val q: SimpleTypeD = SSatisfies((a: Any) => a == false || a == "b" || a == 2.5, "q")
    val leaves: Vector[SimpleTypeD] = Vector(
      STop, SEmpty, SAtomic(classOf[java.lang.Double]), SAtomic(classOf[String]), SAtomic(classOf[java.lang.Boolean]),
      SAtomic(classOf[Integer]), SAtomic(classOf[Object]), SEql(true), SEql(false), SEql(1.5), SEql("a"),
      SMember(1.5, 2.5), SMember("a", "b"), SMember(true, false), SMember(1.5, "a", true), p, q)
    val values: Seq[Any] = Seq(true, false, 0, 1, 1.5, 2.5, 3.5, "a", "b", "c", ())
    val seed = scala.util.Random.nextInt(1000000)
    val chooser = new scala.util.Random(seed)

    // a recipe, so that each order gets new objects and no result is remembered from another order
    def recipe(depth: Int): () => SimpleTypeD =
      (if (depth > 0) chooser.nextInt(5) else 0) match {
        case 0 =>
          val leaf = leaves(chooser.nextInt(leaves.size))
          () => leaf
        case 1 =>
          val operand = recipe(depth - 1)
          () => SNot(operand())
        case _ =>
          val operands = List.fill(2 + chooser.nextInt(2))(recipe(depth - 1))
          if (chooser.nextBoolean()) () => SAnd(operands.map(_()) *)
          else () => SOr(operands.map(_()) *)
      }

    var count = 0
    SCombination.ruleOrder.withValue(rules => { count = rules.size; rules }) {
      SAnd(p, q).canonicalize()
    }
    val orders = (0 until count - 1).toList :: List.fill(5)(chooser.shuffle((0 until count - 1).toList))
    var failures: Map[String, String] = Map()
    for {_ <- 1 to 150
         make = recipe(List(1, 2, 2, 3)(chooser.nextInt(4)))
         order <- orders
         nf <- List(None, Some(NormalForm.Dnf), Some(NormalForm.Cnf))} {
      var steps = 0
      val reorder: SCombination.Rules => SCombination.Rules = rules => {
        steps += 1
        if (steps > 20000) throw new IllegalStateException("simplification does not end")
        order.map(rules) :+ rules.last
      }
      val td = make()
      def fail(kind: String, message: String): Unit =
        if (!failures.contains(kind) || message.length < failures(kind).length)
          failures += kind -> message
      try {
        val result = SCombination.ruleOrder.withValue(reorder)(td.canonicalize(nf))
        values.find(v => td.typep(v) != result.typep(v))
          .foreach(v => fail("membership changed", s"v=$v $nf $td -> $result order=$order"))
      } catch {
        case e: Throwable => fail(e.getClass.getSimpleName, s"${e.getMessage} on $nf $td order=$order")
      }
    }
    assert(failures.isEmpty, s"seed=$seed $failures")
  }

  // Each rule of canonicalize, applied by itself, must not change which values belong to a type.  The other tests see
  // only the result of all rules together, where a rule may never receive some inputs.
  test("each simplification rule") {
    val awkward: Vector[SimpleTypeD] = Vector(
      STop, SEmpty, SAtomic(classOf[Integer]), SAtomic(classOf[String]), SAtomic(classOf[java.lang.Boolean]),
      SAtomic(classOf[Number]), SAtomic(classOf[Object]), SAtomic(classOf[java.io.Serializable]), SMember(1, 2),
      SMember(2, 3, "a"), SEql(1), SEql("a"), SEql(true), SMember(true, false))
    val values: Seq[Any] = interestingValues.toSeq ++ Seq[Any](1, 2, 3, "a", true, false, 1.0, 1L)
    val random = new scala.util.Random

    def choose[T](xs: Seq[T]): T = xs(random.nextInt(xs.size))

    def build(leaves: Seq[SimpleTypeD], depth: Int): SimpleTypeD =
      (if (depth > 0) random.nextInt(6) else 0) match {
        case 0 | 1 => choose(leaves)
        case 2 => SNot(build(leaves, depth - 1))
        case _ =>
          val operands = List.fill(2 + random.nextInt(2))(build(leaves, depth - 1))
          if (random.nextBoolean()) SAnd(operands *) else SOr(operands *)
      }

    val rules: List[(String, (SCombination, Option[NormalForm.NormalForm]) => SimpleTypeD)] = List(
      ("1", (c, _) => c.conversion1()), ("2", (c, _) => c.conversion2()), ("3", (c, _) => c.conversion3()),
      ("4", (c, _) => c.conversion4()), ("5", (c, _) => c.conversion5()), ("6", (c, _) => c.conversion6()),
      ("7", (c, nf) => c.conversion7(nf)), ("8", (c, _) => c.conversion8()), ("9", (c, _) => c.conversion9()),
      ("10", (c, _) => c.conversion10()), ("11", (c, _) => c.conversion11()), ("12", (c, _) => c.conversion12()),
      ("13", (c, _) => c.conversion13()), ("14", (c, _) => c.conversion14()), ("15", (c, _) => c.conversion15()),
      ("16", (c, _) => c.conversion16()), ("17", (c, _) => c.conversion17()), ("D1", (c, _) => c.conversionD1()),
      ("D3", (c, _) => c.conversionD3()), ("finite-type", (c, _) => c.conversionFiniteType()),
      ("1063", (c, _) => c.conversion1063()), ("98", (c, _) => c.conversion98()),
      ("99", (c, nf) => c.conversion99(nf)))
    val fired = scala.collection.mutable.Map(rules.map(_._1 -> 0) *)
    val failures = scala.collection.mutable.Map[String, String]()

    for (_ <- 1 to 2 * num_random_tests) {
      // few leaves per type, so that operands repeat, as many rules require
      val leaves: Vector[SimpleTypeD] =
        Vector.fill(2 + random.nextInt(3))(if (random.nextInt(10) < 6) choose(awkward) else randomType(1))
      val operands = List.fill(1 + random.nextInt(4))(build(leaves, 2))
      // two clauses differing only in one negation, as rules 9 and 17 require
      def clauses(): SimpleTypeD = {
        val List(a, b, c) = random.shuffle(awkward.toList).take(3)
        val rest = if (random.nextBoolean()) List(c) else Nil
        val more = if (random.nextBoolean()) List(build(leaves, 1)) else Nil
        val positive = a :: b :: rest
        val negative = a :: SNot(b) :: rest
        if (random.nextBoolean()) SAnd((SOr(positive *) :: SOr(negative *) :: more) *)
        else SOr((SAnd(positive *) :: SAnd(negative *) :: more) *)
      }
      val drawn =
        if (random.nextInt(20) == 0) // Boolean beside the negation of its values, which chance alone rarely produces
          SAnd(SAtomic(classOf[java.lang.Boolean]), SNot(choose(List(SEql(true), SEql(false), SMember(true, false)))),
               build(leaves, 1))
        else if (random.nextInt(10) == 0) clauses()
        else if (random.nextInt(20) == 0) { // two negated lists side by side, as rule 13 requires
          val List(first, second) =
            random.shuffle(List[SimpleTypeD](SMember(1, 2), SMember(2, 3, "a"), SEql(1), SEql("a"))).take(2)
          val operands = List(SNot(first), SNot(second), build(leaves, 1))
          if (random.nextBoolean()) SAnd(operands *) else SOr(operands *)
        }
        else if (random.nextBoolean()) SAnd(operands *)
        else SOr(operands *)
      drawn match {
        case td: SCombination =>
          val nf = Some(choose(List(NormalForm.Dnf, NormalForm.Cnf)))
          for ((name, rule) <- rules) {
            val message: Option[String] =
              try {
                val result = rule(td, nf)
                if (result == td)
                  None
                else {
                  // Many rules rebuild the type, which alone turns (and x) into x.  That is the work of rule 1, so
                  // another rule counts as applied only if it did something more.
                  if (name == "1" || result != td.conversion1())
                    fired(name) += 1
                  values.find(v => td.typep(v) != result.typep(v)).map(v => s"v=$v $td -> $result")
                }
              } catch {
                case e: Exception => Some(s"$e on $td")
              }
            for (m <- message if !failures.contains(name) || m.length < failures(name).length)
              failures(name) = m
          }
        case _ => ()
      }
    }
    assert(failures.isEmpty, failures.map { case (k, m) => s"\nrule $k: $m" }.mkString)
    val never = rules.map(_._1).filter(fired(_) == 0)
    assert(never.isEmpty, s"rules which never applied: $never of $fired")
  }

  // Boolean and (member false true) each contain the other; which of the two is written first must not matter
  test("equivalent operands in any order") {
    val boolean: SimpleTypeD = SAtomic(classOf[java.lang.Boolean])
    val both: SimpleTypeD = SMember(false, true)
    val always: SimpleTypeD = SSatisfies((_: Any) => true, "always")
    val and: List[SimpleTypeD] = List(boolean, SNot(SAtomic(classOf[java.sql.Date])),
                                      SOr(SAtomic(classOf[RandomType.Trait3X]), SEql(true)), both)
    val or: List[SimpleTypeD] = List(boolean, both, always, SAtomic(classOf[String]))
    for {(operands, combination) <- List((and, (tds: List[SimpleTypeD]) => SAnd(tds *)),
                                         (or, (tds: List[SimpleTypeD]) => SOr(tds *)))
         nf <- List(None, Some(NormalForm.Dnf), Some(NormalForm.Cnf))} {
      val forms = operands.permutations.map(p => combination(p).canonicalize(nf).toString).toSet
      assert(forms.size == 1, s"$nf: $forms")
    }
    assert(SAnd(and *).canonicalize() == SEql(true))
  }

  // the dual of (and Boolean (not (= true))) being (= false)
  test("Boolean within an or") {
    val notBoolean: SimpleTypeD = SNot(SAtomic(classOf[Boolean]))
    val text: SimpleTypeD = SAtomic(classOf[String])
    val pairs: List[(SimpleTypeD, SimpleTypeD)] = List(
      (SOr(notBoolean, SEql(true)), SNot(SEql(false))),
      (SOr(notBoolean, SEql(false)), SNot(SEql(true))),
      (SOr(notBoolean, SEql(true), text), SNot(SEql(false))),
      (SOr(notBoolean, SMember(false, true)), STop))
    for {(given_, expected) <- pairs
         nf <- List(None, Some(NormalForm.Dnf), Some(NormalForm.Cnf))}
      assert(given_.canonicalize(nf) == expected.canonicalize(nf), s"$nf: $given_")
  }

  // Boolean has two values, so the other operands of an and or an or can settle them, one by one
  test("finite type with other operands") {
    val boolean: SimpleTypeD = SAtomic(classOf[java.lang.Boolean])
    val t: SimpleTypeD = SEql(true)
    val f: SimpleTypeD = SEql(false)
    val p: SimpleTypeD = SSatisfies((a: Any) => a == true || a == 2, "p") // true of true, not of false
    val pairs: List[(SimpleTypeD, SimpleTypeD)] = List(
      (SOr(t, f, p), SOr(boolean, p)),
      (SAnd(SNot(t), SNot(f), SNot(p)), SAnd(SNot(boolean), SNot(p))),
      (SAnd(boolean, SNot(t), SNot(p)), f),
      (SAnd(boolean, SNot(p)), f),
      (SOr(SNot(boolean), t, p), SNot(f)),
      (SOr(SNot(boolean), p), SNot(f)),
      (SOr(boolean, p), SOr(f, p)),
      (SOr(boolean, t), boolean),
      (SAnd(SNot(boolean), SNot(t)), SNot(boolean)))
    for {(given_, expected) <- pairs
         nf <- List(None, Some(NormalForm.Dnf), Some(NormalForm.Cnf))}
      assert(given_.canonicalize(nf) == expected.canonicalize(nf), s"$nf: $given_")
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
