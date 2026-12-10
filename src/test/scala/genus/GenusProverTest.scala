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
