package genus

import adjuvant.AdjFunSuite
import genus.RandomType.{interestingValues, randomType}

class GenusProverTest extends AdjFunSuite {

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
