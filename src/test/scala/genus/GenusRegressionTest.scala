// Copyright (©) 2026 EPITA Research and Development Laboratory
//
// Permission is hereby granted, free of charge, to any person obtaining
// a copy of this software and associated documentation
// files (the "Software"), to deal in the Software without restriction,
// including without limitation the rights to use, copy, modify, merge,
// publish, distribute, sublicense, and/or sell copies of the Software,
// and to permit persons to whom the Software is furnished to do so,
// subject to the following conditions:
//
// The above copyright notice and this permission notice shall be
// included in all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
// EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
// MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
// NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE
// LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION
// OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION
// WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

// Regression cases which were discovered in one implementation, translated to this one.  Each is named after
// its origin, py..., scala..., or clj..., and names the original test, so that the two can be compared:
//   python-rte   pyrte/tests/genus_tests.py
//   scala-rte    src/test/scala/genus/{GenusCanonicalize,GenusDisjoint,GenusSubtypep}.scala
//   clojure-rte  test/genus_{disjoint,subtype}_test.clj
// A case which this implementation already had under its own name is not repeated here.

package genus

import adjuvant.AdjFunSuite
import genus.NormalForm._

object RegressionTypes {
  trait TestA
  class Test1 extends TestA
  trait TestB
  class Test2 extends TestA with TestB
}

class GenusRegressionTest extends AdjFunSuite {

  import RegressionTypes._

  val int: SimpleTypeD = SAtomic(classOf[Integer])
  val double: SimpleTypeD = SAtomic(classOf[java.lang.Double])
  val testA: SimpleTypeD = SAtomic(classOf[TestA])
  val test1: SimpleTypeD = SAtomic(classOf[Test1])
  val testB: SimpleTypeD = SAtomic(classOf[TestB])
  val test2: SimpleTypeD = SAtomic(classOf[Test2])
  val even: SimpleTypeD = SSatisfies((a: Any) => a match {case i: Int => i % 2 == 0; case _ => false}, "even")
  val odd: SimpleTypeD = SSatisfies((a: Any) => a match {case i: Int => i % 2 == 1; case _ => false}, "odd")

  test("py385") { // test_discovered_case_385
    val td = SAnd(SEmpty, even)
    assert(SAnd(STop, td).canonicalize(Some(Dnf)) == SEmpty)
    assert(!STop.disjoint(td).contains(false))
  }

  test("py375") { // test_discovered_case_375, 375b, 375c, 375d
    val td1 = SAnd(SNot(testB), SNot(int), SOr(test1, even))
    val td2 = SAnd(SNot(SAnd(SNot(testB), SOr(test1, even))), SNot(int))
    for {(name, form) <- List[(String, SimpleTypeD => SimpleTypeD)](
      ("as written", t => t), ("plain", t => t.canonicalize()),
      ("dnf", t => t.canonicalize(Some(Dnf))), ("cnf", t => t.canonicalize(Some(Cnf))))} {
      val (a, b) = (form(td1), form(td2))
      assert(SAnd(a, b).canonicalize(Some(Dnf)) == SEmpty, name)
      assert(!a.disjoint(b).contains(false), name)
    }
  }

  test("py297") { // test_discovered_case_297
    for (td <- List(SAnd(SNot(SAnd(even, SOr(testB, int))), SNot(testB)),
                    SAnd(SNot(testB), SNot(SOr(SAnd(testB, even), SAnd(int, even)))),
                    SAnd(SNot(testB), SNot(SOr(SAnd(testA, testB), SAnd(testB, even), SAnd(int, even))))))
      assert(!td.inhabited.contains(false), td)
  }

  test("py240") { // test_discovered_case_240
    val td1 = SAnd(test2, testA)
    val td2 = SAnd(int, double)
    val td3 = SAnd(SNot(td1), SNot(td2))
    val td4 = SOr(td1, td2)
    assert(td2.inhabited.contains(false))
    assert(!td3.subtypep(td4).contains(true))
    assert(!td4.subtypep(td3).contains(true))
    assert(!SNot(td4).subtypep(td3).contains(false))
  }

  test("py445") { // test_discovered_case_445
    val td1 = SAnd(SOr(SEql(0), test2), SAnd(testA, odd))
    val td2 = SOr(SOr(test1, int), SAnd(SEql(3.14), SEql("")))
    assert(!SOr(SNot(td1), SNot(td2)).subtypep(SNot(SAnd(td1, td2))).contains(false))
  }

  test("py463") { // test_discovered_case_463
    val td1 = SAnd(SOr(int, test2), testA)
    val td2 = SOr(test1, int)
    val both = SAnd(td1, td2)
    assert(td1.disjoint(td2).contains(true))
    assert(both.subtypep(SNot(td1)).contains(true))
    assert(both.subtypep(SNot(td2)).contains(true))
    assert(both.subtypep(SOr(SNot(td1), SNot(td2))).contains(true))
    assert(!SOr(SNot(td1), SNot(td2)).inhabited.contains(false))
    assert(!SNot(both).inhabited.contains(false))
    assert(both.subtypep(td1).contains(true))
    assert(td1.subtypep(SNot(both)).contains(true))
    assert(!SNot(td1).subtypep(SNot(both)).contains(false))
    assert(!SNot(td2).subtypep(SNot(both)).contains(false))
    assert(!SOr(SNot(td1), SNot(td2)).subtypep(SNot(both)).contains(false))
  }

  test("py_unknown") { // test_discovered_cases
    val f = SSatisfies((_: Any) => false, "f")
    // Python expects "don't know" throughout.  This implementation also tries predicates on sample values, so it may
    // answer, but only correctly: f accepts nothing.
    for ((a, b, truth) <- List((int, f, true), (int, SNot(f), false), (SNot(int), f, true),
                               (SNot(int), SNot(f), false)))
      assert(a.disjoint(b).forall(_ == truth), s"disjoint($a, $b)")
    for ((a, b, truth) <- List((SNot(int), SNot(f), true), (int, f, false), (int, SNot(f), true),
                               (SNot(int), f, false)))
      assert(a.subtypep(b).forall(_ == truth), s"subtypep($a, $b)")
  }

  test("py_cases2") { // test_discovered_cases2
    assert(SAnd(SEql(3.14), SMember("a", "b", "c")).canonicalize() == SEmpty)
    assert(SOr(SEql("a"), int).canonicalize() != int)
  }

  test("py_cases3") { // test_discovered_cases3
    assert(SNot(test1).subtypep(int).contains(false))
    assert(int.subtypep(test1).contains(false))
    assert(test1.subtypep(int).contains(false))
    assert(int.subtypep(SNot(test1)).contains(true))
    assert(test1.subtypep(SNot(int)).contains(true))
    assert(SNot(int).subtypep(test1).contains(false))
    assert(SAnd(int, SNot(test1)).canonicalize() == int)
    assert(SOr(int, SNot(test1)).canonicalize() == SNot(test1))
  }

  test("py_cases4") { // test_discovered_cases4, test_discovered_cases_867
    assert(SNot(SEmpty).canonicalize() == STop)
    assert(double.disjoint(SEmpty).contains(true))
    assert(double.inhabited.contains(true))
    assert(SNot(SEmpty).inhabited.contains(true))
    assert(double.subtypep(SEmpty).contains(false))
    assert(!double.disjoint(SNot(SEmpty)).contains(true))
    assert(SAnd(double, SNot(SEmpty)).canonicalize() == double)
    assert(double.subtypep(SNot(SEmpty)).contains(true))
    assert(SNot(test1).subtypep(test1).contains(false))
  }

  test("py1018") { // test_discovered_case_1018
    assert(SOr(test2, odd).subtypep(SOr(odd, test2)).contains(true))
  }

  test("py134") { // test_discovered_case_134
    val string = SAtomic(classOf[String])
    val td = SAnd(SNot(SMember(1, 2, 3)), SNot(string))
    assert(SNot(SMember(1, 2, 3)).disjoint(SNot(string)).contains(false))
    assert(td.inhabited.contains(true))
    assert(td.disjoint(STop).contains(false))
  }

  test("clj132") { // t-discovered-case-disjoint-132
    val td = SAnd(SNot(double), SOr(test1, even))
    assert(td.subtypep(SNot(double)).contains(true))
    assert(int.disjoint(double).contains(true))
    assert(int.disjoint(test1).contains(true))
    assert(!td.disjoint(int).contains(true)) // 2 belongs to both
  }

  test("clj134") { // t-discovered-case-disjoint-134
    SAtomic.withOpenWorldView {
      val number = SAtomic(classOf[java.lang.Number])
      val chars = SAtomic(classOf[java.lang.CharSequence])
      assert(number.disjoint(chars).contains(false))
      assert(!SAnd(number).disjoint(chars).contains(true))
    }
  }

  test("clj290") { // t-disjoint-discovered-case-290
    SAtomic.withOpenWorldView {
      val chars = SAtomic(classOf[java.lang.CharSequence])
      val td = SAnd(SNot(SAtomic(classOf[java.math.BigDecimal])), SNot(SAtomic(classOf[java.math.BigInteger])),
                    SNot(SAtomic(classOf[java.lang.Double])), chars, SAtomic(classOf[java.lang.Number]))
      assert(td.inhabited.contains(true))
      assert(td.disjoint(chars).contains(false))
    }
  }

  test("clj291") { // t-disjoint-discovered-case-291
    val notComparable = SNot(SAtomic(classOf[java.lang.Comparable[?]]))
    val big = SAtomic(classOf[java.math.BigDecimal])
    assert(notComparable.disjoint(big).contains(true))
    assert(SAnd(notComparable, big).inhabited.contains(false))
  }

  test("clj_member") { // t-discovered-cases
    val x = SNot(SMember("a", "b"))
    assert(!x.subtypep(SOr(SEql(List()), x)).contains(false))
  }
}
