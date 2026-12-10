package genus

import adjuvant.AdjFunSuite

// Two interfaces with one implementation each, and no class implementing both.
trait LeftOnly
trait RightOnly
class LeftImpl extends LeftOnly
class RightImpl extends RightOnly

// Control: two interfaces which one class does implement.
trait SharedLeft
trait SharedRight
class SharedImpl extends SharedLeft with SharedRight

// Three interfaces which overlap pairwise, although no class implements all three.
trait TripleA
trait TripleB
trait TripleC
class TripleAB extends TripleA with TripleB
class TripleBC extends TripleB with TripleC
class TripleAC extends TripleA with TripleC

// TODO testing scheme for disjoint and inhabited, to be run in both world views.
//  1. Fixed cases: (a) two unrelated interfaces; (b) two interfaces with a common class; (c) two JDK interfaces
//     with a common JDK class; (d) three interfaces which overlap pairwise but have no common class;
//     (e) a class intersected with interfaces and negated types; (f) an intersection with a pair for which
//     disjoint answers None, which must not be reported as empty without proof.
//  2. Soundness oracle on random intersections: if some sample value passes typep for every operand, then
//     inhabited must not be Some(false), and no pair of operands may have disjoint = Some(true).
//  3. Witness oracle, closed world view: if inhabited is Some(true) for an intersection of classes, interfaces,
//     and their negations, then the fixtures must contain a class which witnesses the answer.  Use a closed
//     set of fixture traits and classes, so that the expected answer is computed independently by brute force.
//  4. Symmetry and consistency: a.disjoint(b) == b.disjoint(a); and SAnd(a, b).inhabited must not contradict
//     a.disjoint(b).
//  5. After the fix, replace `ignore` below by `test`, and expect GenusDisjoint "discovered case 135", which
//     runs in the open world view, to keep passing.
class GenusInterfaceDisjointTest extends AdjFunSuite {

  private def report(world: String, a: SimpleTypeD, b: SimpleTypeD): Unit =
    println(s"$world $a / $b: disjoint=${a.disjoint(b)}" +
              s" and.inhabited=${SAnd(a, b).inhabited}" +
              s" and.canonical=${SAnd(a, b).canonicalize()}" +
              s" a<b=${a.subtypep(b)}")

  test("premises: both are interfaces, and each is implemented") {
    assert(SAtomic.isInterface(classOf[LeftOnly]))
    assert(SAtomic.isInterface(classOf[RightOnly]))
    SAtomic.withClosedWorldView {
      assert(SAtomic.existsInstantiatableSubclass(classOf[LeftOnly]))
      assert(SAtomic.existsInstantiatableSubclass(classOf[RightOnly]))
      assert(!SAtomic.existsCommonInstantiatableSubclass(classOf[LeftOnly], classOf[RightOnly]))
      assert(SAtomic.existsCommonInstantiatableSubclass(classOf[SharedLeft], classOf[SharedRight]))
    }
  }

  // closed world: only the classes which exist now, so no value belongs to both interfaces.
  // IGNORED, a known defect deferred to the audit of the genus layer: SAtomic.disjointDown
  // answers Some(false), and SAnd.inhabitedDown certifies the empty intersection as inhabited.
  ignore("closed world: unrelated interfaces are not claimed to overlap") {
    SAtomic.withClosedWorldView {
      val a = SAtomic(classOf[LeftOnly])
      val b = SAtomic(classOf[RightOnly])
      report("closed", a, b)
      assert(!a.disjoint(b).contains(false), "disjoint answered: provably overlapping")
      assert(!SAnd(a, b).inhabited.contains(true), "the empty intersection is certified inhabited")
    }
  }

  // open world: a class implementing both may be defined later, so disjointness cannot be proven
  test("open world: unrelated interfaces are not claimed to be disjoint") {
    SAtomic.withOpenWorldView {
      val a = SAtomic(classOf[LeftOnly])
      val b = SAtomic(classOf[RightOnly])
      report("open", a, b)
      assert(!a.disjoint(b).contains(true))
    }
  }

  test("closed world control: interfaces with a common class are not claimed disjoint") {
    SAtomic.withClosedWorldView {
      val a = SAtomic(classOf[SharedLeft])
      val b = SAtomic(classOf[SharedRight])
      report("closed", a, b)
      assert(!a.disjoint(b).contains(true))
    }
  }

  // IGNORED, a known defect (case (d) of the testing scheme above): SAnd.inhabitedDown certifies the empty
  // intersection of three interfaces as inhabited.
  ignore("closed world: pairwise overlap does not prove a three-way intersection inhabited") {
    SAtomic.withClosedWorldView {
      val abc = SAnd(SAtomic(classOf[TripleA]), SAtomic(classOf[TripleB]), SAtomic(classOf[TripleC]))
      assert(!abc.inhabited.contains(true), "the empty intersection is certified inhabited")
    }
  }

  // java.lang.String implements both CharSequence and Comparable
  test("closed world: JDK interfaces with a common class are not claimed disjoint") {
    SAtomic.withClosedWorldView {
      val a = SAtomic(classOf[java.lang.CharSequence])
      val b = SAtomic(classOf[java.lang.Comparable[?]])
      assert(a.typep("x") && b.typep("x"))
      report("closed", a, b)
      assert(!a.disjoint(b).contains(true), "disjoint answered, although a String belongs to both")
    }
  }
}
