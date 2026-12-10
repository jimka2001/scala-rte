package genus

import adjuvant.AdjFunSuite
import genus.RandomType.{interestingValues, randomType}
import genus.Types.mdtd
import scala.collection.mutable

class GenusMdtdTest extends AdjFunSuite {

  // The four properties of mdtd, ported from the t-mdtd tests of clojure-rte.  For each property which fails,
  // the shortest example is kept.
  private def check(inputLists: Iterable[Seq[SimpleTypeD]]): Unit = {
    val worst = mutable.Map[String, String]()
    for (inputs <- inputLists) {
      def report(claim: String, detail: => String): Unit = {
        val message = s"tds=$inputs $detail"
        if (!worst.contains(claim) || message.length < worst(claim).length)
          worst(claim) = message
      }

      try {
        val pieces = mdtd(inputs.toSet).toList
        for {((tdI, _), i) <- pieces.zipWithIndex
             (tdJ, _) <- pieces.drop(i + 1)
             if tdI.disjoint(tdJ).contains(false)}
          report("pieces overlap", s"$tdI and $tdJ")
        for (v <- interestingValues) {
          val containing = pieces.filter(_._1.typep(v))
          if (containing.size != 1)
            report("value not in exactly one piece", s"v=$v pieces=${containing.map(_._1)}")
          for ((td, (factors, disjoints)) <- containing) {
            for (f <- factors if !f.typep(v)) report("value not in a factor", s"v=$v piece=$td factor=$f")
            for (d <- disjoints if d.typep(v)) report("value in a disjoint", s"v=$v piece=$td disjoint=$d")
          }
        }
      } catch {
        case e: Throwable => report("exception " + e.getClass.getSimpleName, String.valueOf(e.getMessage).take(200))
      }
    }
    assert(worst.isEmpty, worst.map { case (k, m) => s"\n$k: $m" }.mkString)
  }

  test("mdtd properties") {
    check(for {depth <- 0 to 2
               length <- 1 to 4
               _ <- 1 to num_random_tests / 10}
    yield Seq.fill(length)(randomType(depth)))
  }

  test("mdtd properties on awkward types") {
    val string = SAtomic(classOf[String])
    val int = SAtomic(classOf[Integer])
    val never = SSatisfies((_: Any) => false, "never")
    val pool: List[SimpleTypeD] = List(
      STop, SEmpty, SOr(SEmpty, SEmpty), SAnd(int, SNot(int)), SAnd(string, int), string, int,
      SAtomic(classOf[Number]), SAtomic(classOf[Object]), SNot(SAtomic(classOf[Object])),
      SAtomic(classOf[java.lang.Comparable[?]]), SAtomic(classOf[java.io.Serializable]), SAtomic(classOf[Throwable]),
      SAtomic(classOf[java.lang.Boolean]), SMember(1, 2), SEql("a"), SNot(SMember(1, 2)), never, SNot(never))
    check((pool.combinations(2) ++ pool.combinations(3)).toList)
  }
}
