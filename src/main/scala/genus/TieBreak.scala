package genus

/** An order of last resort for unequal objects which the comparison of type designators cannot otherwise separate,
  * such as two predicates with one printed name.  Each object is numbered the first time it is asked about, so the
  * order is consistent within one run of the program, but not from one run to the next.
  */
object TieBreak {
  private val numbers = new java.util.WeakHashMap[Any, java.lang.Long]()
  private var count = 0L

  private def number(x: Any): Long = {
    if (!numbers.containsKey(x)) {
      count += 1
      numbers.put(x, count)
    }
    numbers.get(x)
  }

  def less(a: Any, b: Any): Boolean = synchronized {
    number(a) < number(b)
  }
}
