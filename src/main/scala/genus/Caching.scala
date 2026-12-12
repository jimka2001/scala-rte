package genus

import scala.collection.mutable
import scala.util.DynamicVariable

/** A global switch to turn off the caching of answers about types, for testing: an answer which changes when caching
  * is off depended on what had been asked before.  Set the environment variable GENUS_CACHING=false, or use
  * Caching.disabled { ... }.
  */
object Caching {
  private val active = new DynamicVariable[Boolean](!sys.env.get("GENUS_CACHING").exists(_.equalsIgnoreCase("false")))

  def enabled: Boolean = active.value

  def disabled[T](body: => T): T = active.withValue(false)(body)

  // the answer remembered in the map for the key, if caching is on, otherwise the answer computed again
  def lookup[K, V](map: mutable.Map[K, V], key: K)(compute: => V): V =
    if (enabled) map.getOrElseUpdate(key, compute) else compute
}
