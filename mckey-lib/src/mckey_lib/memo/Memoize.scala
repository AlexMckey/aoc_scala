package mckey_lib.memo

import scala.collection.mutable
import scala.collection.concurrent.TrieMap
import java.util.concurrent.atomic.AtomicLong

// ============================================================================
// 1. СТРУКТУРА ДАННЫХ И КЭШ-КОНТЕКСТЫ
// ============================================================================

case class CacheStats(size: Int, hits: Long, misses: Long):
  def hitRate: Double = if (hits + misses == 0) 0.0 else hits.toDouble / (hits + misses)
  override def toString: String =
    s"CacheStats(size=$size, hits=$hits, misses=$misses, hitRate=${String.format("%.2f", hitRate * 100)}%)"

/** Базовый интерфейс кэша для мемоизации */
trait Cache[K, V]:
  def get(key: K): Option[V]
  def put(key: K, value: V): Unit
  def getOrElseUpdate(key: K)(value: => V): V =
    get(key) match
      case Some(cached) => cached
      case None =>
        val res = value
        put(key, res)
        res
  def size: Int
  def clear(): Unit
  def stats: CacheStats

// Точки входа фабрик
object Cache:
  def empty[K, V]: Cache[K, V] = new StandardCache[K, V]
  def withStats[K, V]: Cache[K, V] = new StatsCache[K, V]
  def lru[K, V](maxSize: Int): Cache[K, V] = new LRUCache[K, V](maxSize)

// Реализация 1: Стандартный быстрый кэш
private class StandardCache[K, V] extends Cache[K, V]:
  private val map = TrieMap.empty[K, V]
  override def get(key: K): Option[V] = map.get(key)
  override def put(key: K, value: V): Unit = map.put(key, value)
  override def getOrElseUpdate(key: K)(value: => V): V = map.getOrElseUpdate(key, value)
  override def size: Int = map.size
  override def clear(): Unit = map.clear()
  override def stats: CacheStats = CacheStats(map.size, 0, 0)

// Реализация 2: Кэш со стабильным подсчетом попаданий и промахов
private class StatsCache[K, V] extends Cache[K, V]:
  private val map = TrieMap.empty[K, V]
  private val hits = AtomicLong(0L)
  private val misses = AtomicLong(0L)

  override def get(key: K): Option[V] = map.get(key) match
    case Some(v) => hits.incrementAndGet(); Some(v)
    case None    => misses.incrementAndGet(); None

  override def put(key: K, value: V): Unit = map.put(key, value)
  override def getOrElseUpdate(key: K)(value: => V): V =
    map.get(key) match
      case Some(v) =>
        hits.incrementAndGet()
        v
      case None =>
        misses.incrementAndGet()
        map.getOrElseUpdate(key, value)

  override def size: Int = map.size
  override def clear(): Unit =
    map.clear()
    hits.set(0L)
    misses.set(0L)
  override def stats: CacheStats = CacheStats(map.size, hits.get(), misses.get())

// Реализация 3: Высокоэффективный LRU кэш фиксированного размера
private class LRUCache[K, V](maxSize: Int) extends Cache[K, V]:
  private val map = mutable.LinkedHashMap.empty[K, V]
  override def get(key: K): Option[V] = synchronized:
    getUnsafe(key)

  override def put(key: K, value: V): Unit = synchronized:
    putUnsafe(key, value)

  override def getOrElseUpdate(key: K)(value: => V): V = synchronized:
    getUnsafe(key) match
      case Some(cached) => cached
      case None =>
        val res = value
        putUnsafe(key, res)
        res

  override def size: Int = synchronized(map.size)
  override def clear(): Unit = synchronized(map.clear())
  override def stats: CacheStats = synchronized(CacheStats(map.size, 0, 0))

  private def getUnsafe(key: K): Option[V] =
    map.get(key).map { v =>
      map.remove(key)
      map.put(key, v)
      v
    }

  private def putUnsafe(key: K, value: V): Unit =
    if maxSize <= 0 then return
    if map.contains(key) then map.remove(key)
    else if map.size >= maxSize then
      if map.nonEmpty then map.remove(map.head._1)
    map.put(key, value)

// ============================================================================
// 2. ДВИЖОК МЕМОИЗАЦИИ (MEMO DSL)
// ============================================================================

object Memo:

  /** Базовый оператор мемоизации: извлекает или вычисляет значение внутри контекста */
  def apply[K, V](key: K)(value: => V)(using c: Cache[K, V]): V =
    c.getOrElseUpdate(key)(value)

  /** Создает мемоизированную версию обычной функции */
  def function[K, V](f: K => V)(using c: Cache[K, V]): K => V =
    key => apply(key)(f(key))

  /** Создает мемоизированную версию РЕКУРСИВНОЙ функции (Идеально для AoC) 
   * Избавлено от lazy val ради максимального быстродействия.
   */
  def recursive[K, V](f: (K, K => V) => V)(using c: Cache[K, V]): K => V =
    var memoized: K => V = null
    memoized = key => apply(key)(f(key, memoized))
    memoized
