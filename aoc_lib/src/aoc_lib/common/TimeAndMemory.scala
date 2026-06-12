package aoc_lib.common

// Использование памяти в мегабайтах
extension (memory: Long)
  def inMB: Double = memory.toDouble / (1024 * 1024)

def time[T](action: => T): (T, Long) =
  val start = System.nanoTime()
  val res   = action
  val time  = System.nanoTime() - start
  res -> time

def memory[T](action: => T): (T, Long) =
  val runtime = Runtime.getRuntime
  System.gc() // Принудительная сборка мусора для более точного измерения
  val memoryBefore = runtime.totalMemory() - runtime.freeMemory()
  val res = action
  val memoryAfter = runtime.totalMemory() - runtime.freeMemory()
  val memoryUsed = memoryAfter - memoryBefore
  res -> memoryUsed

def timeAndMemory[T](action: => T): (T, Long, Long) =
  val runtime = Runtime.getRuntime
  System.gc() // Принудительная сборка мусора для более точного измерения
  val memoryBefore = runtime.totalMemory() - runtime.freeMemory()
  val timeStart = System.nanoTime()
  val res = action
  val timeEnd = System.nanoTime()
  val memoryAfter = runtime.totalMemory() - runtime.freeMemory()
  val timeUsed = timeEnd - timeStart
  val memoryUsed = memoryAfter - memoryBefore
  (res, timeUsed, memoryUsed)
