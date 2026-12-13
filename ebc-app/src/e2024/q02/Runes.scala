package e2024.q02

import mckey_lib.ebc.*

/** Words from the `WORDS:` header and the inscription below the blank line. */
case class Inscription(words: List[String], text: String)

object Inscription:
  given Parse[Inscription] = Parse.total(parse)

  def parse(input: String): Inscription =
    val normalized = input.replace("\r\n", "\n").stripLineEnd
    val parts = normalized.split("\n\n", 2)
    val words = parts(0).drop(6).split(",").iterator.filter(_.nonEmpty).toList
    Inscription(words, parts(1))

  /** Parts 2 and 3 read every rune forwards and backwards. */
  def withReverses(words: List[String]): List[String] =
    (words ++ words.map(_.reverse)).distinct

def countOccurrences(text: String, word: String): Int =
  if word.isEmpty then 0
  else
    var idx = text.indexOf(word)
    var count = 0
    while idx != -1 do
      count += 1
      idx = text.indexOf(word, idx + 1)
    count

/** Number of inscription indexes that belong to at least one word. */
def coveredCount(text: String, words: Iterable[String]): Int =
  val hit = Array.fill(text.length)(false)
  var total = 0
  def mark(index: Int): Unit =
    if !hit(index) then
      hit(index) = true
      total += 1

  for word <- words if word.nonEmpty do
    var idx = text.indexOf(word)
    while idx != -1 do
      var offset = 0
      while offset < word.length do
        mark(idx + offset)
        offset += 1
      idx = text.indexOf(word, idx + 1)
  total
