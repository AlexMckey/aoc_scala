package mckey_lib.collection

extension (self: String)
  /** Adapts a String for higher-order collection helpers.
    * Allows calls like `"abacaba".asChars.toBag`.
    */
  def asChars: Iterable[Char] = self.toSeq

extension [K, V](self: Map[K, V])
  /** Adapts a Map for helpers that operate on pairs. */
  def asPairs: Iterable[(K, V)] = self
