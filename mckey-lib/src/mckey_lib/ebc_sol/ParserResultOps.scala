package mckey_lib.ebc_sol

import mckey_lib.parser.Parsed

extension [A](parsed: Parsed[A])
  /** Converts parser errors into the Everybody Codes solution error type. */
  def toEResult: Either[EbcError, A] =
    parsed.left.map(error => EbcError.ParseError(error.toString))
