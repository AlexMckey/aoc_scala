import scala.annotation.targetName

/** Root package keeps only shared type aliases (see [[Types]]) and `pipe`.
  *
  * Prefer focused import bundles in day code:
  *   - `import mckey_lib.aoc.*`
  *   - `import mckey_lib.ebc.*`
  *   - `import mckey_lib.grids.*` / `import mckey_lib.grids.given`
  *   - `import mckey_lib.algo.*`
  *   - `import mckey_lib.syntax.*`
  *   - `import mckey_lib.maths.*`
  */
package object mckey_lib:
  export mckey_lib.number.{Extrema, given}

  extension [A](a: A)
    inline def pipe[B](inline f: A => B): B = f(a)
    @targetName("pipe")
    inline def |>[B](inline f: A => B): B = f(a)
