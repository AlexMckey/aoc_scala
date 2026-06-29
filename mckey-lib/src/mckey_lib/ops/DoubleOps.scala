package mckey_lib.ops

object DoubleOps:
  extension (self: Double)
    /** Approximate equality with epsilon 1e-9. */
    def ~=(other: Double): Boolean = math.abs(self - other) < 1e-9
    /** Approximate equality with a caller-provided epsilon. */
    def ~=(other: Double, epsilon: Double): Boolean = math.abs(self - other) < epsilon
