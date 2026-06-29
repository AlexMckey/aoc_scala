package mckey_lib.modulus

import utest.*

object ModulusTest extends TestSuite:
  private val PrimeModulusValue = 11L
  private val CompositeModulusValue = 10L
  private val BaseValue = 3L
  private val ExponentValue = 4L

  val tests = Tests {
    test("BigMod.apply / toLong keeps the original value") {
      val value = BigMod(42L)

      assert(value.toLong == 42L)
    }

    test("BigMod.unapply parses a valid string") {
      val parsed = BigMod.unapply("123456789")

      assert(parsed.map(_.toLong) == Some(123456789L))
    }

    test("BigMod.unapply returns None for an invalid string") {
      val parsed = BigMod.unapply("not-a-number")

      assert(parsed.isEmpty)
    }

    test("toIndex normalizes negative and large values") {
      given BigMod = BigMod(PrimeModulusValue)

      assert(BigMod(-1L).toIndex == 10)
      assert(BigMod(-12L).toIndex == 10)
      assert(BigMod(-22L).toIndex == 0)
      assert(BigMod(PrimeModulusValue).toIndex == 0)
      assert(BigMod(PrimeModulusValue + 1L).toIndex == 1)
    }

    test("operations require a positive modulus") {
      given BigMod = BigMod(0L)

      assertThrows[IllegalArgumentException] {
        BigMod(3L) + 1L
      }
    }

    test("unary_- changes sign without normalization") {
      val value = -BigMod(7L)

      assert(value.toLong == -7L)
    }

    test("+ Long adds and normalizes by modulus") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(8L) + 7L

      assert(result.toLong == 4L)
    }

    test("- Long subtracts and normalizes by modulus") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(3L) - 8L

      assert(result.toLong == 6L)
    }

    test("* Long multiplies and normalizes by modulus") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(7L) * 5L

      assert(result.toLong == 2L)
    }

    test("** Long raises to a power by modulus") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(BaseValue) ** ExponentValue

      assert(result.toLong == 4L)
    }

    test("** BigInt uses a non-modular exponent") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(BaseValue) ** BigInt(ExponentValue)

      assert(result.toLong == 4L)
    }

    test("+ BigMod adds two modular values") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(9L) + BigMod(6L)

      assert(result.toLong == 4L)
    }

    test("- BigMod subtracts two modular values") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(2L) - BigMod(5L)

      assert(result.toLong == 8L)
    }

    test("* BigMod multiplies two modular values") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(4L) * BigMod(8L)

      assert(result.toLong == 10L)
    }

    test("modInv returns the multiplicative inverse") {
      given BigMod = BigMod(PrimeModulusValue)

      val inverse = BigMod(3L).modInv
      val identity = BigMod(3L) * inverse

      assert(inverse.toLong == 4L)
      assert(identity.toLong == BigMod.one.toLong)
    }

    test("modInv throws ArithmeticException when no inverse exists") {
      given BigMod = BigMod(CompositeModulusValue)

      assertThrows[ArithmeticException] {
        BigMod(4L).modInv
      }
    }

    test("geometricSum sums n powers") {
      given BigMod = BigMod(PrimeModulusValue)

      val multiplier = BigMod(2L)
      val ratio = BigMod(3L)
      val termsCount = 4L
      val result = multiplier.geometricSum(ratio, termsCount)

      assert(result.toLong == 3L)
    }

    test("geometricSum returns zero for zero terms") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(5L).geometricSum(BigMod(7L), 0L)

      assert(result.toLong == BigMod.zero.toLong)
    }

    test("geometricSum returns the multiplier for one term") {
      given BigMod = BigMod(PrimeModulusValue)

      val result = BigMod(5L).geometricSum(BigMod(7L), 1L)

      assert(result.toLong == 5L)
    }

    test("geometricSum requires a non-negative term count") {
      given BigMod = BigMod(PrimeModulusValue)

      assertThrows[IllegalArgumentException] {
        BigMod(5L).geometricSum(BigMod(7L), -1L)
      }
    }
  }
end ModulusTest
