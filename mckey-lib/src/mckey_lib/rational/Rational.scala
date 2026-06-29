package mckey_lib.rational

import scala.annotation.targetName
import scala.util.Try

case class Rational private (nominator: BigInt, denominator: BigInt) derives CanEqual:
  override def toString: String =
    if denominator == 1 then nominator.toString
    else s"$nominator/$denominator"

  infix def * (factor: BigInt): Rational = Rational(nominator * factor, denominator)
  infix def / (factor: BigInt): Rational = Rational(nominator, denominator * factor)

extension (x: Long)
  def toRational: Rational = Rational(BigInt(x), BigInt(1))
  def \ (y: Long): Rational = Rational(BigInt(x), BigInt(y))

  @targetName("multLongRational")
  infix def * (r: Rational): Rational = r * x

  @targetName("divLongRational")
  infix def / (r: Rational): Rational = Rational(r.denominator * x, r.nominator)

extension (s: String)
  def toRational: Rational =
    Rational.parseString(s).getOrElse(throw new NumberFormatException(s"Invalid rational $s"))

object Rational extends Fractional[Rational]:
  given Ordering[Rational] = Rational

  def apply(i: Long): Rational = new Rational(BigInt(i), BigInt(1))

  // Главная фабрика с автоматическим сокращением через НОД (gcd) и нормализацией знака
  def apply(n: BigInt, d: BigInt): Rational =
    if d == 0 then throw new IllegalArgumentException("Denominator can't be 0")
    if n == 0 then new Rational(BigInt(0), BigInt(1))
    else
      val g = n.abs.gcd(d.abs)
      val sign = n.signum * d.signum
      new Rational(BigInt(sign) * n.abs / g, d.abs / g)

  // Numeric Трейт Реализация

  override def plus(x: Rational, y: Rational): Rational =
    val g = x.denominator.gcd(y.denominator)
    val k = (x.denominator / g) * y.denominator // LCM для BigInt
    val num = x.nominator * (k / x.denominator) + y.nominator * (k / y.denominator)
    Rational(num, k)

  override def minus(x: Rational, y: Rational): Rational =
    val g = x.denominator.gcd(y.denominator)
    val k = (x.denominator / g) * y.denominator
    val num = x.nominator * (k / x.denominator) - y.nominator * (k / y.denominator)
    Rational(num, k)

  override def times(x: Rational, y: Rational): Rational =
    Rational(x.nominator * y.nominator, x.denominator * y.denominator)

  override def negate(x: Rational): Rational =
    new Rational(-x.nominator, x.denominator)

  override def fromInt(x: Int): Rational = Rational(BigInt(x), BigInt(1))

  override def parseString(str: String): Option[Rational] = str.split("/") match
    case Array(n, d) =>
      for
        num <- Numeric.BigIntIsIntegral.parseString(n.trim)
        den <- Numeric.BigIntIsIntegral.parseString(d.trim)
        rational <- Try(Rational(num, den)).toOption
      yield rational
    case Array(x) =>
      Numeric.BigIntIsIntegral.parseString(x.trim).map(b => Rational(b, BigInt(1)))
    case _ => None

  override def toLong(x: Rational): Long = (x.nominator / x.denominator).toLong
  override def toInt(x: Rational): Int = toLong(x).toInt
  override def toDouble(x: Rational): Double = x.nominator.toDouble / x.denominator.toDouble
  override def toFloat(x: Rational): Float = toDouble(x).toFloat
  override def abs(x: Rational): Rational = new Rational(x.nominator.abs, x.denominator)

  // Ordering Трейт Реализация

  override def compare(x: Rational, y: Rational): Int =
    val g = x.denominator.gcd(y.denominator)
    val k = (x.denominator / g) * y.denominator
    val xn = x.nominator * (k / x.denominator)
    val yn = y.nominator * (k / y.denominator)
    xn.compare(yn)

  // Fractional Трейт Реализация

  override def div(x: Rational, y: Rational): Rational =
    Rational(x.nominator * y.denominator, y.nominator * x.denominator)
