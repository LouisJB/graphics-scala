
import Math._


case class Complex(val re: Double, val im: Double) {
  def r =
    sqrt(re * re + im * im)
  infix def plus(other: Complex) =
    Complex(re + other.re, im + other.im)
  infix def minus(other: Complex) =
    Complex(re - other.re, im - other.im)
  infix def minus(otherRe: Double) =
    Complex(re - otherRe, im)
  // ((a+ib)(c+id)=(ac-bd)+i(ad+bc)\)
  infix def mult(other: Complex) =
    Complex(re * other.re - this.im * other.im, re * other.im + im * other.re)
  infix def mult(scalar: Double) =
    Complex(re *  scalar, im * scalar)
  infix def divide(other: Complex) = {
    val d = pow(other.re, 2.0) + pow(other.im, 2.0)
    Complex(
      (re * other.re + im * other.im) / d,
      (im * other.re - re * other.im) / d
    )
  }

  def toPolar = Polar(r, atan(im/re))
}
case object Complex {
  def square(c: Complex) =
    Complex(c.re * c.re - c.im * c.im, 2.0 * c.re * c.im)

  // sin(𝑎 + 𝑏𝑖) = sin 𝑎 cosh 𝑏 + 𝑖cos𝑎 sinh 𝑏
  def sin(c: Complex) =
    Complex(Math.sin(c.re) * cosh(c.im), cos(c.re) * sinh(c.im))
}

case class Polar(r : Double, theta: Double) {
  def pow(n: Double) = Polar(Math.pow(r, n), n * theta)
  def toCartesian = Complex(r * cos(theta), r * Math.sin(theta))
}
