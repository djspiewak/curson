package curson

sealed trait Parser[+A] extends Product with Serializable

object Parser {
  final case class Parser1[A, +B](term1: Terminal[A], f: A => B) extends Parser[B]
  final case class Parser2[A, B, +C](term1: Terminal[A], term2: Terminal[B], f: (A, B) => C) extends Parser[C]
}
