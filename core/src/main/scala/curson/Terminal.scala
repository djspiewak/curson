package curson

final case class Terminal[+A](cursor: Cursor, parser: Parser[A])
