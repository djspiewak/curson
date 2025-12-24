package curson

sealed abstract class Cursor extends Product with Serializable { self =>

  def /(that: Cursor): Cursor = Cursor.Path(this, that)
  def /(that: String): Cursor = Cursor.Path(this, Cursor.Key(that))
  def /(that: Int): Cursor = Cursor.Path(this, Cursor.Index(that))

  def as[A: Parser]: Terminal[A] = ???
}

object Cursor {

  case object Root extends Cursor
  case object * extends Cursor

  final case class Key(name: String) extends Cursor
  final case class Index(idx: Int) extends Cursor

  final case class Path(left: Cursor, right: Cursor) extends Cursor
}
