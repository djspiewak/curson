package curson

sealed trait Path extends Product with Serializable {

  def \(key: String): Path = Path.Key(this, key)
  def \(idx: Int): Path = Path.Index(this, idx)

  def as[A: Codec]: Selection[A] = ???

  // TODO optional, unflatten/pivot, reduce(?)
}

object Path {
  case object Root extends Path

  final case class Key(prefix: Path, key: String) extends Path
  final case class Index(prefix: Path, idx: Int) extends Path

  // TODO *
}
