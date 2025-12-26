package curson

final case class Selection[A](path: Path, codec: Codec[A])
