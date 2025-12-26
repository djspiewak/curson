package curson

// marker capability for the parser
sealed trait Codec[A] extends Product with Serializable

object Codec {
  implicit case object String extends Codec[java.lang.String]
  implicit case object Int extends Codec[scala.Int]
  implicit case object Double extends Codec[scala.Double]
  implicit case object Boolean extends Codec[scala.Boolean]
  implicit case object Null extends Codec[Unit]
}
