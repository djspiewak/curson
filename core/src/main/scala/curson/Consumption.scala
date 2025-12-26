package curson

sealed trait Consumption extends Product with Serializable

object Consumption {
  case object Success extends Consumption
  case object SkipColumn extends Consumption
  // case object SkipRow extends Consumption
  case object Error extends Consumption
}
