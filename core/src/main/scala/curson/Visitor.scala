package curson

abstract class Visitor {
  def string(s: String): Consumption
  def number(n: String): Consumption
  def boolean(b: Boolean): Consumption
  def nil(): Consumption

  def key(key: String): Consumption
  def index(idx: Int): Consumption

  // you can get errors from popping if you're mising scalars
  def endStruct(): Consumption
  def endRow(): Consumption
}

private[curson] abstract class ScalarVisitor extends Visitor {
  def key(key: String) = Consumption.Error
  def index(idx: Int) = Consumption.Error
  def endStruct() = Consumption.Error
  def endRow() = Consumption.Error
}

object Visitor {

  def descend(
      keys: Array[String],
      indices: Array[Int],
      delegates: Array[Visitor]
  ): Visitor = new Visitor {
    private[this] var active: Visitor = _
    private[this] var depth = 0

    def string(s: String) =
      if (active == null)
        Consumption.Error
      else
        active.string(s)

    def number(n: String) =
      if (active == null)
        Consumption.Error
      else
        active.number(n)

    def boolean(b: Boolean) =
      if (active == null)
        Consumption.Error
      else
        active.boolean(b)

    def nil() =
      if (active == null)
        Consumption.Error
      else
        active.nil()

    def key(key: String) = {
      if (active == null) {
        var i = 0
        var found = false
        while (!found && i < keys.length) {
          found = keys(i) == key
          i += 1
        }

        if (found) {
          depth = 1
          active = delegates(i)
          Consumption.Success
        } else {
          Consumption.SkipColumn
        }
      } else {
        depth += 1
        active.key(key)
      }
    }

    def index(idx: Int) = {
      if (active == null) {
        var i = 0
        var found = false
        while (!found && i < indices.length) {
          found = indices(i) == idx
          i += 1
        }

        if (found) {
          depth = 1
          active = delegates(i)
          Consumption.Success
        } else {
          Consumption.SkipColumn
        }
      } else {
        depth += 1
        active.index(idx)
      }
    }

    def endStruct() = {
      if (active == null) {
        // this can't happen because our parent should eat the event
        throw new IllegalStateException("incorrect parent delegation")
      } else {
        depth -= 1
        if (depth <= 0) {
          active = null
          Consumption.Success
        } else {
          active.endStruct()
        }
      }
    }

    def endRow() = {
      // this can't happen because our parent should eat the event
      throw new IllegalStateException("incorrect parent delegation")
    }
  }
}
