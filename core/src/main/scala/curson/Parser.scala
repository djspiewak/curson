package curson

final class Parser[+A] private[curson] (
    private[curson] val selections: Vector[Selection[_]],
    private[curson] val f: AnyRef
) {

  import Parser.Trie

  // TODO this is a bit weird; should be efficiently doable though (will need Parser.Or)
  def |[B >: A](that: Parser[B]): Parser[B] = ???

  def compile: Visitor = {
    val strings = new Array[String](selections.length)
    val booleans = new Array[Boolean](selections.length)
    var seen = 0
    val mask = (1 << selections.length) - 1

    def scalar(codec: Codec[_], i: Int): Visitor = codec match {
      case Codec.String =>
        new ScalarVisitor {
          def string(s: String) = {
            seen |= 1 << i
            strings(i) = s
            Consumption.Success
          }

          def number(n: String) = Consumption.Error
          def boolean(b: Boolean) = Consumption.Error
          def nil() = Consumption.Error
        }

      case Codec.Int | Codec.Double =>
        new ScalarVisitor {
          def string(s: String) = Consumption.Error

          def number(n: String) = {
            seen |= 1 << i
            strings(i) = n
            Consumption.Success
          }

          def boolean(b: Boolean) = Consumption.Error
          def nil() = Consumption.Error
        }

      case Codec.Boolean =>
        new ScalarVisitor {
          def string(s: String) = Consumption.Error
          def number(n: String) = Consumption.Error

          def boolean(b: Boolean) = {
            seen |= 1 << i
            booleans(i) = b
            Consumption.Success
          }

          def nil() = Consumption.Error
        }

      case Codec.Null =>
        new ScalarVisitor {
          def string(s: String) = Consumption.Error
          def number(n: String) = Consumption.Error
          def boolean(b: Boolean) = Consumption.Error

          def nil() = {
            seen |= 1 << i
            Consumption.Error
          }
        }
    }

    def visit(trie: Trie): Visitor = {
      val Trie(scalars, keys, indices) = trie

      // scalars and vectors are mutually exclusive right now
      if (scalars.isEmpty) {
        val length = keys.size + indices.size
        val keysArr = Array.fill[String](length)(null)
        val indicesArr = Array.fill(length)(-1)
        val delegatesArr = new Array[Visitor](length)

        val i = keys.foldLeft(0) { case (i, (key, trie)) =>
          keysArr(i) = key
          delegatesArr(i) = visit(trie)
          i + 1
        }

        val _ = indices.foldLeft(i) { case (i, (index, trie)) =>
          indicesArr(i) = index
          delegatesArr(i) = visit(trie)
          i + 1
        }

        Visitor.descend(keysArr, indicesArr, delegatesArr)
      } else {
        // we only allow a single scalar type at each locus
        require(scalars.length == 1)

        val (codec, i) = scalars.head
        scalar(codec, i)
      }
    }

    visit(selections.zipWithIndex.foldLeft(Trie.Empty)(_ + _))
  }
}

object Parser {

  def apply[A, R](selectA: Selection[A])(f: A => R): Parser[R] =
    new Parser(Vector(selectA), f)

  def apply[A, B, R](selectA: Selection[A], selectB: Selection[B])(
      f: (A, B) => R
  ): Parser[R] =
    new Parser(Vector(selectA, selectB), f)

  def apply[A, B, C, R](
      selectA: Selection[A],
      selectB: Selection[B],
      selectC: Selection[C]
  )(f: (A, B, C) => R): Parser[R] =
    new Parser(Vector(selectA, selectB, selectC), f)

  def apply[A, B, C, D, R](
      selectA: Selection[A],
      selectB: Selection[B],
      selectC: Selection[C],
      selectD: Selection[D]
  )(f: (A, B, C, D) => R): Parser[R] =
    new Parser(Vector(selectA, selectB, selectC, selectD), f)

  def apply[A, B, C, D, E, R](
      selectA: Selection[A],
      selectB: Selection[B],
      selectC: Selection[C],
      selectD: Selection[D],
      selectE: Selection[E]
  )(f: (A, B, C, D, E) => R): Parser[R] =
    new Parser(Vector(selectA, selectB, selectC, selectD), f)

  // TODO more arities

  /** Prefix trie encoding of Vector[Selection[_]]
    *
    * Technically a bit more general than needed. Scalars and vectors are
    * mututally exclusive, and you can only have one scalar at a locus. Leaving
    * it in its general form though gives us a place to start for Or.
    */
  private final case class Trie(
      scalars: Vector[(Codec[_], Int)],
      keys: Map[String, Trie],
      indices: Map[Int, Trie]
  ) {

    def +(pair: (Selection[_], Int)): Trie = {
      val (selection, i) = pair

      def build(path: Path, child: Trie): Trie = path match {
        case Path.Root =>
          child

        case Path.Key(prefix, key) =>
          build(prefix, Trie.Empty.copy(keys = keys + (key -> child)))

        case Path.Index(prefix, index) =>
          build(prefix, Trie.Empty.copy(indices = indices + (index -> child)))
      }

      def merge(left: Trie, right: Trie): Trie = {
        val overlapKeys = left.keys.keySet.intersect(right.keys.keySet)
        val overlapIndices = left.indices.keySet.intersect(right.indices.keySet)

        val partial = Trie(
          left.scalars ++ right.scalars,
          left.keys ++ right.keys,
          left.indices ++ right.indices
        )

        val keys = overlapKeys.foldLeft(partial.keys) { (keys, key) =>
          keys + (key -> merge(left.keys(key), right.keys(key)))
        }

        val partial2 = partial.copy(keys = keys)

        val indices = overlapIndices.foldLeft(partial.indices) {
          (indices, idx) =>
            indices + (idx -> merge(left.indices(idx), right.indices(idx)))
        }

        partial2.copy(indices = indices)
      }

      val built = build(
        selection.path,
        Trie.Empty.copy(scalars = Vector(selection.codec -> i))
      )
      merge(this, built)
    }
  }

  private object Trie {
    val Empty = Trie(Vector(), Map(), Map())
  }
}
