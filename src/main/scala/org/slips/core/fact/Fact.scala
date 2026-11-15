package org.slips.core.fact

import org.slips.NotTuple
import org.slips.Signature
import org.slips.core
import org.slips.core.SourceLocation
import org.slips.core.WithSignature
import org.slips.core.conditions.Condition
import org.slips.core.fact.*
import org.slips.core.fact.Fact.*
import scala.util.NotGiven

sealed trait Fact[T <: Any : NotTuple](using T: FactOps[T], F: Signature.SignType[Fact[T]]) extends WithSignature {
  self =>

  type Origin
  val sample: T

  def source: Fact.Source[Origin]

  def signature: Signature =
    F.signature.unite(T.signature)((f, t) => s"$f[$t]($sample)")
}

object Fact {

  type TMap        = [x <: NonEmptyTuple] =>> Tuple.Map[x, Fact]
  type TInverseMap = [x <: NonEmptyTuple] =>> Tuple.InverseMap[x, Fact]
  type TIsMapped   = [x <: NonEmptyTuple] =>> Tuple.IsMappedBy[Fact][x]

  type Val[X] = X match {
    case a *: EmptyTuple => Fact[a] *: EmptyTuple
    case a *: t          => Fact[a] *: TMap[t]
    case _               => Fact[X]
  }

  type InverseVal[X] = X match {
    case Fact[h] *: EmptyTuple.type => h *: EmptyTuple
    case Fact[h] *: t               => h *: InverseVal[t]
    case Fact[a]                    => a
  }

  sealed class Source[T] private[Fact] (
    override val signature: Signature,
    override val sample: T,
    val sourceCondition: Option[Condition.Source[T]]
  )(using val scalarEv: ScalarFact[T], val factOps: FactOps[T], val sourceLocation: SourceLocation)
      extends Fact[T] {
    self =>
    override type Origin = T
    override val source: Source[T] = self
  }

  object Source {
    def apply[T](source: Condition.Source[T])(using T: FactOps[T], F: ScalarFact[T])(using SourceLocation): Source[T] =
      new Source(source.signature, T.empty, Some(source))
  }

  sealed trait CanBeLiteral[T] extends AnyRef
  object CanBeLiteral {
    given [T <: NonEmptyTuple] => NotGiven[TIsMapped[T]] => CanBeLiteral[T] =
      new CanBeLiteral[T] {}

    given [T] => NotTuple[T] => NotGiven[T =:= Fact[?]] => CanBeLiteral[T] =
      new CanBeLiteral[T] {}
  }

  sealed class Literal[I](override val sample: I)(
    using SourceLocation,
    FactOps[I],
    ScalarFact[I]
  ) extends Fact.Source[I](Signature.Manual(sample.toString), sample, None) {
    type Origin = I
  }

  object Literal {
    inline def apply[I : {CanBeLiteral, FactOps, ScalarFact}](inline i: I)(using SourceLocation): Literal[I] =
      new Literal(i)
  }
  val unit: Fact[Unit] = new Literal[Unit](())(using SourceLocation("", 0))

  final case class Map[T, Q: FactOps](pred: Fact[T], map: T => Q, mapSign: Signature)(
    using val sourceLocation: SourceLocation
  ) extends Fact[Q] {
    override type Origin = pred.Origin
    override val source: Source[Origin] = pred.source

    override val signature: Signature = Signature.DerivedBinary(pred.signature, mapSign, (s1, s2) => s"$s1 -> $s2")
    override val sample: Q            = map(pred.sample)
  }

}
