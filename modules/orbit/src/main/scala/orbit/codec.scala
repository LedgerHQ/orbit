package orbit

import io.circe.Json
import io.circe.Encoder
import io.circe.Decoder

trait ParamEncoder[A]:
  def encode(a: A): Vector[Json]

extension [A](a: A) def encodeParams(using enc: ParamEncoder[A]): Vector[Json] = enc.encode(a)

object ParamEncoder:

  given ParamEncoder[EmptyTuple] = _ => Vector.empty

  given [H, T <: Tuple](using head: Encoder[H], tail: ParamEncoder[T]): ParamEncoder[H *: T] =
    tuple => tail.encode(tuple.tail).prepended(head.apply(tuple.head))

trait ParamDecoder[A]:
  def decode(params: Vector[Json]): Decoder.Result[A]

extension (params: Vector[Json]) def decodeParams[A](using dec: ParamDecoder[A]): Decoder.Result[A] = dec.decode(params)

object ParamDecoder:

  given ParamDecoder[EmptyTuple] = _ => Right(EmptyTuple)

  given [H, T <: Tuple](using head: Decoder[H], tail: ParamDecoder[T]): ParamDecoder[H *: T] =
    params =>
      for
        head <- params.head.as(head)
        tail <- tail.decode(params.tail)
      yield head *: tail
