package orbit

import io.circe.Encoder
import io.circe.Decoder
import io.circe.Json
import io.circe.syntax.*
import cats.syntax.all.*
import cats.Applicative

final case class Method[Input <: Tuple, Error, Output](
    name: String,
    params: Vector[Param[?]]
) {

  protected def __call(
      input: Input
  )(using ParamEncoder[Input], Decoder[Error], Decoder[Output]): Call[Either[Call.Failure[Error], Output]] =
    Call.Single(name, input.encodeParams)

  def handle[F[_]: Applicative](
      f: Input => F[Either[Call.Failure[Error], Output]]
  )(using ParamDecoder[Input], Encoder[Error], Encoder[Output]): server.MethodHandle[F] =
    server.MethodHandle(
      this,
      request =>
        request.params.decodeParams[Input] match
          case Right(input) =>
            f(input).map:
              case Right(success) => Response.Success(request.id, success.asJson)
              case Left(failure)  => Response.Failure(request.id, failure.toFailureData)
          case Left(error)  =>
            val data = FailureData(-32602, s"Invalid params: ${error.message}", None)
            Response.Failure(request.id, data).pure
    )

  def param[I](param: Param[I]): Method[Tuple.Append[Input, I], Error, Output] =
    copy(params = params.appended(param))

  def output[O]: Method[Input, Error, O] = copy()
  def error[E]: Method[Input, E, Output] = copy()
}

object Method {
  def apply(name: String): Method[EmptyTuple, Json, Json] =
    Method(name, Vector.empty)

  extension [E, O](method: Method[EmptyTuple, E, O])
    def call(using Decoder[E], Decoder[O]): Call[Either[Call.Failure[E], O]] =
      method.__call(EmptyTuple)

  extension [I, E, O](method: Method[I *: EmptyTuple, E, O])
    def call(input: I)(using ParamEncoder[I *: EmptyTuple], Decoder[E], Decoder[O]): Call[Either[Call.Failure[E], O]] =
      method.__call(input *: EmptyTuple)

  extension [I <: Tuple, O, E](method: Method[I, E, O])
    def call(input: I)(using ParamEncoder[I], Decoder[E], Decoder[O]): Call[Either[Call.Failure[E], O]] =
      method.__call(input)

}

final case class Param[I](
    encoder: Encoder[I],
    name: Option[String],
    description: Option[String]
) {
  def name(value: String): Param[I] = copy(name = Some(value))

  def description(value: String): Param[I] = copy(description = Some(value))

}

object Param {
  def apply[I](using Encoder[I]): Param[I] = Param(Encoder[I], None, None)
}
