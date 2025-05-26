package orbit

import io.circe.Encoder
import io.circe.Decoder
import io.circe.Json
import io.circe.syntax.*
import cats.syntax.all.*
import cats.Applicative

sealed trait Method[In <: Tuple, Err, Out] {
  def name: String
  def params: Vector[Param[?]]

  protected def __call(
      input: In
  )(using ParamEncoder[In], Decoder[Err], Decoder[Out]): Call[Either[Call.Failure[Err], Out]] =
    Call.Single(name, input.encodeParams)

  def handle[F[_]: Applicative](
      f: In => F[Either[Call.Failure[Err], Out]]
  )(using ParamDecoder[In], Encoder[Err], Encoder[Out]): server.MethodHandle[F] =
    server.MethodHandle(
      this,
      request =>
        request.params.decodeParams[In] match
          case Right(input) =>
            f(input).map:
              case Right(success) => Response.Success(request.id, success.asJson)
              case Left(failure)  => Response.Failure(request.id, failure.toFailureData)
          case Left(error)  =>
            val data = FailureData(-32602, s"Invalid params: ${error.message}", None)
            Response.Failure(request.id, data).pure
    )
}

object Method {
  def apply(name: String): NoParams[Json, Json] =
    NoParams(name)

  case class NoParams[Err, Out](name: String) extends Method[EmptyTuple, Err, Out]:
    def params: Vector[Param[?]] = Vector.empty

    def output[O]: NoParams[Err, O] = copy()
    def error[E]: NoParams[E, Out]  = copy()

    def param[I](param: Param[I]): OneParam[I, Err, Out] =
      OneParam(name, param)

    def call(using Decoder[Err], Decoder[Out]): Call[Either[Call.Failure[Err], Out]] =
      __call(EmptyTuple)

  case class OneParam[In, Err, Out](name: String, param: Param[?]) extends Method[In *: EmptyTuple, Err, Out]:
    def params: Vector[Param[?]] = Vector(param)

    def output[O]: OneParam[In, Err, O] = copy()
    def error[E]: OneParam[In, E, Out]  = copy()

    def param[I](next: Param[I]): WithParams[In *: I *: EmptyTuple, Err, Out] =
      WithParams(name, Vector(param, next))

    def call(input: In)(using Encoder[In], Decoder[Err], Decoder[Out]): Call[Either[Call.Failure[Err], Out]] =
      __call(input *: EmptyTuple)

  case class WithParams[In <: Tuple, Err, Out](name: String, params: Vector[Param[?]]) extends Method[In, Err, Out]:
    def output[O]: WithParams[In, Err, O] = copy()
    def error[E]: WithParams[In, E, Out]  = copy()

    def call(
        input: In
    )(using ParamEncoder[In], Decoder[Err], Decoder[Out]): Call[Either[Call.Failure[Err], Out]] =
      __call(input)

    def param[I](param: Param[I]): WithParams[Tuple.Append[In, I], Err, Out] =
      copy(params = params.appended(param))

}

final case class Param[I](
    name: Option[String],
    description: Option[String]
) {
  def name(value: String): Param[I] = copy(name = Some(value))

  def description(value: String): Param[I] = copy(description = Some(value))

}

object Param {
  def apply[I]: Param[I] = Param(None, None)
}
