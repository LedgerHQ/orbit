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

  def handle[F[_]: Applicative](
      f: In => F[Either[Call.Failure[Err], Out]]
  )(using Decoder[In], Encoder[Err], Encoder[Out]): server.MethodHandle[F] =
    server.MethodHandle(
      this,
      request =>
        request.params.as[In] match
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
      Call.Single(name, Json.arr())

  case class OneParam[In, Err, Out](name: String, param: Param[?]) extends Method[In *: EmptyTuple, Err, Out]:
    def params: Vector[Param[?]] = Vector(param)

    def output[O]: OneParam[In, Err, O] = copy()
    def error[E]: OneParam[In, E, Out]  = copy()

    def param[I](next: Param[I]): WithParams[In *: I *: EmptyTuple, Err, Out] =
      WithParams(name, Vector(param, next))

    def call(input: In)(using Encoder[In], Decoder[Err], Decoder[Out]): Call[Either[Call.Failure[Err], Out]] =
      Call.Single(name, Json.arr(input.asJson))

  case class WithParams[In <: Tuple, Err, Out](name: String, params: Vector[Param[?]]) extends Method[In, Err, Out]:
    def output[O]: WithParams[In, Err, O] = copy()
    def error[E]: WithParams[In, E, Out]  = copy()

    def call(
        input: In
    )(using Encoder.AsArray[In], Decoder[Err], Decoder[Out]): Call[Either[Call.Failure[Err], Out]] =
      Call.Single(name, input.asJson)

    def param[I](param: Param[I]): WithParams[Tuple.Append[In, I], Err, Out] =
      copy(params = params.appended(param))

}

enum Param[-I]:
  def name: Option[String]
  def desc: Option[String]
  case Const[I](name: Option[String], desc: Option[String], value: I) extends Param[I]
  case Var[I](name: Option[String], desc: Option[String])             extends Param[I]

object Param:
  extension [I](param: Param.Var[I])
    def name(name: String): Param.Var[I] = param.copy(name = Some(name))
    def desc(desc: String): Param.Var[I] = param.copy(desc = Some(desc))
    def const(value: I): Param.Const[I]  = Param.Const(param.name, param.desc, value)

  extension [I](param: Param.Const[I])
    def name(name: String): Param.Const[I] = param.copy(name = Some(name))
    def desc(desc: String): Param.Const[I] = param.copy(desc = Some(desc))
    def value(value: I): Param.Const[I]    = param.copy(value = value)

  def apply[I]: Param.Var[I] = Param.Var(None, None)
