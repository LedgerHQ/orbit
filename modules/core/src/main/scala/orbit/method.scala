package orbit

import io.circe.Encoder
import io.circe.Decoder
import io.circe.Json
import io.circe.syntax.*
import cats.syntax.all.*
import cats.Applicative

sealed trait Method[Params <: Tuple, Err, Out] {
  def name: String
  def params: Params

  def handleF[F[_]: Applicative](
      f: AllParams.Values[Params] => F[Either[Call.Failure[Err], Out]]
  )(using Decoder[AllParams.Values[Params]], Encoder[Err], Encoder[Out]): server.MethodHandle[F] =
    server.MethodHandle(
      this,
      request =>
        request.params.as[AllParams.Values[Params]] match
          case Right(input) =>
            f(input).map:
              case Right(success) => Response.Success(request.id, success.asJson)
              case Left(failure)  => Response.Failure(request.id, failure.toFailureData)
          case Left(error)  =>
            val data = FailureData(-32602, s"Invalid params: ${error.message}", None)
            Response.Failure(request.id, data).pure
    )

  inline def callF(using
      Encoder.AsArray[AllParams.Values[Params]],
      Decoder[Err],
      Decoder[Out]
  ): AllParams.Values[Params] => Call[Either[Call.Failure[Err], Out]] =
    inputs => Call.Single(name, inputs.asJson)
}

object Method {

  def apply(name: String): NoParams[EmptyTuple, Json, Json] =
    NoParams(name, EmptyTuple)

  case class NoParams[Params <: Tuple, Err, Out](name: String, params: Params) extends Method[Params, Err, Out]:
    def output[O]: NoParams[Params, Err, O] = copy()
    def error[E]: NoParams[Params, E, Out]  = copy()

    def param[I](param: Param.Var[I]): OneParam[Tuple.Append[Params, Param.Var[I]], Err, Out] =
      OneParam(name, params :* param)

    def param[I](param: Param.Const[I]): OneParam[Tuple.Append[Params, Param.Const[I]], Err, Out] =
      OneParam(name, params :* param)

    given Encoder.AsArray[AllParams.Values[Params]] = Encoder.AsArray.instance(_ => Vector.empty)

    given (using ev: EmptyTuple =:= AllParams.Values[Params]): Decoder[AllParams.Values[Params]] =
      EmptyTuple.pure[Decoder].map(ev.apply)

    given Decoder[EmptyTuple] = EmptyTuple.pure[Decoder]

    inline def handle[F[_]: Applicative](
        f: F[Either[Call.Failure[Err], Out]]
    )(using
        EmptyTuple =:= AllParams.Values[Params],
        Encoder[Err],
        Encoder[Out]
    ): server.MethodHandle[F] =
      handleF(_ => f)

    inline def call(using
        EmptyTuple =:= AllParams.Values[Params],
        Decoder[Err],
        Decoder[Out]
    ): Call[Either[Call.Failure[Err], Out]] =
      callF(EmptyTuple)

  case class OneParam[Params <: Tuple, Err, Out](name: String, params: Params) extends Method[Params, Err, Out]:
    def output[O]: OneParam[Params, Err, O] = copy()
    def error[E]: OneParam[Params, E, Out]  = copy()

    def param[I](param: Param.Var[I]): WithParams[Tuple.Append[Params, Param.Var[I]], Err, Out] =
      WithParams(name, params :* param)

    def param[I](param: Param.Const[I]): WithParams[Tuple.Append[Params, Param.Const[I]], Err, Out] =
      WithParams(name, params :* param)

    inline def call[I](using
        (I *: EmptyTuple) =:= AllParams.Values[Params],
        Encoder.AsArray[AllParams.Values[Params]],
        Decoder[Err],
        Decoder[Out]
    ): I => Call[Either[Call.Failure[Err], Out]] = input => callF(input *: EmptyTuple)

    inline def handle[F[_]: Applicative](
        f: AllParams.Values[Params] => F[Either[Call.Failure[Err], Out]]
    )(using Decoder[AllParams.Values[Params]], Encoder[Err], Encoder[Out]): server.MethodHandle[F] =
      handleF(f)

  case class WithParams[Params <: Tuple, Err, Out](name: String, params: Params) extends Method[Params, Err, Out]:
    def output[O]: WithParams[Params, Err, O] = copy()
    def error[E]: WithParams[Params, E, Out]  = copy()

    def param[I](param: Param.Var[I]): WithParams[Tuple.Append[Params, Param.Var[I]], Err, Out] =
      WithParams(name, params :* param)

    def param[I](param: Param.Const[I]): WithParams[Tuple.Append[Params, Param.Const[I]], Err, Out] =
      WithParams(name, params :* param)

    inline def call(using
        Encoder.AsArray[AllParams.Values[Params]],
        Decoder[Err],
        Decoder[Out]
    ): AllParams.Values[Params] => Call[Either[Call.Failure[Err], Out]] = callF

    inline def handle[F[_]: Applicative](
        f: AllParams.Values[Params] => F[Either[Call.Failure[Err], Out]]
    )(using Decoder[AllParams.Values[Params]], Encoder[Err], Encoder[Out]): server.MethodHandle[F] =
      handleF(f)

}

enum Param[-I]:
  case Const[I](name: Option[String], desc: Option[String], value: I) extends Param[I]
  case Var[I](name: Option[String], desc: Option[String])             extends Param[I]

object Param:

  extension [I](param: Var[I])
    def name(name: String): Var[I]  = param.copy(name = Some(name))
    def desc(desc: String): Var[I]  = param.copy(desc = Some(desc))
    def default(value: I): Const[I] = Const(param.name, param.desc, value)

  extension [I](param: Const[I])
    def name(name: String): Const[I] = param.copy(name = Some(name))
    def desc(desc: String): Const[I] = param.copy(desc = Some(desc))
    def default(value: I): Const[I]  = param.copy(value = value)

  def apply[I]: Var[I] = Var(None, None)

object ConstParams:
  import compiletime.ops.any.*
  import compiletime.ops.int.S
  import compiletime.ops.string.{`+` as Concat}

  type Name[I <: Int] = Concat["p", ToString[I]]

  type Names[T <: Tuple, I <: Int] <: Tuple = T match
    case EmptyTuple             => EmptyTuple
    case Param.Const[a] *: tail => Name[I] *: Names[tail, S[I]]
    case Param.Var[a] *: tail   => Names[tail, I]

  inline def names[T <: Tuple]: List[String] =
    compiletime.constValueTuple[Names[T, 0]].toArray.toList.asInstanceOf

  type Values[T <: Tuple] <: Tuple = T match
    case EmptyTuple             => EmptyTuple
    case Param.Const[a] *: tail => a *: Values[tail]
    case Param.Var[a] *: tail   => Values[tail]

  inline def values[T <: Tuple](params: T): List[Any] =
    inline params match
      case EmptyTuple                  => Nil
      case (p: Param.Const[a]) *: tail => p.value :: values(tail)
      case (_: Param.Var[a]) *: tail   => values(tail)
      case _                           => compiletime.error("unreachable")

  type DefaultMapType[T <: Tuple] = NamedTuple.NamedTuple[Names[T, 0], Values[T]]

  inline def defaultMapValue[T <: Tuple](params: T): Map[String, Any] =
    names.zip(values(params)).toMap

  class DefaultMap[T <: Tuple](values: Map[String, Any]) extends Selectable:
    type Fields = DefaultMapType[T]

    def selectDynamic(name: String): Any = values(name)

  inline def defaultMap[Params <: Tuple](m: Method[Params, ?, ?]): DefaultMap[Params] =
    new DefaultMap[Params](defaultMapValue(m.params))

object VarParams:
  type Values[T <: Tuple] <: Tuple = T match
    case EmptyTuple             => EmptyTuple
    case Param.Const[a] *: tail => Values[tail]
    case Param.Var[a] *: tail   => a *: Values[tail]

object AllParams:
  type Values[T <: Tuple] <: Tuple = T match
    case EmptyTuple             => EmptyTuple
    case Param.Const[a] *: tail => a *: Values[tail]
    case Param.Var[a] *: tail   => a *: Values[tail]
