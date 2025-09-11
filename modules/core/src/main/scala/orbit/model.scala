package orbit

import io.circe.{Decoder, DecodingFailure, Encoder, Json}
import io.circe.syntax.*
import cats.syntax.either.*
import cats.syntax.functor.*
import scala.util.Try

enum JRPCVersion(val strValue: String):
  case `1.0` extends JRPCVersion("1.0")
  case `2.0` extends JRPCVersion("2.0")

object JRPCVersion:
  given Encoder[JRPCVersion] = Encoder.encodeString.contramap(_.strValue)
  given Decoder[JRPCVersion] =
    Decoder.decodeString.emap(str => Try(JRPCVersion.valueOf(str)).toEither.leftMap(_.getMessage))

sealed trait Message:
  def id: Int

protected def ensureRPCVersion[A](decoder: Decoder[A])(using expectedVersion: JRPCVersion): Decoder[A] =
  Decoder.instance: cursor =>
    for
      _     <- cursor
                 .downField("jsonrpc")
                 .as[Option[JRPCVersion]]
                 .filterOrElse(
                   {
                     case Some(version) if expectedVersion == version  => true
                     case None if expectedVersion == JRPCVersion.`1.0` => true
                     case _                                            => false
                   },
                   DecodingFailure("Invalid jsonrpc version", cursor.history)
                 )
      value <- decoder(cursor)
    yield value

protected def appendRPCVersion[A](encoder: Encoder.AsObject[A])(using
    expectedVersion: JRPCVersion
): Encoder.AsObject[A] =
  expectedVersion match
    case JRPCVersion.`1.0` => encoder.mapJsonObject(_.add("jsonrpc", "1.0".asJson))
    case JRPCVersion.`2.0` => encoder.mapJsonObject(_.add("jsonrpc", "2.0".asJson))

final case class Request(id: Int, method: String, params: Vector[Json]) extends Message

object Request:
  given (using JRPCVersion): Encoder[Request] = appendRPCVersion(Encoder.AsObject.derived)
  given (using JRPCVersion): Decoder[Request] = ensureRPCVersion(Decoder.derived)

enum Response extends Message:
  case Success(id: Int, result: Json)
  case Failure(id: Int, error: FailureData)

final case class FailureData(code: Int, message: String, data: Option[Json])

object Response:

  given Decoder[FailureData] = Decoder.derived

  given (using JRPCVersion): Decoder[Response.Failure] = ensureRPCVersion(Decoder.derived)
  given (using JRPCVersion): Decoder[Response.Success] = ensureRPCVersion(Decoder.derived)

  given Encoder[FailureData] = Encoder.AsObject.derived

  given (using JRPCVersion): Encoder[Response.Failure] = appendRPCVersion(Encoder.AsObject.derived)
  given (using JRPCVersion): Encoder[Response.Success] = appendRPCVersion(Encoder.AsObject.derived)

  given (using JRPCVersion): Decoder[Response] = Decoder[Response.Success].widen `or` Decoder[Response.Failure].widen

  given (using JRPCVersion): Encoder[Response] = Encoder.instance:
    case res: Response.Success => res.asJson
    case res: Response.Failure => res.asJson
