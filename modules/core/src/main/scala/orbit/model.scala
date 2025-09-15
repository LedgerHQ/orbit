package orbit

import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import cats.syntax.all.*

enum JRPCVersion:
  case V1, V2

sealed trait Message:
  def id: Int

protected def ensureRPCVersion[A](decoder: Decoder[A])(using expectedVersion: JRPCVersion): Decoder[A] =
  expectedVersion match
    case JRPCVersion.V1 => decoder
    case JRPCVersion.V2 => Decoder.instance(_.downField("jsonrpc").as["2.0"]) *> decoder

protected def appendRPCVersion[A](encoder: Encoder.AsObject[A])(using
    expectedVersion: JRPCVersion
): Encoder.AsObject[A] =
  expectedVersion match
    case JRPCVersion.V1 => encoder
    case JRPCVersion.V2 => encoder.mapJsonObject(_.add("jsonrpc", Json.fromString("2.0")))

final case class Request(id: Int, method: String, params: Json) extends Message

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
