package orbit

import io.circe.Json
import io.circe.syntax.*
import io.circe.Encoder
import io.circe.Decoder
import cats.syntax.functor.*
import io.circe.DecodingFailure

sealed trait Message:
  def id: Int

protected def appendRPCVersion[A](encoder: Encoder.AsObject[A]): Encoder.AsObject[A] =
  val version = "2.0".asJson
  encoder.mapJsonObject(_.add("jsonrpc", version))

protected def ensureRPCVersion[A](decoder: Decoder[A]): Decoder[A] =
  Decoder.instance: cursor =>
    def invalidVersion = DecodingFailure("Invalid jsonrpc version", cursor.history)
    for
      _     <- cursor.downField("jsonrpc").as[String].filterOrElse(_ == "2.0", invalidVersion)
      value <- decoder(cursor)
    yield value

final case class Request(id: Int, method: String, params: Vector[Json]) extends Message

object Request:
  given Encoder[Request] = appendRPCVersion(Encoder.AsObject.derived)
  given Decoder[Request] = ensureRPCVersion(Decoder.derived)

enum Response extends Message:
  case Success(id: Int, result: Json)
  case Failure(id: Int, error: FailureData)

final case class FailureData(code: Int, message: String, data: Option[Json])

object Response:

  given Decoder[FailureData] = Decoder.derived

  given Decoder[Response.Failure] = ensureRPCVersion(Decoder.derived)
  given Decoder[Response.Success] = ensureRPCVersion(Decoder.derived)

  given Encoder[FailureData] = Encoder.AsObject.derived

  given Encoder[Response.Failure] = appendRPCVersion(Encoder.AsObject.derived)
  given Encoder[Response.Success] = appendRPCVersion(Encoder.AsObject.derived)

  given Decoder[Response] = Decoder[Response.Success].widen or Decoder[Response.Failure].widen

  given Encoder[Response] = Encoder.instance:
    case res: Response.Success => res.asJson
    case res: Response.Failure => res.asJson
