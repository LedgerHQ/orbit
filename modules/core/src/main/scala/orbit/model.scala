package orbit

import io.circe.*
import io.circe.Decoder.Result
import io.circe.syntax.*

enum JRPCVersion(val strValue: String):
  case V1 extends JRPCVersion("1.0")
  case V2 extends JRPCVersion("2.0")

object JRPCVersion:
  given Encoder[JRPCVersion] = Encoder.encodeString.contramap(_.strValue)
  given Decoder[JRPCVersion] = Decoder.decodeString.emap {
    case "1.0"   => Right(V1)
    case "2.0"   => Right(V2)
    case unknown => Left(s"unknown JRPC version: $unknown")
  }

sealed trait Message:
  def id: Int // TODO: Should be Option[Int] to handle global batch errors (i.e. batch limit exceeded)

protected def ensureRPCVersion[A](decoder: Decoder[A])(using expectedVersion: JRPCVersion): Decoder[A] =
  expectedVersion match
    case JRPCVersion.V1 => decoder
    case JRPCVersion.V2 =>
      Decoder.instance: cursor =>
        for
          _     <- cursor
                     .downField("jsonrpc")
                     .as[JRPCVersion]
                     .filterOrElse(_ == JRPCVersion.V2, DecodingFailure("Invalid jsonrpc version", cursor.history))
          value <- decoder(cursor)
        yield value

protected def appendRPCVersion[A](encoder: Encoder.AsObject[A])(using
    expectedVersion: JRPCVersion
): Encoder.AsObject[A] =
  expectedVersion match
    case JRPCVersion.V1 => encoder
    case JRPCVersion.V2 => encoder.mapJsonObject(_.add("jsonrpc", JRPCVersion.V2.asJson))

final case class Request(id: Int, method: String, params: Json) extends Message

object Request:
  given (using JRPCVersion): Encoder[Request] = appendRPCVersion(Encoder.AsObject.derived)
  given (using JRPCVersion): Decoder[Request] = ensureRPCVersion(Decoder.derived)

enum Response extends Message:
  case Success(id: Int, result: Json)
  case Failure(id: Int, error: FailureData)

final case class FailureData(code: Int, message: String, data: Option[Json])

object FailureData:
  def invalidRequest(message: String, data: Option[Json])    = FailureData(-32600, message, data)
  def methodNotFound(message: String, data: Option[Json])    = FailureData(-32601, message, data)
  def invalidParameters(message: String, data: Option[Json]) = FailureData(-32602, message, data)
  def internalError(message: String, data: Option[Json])     = FailureData(-32603, message, data)
  def parseError(message: String, data: Option[Json])        = FailureData(-32700, message, data)

object Response:

  given Decoder[FailureData] = Decoder.derived

  private val errorV1Decoder = new Decoder[FailureData] {
    override def apply(c: HCursor): Result[FailureData] =
      val code    = c.get[Int]("code").getOrElse(-32077)
      val message = c.get[String]("message").getOrElse("Could not parse the V1 error as jsonrpcV2 error")
      Right(FailureData(code, message, c.focus))
  }

  private val failureV1Decoder = new Decoder[Response.Failure] {
    override def apply(c: HCursor): Result[Response.Failure] =
      for
        id    <- c.get[Int]("id")
        error <- c.get("error")(using errorV1Decoder)
      yield Response.Failure(id, error)
  }

  given (using jrpcVersion: JRPCVersion): Decoder[Response.Failure] = ensureRPCVersion {
    jrpcVersion match {
      case JRPCVersion.V1 => Decoder.derived[Response.Failure] `or` failureV1Decoder
      case JRPCVersion.V2 => Decoder.derived
    }
  }
  given (using JRPCVersion): Decoder[Response.Success]              = ensureRPCVersion(Decoder.derived)

  given Encoder[FailureData] = Encoder.AsObject.derived

  given (using JRPCVersion): Encoder[Response.Failure] = appendRPCVersion(Encoder.AsObject.derived)
  given (using JRPCVersion): Encoder[Response.Success] = appendRPCVersion(Encoder.AsObject.derived)

  given (using jrpc: JRPCVersion): Decoder[Response] = cursor =>
    val hasResult = cursor.downField("result").focus.exists(_ != Json.Null)
    val hasError  = cursor.downField("error").focus.exists(_ != Json.Null)
    (hasResult, hasError) match
      case (true, false)  => cursor.as[Response.Success]
      case (false, true)  => cursor.as[Response.Failure]
      case (true, true)   => Left(DecodingFailure("Response cannot have both result and error", cursor.history))
      case (false, false) => Left(DecodingFailure("Response must have either result or error", cursor.history))

  given (using JRPCVersion): Encoder[Response] = Encoder.instance:
    case res: Response.Success => res.asJson
    case res: Response.Failure => res.asJson
