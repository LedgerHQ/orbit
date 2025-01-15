package orbit

import io.circe.Json
import io.circe.syntax.*
import io.circe.DecodingFailure
import io.circe.Encoder
import io.circe.Decoder
import cats.syntax.functor.*

sealed trait Message:
  def id: Int

final case class Request(id: Int, method: String, params: Vector[Json]) extends Message

enum Response extends Message:
  case Success(id: Int, result: Json)
  case Failure(id: Int, error: FailureData)

final case class FailureData(code: Int, message: String, data: Option[Json])

given Encoder[Request] = Encoder.instance: req =>
  Json.obj(
    "jsonrpc" := "2.0",
    "id"      := req.id,
    "method"  := req.method,
    "params"  := Json.fromValues(req.params)
  )

given Decoder[Response.Success] = Decoder.derived
given Decoder[FailureData]      = Decoder.derived
given Decoder[Response.Failure] = Decoder.derived
given Decoder[Response]         =
  Decoder[Response.Success].widen or
    Decoder[Response.Failure].widen
