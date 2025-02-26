package orbit.client

import orbit.*
import org.typelevel.otel4s.metrics.Meter
import cats.syntax.all.*
import cats.MonadThrow
import cats.Applicative
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.Attribute
import io.circe.*

trait ClientBackend[F[_]]:
  def sendBatch(batch: Vector[Request]): F[Vector[Response]]

  def withMaxBatchSize(size: Int)(using Applicative[F]): ClientBackend[F] =
    ClientBackend.withMaxBatchSize(size)(this)

  def withMetrics(meter: Meter[F]): ClientBackend[F] =
    ClientBackend.withMetrics(meter)(this)

  def withTracing(tracer: Tracer[F])(using MonadThrow[F]): ClientBackend[F] =
    ClientBackend.withTracing(tracer)(this)

object ClientBackend:
  def fromService[F[_]](service: server.Service[F]): ClientBackend[F] =
    batch => service.handleBatch(batch)

  def withMaxBatchSize[F[_]](size: Int)(inner: ClientBackend[F])(using Applicative[F]): ClientBackend[F] =
    batch => batch.grouped(size).toVector.flatTraverse(inner.sendBatch)

  def withMetrics[F[_]](meter: Meter[F])(inner: ClientBackend[F]): ClientBackend[F] = ???

  def withTracing[F[_]](tracer: Tracer[F])(inner: ClientBackend[F])(using MonadThrow[F]): ClientBackend[F] =

    def requestAttributes(req: Request): Vector[Attribute[?]] =
      Vector(
        Attribute("method", req.method),
        Attribute("params", req.params.map(_.noSpaces).mkString("[", ", ", "]"))
      )

    val succintPrint: Json.Folder[String] =
      val MAX_LENGTH = 64
      new Json.Folder[String]:
        def onNull: String                       = "null"
        def onBoolean(value: Boolean): String    = value.toString
        def onNumber(value: JsonNumber): String  = value.toString
        def onString(value: String): String      =
          if value.length > MAX_LENGTH then s"${value.take(MAX_LENGTH)}...(${value.length} chars)"
          else value
        def onArray(value: Vector[Json]): String = "<array>"
        def onObject(value: JsonObject): String  = "<object>"

    def successAttributes(res: Response.Success): Vector[Attribute[?]] =
      Vector(
        Attribute("success", true),
        Attribute("result", res.result.foldWith(succintPrint))
      )

    def failureAttributes(res: Response.Failure): Vector[Attribute[?]] =
      Vector(
        Attribute("success", false),
        Attribute("error.code", res.error.code.toLong),
        Attribute("error.message", res.error.message),
        Attribute("error.data", res.error.data.map(_.noSpaces).getOrElse("<empty>"))
      )

    def responseAttributes(res: Response): Vector[Attribute[?]] =
      res match
        case res: Response.Success => successAttributes(res)
        case res: Response.Failure => failureAttributes(res)

    batch =>
      val requests = batch.map(req => req.id -> req).toMap
      tracer.span("orbit.client.sendBatch").use { span =>
        inner.sendBatch(batch).flatTap { responses =>
          responses.traverse_ { res =>
            val attrs = requestAttributes(requests(res.id)) ++ responseAttributes(res)
            span.addEvent("orbit.client.exchange", attrs)
          }
        }
      }

final case class Client[F[_]](backend: ClientBackend[F]) {
  def sendEither[O](call: Call[O])(using Applicative[F]): F[Either[Throwable, O]] =
    val batch = call.encodeBatch.runA(0).value

    // If the batch is empty, we skip network call
    val result = if batch.nonEmpty then backend.sendBatch(batch) else Vector.empty.pure

    result.map { responses =>
      val result = responses.map(res => (res.id, res)).toMap
      call.decodeBatch(result).runA(0)
    }

  def send[O](call: Call[O])(using MonadThrow[F]): F[O] =
    sendEither(call).rethrow
}
