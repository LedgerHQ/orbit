package orbit.otel4s

import org.typelevel.otel4s.metrics.Counter
import org.typelevel.otel4s.metrics.Histogram
import java.util.concurrent.TimeUnit
import cats.effect.kernel.Resource.ExitCase
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.Attribute

import org.typelevel.otel4s.metrics.Meter
import cats.syntax.all.*

import orbit.client.*
import orbit.*
import cats.Applicative
import cats.effect.kernel.Resource
import cats.effect.kernel.MonadCancel

extension [F[_]](backend: ClientBackend[F])
  def instrumented(instruments: Instruments[F], shortPrint: ShortPrint)(using
      MonadCancel[F, Throwable]
  ): ClientBackend[F] =
    instrumentedImpl(backend, instruments, shortPrint)

case class Instruments[F[_]](
    tracer: Tracer[F],
    batchNumber: Counter[F, Long],
    batchDuration: Histogram[F, Long],
    requests: Counter[F, Long]
):
  def recordBatch(using Applicative[F]): Resource[F, Unit] =
    batchDuration
      .recordDuration(TimeUnit.MILLISECONDS)
      .onFinalizeCase:
        case ExitCase.Succeeded  =>
          batchNumber.inc(Attribute("status", "success"))
        case ExitCase.Errored(e) =>
          batchNumber.inc(Attribute("status", "error"), Attribute("error.class", e.getClass.getName))
        case ExitCase.Canceled   =>
          batchNumber.inc(Attribute("status", "canceled"))

object Instruments:

  def apply[F[_]](using F: Instruments[F]): Instruments[F] = F

  def init[F[_]: Tracer: Meter: Applicative]: F[Instruments[F]] =
    (
      Tracer[F].pure,
      Meter[F].counter[Long]("orbit.client.batch.number").create,
      Meter[F].histogram[Long]("orbit.client.batch.duration").create,
      Meter[F].counter[Long]("orbit.client.request.number").create
    ).mapN(Instruments.apply)

def instrumentedImpl[F[_]](inner: ClientBackend[F], instruments: Instruments[F], shortPrint: ShortPrint)(using
    MonadCancel[F, Throwable]
): ClientBackend[F] =

  def requestMetricsAttributes(req: Request): Vector[Attribute[?]] =
    Vector(
      Attribute("method", req.method)
    )

  def successMetricsAttributes(res: Response.Success): Vector[Attribute[?]] =
    Vector(
      Attribute("success", true)
    )

  def failureMetricsAttributes(res: Response.Failure): Vector[Attribute[?]] =
    Vector(
      Attribute("success", false),
      Attribute("error.code", res.error.code.toLong)
    )

  def responseMetricsAttributes(res: Response): Vector[Attribute[?]] =
    res match
      case res: Response.Success => successMetricsAttributes(res)
      case res: Response.Failure => failureMetricsAttributes(res)

  def requestEventAttributes(req: Request): Vector[Attribute[?]] =
    Vector(
      Attribute("method", req.method),
      Attribute("params", req.params.map(_.foldWith(shortPrint)).mkString("[", ", ", "]"))
    )

  def successEventAttributes(res: Response.Success): Vector[Attribute[?]] =
    Vector(
      Attribute("success", true),
      Attribute("result", res.result.foldWith(shortPrint))
    )

  def failureEventAttributes(res: Response.Failure): Vector[Attribute[?]] =
    Vector(
      Attribute("success", false),
      Attribute("error.code", res.error.code.toLong),
      Attribute("error.message", res.error.message),
      Attribute("error.data", res.error.data.map(_.noSpaces).getOrElse("<empty>"))
    )

  def responseEventAttributes(res: Response): Vector[Attribute[?]] =
    res match
      case res: Response.Success => successEventAttributes(res)
      case res: Response.Failure => failureEventAttributes(res)

  batch =>
    val requests = batch.map(req => req.id -> req).toMap
    instruments.tracer.span("orbit.client.sendBatch").use { span =>
      instruments.recordBatch.surround {
        inner.sendBatch(batch).flatTap { responses =>
          responses.traverse_ { res =>
            val metricsAttrs = requestEventAttributes(requests(res.id)) ++ responseEventAttributes(res)
            val eventAttrs   = requestMetricsAttributes(requests(res.id)) ++ responseMetricsAttributes(res)
            instruments.requests.inc(metricsAttrs) *> span.addEvent("orbit.client.exchange", eventAttrs)
          }

        }
      }
    }
