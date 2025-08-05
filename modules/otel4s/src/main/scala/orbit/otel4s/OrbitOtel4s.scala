package orbit.otel4s

import org.typelevel.otel4s.metrics.Counter
import org.typelevel.otel4s.metrics.Histogram

import java.util.concurrent.TimeUnit
import cats.effect.kernel.Resource.ExitCase
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.semconv.experimental.attributes.RpcExperimentalAttributes.*
import org.typelevel.otel4s.semconv.attributes.OtelAttributes.*
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.metrics.Meter
import cats.syntax.all.*
import orbit.client.*
import orbit.*
import cats.Applicative
import cats.effect.kernel.Resource
import cats.effect.kernel.MonadCancel
import org.typelevel.otel4s.trace.StatusCode

extension [F[_]](backend: ClientBackend[F])
  def instrumented(instruments: Instruments[F], shortPrint: ShortPrint)(using
      MonadCancel[F, Throwable]
  ): ClientBackend[F] =
    instrumentedImpl(backend, instruments, shortPrint)

case class Instruments[F[_]](
    tracer: Tracer[F],
    batchCount: Counter[F, Long],
    batchDuration: Histogram[F, Long],
    requestCount: Counter[F, Long]
):
  def recordBatch(using Applicative[F]): Resource[F, Unit] =
    batchDuration
      .recordDuration(TimeUnit.MILLISECONDS)
      .onFinalizeCase:
        case ExitCase.Succeeded  =>
          batchCount.inc(Attribute("status", "success"))
        case ExitCase.Errored(e) =>
          batchCount.inc(Attribute("status", "error"), Attribute("error.class", e.getClass.getName))
        case ExitCase.Canceled   =>
          batchCount.inc(Attribute("status", "canceled"))

object Instruments:

  def apply[F[_]](using F: Instruments[F]): Instruments[F] = F

  def init[F[_]](prefix: String = "")(using Tracer[F], Meter[F], Applicative[F]): F[Instruments[F]] =
    // for units conventions, see https://opentelemetry.io/docs/specs/semconv/general/metrics/#instrument-units

    val batchNumber = Meter[F]
      .counter[Long](s"$prefix.orbit.client.batch.number")
      .withDescription("Number of network round trips (batches made by the client)")
      .withUnit("{batch}")

    val batchDuration = Meter[F]
      .histogram[Long](s"$prefix.orbit.client.batch.duration")
      .withDescription("Histogram of network round trips")
      .withUnit("ms")

    val requestNumber = Meter[F]
      .counter[Long](s"$prefix.orbit.client.request.number")
      .withDescription("Number of requests made by the client across all batches")
      .withUnit("{request}")

    (batchNumber.create, batchDuration.create, requestNumber.create).mapN(Instruments(Tracer[F], _, _, _))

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

  // see https://opentelemetry.io/docs/specs/semconv/rpc/json-rpc/
  def requestEventAttributes(req: Request): Vector[Attribute[?]] =
    Vector(
      Attribute(RpcSystem, "jsonrpc"),
      Attribute(RpcMethod, req.method),
      Attribute(RpcMessageType, RpcMessageTypeValue.Sent.value),
      Attribute(RpcMessageId, req.id.toLong),
      Attribute(RpcJsonrpcVersion, "2.0"),
      Attribute("rpc.jsonrpc.params", req.params.map(shortPrint.apply).mkString("[", ", ", "]"))
    )

  def successEventAttributes(res: Response.Success): Vector[Attribute[?]] =
    Vector(
      Attribute(OtelStatusCode, OtelStatusCodeValue.Ok.value),
      Attribute("result", shortPrint(res.result))
    )

  // see https://opentelemetry.io/docs/specs/semconv/rpc/json-rpc/
  def failureEventAttributes(res: Response.Failure): Vector[Attribute[?]] =
    Vector(
      Attribute(OtelStatusCode, OtelStatusCodeValue.Error.value),
      Attribute(RpcJsonrpcErrorCode, res.error.code.toLong),
      Attribute(RpcJsonrpcErrorMessage, res.error.message)
    ) ++ res.error.data.map(e => Attribute("rpc.jsonrpc.error_data", e.noSpaces))

  def responseEventAttributes(res: Response): Vector[Attribute[?]] =
    res match
      case res: Response.Success => successEventAttributes(res)
      case res: Response.Failure => failureEventAttributes(res)

  batch =>
    val requests = batch.map(req => req.id -> req).toMap
    instruments.tracer.span("orbit.client.sendBatch").use { span =>
      instruments.recordBatch.surround {
        inner
          .sendBatch(batch)
          .flatTap { responses =>
            Applicative[F].whenA(responses.forall(_.isInstanceOf[Response.Success]))(span.setStatus(StatusCode.Ok)) >>
              responses.traverse_ { res =>
                val req = requests(res.id)

                val metricsAttrs = requestMetricsAttributes(req) ++ responseMetricsAttributes(res)
                val eventAttrs   = requestEventAttributes(req) ++ responseEventAttributes(res)

                instruments.requestCount
                  .inc(metricsAttrs) >> span.addEvent("orbit.client.sendBatch.exchange", eventAttrs)
              }
          }
      }
    }
