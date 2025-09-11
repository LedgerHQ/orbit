package orbit.otel4s

import org.typelevel.otel4s.metrics.Counter
import org.typelevel.otel4s.metrics.Histogram

import java.util.concurrent.TimeUnit
import cats.effect.kernel.Resource.ExitCase
import org.typelevel.otel4s.trace.{SpanKind, StatusCode, Tracer}
import org.typelevel.otel4s.semconv.experimental.attributes.RpcExperimentalAttributes.*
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
    Vector(Attribute("method", req.method))

  def successMetricsAttributes(res: Response.Success): Vector[Attribute[?]] =
    Vector(Attribute("success", true))

  def failureMetricsAttributes(res: Response.Failure): Vector[Attribute[?]] =
    Vector(Attribute("success", false), Attribute("error.code", res.error.code.toLong))

  def responseMetricsAttributes(res: Response): Vector[Attribute[?]] =
    res match
      case res: Response.Success => successMetricsAttributes(res)
      case res: Response.Failure => failureMetricsAttributes(res)

  // see https://opentelemetry.io/docs/specs/semconv/rpc/json-rpc/
  def requestAttributes(req: Request): Vector[Attribute[?]] =
    Vector(
      Attribute(RpcSystem, "jsonrpc"),
      Attribute(RpcMethod, req.method),
      Attribute(RpcMessageType, RpcMessageTypeValue.Sent.value),
      Attribute(RpcMessageId, req.id.toLong),
      Attribute(RpcJsonrpcVersion, "2.0"),
      Attribute("rpc.jsonrpc.params", req.params.map(shortPrint.apply).mkString("[", ", ", "]"))
    )

  // see https://opentelemetry.io/docs/specs/semconv/rpc/json-rpc/
  def failureAttributes(error: FailureData): Vector[Attribute[?]] =
    Vector(
      Attribute(RpcJsonrpcErrorCode, error.code.toLong),
      Attribute(RpcJsonrpcErrorMessage, error.message)
    ) ++ error.data.map(e => Attribute("rpc.jsonrpc.error_data", e.noSpaces))

  def responseEventAttributes(res: Response): Vector[Attribute[?]] =
    res match
      case res: Response.Success => Vector.empty
      case res: Response.Failure => failureAttributes(res.error)

  new ClientBackend[F]:
    override given JRPCVersion                                          = inner.given_JRPCVersion
    override def sendBatch(batch: Vector[Request]): F[Vector[Response]] =
      val requests = batch.map(req => req.id -> req).toMap
      def spanOps  = instruments.tracer.spanBuilder("orbit.client.sendBatch").withSpanKind(SpanKind.Client).build
      instruments.recordBatch.surround {
        instruments.tracer.currentSpanContext.flatMap {
          case Some(context) if context.isValid && batch.size == 1 =>
            spanOps.use { span =>
              for
                _         <- span.addAttributes(requestAttributes(batch.head))
                responses <- inner.sendBatch(batch)
                _         <- responses.head match
                               case Response.Success(_, _)     => span.setStatus(StatusCode.Ok)
                               case Response.Failure(_, error) =>
                                 span.setStatus(StatusCode.Error) >> span.addAttributes(failureAttributes(error))

                metricsAttrs = requestMetricsAttributes(batch.head) ++ responseMetricsAttributes(responses.head)
                _           <- instruments.requestCount.inc(metricsAttrs)
              yield responses
            }
          case Some(context) if context.isValid                    =>
            spanOps.use { span =>
              inner.sendBatch(batch).flatTap {
                _.traverse_ { res =>
                  val req = requests(res.id)

                  val metricsAttrs = requestMetricsAttributes(req) ++ responseMetricsAttributes(res)
                  val eventAttrs   = responseEventAttributes(res)

                  instruments.requestCount.inc(metricsAttrs) >>
                    span.addEvent("orbit.client.sendBatch.exchange", eventAttrs)
                }
              }
            }
          case _                                                   =>
            inner.sendBatch(batch).flatTap {
              _.traverse_ { res =>
                val req          = requests(res.id)
                val metricsAttrs = requestMetricsAttributes(req) ++ responseMetricsAttributes(res)
                instruments.requestCount.inc(metricsAttrs)
              }
            }
        }
      }
