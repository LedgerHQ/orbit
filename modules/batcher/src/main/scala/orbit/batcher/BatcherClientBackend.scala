package orbit.batcher

import cats.effect.{Async, Resource}
import orbit.client.ClientBackend
import orbit.{JRPCVersion, Request, Response}
import cats.syntax.functor.*
import cats.syntax.traverse.*

import scala.concurrent.duration.*
import scala.language.postfixOps
import fs2.concurrent.Channel
import fs2.Pipe
import cats.syntax.all.*
import cats.effect.syntax.all.*
import cats.effect.*
import orbit.batcher.BatcherClientBackend.Settings.default

object BatcherClientBackend:

  /** Build an orbit client backend that automatically batches requests.
    *
    * Beware of the implications of using this backend:
    *   - call batches are reorganized and might actually be resulting in smaller batches depending on settings
    *   - under low pressure, latency will be `maxWaitTime + API latency`: this is best suited for background tasks
    *   - requests from call batches will be mixed together regardless of the method called
    *
    * @param settings
    *   see [[Settings]]
    * @param backend
    *   wrapped backend
    * @return
    *   Orbit backend
    */
  def apply[F[_]: Async](settings: Settings = default)(backend: ClientBackend[F]): Resource[F, ClientBackend[F]] =

    val consume: Pipe[F, Msg[F], Unit] =
      _.groupWithin(settings.maxBatchSize, settings.maxWaitTime)
        .map(chunk => chunk.zipWithIndex.toVector.map((msg, i) => (msg.req.copy(id = i), msg.reply, msg.req.id)).unzip3)
        .parEvalMap(settings.maxConcurrency) { (requests, replies, originalIds) =>
          backend
            .sendBatch(requests)
            .redeemWith(
              recover = error => replies.traverse_(_.complete(error.asLeft)),
              bind = _.traverse_ {
                case r: Response.Success => replies(r.id).complete(r.copy(id = originalIds(r.id)).asRight)
                case r: Response.Failure => replies(r.id).complete(r.copy(id = originalIds(r.id)).asRight)
              }
            )
        }

    Channel.bounded[F, Msg[F]](settings.maxQueueSize).toResource.flatMap { channel =>
      channel.stream.through(consume).compile.drain.background.as {
        new ClientBackend[F]:
          override given JRPCVersion                                          = settings.jrpcVersion
          override def sendBatch(batch: Vector[Request]): F[Vector[Response]] = batch
            .traverse(req => Msg.make(req).flatTap(channel.send))
            .flatMap(_.traverse(_.reply.get.rethrow))
      }
    }

  /** [[BatcherClientBackend]] configuration.
    *
    * @param maxWaitTime
    *   maximum time to wait for a batch to be filled before sending it
    * @param maxBatchSize
    *   maximum number of requests per batch (watch out for the maximum response size of the JSON-RPC API)
    * @param maxQueueSize
    *   maximum number of pending requests before submission is blocking
    * @param maxConcurrency
    *   maximum number of concurrent requests running at the same time
    */
  final case class Settings(
      maxWaitTime: FiniteDuration,
      maxBatchSize: Int,
      maxQueueSize: Int,
      maxConcurrency: Int,
      jrpcVersion: JRPCVersion
  )
  object Settings:
    val default: Settings = Settings(
      maxWaitTime = 1.second,
      maxBatchSize = 8,
      maxQueueSize = 1024,
      maxConcurrency = Int.MaxValue,
      jrpcVersion = JRPCVersion.V2
    )

  private final case class Msg[F[_]](req: Request, reply: Deferred[F, Either[Throwable, Response]])
  private object Msg:
    def make[F[_]: Concurrent](req: Request): F[Msg[F]] = Deferred[F, Either[Throwable, Response]].map(Msg(req, _))
