package orbit.batcher

import cats.{Functor, Parallel}
import cats.effect.{Async, Resource}
import orbit.client.ClientBackend
import com.filippodeluca.batcher.Batcher
import orbit.{Request, Response}
import cats.syntax.functor.*
import cats.syntax.parallel.*

import scala.concurrent.duration.*
import scala.language.postfixOps

object BatcherClientBackend:

  /** Build an orbit client backend that automatically batches requests using [[https://github.com/filosganga/batcher]].
    *
    * Beware of the implications of using this backend:
    *   - call batches are reorganized and might actually be resulting in smaller batches depending on settings
    *   - under low pressure, latency will be `linger + API latency`: this is best suited for background tasks
    *   - requests from call batches will be mixed together regardless of the method called
    *
    * @param maxConcurrency
    *   maximum number of concurrent requests running at the same time
    * @param maxBatchSize
    *   maximum number of requests per batch (watch out for the maximum response size of the JSON-RPC API)
    * @param linger
    *   maximum time to wait for a batch to be filled before sending it
    * @param backend
    *   wrapped backend
    * @return
    *   Orbit backend
    */
  def apply[F[_]: { Async, Parallel }](
      maxConcurrency: Int = Int.MaxValue,
      maxBatchSize: Int = 8,
      linger: FiniteDuration = 1 second
  )(backend: ClientBackend[F]): Resource[F, ClientBackend[F]] =
    Batcher
      .resource(maxConcurrency, maxBatchSize, linger)(IndexedSeqClientBackend(backend).sendBatch)
      .map(batcher => _.parTraverse(batcher.apply))

  private final case class IndexedSeqClientBackend[F[_]: Functor](backend: ClientBackend[F]):
    def sendBatch(batch: IndexedSeq[Request]): F[IndexedSeq[Response]] =
      backend.sendBatch(batch.toVector).map(_.toIndexedSeq)
