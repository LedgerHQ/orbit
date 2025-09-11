package orbit.client

import orbit.*
import cats.syntax.all.*
import cats.MonadThrow
import cats.Applicative

trait ClientBackend[F[_]](using val jsonrpc: JRPCVersion):
  def sendBatch(batch: Vector[Request]): F[Vector[Response]]

  def withMaxBatchSize(size: Int)(using Applicative[F]): ClientBackend[F] =
    ClientBackend.withMaxBatchSize(size)(this)

object ClientBackend:
  def fromService[F[_]](service: server.Service[F], jsonrpc: JRPCVersion = JRPCVersion.`2.0`): ClientBackend[F] =
    new ClientBackend[F](using jsonrpc):
      def sendBatch(batch: Vector[Request]): F[Vector[Response]] = service.handleBatch(batch)

  def withMaxBatchSize[F[_]](size: Int)(inner: ClientBackend[F])(using Applicative[F]): ClientBackend[F] =
    new ClientBackend[F](using inner.jsonrpc):
      def sendBatch(batch: Vector[Request]): F[Vector[Response]] =
        batch.grouped(size).toVector.flatTraverse(inner.sendBatch)

final case class Client[F[_]](backend: ClientBackend[F]) {
  def sendEither[O](call: Call[O], jrpcVersion: JRPCVersion = JRPCVersion.`2.0`)(using
      Applicative[F]
  ): F[Either[Throwable, O]] =
    val batch = call.encodeBatch.runA(0).value

    // If the batch is empty, we skip network call
    val result = if batch.nonEmpty then backend.sendBatch(batch) else Vector.empty.pure

    result.map { responses =>
      val result = responses.map(res => (res.id, res)).toMap
      call.decodeBatch(result).runA(0)
    }

  def send[O](call: Call[O], jrpcVersion: JRPCVersion = JRPCVersion.`2.0`)(using MonadThrow[F]): F[O] =
    sendEither(call, jrpcVersion).rethrow
}
