package orbit.client

import orbit.*
import cats.syntax.all.*
import cats.MonadThrow
import cats.Functor

trait ClientBackend[F[_]]:
  def sendBatch(batch: Vector[Request]): F[Vector[Response]]

object ClientBackend:
  def fromService[F[_]](service: server.Service[F]): ClientBackend[F] =
    batch => service.handleBatch(batch)

final case class Client[F[_]](backend: ClientBackend[F]) {

  def sendEither[O](call: Call[O])(using Functor[F]): F[Either[Throwable, O]] =
    val batch = call.encodeBatch.runA(0).value
    backend.sendBatch(batch).map { responses =>
      val result = responses.map(res => (res.id, res)).toMap
      call.decodeBatch(result).runA(0)
    }

  def send[O](call: Call[O])(using MonadThrow[F]): F[O] =
    sendEither(call).rethrow
}
