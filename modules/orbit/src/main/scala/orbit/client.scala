package orbit.client

import orbit.*
import cats.Monad
import cats.syntax.all.*
import cats.MonadThrow
import cats.Parallel
import cats.Applicative

trait ClientBackend[F[_]]:
  def sendBatch(batch: Vector[Request]): F[Vector[Response]]

object ClientBackend:
  def fromRouter[F[_]: Applicative: Parallel](router: server.MethodRouter[F]): ClientBackend[F] =
    batch => router.dispatchMany(batch)

final case class Client[F[_]](backend: ClientBackend[F]) {
  def send[O](call: Call[O])(using MonadThrow[F]): F[O] =
    val batch = call.encodeBatch.runA(0).value
    backend.sendBatch(batch).flatMap { responses =>
      val result = responses.map(res => (res.id, res)).toMap
      MonadThrow[F].fromEither(call.decodeBatch(result).runA(0))
    }
}
