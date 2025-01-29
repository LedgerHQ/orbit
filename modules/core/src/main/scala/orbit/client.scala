package orbit.client

import orbit.*
import cats.syntax.all.*
import cats.MonadThrow
import cats.Parallel
import cats.Applicative
import cats.Functor

trait ClientBackend[F[_]]:
  def sendBatch(batch: Vector[Request]): F[Vector[Response]]

object ClientBackend:
  def fromRouter[F[_]](router: server.MethodRouter[F])(using Applicative[F], Parallel[F]): ClientBackend[F] =
    batch => router.dispatchMany(batch)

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
