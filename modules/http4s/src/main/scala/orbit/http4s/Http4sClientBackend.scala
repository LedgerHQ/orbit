package orbit.http4s

import cats.effect.Concurrent
import cats.syntax.traverse.*
import cats.syntax.parallel.*
import orbit.{Request, Response, given}
import orbit.client.ClientBackend
import org.http4s.Method.POST
import org.http4s.client.Client as Http4sClient
import org.http4s.Uri
import org.http4s.client
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.dsl.Http4sClientDsl
import cats.effect.kernel.instances.spawn.*

object Http4sClientBackend:

  private trait Backend[F[_]] extends ClientBackend[F], Http4sClientDsl[F]

  def apply[F[_]: Concurrent](client: Http4sClient[F], uri: Uri): ClientBackend[F] =
    sequential(client, uri)

  def sequential[F[_]: Concurrent](client: Http4sClient[F], uri: Uri): ClientBackend[F] = new Backend[F]:
    override def sendBatch(batch: Vector[Request]): F[Vector[Response]] =
      batch.map(POST(_, uri)).traverse(client.fetchAs)

  def parallel[F[_]: Concurrent](client: Http4sClient[F], uri: Uri): ClientBackend[F] = new Backend[F]:
    override def sendBatch(batch: Vector[Request]): F[Vector[Response]] =
      batch.map(POST(_, uri)).parTraverse(client.fetchAs)
