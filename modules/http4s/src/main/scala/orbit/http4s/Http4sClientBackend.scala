package orbit.http4s

import cats.effect.Concurrent
import orbit.{Request, Response, given}
import orbit.client.ClientBackend
import org.http4s.Method.POST
import org.http4s.client.Client as Http4sClient
import org.http4s.Uri
import org.http4s.client
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.dsl.Http4sClientDsl

object Http4sClientBackend:

  def apply[F[_]: Concurrent](client: Http4sClient[F], uri: Uri): ClientBackend[F] =
    new ClientBackend[F]:
      val dsl = Http4sClientDsl[F]
      import dsl.*

      def sendBatch(batch: Vector[Request]): F[Vector[Response]] =
        client.fetchAs(POST(batch, uri))
