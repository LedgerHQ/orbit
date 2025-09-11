package orbit.http4s

import cats.effect.Concurrent
import orbit.{JRPCVersion, Request, Response}
import orbit.client.ClientBackend
import org.http4s.Method.POST
import org.http4s.client.Client as Http4sClient
import org.http4s.Uri
import org.http4s.client
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.dsl.Http4sClientDsl

object Http4sClientBackend:

  def apply[F[_]: Concurrent](
      client: Http4sClient[F],
      uri: Uri,
      jsonrpc: JRPCVersion = JRPCVersion.V2
  ): ClientBackend[F] =
    val dsl = Http4sClientDsl[F]
    import dsl.*

    new ClientBackend[F]:
      override given JRPCVersion                                          = jsonrpc
      override def sendBatch(batch: Vector[Request]): F[Vector[Response]] = client.fetchAs(POST(batch, uri))
