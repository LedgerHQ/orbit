package orbit.http4s

import cats.effect.Concurrent
import cats.syntax.traverse.*
import cats.syntax.parallel.*
import orbit.given
import orbit.client.ClientBackend
import org.http4s.Method.POST
import org.http4s.client.Client as Http4sClient
import org.http4s.Uri
import org.http4s.client
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.dsl.Http4sClientDsl
import cats.effect.kernel.instances.spawn.*

object Http4sClientBackend:

  def apply[F[_]: Concurrent](client: Http4sClient[F], uri: Uri): ClientBackend[F] =
    sequential(client, uri)
  
  def sequential[F[_]: Concurrent](client: Http4sClient[F], uri: Uri): ClientBackend[F] =
    object dsl extends Http4sClientDsl[F]
    import dsl.*
    _.map(POST(_, uri)).traverse(client.fetchAs)

  def parallel[F[_]: Concurrent](client: Http4sClient[F], uri: Uri): ClientBackend[F] =
    object dsl extends Http4sClientDsl[F]
    import dsl.*
    _.map(POST(_, uri)).parTraverse(client.fetchAs)
