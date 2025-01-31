package orbit.http4s

import orbit.server.*
import cats.effect.Concurrent
import cats.syntax.all.*
import org.http4s.circe.CirceEntityCodec.*
import orbit.Request as OrbitRequest
import orbit.given
import org.http4s.*
import org.http4s.circe.*
import io.circe.*

object Http4sServer extends CirceEntityDecoder, CirceEntityEncoder {
  def routes[F[_]](service: Service[F])(using Concurrent[F]): HttpRoutes[F] =
    HttpRoutes.of {
      case req if req.method == Method.POST && req.pathInfo.isEmpty =>
        for
          requests  <- req.as[Vector[OrbitRequest]]
          responses <- service.handleBatch(requests)
        yield Response[F](Status.Ok).withEntity(responses)
    }
}
