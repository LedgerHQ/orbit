package orbit.http4s

import orbit.server.*
import cats.effect.Concurrent
import cats.syntax.all.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.*
import org.http4s.circe.*
import io.circe.*
import orbit.JRPCVersion

object Http4sServer extends CirceEntityDecoder, CirceEntityEncoder {
  def routes[F[_]](service: Service[F], version: JRPCVersion)(using Concurrent[F]): HttpRoutes[F] =
    given JRPCVersion = version
    HttpRoutes.of {
      case req if req.method == Method.POST && req.pathInfo.isEmpty =>
        req.as[Json].flatMap(service.handle).map {
          case Right(json) => Response[F](Status.Ok).withEntity(json)
          case Left(error) => Response[F](Status.BadRequest).withEntity(error.message)
        }
    }
}
