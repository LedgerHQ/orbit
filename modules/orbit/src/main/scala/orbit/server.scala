package orbit.server

import orbit.*
import cats.Applicative
import cats.Parallel
import cats.syntax.all.*

type AnyMethod = Method[?, ?, ?]

final case class MethodHandle[F[_]](method: AnyMethod, action: Request => F[Response])

final case class MethodRouter[F[_]](handles: Vector[MethodHandle[F]]) {
  def add(handle: MethodHandle[F]): MethodRouter[F] = copy(handles = handles.appended(handle))

  def dispatch(using Applicative[F]): Request => F[Response] =
    val table = handles.map(handle => (handle.method.name, handle.action)).toMap

    def orNotFound(request: Request): F[Response] =
      val data = FailureData(-32601, s"Method not found (${request.method})", None)
      Response.Failure(request.id, data).pure

    request => table.getOrElse(request.method, orNotFound)(request)

  def dispatchMany(using Parallel[F], Applicative[F]): Vector[Request] => F[Vector[Response]] =
    requests => requests.parTraverse(dispatch)

}

object MethodRouter:
  def apply[F[_]]: MethodRouter[F] = MethodRouter(Vector.empty)
