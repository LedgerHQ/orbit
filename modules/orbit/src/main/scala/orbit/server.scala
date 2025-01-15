package orbit.server

import orbit.*
import cats.Applicative

type AnyMethod = Method[?, ?, ?]

final case class MethodHandle[F[_]](method: AnyMethod, action: Request => F[Response])

final case class MethodRouter[F[_]](handles: Vector[MethodHandle[F]]) {
  def add(handle: MethodHandle[F]): MethodRouter[F] = copy(handles = handles.appended(handle))

  def dispatch(using F: Applicative[F]): Request => F[Response] =
    val table = handles.map(handle => (handle.method.name, handle.action)).toMap

    def orNotFound(request: Request): F[Response] =
      val data = FailureData(-32601, s"Method not found (${request.method})", None)
      F.pure(Response.Failure(request.id, data))

    request => table.getOrElse(request.method, orNotFound)(request)
}
