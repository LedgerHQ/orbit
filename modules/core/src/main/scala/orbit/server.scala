package orbit.server

import cats.syntax.all.*
import cats.{Applicative, CommutativeApplicative, Monad, MonadThrow, Parallel}
import io.circe.syntax.*
import io.circe.{Decoder, Json}
import orbit.*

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

}

object MethodRouter:

  given Decoder[EmptyTuple] = EmptyTuple.pure

  def apply[F[_]]: MethodRouter[F] = MethodRouter(Vector.empty)

trait Service[F[_]]:
  def handleBatch(requests: Vector[Request]): F[Vector[Response]]

  def handleSingle(request: Request): F[Response]

  def handle(request: Json)(using MonadThrow[F], JRPCVersion): F[Decoder.Result[Json]] =
    if request.isArray
    then request.as[Vector[Request]].traverse(batch => handleBatch(batch).map(_.asJson))
    else request.as[Request].traverse(single => handleSingle(single).map(_.asJson))

object Service:
  def sequential[F[_]: Applicative](router: MethodRouter[F]): Service[F] =
    new Service[F]:
      def handleBatch(requests: Vector[Request]): F[Vector[Response]] = requests.traverse(router.dispatch)
      def handleSingle(request: Request): F[Response]                 = router.dispatch(request)

  def parallel[F[_]: {Applicative, CommutativeApplicative, Monad}](router: MethodRouter[F]): Service[F] =
    given Parallel.Aux[F, F] = Parallel.identity[F]
    new Service[F]:
      def handleBatch(requests: Vector[Request]): F[Vector[Response]] = requests.parUnorderedTraverse(router.dispatch)
      def handleSingle(request: Request): F[Response]                 = router.dispatch(request)
