package orbit.server

import orbit.*
import cats.Applicative
import cats.Parallel
import cats.syntax.all.*
import cats.CommutativeMonad
import io.circe.Json
import io.circe.Decoder
import io.circe.syntax.*
import cats.MonadThrow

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
  given JRPCVersion = scala.compiletime.deferred
  def handleBatch(requests: Vector[Request]): F[Vector[Response]]
  def handleSingle(request: Request): F[Response]

  def handle(request: Json)(using MonadThrow[F]): F[Decoder.Result[Json]] =
    if request.isArray
    then request.as[Vector[Request]].traverse(batch => handleBatch(batch).map(_.asJson))
    else request.as[Request].traverse(single => handleSingle(single).map(_.asJson))

object Service:
  def sequential[F[_]: Applicative](router: MethodRouter[F], jsonrpc: JRPCVersion = JRPCVersion.V2): Service[F] =
    new Service[F]:
      override given JRPCVersion                                      = jsonrpc
      def handleBatch(requests: Vector[Request]): F[Vector[Response]] = requests.traverse(router.dispatch)
      def handleSingle(request: Request): F[Response]                 = router.dispatch(request)

  // Parallel.Aux[M, M] can not be found if M is CommutativeMonad
  // Even though the Monad[M] instance can be correctly resolved
  given [M[_]](using CommutativeMonad[M]): Parallel.Aux[M, M] = Parallel.identity[M]

  def parallel[F[_]](router: MethodRouter[F], jsonrpc: JRPCVersion = JRPCVersion.V2)(using
      CommutativeMonad[F]
  ): Service[F] =
    new Service[F]:
      override given JRPCVersion                                      = jsonrpc
      def handleBatch(requests: Vector[Request]): F[Vector[Response]] = requests.parUnorderedTraverse(router.dispatch)
      def handleSingle(request: Request): F[Response]                 = router.dispatch(request)
