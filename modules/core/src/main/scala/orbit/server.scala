package orbit.server

import cats.syntax.all.*
import cats.{Applicative, CommutativeApplicative, MonadThrow, Parallel}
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
      val data = FailureData.methodNotFound(s"Method not found (${request.method})", None)
      Response.Failure(request.id, data).pure

    request => table.getOrElse(request.method, orNotFound)(request)

}

object MethodRouter:

  given Decoder[EmptyTuple] = EmptyTuple.pure

  def apply[F[_]]: MethodRouter[F] = MethodRouter(Vector.empty)

trait Service[F[_]: MonadThrow]:
  protected val _maxBatchSize: Int = Defaults.maxBatchSize

  def handleSingle(request: Request): F[Response]
  def handleBatch(requests: Vector[Request]): F[Vector[Response]]

  private def _handleSingle(request: Request): F[Response]                 = handleSingle(request)
  private def _handleBatch(requests: Vector[Request]): F[Vector[Response]] = handleBatch(requests)

  def withMaxBatchSize(maxBatchSize: Int): Service[F] = new Service[F]:
    override protected val _maxBatchSize: Int                       = maxBatchSize
    def handleSingle(request: Request): F[Response]                 = _handleSingle(request)
    def handleBatch(requests: Vector[Request]): F[Vector[Response]] = _handleBatch(requests)

  def handle(request: Json)(using JRPCVersion): F[Decoder.Result[Json]] =
    if request.isArray
    then request.as[Vector[Request]].traverse(batch => handleBatch(batch).map(_.asJson))
    else request.as[Request].traverse(single => handleSingle(single).map(_.asJson))

object Service:
  private def defaultFailureData: FailureData                                       = FailureData.internalError("internal server error", None)
  private def batchLimitError(batchSize: Int, serverMaxBatchSize: Int): FailureData =
    FailureData(-32000, s"batch limit $serverMaxBatchSize exceeded, got $batchSize", None)

  def sequential[F[_]: MonadThrow](router: MethodRouter[F]): Service[F] =
    new Service[F]:
      def handleSingle(request: Request): F[Response] = router
        .dispatch(request)
        .handleError(_ => Response.Failure(request.id, defaultFailureData))

      def handleBatch(requests: Vector[Request]): F[Vector[Response]] =
        if requests.length <= _maxBatchSize then requests.traverse(handleSingle)
        else Vector(Response.Failure(-1, batchLimitError(requests.length, _maxBatchSize))).pure // TODO: None ?

  def parallel[M[_]: MonadThrow, F[_]](
      router: MethodRouter[M]
  )(using Parallel.Aux[M, F], CommutativeApplicative[F]): Service[M] =
    new Service[M]:
      def handleSingle(request: Request): M[Response] = router
        .dispatch(request)
        .handleError(_ => Response.Failure(request.id, defaultFailureData))

      def handleBatch(requests: Vector[Request]): M[Vector[Response]] =
        if requests.length <= _maxBatchSize then requests.parUnorderedTraverse(handleSingle)
        else Vector(Response.Failure(-1, batchLimitError(requests.length, _maxBatchSize))).pure // TODO: None ?
