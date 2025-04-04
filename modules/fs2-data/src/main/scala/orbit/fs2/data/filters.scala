package orbit.fs2.data

import orbit.fs2.data.Http4sFs2DataClientBackend.Filter
import orbit.fs2.data.fs2data.*
import cats.syntax.option.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.applicative.*
import cats.data.NonEmptyMap
import cats.effect.Concurrent
import io.circe.Decoder
import fs2.Stream
import orbit.Request

private object filters:

  type BatchToJsonPipe[F[_]] = Vector[Request] => JsonPipe[F]

  private object jsonrpc:
    val id     = "id"
    val result = "result"

  def toBatchToPipe[F[_]: Concurrent]: Filter[F] => BatchToJsonPipe[F] =
    case Filter.Identity()         => _ => identity
    case Filter.Batch(pipe)        => _ => pipe
    case Filter.Response(pipe)     => _ => perResponse(pipe)
    case Filter.Result(pipe)       => _ => perResult(pipe)
    case Filter.PerMethod(methods) => perMethod(methods)

  private def perResponse[F[_]: Concurrent](pipe: JsonPipe[F]): JsonPipe[F] =
    elementwise.perArrayElement(pipe)

  private def perResult[F[_]: Concurrent](pipe: JsonPipe[F]): JsonPipe[F] =
    perResponse {
      elementwise.forObjectField(jsonrpc.result)(pipe)
    }

  private def perMethod[F[_]: Concurrent](filters: NonEmptyMap[String, Filter[F] & Filter.Single]): BatchToJsonPipe[F] =
    requests =>
      val methodById = requests.map(r => (r.id, r.method)).toMap
      perId {
        methodById.get(_).flatMap(filters.lookup).fold[JsonPipe[F]](identity) {
          case Filter.Identity()   => identity
          case Filter.Result(pipe) => pipe
        }
      }

  private def perId[F[_]: Concurrent](pipeById: Int => JsonPipe[F]): JsonPipe[F] =
    perResponse { stream =>
      for
        inputFields    <- stream.through(unwrap.asObject).chunkAll
        (id, idStream) <- Stream.chunk(inputFields).evalMapFilter[F, (Int, JsonStream[F])] {
                            case (_ @jsonrpc.id, s) => s.peekAs[Int].map(_.some)
                            case _                  => none.pure
                          }
        outputFields    = inputFields.foldMap {
                            case (key @ jsonrpc.id, _)     => idStream.through(wrap.asObjectField(key))
                            case (key @ jsonrpc.result, s) => s.through(pipeById(id)).through(wrap.asObjectField(key))
                            case (key, s)                  => s.through(wrap.asObjectField(key))
                          }
        outputObject   <- outputFields.through(wrap.asObject)
      yield outputObject
    }
