package orbit.fs2.data

import cats.effect.Concurrent
import cats.syntax.applicative.*
import cats.syntax.apply.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.foldable.*
import cats.syntax.option.*
import fs2.{Pipe, Stream}
import fs2.concurrent.Channel
import fs2.data.json.circe.*
import fs2.data.json.Token
import fs2.data.json.Token.*
import fs2.data.json.codec.deserialize
import fs2.data.json.jsonpath.filter
import fs2.data.json.jsonpath.literals.*
import fs2.data.json.wrap.*
import io.circe.Decoder
import scala.util.chaining.*

object fs2data:

  type JsonStream[F[_]] = Stream[F, Token]
  type JsonPipe[F[_]]   = Pipe[F, Token, Token]

  // apply pipes elementwise to container elements
  object elementwise:

    def perArrayElement[F[_]: Concurrent](pipe: JsonPipe[F]): JsonPipe[F] =
      _.through(unwrap.asArray)
        .map(_.through(pipe))
        .chunkAll
        .flatMap(_.fold)
        .through(wrap.asArray)

    def perObjectField[F[_]: Concurrent](pipe: String => JsonPipe[F]): JsonPipe[F] =
      _.through(unwrap.asObject)
        .map((key, s) => s.through(pipe(key)).through(wrap.asObjectField(key)))
        .chunkAll
        .flatMap(_.fold)
        .through(wrap.asObject)

    def forObjectField[F[_]: Concurrent](key: String)(pipe: JsonPipe[F]): JsonPipe[F] =
      perObjectField {
        case `key` => pipe
        case _     => identity
      }

  // fanout: turns a single stream into multiple streams elementwise
  object unwrap:

    def asArray[F[_]: Concurrent]: Pipe[F, Token, JsonStream[F]] =
      _.through(filter.unsafeRaw(jsonpath"$$[*]", maxNest = 0))

    def asObject[F[_]: Concurrent]: Pipe[F, Token, (String, JsonStream[F])] =

      final case class Field private (key: String, channel: Channel[F, Token], depth: Int = 0, out: Boolean = true):
        def noOutput: Field                 = copy(out = false)
        def increaseDepth: Field            = copy(depth = depth + 1)
        def decreaseDepth: Field            = copy(depth = depth - 1)
        def emit: Token => F[Option[Field]] = channel.send(_: Token).as(this.some)
        def close: F[Option[Field]]         = channel.close.void.as(this.some)

      object Field:
        def open(key: String): F[Option[Field]] =
          Channel.unbounded[F, Token].map(channel => apply(key, channel).some)

      _.evalScan(none[Field]) {
        case (None, Key(key))                                    => Field.open(key)
        case (None, _)                                           => none.pure
        case (Some(field), token @ StartObject)                  => field.noOutput.increaseDepth.emit(token)
        case (Some(field), token @ EndObject) if field.depth > 0 => field.noOutput.decreaseDepth.emit(token)
        case (Some(field), token @ EndObject)                    => field.noOutput.close
        case (Some(field), Key(key)) if field.depth == 0         => field.noOutput.close *> Field.open(key)
        case (Some(field), token)                                => field.noOutput.emit(token)
      }
        .flatMap(o => Stream.fromOption(o.filter(_.out)))
        .map(field => (field.key, field.channel.stream))

  // fanin: wraps a stream of elements with container tokens
  object wrap:

    def asArray[F[_]: Concurrent]: JsonPipe[F] =
      asTopLevelArray

    def asObject[F[_]: Concurrent]: JsonPipe[F] =
      Stream.emit(StartObject) ++ _ ++ Stream.emit(EndObject)

    def asObjectField[F[_]: Concurrent](key: String): JsonPipe[F] =
      Stream.emit(Key(key)) ++ _

  // peek: decode values while returning initial stream
  extension [F[_]: Concurrent](stream: JsonStream[F])

    def peekWith[A](pipe: Pipe[F, Token, A]): F[(A, JsonStream[F])] = for
      channel <- Channel.unbounded[F, Token]
      value   <- stream.broadcastThrough(channel.sendAll, pipe).compile.onlyOrError
    yield (value, channel.stream)

    def peekAs[A: Decoder]: F[(A, JsonStream[F])] =
      peekWith(deserialize[F, A])

    def emptyIf(pipe: Pipe[F, Token, Boolean]): JsonStream[F] =
      stream.peekWith(pipe).pipe(Stream.eval).flatMap {
        case (true, s)  => Stream.empty
        case (false, s) => s
      }
