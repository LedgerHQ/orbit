package orbit.fs2.data

import cats.data.NonEmptyMap
import cats.syntax.flatMap.*
import cats.effect.Concurrent
import orbit.{JRPCVersion, Request, Response}
import orbit.client.ClientBackend
import orbit.fs2.data.filters.*
import orbit.fs2.data.fs2data.JsonPipe
import fs2.Stream
import fs2.data.json.Token
import fs2.data.json.circe.*
import fs2.data.json.codec.deserialize
import org.http4s.Method.POST
import org.http4s.client.Client as Http4sClient
import org.http4s.Uri
import org.http4s.client.dsl.Http4sClientDsl
import org.http4s.circe.CirceEntityEncoder.*
import org.http4s.fs2data.json.*

object Http4sFs2DataClientBackend:

  /** Build an `http4s` client backend that streaming decodes JSON response using `fs2-data` before deserializing into
    * `circe`'s [[Json]] type.
    *
    * @param client
    *   `http4s` client
    * @param uri
    *   JSON-RPC endpoint
    * @return
    *   an `orbit` [[ClientBackend]]
    */
  def apply[F[_]: Concurrent](client: Http4sClient[F], uri: Uri, jsonrpc: JRPCVersion): ClientBackend[F] =
    filtered(client, uri, jsonrpc)(Filter.Identity())

  /** Build an `http4s` client backend that streaming decodes JSON response using `fs2-data` and runs it through a
    * filtering pipe before deserializing into `circe`'s [[Json]] type.
    *
    * This allows to filter out unneeded data on the fly instead of holding it all deserialized in memory.
    *
    * @param client
    *   `http4s` client
    * @param uri
    *   JSON-RPC endpoint
    * @param filter
    *   Defines strategy for filtering the JSON-RPC response JSON stream
    * @return
    *   an `orbit` [[ClientBackend]]
    */
  def filtered[F[_]: Concurrent](client: Http4sClient[F], uri: Uri, jsonrpc: JRPCVersion)(
      filter: Filter[F]
  ): ClientBackend[F] =
    filtered(client, uri, jsonrpc)(toBatchToPipe(filter))

  /** Build an `http4s` client backend that streaming decodes JSON response using `fs2-data` and runs it through a
    * filtering pipe before deserializing into `circe`'s [[Json]] type.
    *
    * This allows to filter out unneeded data on the fly instead of holding it all deserialized in memory.
    *
    * @param client
    *   `http4s` client
    * @param uri
    *   JSON-RPC endpoint
    * @param pipe
    *   function that provides a pipe for filtering the JSON-RPC response JSON stream for a given request
    * @return
    *   an `orbit` [[ClientBackend]]
    */
  def filtered[F[_]: Concurrent](client: Http4sClient[F], uri: Uri, jsonrpc: JRPCVersion)(
      pipe: BatchToJsonPipe[F]
  ): ClientBackend[F] =
    val dsl = Http4sClientDsl[F]
    import dsl.*

    new ClientBackend[F]:
      override given JRPCVersion                                          = jsonrpc
      override def sendBatch(batch: Vector[Request]): F[Vector[Response]] =
        client.run(POST(batch, uri)).use { response =>
          response.as[Stream[F, Token]].flatMap {
            _.through(pipe(batch))
              .through(deserialize[F, Vector[Response]])
              .compile
              .onlyOrError
          }
        }

  /** Defines [[Http4sFs2DataClientBackend]]'s JSON response filtering pipe. */
  enum Filter[F[_]]:

    /** Apply no filtering to the response. */
    case Identity() extends Filter[F], Filter.Single

    /** Apply pipe once to the raw response for the whole batch.
      *
      * Example input:
      * {{{
      *   [
      *     { "jsonrpc": "2.0", "id": 0, "result": { "foo":  "bar" } },
      *     { "jsonrpc": "2.0", "id": 1, "result": 42 },
      *     { "jsonrpc": "2.0", "id": 2, "error": { "code": -32601, "message": "Method not found", data: null } }
      *   ]
      * }}}
      *
      * Output must be a well-formed JSON-RPC response array.
      */
    case Batch(pipe: JsonPipe[F])

    /** Apply pipe to each raw response.
      *
      * Example inputs:
      * {{{
      *   { "jsonrpc": "2.0", "id": 0, "result": { "foo":  "bar" } }
      * }}}
      * or:
      * {{{
      *   { "jsonrpc": "2.0", "id": 0, "error": { "code": -32601, "message": "Method not found", data: null } }
      * }}}
      *
      * Output must be a well-formed JSON-RPC response.
      */
    case Response(pipe: JsonPipe[F]) extends Filter[F]

    /** Apply pipe to each successful response's `result` field.
      *
      * Example input:
      * {{{
      *   { "foo":  "bar" }
      * }}}
      */
    case Result(pipe: JsonPipe[F]) extends Filter[F], Filter.Single

    /** Apply filter based on request method.
      *
      * If map does not contain for the method, no filtering is applied.
      */
    case PerMethod(methods: NonEmptyMap[String, Filter[F] & Filter.Single])

  object Filter:
    trait Single
