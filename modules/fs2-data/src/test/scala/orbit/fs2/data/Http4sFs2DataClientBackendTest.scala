package orbit.fs2.data

import io.circe.syntax.*
import cats.data.NonEmptyMap
import cats.effect.*
import cats.syntax.either.*
import fs2.data.json.{Token, jq}
import fs2.data.json.jq.Jq
import fs2.data.json.jq.literals.*
import io.circe.*
import io.circe.literal.*
import munit.{Assertions, CatsEffectAssertions, CatsEffectSuite, Location}
import orbit.Call.Failure
import orbit.client.Client
import orbit.fs2.data.Http4sFs2DataClientBackend.Filter
import orbit.fs2.data.fs2data.*
import orbit.{Call, JRPCVersion, Method}
import org.http4s
import org.http4s.circe.*
import org.http4s.implicits.*

import scala.util.chaining.*

class Http4sFs2DataClientBackendTest extends CatsEffectSuite, Assertions, CatsEffectAssertions:

  test("no filtering")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.Identity(),
    expected = json"""{ "foo":  "bar" }""".asRight
  )

  test("per batch filtering - identity")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.Batch(identity),
    expected = json"""{ "foo":  "bar" }""".asRight
  )

  test("per batch filtering - with jq transformation")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.Batch(jq"""[ .[] | { "jsonrpc": .jsonrpc, "id": .id, "result": .result.foo } ]""".asPipe),
    expected = json""""bar"""".asRight
  )

  test("per response filtering - identity")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.Response(identity),
    expected = json"""{ "foo":  "bar" }""".asRight
  )

  test("per response filtering - with jq transformation")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.Response(jq"""{ "jsonrpc": .jsonrpc, "id": .id, "result": .result.foo }""".asPipe),
    expected = json""""bar"""".asRight
  )

  test("per result filtering - identity")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.Result(identity),
    expected = json"""{ "foo":  "bar" }""".asRight
  )

  test("per result filtering - with jq transformation")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.Result(jq""".foo""".asPipe),
    expected = json""""bar"""".asRight
  )

  test("per method filtering - identity")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.PerMethod(NonEmptyMap.of("test" -> Filter.Identity())),
    expected = json"""{ "foo":  "bar" }""".asRight
  )

  test("per method filtering - with jq transformation per result")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.PerMethod(NonEmptyMap.of("test" -> Filter.Result(jq""".foo""".asPipe))),
    expected = json""""bar"""".asRight
  )

  test("per method filtering - with no matching filter")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    filter = Filter.PerMethod(NonEmptyMap.of("other" -> Filter.Result(jq""".foo""".asPipe))),
    expected = json"""{ "foo":  "bar" }""".asRight
  )

  test("application - filter out solana vote transactions")(
    response = json"""
      [
        {
          "jsonrpc": "2.0",
          "id": 0,
          "result": {
            "transactions": [
              { "transaction": { "message": { "instructions": [ { "programId": "NotVote" } ] } } },
              { "transaction": { "message": { "instructions": [ { "programId": "Vote" } ] } } },
              { "transaction": { "message": { "instructions": [ { "programId": "NotVote" }, { "programId": "Vote" } ] } } },
              { "transaction": { "message": { "instructions": [ { "programId": "Vote" }, { "programId": "NotVote" } ] } } },
              { "transaction": { "message": { "instructions": [ { "programId": "Vote" }, { "programId": "Vote" } ] } } }
            ]
          }
        }
      ]
    """,
    filter = Filter.PerMethod(NonEmptyMap.of("test" -> Filter.Result {
      elementwise.forObjectField("transactions") {
        elementwise.perArrayElement {
          _.emptyIf {
            _.through(jq"""[.transaction.message.instructions[].programId]""".asPipe).forall {
              case Token.StringValue("Vote") => true
              case Token.StringValue(_)      => false
              case _                         => true
            }
          }
        }
      }
    })),
    expected = json"""
      {
        "transactions": [
          { "transaction": { "message": { "instructions": [ { "programId": "NotVote" } ] } } },
          { "transaction": { "message": { "instructions": [ { "programId": "NotVote" }, { "programId": "Vote" } ] } } },
          { "transaction": { "message": { "instructions": [ { "programId": "Vote" }, { "programId": "NotVote" } ] } } }
        ]
      }
    """.asRight
  )

  private def test(name: String)(
      response: Json,
      filter: Filter[IO],
      expected: Either[Failure[Json], Json]
  )(using Location): Unit =
    test(name, JRPCVersion.`1.0`)(response, filter, expected)
    test(name, JRPCVersion.`2.0`)(response, filter, expected)

  private def test(name: String, jsonrpc: JRPCVersion)(
      response: Json,
      filter: Filter[IO],
      expected: Either[Failure[Json], Json]
  )(using Location): Unit =
    super.test(s"jsonrpc $jsonrpc - $name") {
      http4s
        .Response()
        .withEntity(response.mapArray(_.map(_.deepMerge(Json.obj("jsonrpc" -> jsonrpc.asJson)))))
        .pipe(http4s.HttpApp.pure[IO])
        .pipe(http4s.client.Client.fromHttpApp)
        .pipe(Http4sFs2DataClientBackend.filtered(_, uri"/", jsonrpc)(filter))
        .pipe(Client.apply)
        .send(Method("test").output[Json].call)
        .assertEquals(expected)
    }
