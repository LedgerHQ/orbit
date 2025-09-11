package orbit.http4s

import cats.effect.*
import cats.syntax.either.*
import io.circe.*
import io.circe.literal.*
import munit.{CatsEffectSuite, Location}
import orbit.Call.Failure
import orbit.client.Client
import orbit.{Call, JRPCVersion, Method}
import org.http4s
import org.http4s.circe.*
import org.http4s.implicits.*

import scala.util.chaining.*
import io.circe.syntax.*

class Http4sClientBackendTest extends CatsEffectSuite:

  test("single call")(
    response = json"""[ { "id": 0, "result": { "foo":  "bar" } } ]""",
    expected = json"""{ "foo":  "bar" }""".asRight
  )

  private def test(name: String)(
      response: Json,
      expected: Either[Failure[Json], Json]
  )(using Location): Unit =
    test(name, JRPCVersion.`1.0`)(response, expected)
    test(name, JRPCVersion.`2.0`)(response, expected)

  private def test(name: String, jsonrpc: JRPCVersion)(response: Json, expected: Either[Failure[Json], Json])(using
      Location
  ): Unit =
    super.test(s"jsonrpc $jsonrpc - $name") {
      http4s
        .Response()
        .withEntity(response.mapArray(_.map(_.deepMerge(Json.obj("jsonrpc" -> jsonrpc.asJson)))))
        .pipe(http4s.HttpApp.pure[IO])
        .pipe(http4s.client.Client.fromHttpApp)
        .pipe(Http4sClientBackend(_, uri"/", jsonrpc))
        .pipe(Client.apply)
        .send(Method("test").output[Json].call)
        .assertEquals(expected)
    }
