package orbit.http4s

import cats.effect.*
import cats.syntax.either.*
import io.circe.*
import io.circe.literal.*
import munit.{CatsEffectSuite, Location}
import orbit.Call.Failure
import orbit.client.Client
import orbit.{Call, Method}
import org.http4s
import org.http4s.circe.*
import org.http4s.implicits.*

import scala.util.chaining.*

class Http4sClientBackendTest extends CatsEffectSuite:

  test("single call")(
    response = json"""[ { "jsonrpc": "2.0", "id": 0, "result": { "foo":  "bar" } } ]""",
    expected = json"""{ "foo":  "bar" }""".asRight
  )

  private def test(name: String)(response: Json, expected: Either[Failure[Json], Json])(using Location): Unit =
    super.test(name) {
      http4s
        .Response()
        .withEntity(response)
        .pipe(http4s.HttpApp.pure[IO])
        .pipe(http4s.client.Client.fromHttpApp)
        .pipe(Http4sClientBackend(_, uri"/"))
        .pipe(Client.apply)
        .send(Method("test").output[Json].call)
        .assertEquals(expected)
    }
