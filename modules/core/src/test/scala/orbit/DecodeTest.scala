package orbit

import io.circe.Json
import orbit.JRPCVersion.{V1, V2}
import io.circe.parser.decode

class DecodeTest extends munit.FunSuite {
  test("jrpc v1 success payload - result with no error") {
    given JRPCVersion = V1

    val payload = """
        |{
        |    "result": "",
        |    "id": "0"
        |}""".stripMargin

    val expected = Response.Success(0, Json.fromString(""))

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v1 success payload - result with error null") {
    given JRPCVersion = V1

    val payload = """
                          |{
                          |    "result": "",
                          |    "error": null,
                          |    "id": "0"
                          |}""".stripMargin

    val expected = Response.Success(0, Json.fromString(""))

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v1 success payload - result null with error null") {
    given JRPCVersion = V1

    val payload = """
                          |{
                          |    "result": null,
                          |    "error": null,
                          |    "id": "0"
                          |}""".stripMargin

    val expected = Response.Success(0, Json.Null)

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v1 errored payload - error") {
    given JRPCVersion = V1

    val payload = """
                    |{
                    |    "error":  {
                    |        "code": 0,
                    |        "message": "error"
                    |    },
                    |    "id": "0"
                    |}""".stripMargin

    val expected = Response.Failure(0, FailureData(0, "error", None))

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v1 errored payload - result null with error") {
    given JRPCVersion = V1

    val payload = """
                    |{
                    |    "result": null,
                    |    "error":  {
                    |        "code": 0,
                    |        "message": "error"
                    |    },
                    |    "id": "0"
                    |}""".stripMargin

    val expected = Response.Failure(0, FailureData(0, "error", None))

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v1 errored payload - result and error - should not happen but hey !") {
    given JRPCVersion = V1

    val payload = """
                    |{
                    |    "result": "",
                    |    "error":  {
                    |        "code": 0,
                    |        "message": "error"
                    |    },
                    |    "id": "0"
                    |}""".stripMargin

    val expected = Response.Failure(0, FailureData(0, "error", None))

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v2 success payload - result") {
    given JRPCVersion = V2

    val payload = """
                    |{
                    |    "jsonrpc": "2.0",
                    |    "result": "",
                    |    "id": "0"
                    |}""".stripMargin

    val expected = Response.Success(0, Json.fromString(""))

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v2 errored payload - error") {
    given JRPCVersion = V2

    val payload = """
                    |{
                    |    "jsonrpc": "2.0",
                    |    "error": {
                    |        "code": 0,
                    |        "message": "error"
                    |    },
                    |    "id": "0"
                    |}""".stripMargin

    val expected = Response.Failure(0, FailureData(0, "error", None))

    assertEquals(decode[Response](payload), Right(expected))
  }
}
