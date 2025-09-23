package orbit

import io.circe.DecodingFailure
import io.circe.Json
import io.circe.ParsingFailure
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
                          |    "result": "success",
                          |    "error": null,
                          |    "id": "0"
                          |}""".stripMargin

    val expected = Response.Success(0, Json.fromString("success"))

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v1 success payload - result (json) with error null") {
    given JRPCVersion = V1

    val payload = """
                          |{
                          |    "result": {"key": "value"},
                          |    "error": null,
                          |    "id": "0"
                          |}""".stripMargin

    val expected = Response.Success(0, Json.obj("key" -> Json.fromString("value")))

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v1 error payload - result with error string") {
    given JRPCVersion = V1

    val payload = """
                    |{
                    |    "result": null,
                    |    "error": "fail!",
                    |    "id": "0"
                    |}""".stripMargin

    val expected =
      Response.Failure(
        0,
        FailureData(
          -32077,
          "Could not parse the V1 error as jsonrpcV2 error",
          Some(Json.fromString("fail!"))
        )
      )

    assertEquals(decode[Response](payload), Right(expected))
  }

  test("jrpc v1 error payload - result with error object") {
    given JRPCVersion = V1

    val payload = """
                    |{
                    |    "result": null,
                    |    "error": {"key": "value"},
                    |    "id": "0"
                    |}""".stripMargin

    val expected =
      Response.Failure(
        0,
        FailureData(
          -32077,
          "Could not parse the V1 error as jsonrpcV2 error",
          Some(Json.obj("key" -> Json.fromString("value")))
        )
      )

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

    decode[Response](payload) match {
      case Left(value)  =>
        value match {
          case ParsingFailure(message, underlying) => fail(s"Should not have failed parsing, $message", underlying)
          case failure: DecodingFailure            =>
            assertEquals(failure.getMessage, "DecodingFailure at : Response must have either result or error")
        }
      case Right(value) => fail(s"Should not have succeeded: $value")
    }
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

    decode[Response](payload) match {
      case Left(value)  =>
        value match {
          case ParsingFailure(message, underlying) => fail(s"Should not have failed parsing, $message", underlying)
          case failure: DecodingFailure            =>
            assertEquals(failure.getMessage, "DecodingFailure at : Response cannot have both result and error")
        }
      case Right(value) => fail(s"Should not have succeeded: $value")
    }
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

  test("jrpc v2 success payload - result is an object") {
    given JRPCVersion = V2

    val payload =
      """
        |{
        |    "jsonrpc": "2.0",
        |    "result": {"key": "value"},
        |    "id": "0"
        |}""".stripMargin

    val expected = Response.Success(0, Json.obj("key" -> Json.fromString("value")))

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

  test("jrpc v2 - parse v2 both fields present") {
    given JRPCVersion = V2
    val payload       = """
                    |{
                    |    "jsonrpc": "2.0",
                    |    "result": "SUCCESS :)",
                    |    "error": {
                    |        "code": 0,
                    |        "message": "error"
                    |    },
                    |    "id": "0"
                    |}""".stripMargin

    decode[Response](payload) match {
      case Left(value)  =>
        value match {
          case ParsingFailure(message, underlying) => fail(s"Should not have failed parsing, $message", underlying)
          case failure: DecodingFailure            =>
            assertEquals(failure.getMessage, "DecodingFailure at : Response cannot have both result and error")
        }
      case Right(value) => fail(s"Should not have succeeded: $value")
    }
  }

  test("jrpc v2 - parse v2 no fields") {
    given JRPCVersion = V2
    val payload       = """
                    |{
                    |    "jsonrpc": "2.0",
                    |    "id": "0"
                    |}""".stripMargin

    decode[Response](payload) match {
      case Left(value)  =>
        value match {
          case ParsingFailure(message, underlying) => fail(s"Should not have failed parsing, $message", underlying)
          case failure: DecodingFailure            =>
            assertEquals(failure.getMessage, "DecodingFailure at : Response must have either result or error")
        }
      case Right(value) => fail(s"Should not have succeeded: $value")
    }
  }
}
