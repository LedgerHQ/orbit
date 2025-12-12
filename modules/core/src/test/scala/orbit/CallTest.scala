package orbit

import cats.syntax.all.*

import scala.util.Try

class CallTest extends munit.FunSuite, TestApi {

  // given io.circe.Encoder.AsArray[EmptyTuple] = ???

  test("call method with 0 arguments") {
    assertEquals(client.sendEither(constZero.call), Try(Right(Right(0))))
  }

  test("call method with 1 argument") {
    assertEquals(client.sendEither(increment.call(1)), Try(Right(Right(2))))
  }

  test("call method with 2 arguments") {
    assertEquals(client.sendEither(add.call(1, 2)), Try(Right(Right(3))))
  }

  test("call method with 2 arguments and error") {
    assertEquals(client.sendEither(div.call(1, 0)), Try(Right(Left(Call.Failure(-32602, "Division by zero", None)))))
  }

  test("batch using tupled calls") {
    val batch = (constZero.call.rethrow, increment.call(1).rethrow, add.call(1, 2).rethrow).tupled
    assertEquals(client.sendEither(batch), Try(Right((0, 2, 3))))
  }

  test("batch using traverse calls") {
    val batch = (1 to 10).toList.traverse(increment.call(_).rethrow)
    assertEquals(client.sendEither(batch), Try(Right((2 to 11).toList)))
  }

  test("batch using Call.batch") {
    val batch = Call.batch((1 to 10).toList.map(increment.call(_).rethrow))
    assertEquals(client.sendEither(batch), Try(Right((2 to 11).toList)))
  }

  test("server error call") {
    assertEquals(client.sendEither(error.call), Try(Right(Left(Call.Failure(-32603, "internal server error", None)))))
  }

  test("errored batch using tupled calls") {
    val batch = (constZero.call, error.call).tupled
    assertEquals(
      client.sendEither(batch),
      Try(Right(Right(0), Left(Call.Failure(-32603, "internal server error", None))))
    )
  }
}
