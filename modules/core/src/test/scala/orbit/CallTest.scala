package orbit

import cats.syntax.all.*

class CallTest extends munit.FunSuite, TestApi {

  // given io.circe.Encoder.AsArray[EmptyTuple] = ???

  test("call method with 0 arguments") {
    assertEquals(seqClient.sendEither(constZero.call), Right(Right(0)))
    assertEquals(parClient.sendEither(constZero.call), Right(Right(0)))
  }

  test("call method with 1 argument") {
    assertEquals(seqClient.sendEither(increment.call(1)), Right(Right(2)))
    assertEquals(parClient.sendEither(increment.call(1)), Right(Right(2)))
  }

  test("call method with 2 arguments") {
    assertEquals(seqClient.sendEither(add.call(1, 2)), Right(Right(3)))
    assertEquals(parClient.sendEither(add.call(1, 2)), Right(Right(3)))
  }

  test("call method with 2 arguments and error") {
    assertEquals(seqClient.sendEither(div.call(1, 0)), Right(Left(Call.Failure(-32602, "Division by zero", None))))
    assertEquals(parClient.sendEither(div.call(1, 0)), Right(Left(Call.Failure(-32602, "Division by zero", None))))
  }

  test("batch using tupled calls") {
    val batch = (constZero.call.rethrow, increment.call(1).rethrow, add.call(1, 2).rethrow).tupled
    assertEquals(seqClient.sendEither(batch), Right((0, 2, 3)))
    assertEquals(parClient.sendEither(batch), Right((0, 2, 3)))
  }

  test("batch using traverse calls") {
    val batch = (1 to 10).toList.traverse(increment.call(_).rethrow)
    assertEquals(seqClient.sendEither(batch), Right((2 to 11).toList))
    assertEquals(parClient.sendEither(batch), Right((2 to 11).toList))
  }

  test("batch using Call.batch") {
    val batch = Call.batch((1 to 10).toList.map(increment.call(_).rethrow))
    assertEquals(seqClient.sendEither(batch), Right((2 to 11).toList))
    assertEquals(parClient.sendEither(batch), Right((2 to 11).toList))
  }
}
