package orbit

import cats.Id
import server.*
import client.*

trait TestApi {

  val constZero = Method("zero")
    .output[Int]
  val increment = Method("one")
    .param(Param[Int])
    .output[Int]

  val add = Method("add")
    .param(Param[Int])
    .param(Param[Int])
    .output[Int]

  val div = Method("div")
    .param(Param[Int])
    .param(Param[Int])
    .output[Int]

  val router = MethodRouter[Id]
    .add(constZero.handle(_ => Right(0)))
    .add(increment.handle(i => Right(i.head + 1)))
    .add(add.handle((a, b) => Right(a + b)))
    .add(div.handle((a, b) => Either.cond(b != 0, a / b, Call.Failure(-32602, "Division by zero", None))))

  import cats.catsParallelForId

  val client = Client(ClientBackend.fromRouter(router))

}
