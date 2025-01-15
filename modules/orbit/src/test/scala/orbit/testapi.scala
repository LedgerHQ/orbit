package orbit

import cats.Id
import server.*
import client.*

object TestApi {
  val add = Method("add")
    .param(Param[Int])
    .param(Param[Int])
    .output[Int]

  val div = Method("div")
    .param(Param[Int])
    .param(Param[Int])
    .output[Int]

  val router = MethodRouter[Id]
    .add(add.handle((a, b) => Right(a + b)))
    .add(div.handle((a, b) => Right(a / b)))

  import cats.catsParallelForId

  val client = Client(ClientBackend.fromRouter(router))
}
