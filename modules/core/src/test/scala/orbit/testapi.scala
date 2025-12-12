package orbit

import orbit.client.*
import orbit.server.*

import scala.util.{Random, Try}

trait TestApi {

  val error = Method("error")
    .output[Unit]

  val constZero = Method("zero")
    .output[Int]

  val increment = Method("one")
    .param(Param[Int].name("i"))
    .output[Int]

  val add = Method("add")
    .param(Param[Int])
    .param(Param[Int])
    .output[Int]

  val div = Method("div")
    .param(Param[Int])
    .param(Param[Int])
    .output[Int]

  val min3 = Method("min3")
    .param(Param[Int])
    .param(Param[Int])
    .param(Param[Int])
    .output[Int]

  val withDefault = Method("withDefault")
    .param(Param[Int].default(42))
    .param(Param[String])
    .param(Param[Boolean].default(true))
    .output[Int]

  val router: MethodRouter[Try] = MethodRouter[Try]
    .add(error.handle(Try(throw new Exception("error"))))
    .add(constZero.handle(Try(Right(0))))
    .add(increment.handle(i => Try(Right(i.head + 1))))
    .add(add.handle((a, b) => Try(Right(a + b))))
    .add(div.handle((a, b) => Try(Either.cond(b != 0, a / b, Call.Failure(-32602, "Division by zero", None)))))
    .add(min3.handle((a, b, c) => Try(Right(a.min(b).min(c)))))

  def shuffled(seed: Long)(service: Service[Try]): Service[Try] =
    val random = Random(seed)
    new Service[Try]:
      def handleSingle(request: Request)         = service.handleSingle(request)
      def handleBatch(requests: Vector[Request]) = service.handleBatch(random.shuffle(requests))

  val seed = 123456789123456789L

  val client = Client(ClientBackend.fromService(shuffled(seed)(Service.sequential(router, OrbitServerConfig.default))))

}
