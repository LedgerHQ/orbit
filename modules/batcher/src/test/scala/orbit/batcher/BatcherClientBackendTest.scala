package orbit.batcher

import cats.effect.*
import cats.effect.std.Random
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import io.circe.*
import munit.{CatsEffectSuite, Location}
import orbit.batcher.BatcherClientBackend.Settings
import orbit.client.{Client, ClientBackend}
import orbit.server.{MethodRouter, Service}
import orbit.{JRPCVersion, Method, Param, Request, Response, given}

import java.util.UUID
import scala.util.chaining.*
import scala.concurrent.duration.*
import scala.language.postfixOps

class BatcherClientBackendTest extends CatsEffectSuite:

  private given Random[IO] = Random.javaUtilConcurrentThreadLocalRandom

  private val echo = Method("echo").param(Param[UUID]).output[UUID]

  private val settings = Settings.default

  test("single orbit call") { client =>
    for
      in  <- IO.randomUUID
      out <- client.send(echo.call(in)).rethrow
    yield assertEquals(out, in)
  }

  test("batched orbit call not filling a batch") { client =>
    for
      in  <- (0 until settings.maxBatchSize - 1).toList.traverse(_ => IO.randomUUID)
      out <- client.send(in.traverse(echo.call)).map(_.sequence).rethrow
    yield assertEquals(out, in)
  }

  test("batched orbit call spanning several batches") { client =>
    for
      in  <- (0 until 2 * settings.maxBatchSize).toList.traverse(_ => IO.randomUUID)
      out <- client.send(in.traverse(echo.call)).map(_.sequence).rethrow
    yield assertEquals(out, in)
  }

  test("several concurrent orbit calls not filling a batch") { client =>
    for
      (in1, in2)   <- (IO.randomUUID, IO.randomUUID).parTupled
      (out1, out2) <- (client.send(echo.call(in1)).rethrow, client.send(echo.call(in2)).rethrow).parTupled
    yield {
      assertEquals(out1, in1)
      assertEquals(out2, in2)
    }
  }

  test("several concurrent orbit calls submitted at random times") { client =>
    for
      in   <- (0 to 10 * settings.maxBatchSize).toList.traverse(_ => IO.randomUUID)
      sleep = Random[IO].betweenLong(0, 10 * settings.maxWaitTime.toMillis).map(_.millis).flatMap(IO.sleep)
      out  <- in.parUnorderedTraverse(id => client.send(echo.call(id)).rethrow)
    yield assertEquals(in.toSet, out.toSet)
  }

  test("many orbit batches interleaved") { client =>
    for
      in  <- (0 until settings.maxBatchSize).toList.traverse(_ => IO.randomUUID).parReplicateA(128)
      out <- in.parUnorderedTraverse(batch => client.send(batch.traverse(echo.call)).map(_.sequence).rethrow)
    yield assertEquals(out.toSet, in.toSet)
  }

  private def test(name: String)(f: Client[IO] => IO[Unit])(using Location): Unit =
    super.test(name) {
      echo
        .handle { case id *: EmptyTuple => id.asRight.pure[IO] }
        .pipe(MethodRouter[IO].add)
        .pipe(Service.sequential(_))
        .pipe(_.shuffled(0L)) // JSON-RPC spec allows server to respond in any order
        .pipe(ClientBackend.fromService(_))
        .pipe(BatcherClientBackend(settings))
        .map(Client.apply)
        .use(f)
        .pipe(TestControl.executeEmbed(_))
    }

  extension [F[_]](service: Service[F])
    def shuffled(seed: Long): Service[F] =
      val random = scala.util.Random(seed)
      new Service[F]:
        override given JRPCVersion                                      = service.given_JRPCVersion
        def handleSingle(request: Request): F[Response]                 = service.handleSingle(request)
        def handleBatch(requests: Vector[Request]): F[Vector[Response]] = service.handleBatch(random.shuffle(requests))
