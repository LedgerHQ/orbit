package orbit.batcher

import cats.effect.*
import cats.effect.std.Random
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import io.circe.*
import munit.{CatsEffectSuite, Location}
import orbit.client.{Client, ClientBackend}
import orbit.server.{MethodRouter, Service}
import orbit.{Method, Param}

import java.util.UUID
import scala.util.chaining.*
import scala.concurrent.duration.*
import scala.language.postfixOps
import orbit.given

class BatcherClientBackendTest extends CatsEffectSuite:

  private given Random[IO] = Random.javaUtilConcurrentThreadLocalRandom

  private val echo = Method("echo").param(Param[UUID]).output[UUID]

  private val (maxConcurrency, maxBatchSize, linger) = (Int.MaxValue, 4, 1 second)

  test("single orbit call") { client =>
    for
      in  <- IO.randomUUID
      out <- client.send(echo.call(in)).rethrow
    yield assertEquals(out, in)
  }

  test("batched orbit call not filling a batch") { client =>
    for
      in  <- (0 until maxBatchSize - 1).toList.traverse(_ => IO.randomUUID)
      out <- client.send(in.traverse(echo.call)).map(_.sequence).rethrow
    yield assertEquals(out, in)
  }

  test("batched orbit call spanning several batches") { client =>
    for
      in  <- (0 until 2 * maxBatchSize).toList.traverse(_ => IO.randomUUID)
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
      in   <- (0 to 10 * maxBatchSize).toList.traverse(_ => IO.randomUUID)
      sleep = Random[IO].betweenLong(0, 10 * linger.toMillis).map(_.millis).flatMap(IO.sleep)
      out  <- in.parUnorderedTraverse(id => client.send(echo.call(id)).rethrow)
    yield assertEquals(in.toSet, out.toSet)
  }

  private def test(name: String)(f: Client[IO] => IO[Unit])(using Location): Unit =
    super.test(name) {
      echo
        .handle { case id *: EmptyTuple => id.asRight.pure[IO] }
        .pipe(MethodRouter[IO].add)
        .pipe(Service.sequential)
        .pipe(ClientBackend.fromService)
        .pipe(BatcherClientBackend(maxConcurrency, maxBatchSize, linger))
        .map(Client.apply)
        .use(f)
        .pipe(TestControl.executeEmbed(_))
    }
