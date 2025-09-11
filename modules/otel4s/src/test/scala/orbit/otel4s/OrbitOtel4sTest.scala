package orbit.otel4s

import munit.CatsEffectSuite
import org.typelevel.otel4s.sdk.testkit.OpenTelemetrySdkTestkit
import cats.effect.IO
import cats.Applicative
import orbit.*
import orbit.client.*
import orbit.server.*
import orbit.given
import org.typelevel.otel4s.sdk.metrics.data.MetricData

import cats.syntax.all.*

class OrbitOtel4sTest extends CatsEffectSuite {

  object api {
    val add = Method("add")
      .param(Param[Int].name("lhs"))
      .param(Param[Int].name("rhs"))
      .output[Int]

    val concat = Method("concat")
      .param(Param[String].name("lhs"))
      .param(Param[String].name("rhs"))
      .output[String]

    val router = MethodRouter[IO]
      .add(add.handle((lhs, rhs) => IO.pure(Right(lhs + rhs))))
      .add(concat.handle((lhs, rhs) => IO.pure(Right(lhs + rhs))))

    val backend = ClientBackend.fromService(Service.sequential(router, JRPCVersion.`2.0`))
  }

  val context = ResourceFunFixture(OpenTelemetrySdkTestkit.inMemory[IO]().evalMap { sdk =>
    for
      tracer <- sdk.tracerProvider.get("orbit.otel4s.test")
      meter  <- sdk.meterProvider.get("orbit.otel4s.test")
      instr  <- Instruments.init("prefix")(using tracer, meter, Applicative[IO])
    yield (sdk, Client(api.backend.instrumented(instr, ShortPrint(16))))
  })

  def assertMetric(metric: MetricData, expected: TelemetryMetric) =
    assertEquals(TelemetryMetric.fromMetricData(metric), expected)

  context.test("1 request 1 batch") { (sdk, client) =>
    val calls = client.send(api.add.call(1, 2))

    calls *> sdk.collectMetrics.map { metrics =>
      assertMetric(
        metrics.find(_.name == "prefix.orbit.client.batch.number").get,
        TelemetryMetric.SumLong("prefix.orbit.client.batch.number", Vector(1))
      )
      assertMetric(
        metrics.find(_.name == "prefix.orbit.client.request.number").get,
        TelemetryMetric.SumLong("prefix.orbit.client.request.number", Vector(1))
      )
    }
  }

  context.test("2 request 1 batch") { (sdk, client) =>
    val calls = client.send((api.add.call(1, 2), api.add.call(3, 4)).tupled)

    calls *> sdk.collectMetrics.map { metrics =>
      assertMetric(
        metrics.find(_.name == "prefix.orbit.client.batch.number").get,
        TelemetryMetric.SumLong("prefix.orbit.client.batch.number", Vector(1))
      )
      assertMetric(
        metrics.find(_.name == "prefix.orbit.client.request.number").get,
        TelemetryMetric.SumLong("prefix.orbit.client.request.number", Vector(2))
      )
    }
  }

  context.test("2 request 2 batchs") { (sdk, client) =>
    val calls = client.send(api.add.call(1, 2)) *> client.send(api.add.call(3, 4))

    calls *> sdk.collectMetrics.map { metrics =>
      assertMetric(
        metrics.find(_.name == "prefix.orbit.client.batch.number").get,
        TelemetryMetric.SumLong("prefix.orbit.client.batch.number", Vector(2))
      )
      assertMetric(
        metrics.find(_.name == "prefix.orbit.client.request.number").get,
        TelemetryMetric.SumLong("prefix.orbit.client.request.number", Vector(2))
      )
    }
  }

}
