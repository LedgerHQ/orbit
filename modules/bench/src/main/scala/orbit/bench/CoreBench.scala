package orbit.bench

import org.openjdk.jmh.annotations.*
import java.util.concurrent.TimeUnit
import org.openjdk.jmh.infra.Blackhole
import cats.syntax.all.*
import orbit.*
import orbit.given
import io.circe.Json

@BenchmarkMode(Array(Mode.AverageTime))
@Fork(1)
@Warmup(iterations = 2, time = 3, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 3, timeUnit = TimeUnit.SECONDS)
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@State(Scope.Benchmark)
class CoreBench {

  final val callVector = (1 to 10000).map(i => Call.Pure(i)).toVector

  final val responseMap: Map[Int, Response] = callVector.zipWithIndex.map { case (call, index) =>
    index -> Response.Success(index, Json.fromInt(index + 1))
  }.toMap

  final val call_using_ap1 =
    callVector.sequence

  final val call_batch = Call.batch(callVector)

  @Benchmark
  def encode_many_calls_using_sequence(bh: Blackhole): Unit = {
    val encoded = call_using_ap1.encodeBatch.runA(0).value
    bh.consume(encoded)
  }

  @Benchmark
  def decode_many_calls_using_sequence(bh: Blackhole): Unit = {
    val decoded = call_using_ap1.decodeBatch(responseMap).runA(0)
    bh.consume(decoded)
  }

  @Benchmark
  def encode_many_calls_using_batch(bh: Blackhole): Unit = {
    val encoded = call_batch.encodeBatch.runA(0).value
    bh.consume(encoded)
  }

  @Benchmark
  def decode_many_calls_using_batch(bh: Blackhole): Unit = {
    val decoded = call_batch.decodeBatch(responseMap).runA(0)
    bh.consume(decoded)
  }

}
