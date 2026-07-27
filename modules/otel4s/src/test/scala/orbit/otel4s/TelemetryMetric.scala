package orbit.otel4s

import org.typelevel.otel4s.sdk.metrics.data.MetricData
import org.typelevel.otel4s.sdk.metrics.data.MetricPoints
import org.typelevel.otel4s.sdk.metrics.data.PointData

// a minimized representation of the MetricData to simplify testing
// source : https://typelevel.org/otel4s/sdk/testkit.html

sealed trait TelemetryMetric
object TelemetryMetric {
  case class SumLong(name: String, values: Vector[Long])     extends TelemetryMetric
  case class SumDouble(name: String, values: Vector[Double]) extends TelemetryMetric

  case class GaugeLong(name: String, values: Vector[Long])     extends TelemetryMetric
  case class GaugeDouble(name: String, values: Vector[Double]) extends TelemetryMetric

  case class Histogram(name: String, values: Vector[Double]) extends TelemetryMetric

  def fromMetricData(metric: MetricData): TelemetryMetric =
    metric.data match {
      case sum: MetricPoints.Sum =>
        val (doubles, longs) = split(sum.points.toVector)
        if (doubles.nonEmpty) SumDouble(metric.name, doubles)
        else SumLong(metric.name, longs)

      case gauge: MetricPoints.Gauge =>
        val (doubles, longs) = split(gauge.points.toVector)
        if (doubles.nonEmpty) GaugeDouble(metric.name, doubles)
        else GaugeLong(metric.name, longs)

      case histogram: MetricPoints.Histogram =>
        Histogram(
          metric.name,
          histogram.points.toVector.flatMap(_.stats.map(_.sum))
        )

      case _: MetricPoints.ExponentialHistogramImpl =>
        sys.error(s"Unexpected ExponentialHistogram metric: ${metric.name}")
    }

  private def split(points: Vector[PointData.NumberPoint]): (Vector[Double], Vector[Long]) =
    points.partitionMap {
      case point: PointData.LongNumber    => Right(point.value)
      case double: PointData.DoubleNumber => Left(double.value)
    }
}
