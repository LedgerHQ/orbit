package orbit
package jdkhttp

import orbit.client.ClientBackend
import java.net.http.HttpClient
import java.net.URI
import java.net.http.HttpRequest
import scala.concurrent.duration.*
import scala.jdk.DurationConverters.*
import io.circe.syntax.*
import java.net.http.HttpResponse
import java.util.concurrent.CompletableFuture

type Failable[A] = Either[Throwable, A]

case class JdkHttpClientConfig(
    uri: URI,
    timeout: FiniteDuration,
    version: JRPCVersion = JRPCVersion.V2,
    additionalHeaders: Seq[(String, String)] = Seq.empty
):
  def newRequestBuilder: HttpRequest.Builder =
    val initial = HttpRequest
      .newBuilder(uri)
      .setHeader("Content-Type", "application/json")
      .timeout(timeout.toJava)

    additionalHeaders.foldLeft(initial):
      case (builder, (name, value)) => builder.setHeader(name, value)

object JdkHttpClientBackend:

  def sync(client: HttpClient, config: JdkHttpClientConfig): ClientBackend[Failable] =

    given JRPCVersion = config.version

    val requestBuilder = config.newRequestBuilder

    new ClientBackend[Failable]:
      def sendBatch(batch: Vector[Request]): Failable[Vector[Response]] =
        val body = HttpRequest.BodyPublishers.ofString(batch.asJson.noSpaces)

        val request = requestBuilder.POST(body).build()

        val response = client.send(request, HttpResponse.BodyHandlers.ofString())

        if response.statusCode() != 200
        then Left(Exception(s"HTTP ${response.statusCode()}: ${response.body().take(200)}"))
        else io.circe.parser.decode[Vector[Response]](response.body())

  def async(client: HttpClient, config: JdkHttpClientConfig): ClientBackend[CompletableFuture] =

    given JRPCVersion = config.version

    val requestBuilder = config.newRequestBuilder

    new ClientBackend[CompletableFuture]:
      def sendBatch(batch: Vector[Request]): CompletableFuture[Vector[Response]] =
        val body = HttpRequest.BodyPublishers.ofString(batch.asJson.noSpaces)

        val request = requestBuilder.POST(body).build()

        val future = client.sendAsync(request, HttpResponse.BodyHandlers.ofString())

        future.thenApply: response =>
          if response.statusCode() != 200 then
            throw Exception(s"HTTP ${response.statusCode()}: ${response.body().take(200)}")

          io.circe.parser.decode[Vector[Response]](response.body()).fold(throw _, identity)
