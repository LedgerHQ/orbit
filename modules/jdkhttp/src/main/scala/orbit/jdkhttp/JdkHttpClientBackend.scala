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

type Failable[A] = Either[Throwable, A]

object JdkHttpClientBackend:

  def apply(
      client: HttpClient,
      uri: URI,
      timeout: FiniteDuration,
      version: JRPCVersion = JRPCVersion.V2
  ): ClientBackend[Failable] =

    given JRPCVersion = version

    val requestBuilder = HttpRequest
      .newBuilder(uri)
      .setHeader("Content-Type", "application/json")
      .timeout(timeout.toJava)

    new ClientBackend[Failable]:
      def sendBatch(batch: Vector[Request]): Failable[Vector[Response]] =
        val body = HttpRequest.BodyPublishers.ofString(batch.asJson.noSpaces)

        val request = requestBuilder.POST(body).build()

        val response = client.send(request, HttpResponse.BodyHandlers.ofString())

        if response.statusCode() != 200
        then Left(Exception(s"HTTP ${response.statusCode()}: ${response.body().take(200)}"))
        else io.circe.parser.decode[Vector[Response]](response.body())
