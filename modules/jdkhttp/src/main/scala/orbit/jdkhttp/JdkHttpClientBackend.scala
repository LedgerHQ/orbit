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
import cats.MonadThrow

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

  // Necessary to operate in term of CompletableFuture

  given MonadThrow[CompletableFuture] with

    override def pure[A](x: A): CompletableFuture[A] =
      CompletableFuture.completedFuture(x)

    override def raiseError[A](e: Throwable): CompletableFuture[A] =
      CompletableFuture.failedFuture(e)

    override def handleErrorWith[A](fa: CompletableFuture[A])(
        f: Throwable => CompletableFuture[A]
    ): CompletableFuture[A] =
      fa.exceptionallyCompose(err => f(err))

    override def map[A, B](fa: CompletableFuture[A])(f: A => B): CompletableFuture[B] =
      fa.thenApply(a => f(a))

    override def flatMap[A, B](fa: CompletableFuture[A])(f: A => CompletableFuture[B]): CompletableFuture[B] =
      fa.thenCompose(a => f(a))

    override def tailRecM[A, B](a: A)(f: A => CompletableFuture[Either[A, B]]): CompletableFuture[B] =
      // Compose async used to avoid stack overflows
      f(a).thenComposeAsync:
        case Left(nextA) => tailRecM(nextA)(f)
        case Right(b)    => pure(b)
