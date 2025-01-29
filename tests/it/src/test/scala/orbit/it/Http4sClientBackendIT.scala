package orbit.it

import cats.effect.IO
import munit.{Assertions, CatsEffectAssertions, CatsEffectSuite}
import orbit.http4s.Http4sClientBackend
import orbit.it.apis.SolanaRPC
import org.http4s.ember.client.EmberClientBuilder
import orbit.client.Client

class Http4sClientBackendIT extends CatsEffectSuite, Assertions, CatsEffectAssertions:

  test("Solana RPC - getBlockHeight") {
    EmberClientBuilder.default[IO].build.use { httpClient =>
      Client(Http4sClientBackend(httpClient, SolanaRPC.uri))
        .send(SolanaRPC.getBlockHeight.call(SolanaRPC.Config() *: EmptyTuple))
        .assert(_.isRight)
    }
  }
