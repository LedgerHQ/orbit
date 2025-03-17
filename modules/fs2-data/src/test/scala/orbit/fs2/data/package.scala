package orbit.fs2.data

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import fs2.data.json.jq
import fs2.data.json.jq.Jq
import orbit.fs2.data.fs2data.JsonPipe

extension (expr: Jq)
  private def asPipe(using IORuntime): JsonPipe[IO] =
    jq.Compiler[IO].compile(expr).unsafeRunSync()
