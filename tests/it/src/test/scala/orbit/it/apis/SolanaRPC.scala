package orbit.it.apis

import io.circe.{Codec, Json}
import orbit.{Method, Param}
import org.http4s.implicits.*

object SolanaRPC:

  val uri = uri"https://solana.coin.ledger.com"

  val getBlockHeight: Method.OneParam[Param.Var[Config] *: EmptyTuple, Json, Long] =
    Method("getBlockHeight")
      .param(Param[Config].name("config").desc("Request configuration object"))
      .output[Long]

  final case class Config(
      commitment: Option[String] = None,
      minContextSlot: Option[Long] = None
  ) derives Codec.AsObject
