package orbit.it.apis

import orbit.Method
import org.http4s.implicits.*

object SolanaRPC:

  val uri = uri"https://solana.coin.ledger.com"

  val getHealth = Method("getHealth").output[String]
