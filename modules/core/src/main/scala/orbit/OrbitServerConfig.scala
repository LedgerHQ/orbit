package orbit

case class OrbitServerConfig(maxBatchSize: Int)

object OrbitServerConfig:
  def default: OrbitServerConfig = OrbitServerConfig(100)
