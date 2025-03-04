package orbit.otel4s

import io.circe.*

final case class ShortPrint(maxLength: Int) extends Json.Folder[String]:
  def onNull: String                       = "null"
  def onBoolean(value: Boolean): String    = value.toString
  def onNumber(value: JsonNumber): String  = value.toString
  def onString(value: String): String      =
    if value.length > maxLength then s"${value.take(maxLength)}...(${value.length} chars)"
    else value
  def onArray(value: Vector[Json]): String = "<array>"
  def onObject(value: JsonObject): String  = "<object>"

  def apply(json: Json): String = json.foldWith(this)
