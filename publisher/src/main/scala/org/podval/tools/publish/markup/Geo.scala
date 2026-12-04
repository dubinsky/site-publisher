package org.podval.tools.publish.markup

/** Latitude, then longitude, in range. The same pair TEI `geo` stores. */
final class Geo private[markup] (val lat: Double, val lon: Double):
  override def equals(obj: Any): Boolean = obj.asInstanceOf[Matchable] match
    case that: Geo => lat == that.lat && lon == that.lon
    case _ => false

  override def hashCode: Int = 31 * java.lang.Double.hashCode(lat) + java.lang.Double.hashCode(lon)

  override def toString: String = s"Geo($lat,$lon)"

enum GeoResult derives CanEqual:
  case Absent
  case Point(geo: Geo)
  case Bad(text: String)

object Geo:
  given CanEqual[Geo, Geo] = CanEqual.derived

  def parse(text: String): GeoResult =
    val trimmed: String = text.trim
    if trimmed.isEmpty then GeoResult.Absent
    else
      trimmed.split("\\s+").toList match
        case latText :: lonText :: Nil =>
          val point: Option[Geo] =
            for
              lat <- latText.toDoubleOption
              lon <- lonText.toDoubleOption
              if lat >= -90 && lat <= 90 && lon >= -180 && lon <= 180
            yield new Geo(lat, lon)
          point.fold(GeoResult.Bad(trimmed))(GeoResult.Point(_))
        case _ =>
          GeoResult.Bad(trimmed)
