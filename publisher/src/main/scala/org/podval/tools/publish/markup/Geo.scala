package org.podval.tools.publish.markup

/** Latitude, then longitude, in range. The same pair TEI `geo` stores. */
final case class Geo private (lat: Double, lon: Double) derives CanEqual

enum GeoResult derives CanEqual:
  case Absent
  case Point(geo: Geo)
  case Bad(text: String)

object Geo:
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
            yield Geo(lat, lon)
          point.fold(GeoResult.Bad(trimmed))(GeoResult.Point(_))
        case _ =>
          GeoResult.Bad(trimmed)
