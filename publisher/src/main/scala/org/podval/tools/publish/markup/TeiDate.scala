package org.podval.tools.publish.markup

import org.opentorah.calendar.Calendar
import org.opentorah.calendar.jewish.Jewish
import org.opentorah.calendar.roman.{Gregorian, Julian}
import org.podval.metadata.Language
import org.podval.tools.publish.util.IdGenerator
import org.podval.xml.{Xml, XmlAttribute, XmlElement}
import java.util.Locale

/** TEI `<date>` temporal attributes → hover table in Julian / Gregorian / Jewish.
  * Call after `Xml2Html`. The walk re-enters `span.date-tip`, and `Xml2Html.convert`
  * on that visit renames `class` to `tei-class`. */
object TeiDate:
  val julianName: String = "julian"
  val gregorianName: String = "gregorian"
  val julianCalendarRef: String = s"#${TeiCalendar.Julian.xmlId}"
  val gregorianCalendarRef: String = s"#${TeiCalendar.Gregorian.xmlId}"

  private val tip: Tip = Tip("date")
  private object Converted extends XmlAttribute("data-calendars")

  private val temporalNames: Seq[String] = Seq("when", "notBefore", "notAfter", "from", "to")

  private enum Precision:
    case Year(year: Int)
    case YearMonth(year: Int, month: Int)
    case Day(year: Int, month: Int, day: Int)

  private enum Role:
    case From, NotBefore, To, NotAfter

    def isEnd: Boolean = this match
      case To | NotAfter => true
      case From | NotBefore => false

  private final case class Bound(role: Role, raw: String, precision: Precision)

  private enum Temporal:
    case Absent
    case When(raw: String, precision: Precision)
    case Range(start: Option[Bound], end: Option[Bound])
    case Invalid(messages: Seq[String], when: Option[String], parsedEnds: Seq[Bound])

  private final case class DateValue(temporal: Temporal, sourceJulian: Boolean)

  // Start-like then end-like. `from`/`notBefore` and `to`/`notAfter` are mutually exclusive.
  private val endSpecs: Seq[(String, Role)] = Seq(
    "from" -> Role.From,
    "notBefore" -> Role.NotBefore,
    "to" -> Role.To,
    "notAfter" -> Role.NotAfter
  )

  def convert(
    element: Xml.Element,
    errorReporter: PageErrorReporter,
    tipIds: Option[IdGenerator] = None
  ): Xml.Element =
    // The wrapped `<date>` is visited again as a child of `span.date-ref`.
    if !element.isNamed("date") || element.get(Converted).isDefined then element
    else
      given Language.Spec = errorReporter.languageSpec
      val parsed: Temporal = temporal(element)
      parsed match
        case Temporal.Absent =>
          element
        case _ =>
          sourceCalendar(element, errorReporter) match
            case Left(calendarError) =>
              val messages: Seq[String] = parsed match
                case Temporal.Invalid(temporalMessages, _, _) => temporalMessages :+ calendarError
                case _ => Seq(calendarError)
              reject(element, errorReporter, messages)
            case Right(julian) =>
              val value: DateValue = DateValue(parsed, julian)
              value.temporal match
                case Temporal.Absent =>
                  element
                case Temporal.Invalid(messages, _, ends) =>
                  val reported: Seq[String] =
                    if ends.isEmpty then messages
                    else
                      val calendarErrors: Seq[String] =
                        loadColumns(ends.map(endHover), value.sourceJulian) match
                          case Left(errors) => errors
                          case Right(_) => Seq.empty
                      messages ++ calendarErrors
                  reject(element, errorReporter, reported)
                case Temporal.When(raw, precision) =>
                  val hovers: Seq[Hover] = precision match
                    case Precision.Day(_, _, _) =>
                      Seq(Hover(Messages.text("date.date"), "when", raw, precision, last = false))
                    case Precision.Year(_) | Precision.YearMonth(_, _) =>
                      Seq(
                        Hover(Messages.text("date.from"), "when", raw, precision, last = false),
                        Hover(Messages.text("date.to"), "when", raw, precision, last = true)
                      )
                  hoverTable(element, hovers, errorReporter, value.sourceJulian, tipIds)
                case Temporal.Range(start, end) =>
                  val hovers: Seq[Hover] = (start.toSeq ++ end.toSeq).map(endHover)
                  if hovers.isEmpty then element
                  else hoverTable(element, hovers, errorReporter, value.sourceJulian, tipIds)

  private def reject(
    element: Xml.Element,
    errorReporter: PageErrorReporter,
    messages: Seq[String]
  ): Xml.Element =
    messages.foreach(message => errorReporter.error(PageErrorKind.InvalidDate, message))
    element

  private def temporalValues(element: Xml.Element): Map[String, String] =
    Map.from(temporalNames.flatMap: name =>
      // HTML parse lower-cases attribute names (`notBefore` → `notbefore`).
      element.getNonEmpty(name).orElse(element.getNonEmpty(name.toLowerCase(Locale.ROOT))).map(value => name -> value)
    )

  private enum SourceCalendar derives CanEqual:
    case Julian, Gregorian

  private object SourceCalendar:
    def parse(raw: String): Option[SourceCalendar] = raw match
      case value if value == julianCalendarRef => Some(Julian)
      case value if value == gregorianCalendarRef => Some(Gregorian)
      case _ => None

  private def sourceCalendar(
    element: Xml.Element,
    errorReporter: PageErrorReporter
  ): Either[String, Boolean] =
    element.getNonEmpty("calendar") match
      case None => Right(errorReporter.teiDefaultCalendarIsJulian)
      case Some(calendar) =>
        SourceCalendar.parse(calendar) match
          case Some(SourceCalendar.Julian) => Right(true)
          case Some(SourceCalendar.Gregorian) => Right(false)
          case None =>
            Left(s"Unknown @calendar '$calendar' (expected $julianCalendarRef or $gregorianCalendarRef)")

  private def schematronErrors(values: Map[String, String]): Seq[String] =
    val endOrder: Seq[String] = Seq("notBefore", "notAfter", "from", "to")
    val withWhen: Seq[String] = endOrder.filter(values.contains)
    val whenError: Seq[String] = values.get("when").filter(_ => withWhen.nonEmpty).toSeq.map: when =>
      val names: String = withWhen.map(name => s"@$name").mkString(", ")
      val shown: String = ("when" +: withWhen).map(name => s"$name=${values(name)}").mkString(", ")
      s"The @when attribute cannot be used with $names ($shown)"
    val fromError: Seq[String] = (values.get("from"), values.get("notBefore")) match
      case (Some(from), Some(notBefore)) =>
        Seq(s"The @from and @notBefore attributes cannot be used together (from=$from, notBefore=$notBefore)")
      case _ => Seq.empty
    val toError: Seq[String] = (values.get("to"), values.get("notAfter")) match
      case (Some(to), Some(notAfter)) =>
        Seq(s"The @to and @notAfter attributes cannot be used together (to=$to, notAfter=$notAfter)")
      case _ => Seq.empty
    whenError ++ fromError ++ toError

  private def wrap(
    date: Xml.Element,
    table: Xml.Element,
    reporter: PageErrorReporter,
    tipIds: Option[IdGenerator]
  ): Xml.Element =
    tip.attachTip(date.set(Converted, "true"), Seq(table), reporter.interfaceChrome, tipIds)

  private def temporal(element: Xml.Element): Temporal =
    val values: Map[String, String] = temporalValues(element)
    if values.isEmpty then Temporal.Absent
    else
      val conflicts: Seq[String] = schematronErrors(values)
      if conflicts.nonEmpty then Temporal.Invalid(conflicts, values.get("when"), Nil)
      else values.get("when") match
        case Some(raw) =>
          parseValue("when", raw) match
            case Left(message) => Temporal.Invalid(Seq(message), Some(raw), Nil)
            case Right(precision) => Temporal.When(raw, precision)
        case None =>
          val parsed: Seq[Either[String, Bound]] = endSpecs.flatMap: (name, role) =>
            values.get(name).map: raw =>
              parseValue(name, raw).map(precision => Bound(role, raw, precision))
          val messages: Seq[String] = parsed.collect { case Left(message) => message }
          val bounds: Seq[Bound] = parsed.collect { case Right(bound) => bound }
          if messages.nonEmpty then Temporal.Invalid(messages, None, bounds)
          else
            val start: Option[Bound] = bounds.find(bound => !bound.role.isEnd)
            val end: Option[Bound] = bounds.find(_.role.isEnd)
            (start, end) match
              case (Some(from), Some(to)) if reversed(from, to) =>
                Temporal.Invalid(Seq(reversedMessage(from, to)), None, Nil)
              case _ =>
                Temporal.Range(start, end)

  private final case class Hover(
    header: String,
    name: String,
    raw: String,
    precision: Precision,
    last: Boolean
  )

  private final case class Column(julian: Option[String], gregorian: String, jewish: String)

  private def endHover(bound: Bound)(using Language.Spec): Hover =
    val (header, name) = bound.role match
      case Role.From => (Messages.text("date.from"), "from")
      case Role.NotBefore => (Messages.text("date.notBefore"), "notBefore")
      case Role.To => (Messages.text("date.to"), "to")
      case Role.NotAfter => (Messages.text("date.notAfter"), "notAfter")
    Hover(header, name, bound.raw, bound.precision, bound.role.isEnd)

  private def hoverTable(
    element: Xml.Element,
    hovers: Seq[Hover],
    errorReporter: PageErrorReporter,
    sourceJulian: Boolean,
    tipIds: Option[IdGenerator]
  )(using Language.Spec): Xml.Element =
    loadColumns(hovers, sourceJulian) match
      case Left(messages) =>
        reject(element, errorReporter, messages)
      case Right(columns) =>
        wrap(element, endsTable(
          valueHeaders = hovers.map(_.header),
          julian = if sourceJulian then Some(columns.map(_.julian.get)) else None,
          gregorian = columns.map(_.gregorian),
          jewish = columns.map(_.jewish)
        ), errorReporter, tipIds)

  private def loadColumns(
    hovers: Seq[Hover],
    useJulian: Boolean
  )(using Language.Spec): Either[Seq[String], Seq[Column]] =
    val loaded: Seq[Either[String, Column]] = hovers.map(hover => loadBound(hover, useJulian))
    val errors: Seq[String] = loaded.collect { case Left(message) => message }.distinct
    if errors.nonEmpty then Left(errors)
    else Right(loaded.collect { case Right(column) => column })

  private def loadBound(hover: Hover, useJulian: Boolean)(using Language.Spec): Either[String, Column] =
    val loaded: Either[String, Column] =
      if useJulian then
        expand(Julian, hover.precision, hover.last).map: day =>
          Column(Some(dayString(day)), dayString(day.to(Gregorian)), dayString(day.to(Jewish)))
      else
        expand(Gregorian, hover.precision, hover.last).map: day =>
          Column(None, dayString(day), dayString(day.to(Jewish)))
    loaded.left.map(message => s"$message (${hover.name}=${hover.raw})")

  private def expand(
    calendar: Calendar,
    precision: Precision,
    last: Boolean
  ): Either[String, calendar.Day] =
    catchBound:
      precision match
        case Precision.Year(year) =>
          val y: calendar.Year = calendar.Year(year)
          if last then y.lastDay else y.firstDay
        case Precision.YearMonth(year, month) =>
          val m: calendar.Month = calendar.Year(year).month(month)
          if last then m.lastDay else m.firstDay
        case Precision.Day(year, month, day) =>
          calendar.Year(year).month(month).day(day)

  private def catchBound[A](load: => A): Either[String, A] =
    try Right(load)
    catch case e: IllegalArgumentException => Left(e.getMessage)

  private def dayString(day: Language.ToString)(using spec: Language.Spec): String =
    day.toLanguageString

  private def endsTable(
    valueHeaders: Seq[String],
    julian: Option[Seq[String]],
    gregorian: Seq[String],
    jewish: Seq[String]
  )(using Language.Spec): Xml.Element =
    val julianRow: Option[Xml.Element] = julian.map(values => dataRow(Messages.text("date.julian"), values))
    table(Seq(headerRow(Messages.text("date.calendar") +: valueHeaders)) ++ julianRow.toSeq ++ Seq(
      dataRow(Messages.text("date.gregorian"), gregorian),
      dataRow(Messages.text("date.jewish"), jewish)
    ))

  private def table(rows: Seq[Xml.Element]): Xml.Element =
    Xml.element(XmlElement.Table).setChildren(rows.map(el => el: Xml.Node))

  private def headerRow(labels: Seq[String]): Xml.Element =
    Xml.element(XmlElement.Tr).setChildren(
      labels.map(label => Xml.element(XmlElement.Th).setText(label): Xml.Node)
    )

  private def dataRow(calendar: String, values: Seq[String]): Xml.Element =
    Xml.element(XmlElement.Tr).setChildren(
      (calendar +: values).map(text => Xml.element(XmlElement.Td).setText(text): Xml.Node)
    )

  private def parseValue(name: String, raw: String): Either[String, Precision] =
    if raw.contains("..") then Left(s"`..` is not a W3C temporal value ($name=$raw)")
    else parseTemporal(raw) match
      case Right(precision) => Right(precision)
      case Left(ParseFail.TooFew) => Left(s"Too few dashes in '$name': $raw")
      case Left(ParseFail.TooMany) => Left(s"Too many dashes in '$name': $raw")
      case Left(ParseFail.NotDate) => Left(s"Not a date ($name=$raw)")

  private enum ParseFail:
    case TooFew, TooMany, NotDate

  /** W3C date: optional leading `-`, year of at least four digits, optional `-MM` and `-DD`,
    * optional `T` time on a full day. Time is ignored after the day is read. Timezone is rejected. */
  private def parseTemporal(raw: String): Either[ParseFail, Precision] =
    val bce: Boolean = raw.startsWith("-")
    val body: String = if bce then raw.drop(1) else raw
    if body.isEmpty then Left(ParseFail.NotDate)
    else
      val tAt: Int = body.indexOf('T')
      val datePart: String = if tAt < 0 then body else body.take(tAt)
      val timePart: String = if tAt < 0 then "" else body.drop(tAt)
      // limit -1 keeps a trailing empty piece; the default split would drop it and accept `1800-11-`.
      val parts: Seq[String] = datePart.split("-", -1).toSeq
      if parts.isEmpty || parts.exists(_.isEmpty) then Left(ParseFail.TooFew)
      else if parts.length > 3 then Left(ParseFail.TooMany)
      else if !yearField(parts.head) then Left(ParseFail.NotDate)
      else if parts.drop(1).exists(part => !twoDigits(part)) then Left(ParseFail.NotDate)
      else if timePart.nonEmpty && (parts.length != 3 || !validTime(timePart)) then Left(ParseFail.NotDate)
      else
        val year: Int = if bce then -parts.head.toInt else parts.head.toInt
        parts match
          case Seq(_) => Right(Precision.Year(year))
          case Seq(_, month) => Right(Precision.YearMonth(year, month.toInt))
          case Seq(_, month, day) => Right(Precision.Day(year, month.toInt, day.toInt))
          case _ => Left(ParseFail.NotDate)

  // Corpus dates such as `797-11-23` omit the leading digit. Month and day stay two digits.
  private def yearField(text: String): Boolean =
    text.nonEmpty && text.forall(_.isDigit)

  private def twoDigits(text: String): Boolean =
    text.length == 2 && text.forall(_.isDigit)

  private def validTime(time: String): Boolean =
    if !time.startsWith("T") then false
    else
      val rest: String = time.drop(1)
      val (clock, fraction) = rest.span(_ != '.')
      val parts: Seq[String] = clock.split(":", -1).toSeq
      val clockOk: Boolean =
        (parts.length == 2 || parts.length == 3) && parts.forall(twoDigits)
      val fractionOk: Boolean =
        fraction.isEmpty || (fraction.length > 1 && fraction.drop(1).forall(_.isDigit))
      clockOk && fractionOk

  private def reversed(start: Bound, end: Bound): Boolean =
    yearOf(end.precision) < yearOf(start.precision) ||
      (yearOf(end.precision) == yearOf(start.precision) && endBeforeStart(start.precision, end.precision))

  private def reversedMessage(start: Bound, end: Bound): String =
    s"Date range is reversed (${roleName(start.role)}=${start.raw}, ${roleName(end.role)}=${end.raw})"

  private def roleName(role: Role): String = role match
    case Role.From => "from"
    case Role.NotBefore => "notBefore"
    case Role.To => "to"
    case Role.NotAfter => "notAfter"

  /** One place a date occupies in a year. Month `0` means the date names no month.
    * `groupsDay` is true only for one exact day, so a range does not join that day's line. */
  final case class Slot(month: Int, day: Int, groupsDay: Boolean) derives CanEqual

  final case class Filing(
    years: Seq[Int],
    label: String,
    slotsIn: Int => Seq[Slot]
  ):
    def sortIn(year: Int): (Int, Int) =
      slotsIn(year).headOption.fold((0, 0))(slot => (slot.month, slot.day))

  def emptyFiling: Filing = undated("")

  /** One read of the temporal attributes: the filing, the `@when` token, and whether any is set. */
  private[markup] def filed(date: Xml.Element): (Filing, Option[String], Boolean) =
    val prose: String = PlainText.visible(date, skipNotes = true, skipTips = false)
    temporal(date) match
      case Temporal.Absent =>
        (undated(prose), None, false)
      case Temporal.Invalid(_, when, _) =>
        (undated(prose), when, true)
      case Temporal.When(raw, precision) =>
        val groupsDay: Boolean = precision match
          case Precision.Day(_, _, _) => true
          case Precision.Year(_) | Precision.YearMonth(_, _) => false
        (oneYear(precision, raw, prose, groupsDay), Some(raw), true)
      case Temporal.Range(start, end) =>
        val filing: Filing = (start, end) match
          case (Some(from), Some(to)) => bothEnds(from, to, prose)
          case (Some(one), None) => oneYear(one.precision, one.raw, prose, groupsDay = false)
          case (None, Some(one)) => oneYear(one.precision, one.raw, prose, groupsDay = false)
          case (None, None) => undated(prose)
        (filing, None, true)

  private def undated(label: String): Filing =
    Filing(Seq.empty, label, _ => Seq(Slot(0, 0, false)))

  private def oneYear(precision: Precision, raw: String, prose: String, groupsDay: Boolean): Filing =
    val slot: Slot = slotOf(precision, groupsDay)
    Filing(
      Seq(yearOf(precision)),
      if prose.nonEmpty then prose else raw,
      _ => Seq(slot)
    )

  private def bothEnds(start: Bound, end: Bound, prose: String): Filing =
    val aRaw: String = start.raw
    val bRaw: String = end.raw
    val a: Int = yearOf(start.precision)
    val b: Int = yearOf(end.precision)
    // U+2013 between the attribute strings. U+2014 between prose and that range.
    val label: String =
      if a == b then
        if prose.nonEmpty then prose else rangeLabel(aRaw, bRaw)
      else if prose.nonEmpty then s"$prose \u2014 ${rangeLabel(aRaw, bRaw)}"
      else rangeLabel(aRaw, bRaw)
    val startSlot: Slot = slotOf(start.precision, groupsDay = false)
    val endSlot: Slot = slotOf(end.precision, groupsDay = false)
    val slots: Int => Seq[Slot] =
      if b == a then _ => sameYearSlots(start.precision, end.precision)
      else if b == a + 1 then year => Seq(if year == b then endSlot else startSlot)
      else _ => Seq(startSlot)
    if b < a then undated(label)
    else if b == a && endBeforeStart(start.precision, end.precision) then undated(label)
    else if b == a + 1 then Filing(Seq(a, b), label, slots)
    else Filing(Seq(a), label, slots)

  // Months and days only. A missing month on either end is not this inversion.
  private def endBeforeStart(start: Precision, end: Precision): Boolean =
    (monthOf(start), monthOf(end)) match
      case (Some(fromMonth), Some(toMonth)) if toMonth < fromMonth => true
      case (Some(fromMonth), Some(toMonth)) if toMonth == fromMonth =>
        (dayOf(start), dayOf(end)) match
          case (Some(fromDay), Some(toDay)) => toDay < fromDay
          case _ => false
      case _ => false

  private def rangeLabel(aRaw: String, bRaw: String): String =
    s"$aRaw \u2013 $bRaw"

  private def slotOf(precision: Precision, groupsDay: Boolean): Slot =
    precision match
      case Precision.Day(_, month, day) => Slot(month, day, groupsDay)
      case Precision.YearMonth(_, month) => Slot(month, 0, false)
      case Precision.Year(_) => Slot(0, 0, false)

  /** Both ends name a month: one slot per month from the first through the last.
    * The first slot keeps the old sort position. A range joins a day line only when both ends are that day. */
  private def sameYearSlots(start: Precision, end: Precision): Seq[Slot] =
    (monthOf(start), monthOf(end)) match
      case (Some(fromMonth), Some(toMonth)) if toMonth >= fromMonth =>
        val startDay: Option[Int] = dayOf(start)
        val endDay: Option[Int] = dayOf(end)
        val startNum: Int = startDay.getOrElse(0)
        val endNum: Int = endDay.getOrElse(0)
        val sameDay: Boolean =
          fromMonth == toMonth && startDay.isDefined && endDay.isDefined && startNum == endNum
        (fromMonth to toMonth).toSeq.map: month =>
          val day: Int =
            if month == fromMonth then startNum
            else if month == toMonth then endNum
            else 0
          Slot(month, day, sameDay && month == fromMonth)
      case _ =>
        Seq(slotOf(start, groupsDay = false))

  private def yearOf(precision: Precision): Int = precision match
    case Precision.Year(year) => year
    case Precision.YearMonth(year, _) => year
    case Precision.Day(year, _, _) => year

  private def monthOf(precision: Precision): Option[Int] = precision match
    case Precision.Year(_) => None
    case Precision.YearMonth(_, month) => Some(month)
    case Precision.Day(_, month, _) => Some(month)

  private def dayOf(precision: Precision): Option[Int] = precision match
    case Precision.Day(_, _, day) => Some(day)
    case Precision.Year(_) | Precision.YearMonth(_, _) => None
