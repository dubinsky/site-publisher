package org.podval.tools.publish.page

import org.podval.metadata.Language
import org.podval.tools.publish.markup.{Apparatus, Messages}
import org.podval.tools.publish.site.{ReaderFeatures, Site}
import org.podval.tools.publish.util.Icon
import org.podval.xml.Xml
import org.podval.xml.dsl
import org.podval.xml.dsl.{*, given}

private[publish] enum ColorScheme derives CanEqual:
  case System, Light, Dark
  def token: String = this match
    case System => "system"
    case Light => "light"
    case Dark => "dark"

private[publish] object ColorScheme:
  val all: List[ColorScheme] = ColorScheme.values.toList

private[publish] enum ApparatusMode derives CanEqual:
  case Distinct, Plain, Hidden
  def token: String = this match
    case Distinct => "distinct"
    case Plain => "plain"
    case Hidden => "hidden"

private[publish] object ApparatusMode:
  val all: List[ApparatusMode] = ApparatusMode.values.toList

object SiteChrome:
  private val glossaryExpand: String = "glossary-expand"
  private val abbrExpand: String = "abbr-expand"
  private val transclusionClean: String = "transclusion-clean"
  private val facsimileAside: String = "facsimile-aside"
  val settingsDefaultOff: Seq[String] = Seq(glossaryExpand, transclusionClean)
  val settingsDefaultOn: Seq[String] = Seq(abbrExpand, facsimileAside)
  private[publish] val apparatusModes: Seq[ApparatusMode] = ApparatusMode.all
  private[publish] val colorSchemes: Seq[ColorScheme] = ColorScheme.all

  def header(site: Site, page: MarkupPage): Xml.Element =
    given Language.Spec = site.languageSpec
    val features: ReaderFeatures = site.readerFeatures
    val browse: Seq[Xml.Element] = Seq(
      page.up.flatMap(up => Option.when(up.up.isDefined)(up.navRef(Icon.arrowUp))),
      page.prev.map(_.navRef(Icon.arrowLeft)),
      page.next.map(_.navRef(Icon.arrowRight))
    ).flatten
    val views: Seq[Xml.Element] = page.formatLinks ++ page.translationLinks ++ page.readingLinks
    page.withInterfaceLang(dsl.header(className := "site-header",
      div(className := "wrapper",
        a(
          className := "site-title",
          href := "/",
          rel := "author",
          NamedWindows.hierarchyTarget(site.config).map(name => target := name),
          site.config.title
        ),
        div(className := "site-header-tools",
          Option.when(site.config.search.enabled)(headerSearch(site)),
          button(
            className := "nav-toggle",
            `type` := "button",
            aria("expanded") := "false",
            aria("controls") := "site-nav",
            aria("label") := Messages.text("nav.menu"),
            span(className := "nav-toggle-icon")
          ),
          nav(id := "site-nav", className := "site-nav",
            navGroup("nav-pages", site.pages.headerPages.map(_.ref())),
            navGroup("nav-browse", browse),
            navGroup("nav-views", views)
          ),
          details(className := "site-settings",
            summary(
              className := "site-settings-toggle",
              titleAttr := Messages.text("nav.settings"),
              aria("label") := Messages.text("nav.settings"),
              Icon.gear.html
            ),
            div(className := "site-settings-menu", role := "group", aria("label") := Messages.text("nav.settings"),
              div(className := "site-settings-section", colorSchemeSetting(site)),
              Option.when(features.inText)(
                div(
                  className := "site-settings-section",
                  role := "group",
                  aria("labelledby") := "setting-in-text-label",
                  div(
                    className := "site-settings-heading",
                    id := "setting-in-text-label",
                    Messages.text("settings.in-text")
                  ),
                  Option.when(features.terms)(
                    label(className := "site-settings-item",
                      input(
                        `type` := "checkbox",
                        id := s"setting-$glossaryExpand",
                        attr("data-setting") := glossaryExpand
                      ),
                      Messages.text("settings.glossary")
                    )
                  ),
                  Option.when(features.choice)(
                    label(className := "site-settings-item",
                      input(
                        `type` := "checkbox",
                        id := s"setting-$abbrExpand",
                        attr("data-setting") := abbrExpand,
                        attr("checked") := "checked"
                      ),
                      Messages.text("settings.editorial")
                    )
                  )
                )
              ),
              Option.when(features.layout)(
                div(className := "site-settings-section",
                  Option.when(features.transclusion)(
                    label(className := "site-settings-item",
                      input(
                        `type` := "checkbox",
                        id := s"setting-$transclusionClean",
                        attr("data-setting") := transclusionClean
                      ),
                      Messages.text("settings.transclusion")
                    )
                  ),
                  Option.when(features.facsimile)(
                    label(className := "site-settings-item",
                      input(
                        `type` := "checkbox",
                        id := s"setting-$facsimileAside",
                        attr("data-setting") := facsimileAside,
                        attr("checked") := "checked"
                      ),
                      Messages.text("settings.facsimile")
                    )
                  )
                )
              ),
              Option.when(features.apparatus.nonEmpty)(
                div(
                  className := "site-settings-section",
                  features.apparatus.map: kind =>
                    apparatusSetting(site, kind, Messages.text(s"settings.${kind.token}"))
                )
              )
            )
          )
        )
      )
    ))

  private def headerSearch(site: Site): Xml.Element =
    given Language.Spec = site.languageSpec
    val accessible: String = Messages.text("nav.search")
    element(
      "form",
      className := "header-search",
      attr("action") := "/search",
      attr("method") := "get",
      role := "search",
      button(
        `type` := "submit",
        aria("label") := accessible,
        Icon("magnifying-glass", Icon.Solid).html
      ),
      input(
        `type` := "search",
        attr("name") := "q",
        aria("label") := accessible
      )
    )

  private def colorSchemeSetting(site: Site): Xml.Element =
    given Language.Spec = site.languageSpec
    div(
      className := "site-settings-choice",
      role := "radiogroup",
      aria("labelledby") := "setting-color-scheme-label",
      span(id := "setting-color-scheme-label", className := "site-settings-choice-label", Messages.text("settings.color")),
      div(
        className := "site-settings-radios",
        colorSchemes.map: scheme =>
          val text: String = scheme match
            case ColorScheme.System => Messages.text("settings.system")
            case ColorScheme.Light => Messages.text("settings.light")
            case ColorScheme.Dark => Messages.text("settings.dark")
          colorChoice(scheme.token, text, selected = scheme == colorSchemes.head)
      )
    )

  private def colorChoice(value: String, text: String, selected: Boolean): Xml.Element =
    label(
      input(
        `type` := "radio",
        attr("name") := "color-scheme",
        attr("value") := value
      ).when(selected)(attr("checked") := "checked"),
      text
    )

  private def apparatusSetting(site: Site, kind: Apparatus, groupLabel: String): Xml.Element =
    val setting: String = kind.settingName
    div(
      className := "site-settings-choice",
      role := "radiogroup",
      // Not `data-apparatus`: that attribute is the prose mark, and those rules would wrap this group.
      attr("data-apparatus-kind") := kind.token,
      aria("labelledby") := s"setting-$setting-label",
      span(id := s"setting-$setting-label", className := "site-settings-choice-label", groupLabel),
      div(
        className := "site-settings-radios",
        apparatusModes.map: mode =>
          label(
            input(
              `type` := "radio",
              attr("name") := setting,
              attr("value") := mode.token
            ).when(mode == apparatusModes.head)(attr("checked") := "checked"),
            apparatusLabel(site, kind, mode)
          )
      )
    )

  /** Distinct shows the marks the text uses. Additions `[ ]`, deletions struck through, sources `< >`. */
  private def apparatusLabel(site: Site, kind: Apparatus, mode: ApparatusMode): String =
    given Language.Spec = site.languageSpec
    mode match
      case ApparatusMode.Plain => Messages.text("settings.plain")
      case ApparatusMode.Hidden => Messages.text("settings.hidden")
      case ApparatusMode.Distinct => kind match
        case Apparatus.Add => Messages.text("settings.distinct.add")
        case Apparatus.Del => Messages.text("settings.distinct.del")
        case Apparatus.See => Messages.text("settings.distinct.see")

  private def navGroup(cls: String, items: Seq[Xml.Element]): Option[Xml.Element] =
    Option.when(items.nonEmpty)(div(className := s"nav-group $cls", items))
