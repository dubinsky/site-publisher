package org.podval.tools.publish.util

import zio.blocks.schema.yaml.Yaml

object YamlBlank:
  /** A blank top-level `lang` scalar becomes YAML null.
    * A quoted blank is a scalar, and derived `Option` treats only null as absent.
    * Not recursive. */
  def nullBlankLang(yaml: Yaml): Yaml = yaml match
    case Yaml.Mapping(entries) =>
      Yaml.Mapping(entries.map {
        case (key @ Yaml.Scalar("lang", _), Yaml.Scalar(raw, _)) if raw.trim.isEmpty =>
          (key, Yaml.NullValue)
        case entry => entry
      })
    case other => other
