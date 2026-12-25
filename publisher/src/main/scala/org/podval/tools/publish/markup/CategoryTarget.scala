package org.podval.tools.publish.markup

import zio.blocks.schema.yaml.{Yaml, YamlCodec}

enum CategoryTarget derives CanEqual:
  /** `raw` is the YAML scalar, unchanged, for the unresolved message.
    * `ref` is what `Pages.resolve` receives. */
  case Ref(raw: String, ref: String)
  /** Closed brackets that `WikiLink.parseTarget` rejected. No lookup. */
  case Unparsed(raw: String)
  /** Whitespace-only scalar. Dropped after decode. */
  case Blank(raw: String)

object CategoryTarget:
  def decode(raw: String): CategoryTarget =
    val trimmed: String = raw.trim
    if trimmed.isEmpty then Blank(raw)
    else WikiLink.parseTarget(trimmed).map(target => Ref(raw, target.ref)).getOrElse:
      val closed: Boolean =
        trimmed.endsWith("]]") && (trimmed.startsWith("[[") || trimmed.startsWith("![["))
      if closed then Unparsed(raw) else Ref(raw, trimmed)

  def codec: YamlCodec[CategoryTarget] = new YamlCodec[CategoryTarget]:
    def encodeValue(target: CategoryTarget): Yaml = target match
      case Ref(raw, _) => Yaml.Scalar(raw)
      case Unparsed(raw) => Yaml.Scalar(raw)
      case Blank(raw) => Yaml.Scalar(raw)

    def decodeValue(yaml: Yaml): CategoryTarget = yaml match
      case Yaml.Scalar(value, _) => CategoryTarget.decode(value)
      case _ => error("Expected scalar value")
