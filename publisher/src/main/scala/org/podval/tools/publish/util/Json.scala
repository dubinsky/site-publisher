package org.podval.tools.publish.util

/** Compact JSON strings for published data files.
  *
  * Escapes `"`, `\`, `\b`, `\f`, `\n`, `\r`, `\t`, `<`, `>`, `&`, and other controls.
  * `org.podval.tools.publish.js.Js.quote` is a JavaScript literal: it also escapes `'`,
  * U+2028, and U+2029, and it writes backspace and form feed as `\u0008` and `\u000c`.
  */
object Json:
  def string(s: String): String =
    val escaped: String = s.flatMap:
      case '"' => "\\\""
      case '\\' => "\\\\"
      case '\b' => "\\b"
      case '\f' => "\\f"
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\t' => "\\t"
      case '<' => "\\u003c"
      case '>' => "\\u003e"
      case '&' => "\\u0026"
      case c if c < 32 => f"\\u${c.toInt}%04x"
      case c => c.toString
    s"\"$escaped\""

  /** Compact object. `key` is raw and escaped with `string`. `value` is already-encoded JSON
    * (a `string` result, a number's digits, the token `null`, or object/array text). No spaces.
    */
  def obj(fields: Seq[(String, String)]): String =
    fields.map((key, value) => s"${string(key)}:$value").mkString("{", ",", "}")

  /** Compact array of already-encoded JSON values. No spaces. */
  def arr(values: Seq[String]): String =
    values.mkString("[", ",", "]")
