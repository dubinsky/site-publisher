package org.podval.tools.publish.util

import java.util.Locale

final class Options(
  args: Array[String],
  environmentVariablesPrefix: String
):
  private val (optionArgs: List[String], positionalArgs: List[String]) = args.toList.partition(_.startsWith("--"))

  def positional(position: Int): String = positionalArgs(position)

  def positionals: List[String] = positionalArgs

  private val options: List[(String, String)] = optionArgs.map(_.substring(2)).map: string =>
    val eqIndex = string.indexOf('=')
    if eqIndex != -1
    then (string.substring(0, eqIndex), string.substring(eqIndex + 1))
    else (string, "true") // option without value is treated as a boolean option with value "true"

  def option(name: String): Option[String] = options
    .find(_._1 == name)
    .map(_._2)
    .orElse(sys.env.get(s"${environmentVariablesPrefix}_${name.toUpperCase(Locale.ROOT).replaceAll("-", "_")}"))

  def unknown(allowed: Set[String]): Option[String] =
    options.map(_._1).find(name => !allowed.contains(name))
  
  def booleanOption(name: String): Either[String, Boolean] =
    booleanOption(name, absent = false)

  def booleanOption(name: String, absent: Boolean): Either[String, Boolean] = option(name) match
    case None => Right(absent)
    case Some(value) if value.equalsIgnoreCase("true") => Right(true)
    case Some(value) if value.equalsIgnoreCase("false") => Right(false)
    case Some(_) => Left(name)
