package org.podval.tools.publish.util

object PackageVersion:
  def of(cls: Class[?]): String =
    Option(cls.getPackage.getImplementationVersion).map(_.trim).filter(_.nonEmpty).getOrElse("unknown")
