package net.collatex.reptilian.display

/** Distinct serialization formats supported by the display subsystem. */
enum OutputFormat(val canonicalName: String):
  case Ribbon extends OutputFormat("ribbon")
  case TableH extends OutputFormat("table-h")
  case TableV extends OutputFormat("table-v")
  case HtmlH extends OutputFormat("html-h")
  case HtmlV extends OutputFormat("html-v")
  case Json extends OutputFormat("json")
  case Dot extends OutputFormat("dot")
  case Svg extends OutputFormat("svg")
  case SvgRich extends OutputFormat("svg-rich")
  case GraphMl extends OutputFormat("graphml")
  case Tei extends OutputFormat("tei")
  case Xml extends OutputFormat("xml")

object OutputFormat:
  def fromCanonicalName(name: String): Option[OutputFormat] =
    values.find(_.canonicalName == name)