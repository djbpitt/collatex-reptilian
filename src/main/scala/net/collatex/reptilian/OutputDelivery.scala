package net.collatex.reptilian

import net.collatex.reptilian.ParseArgs.HtmlExtension
import net.collatex.reptilian.display.OutputFormat

/** Construct output filenames and deliver serialized output. */
object OutputDelivery:

  /** Construct an output filename by appending a format-specific suffix.
    *
    * The base path is preserved literally, including any existing
    * filename extension. The HTML extension affects only HTML output
    * formats. This method performs no filesystem access.
    *
    * @param basePath
    *   Validated output base path
    * @param format
    *   Serialization format
    * @param htmlExtension
    *   Filename extension for HTML output
    * @return
    *   Output filename, including any directory components
    */
  def outputFilename(
      basePath: String,
      format: OutputFormat,
      htmlExtension: HtmlExtension
  ): String =
    val suffix = format match
      case OutputFormat.Ribbon  => s".ribbon.${htmlExtension.extension}"
      case OutputFormat.TableH  => ".table-h.txt"
      case OutputFormat.TableV  => ".table-v.txt"
      case OutputFormat.HtmlH   => s".table-h.${htmlExtension.extension}"
      case OutputFormat.HtmlV   => s".table-v.${htmlExtension.extension}"
      case OutputFormat.Json    => ".json"
      case OutputFormat.Dot     => ".dot"
      case OutputFormat.Svg     => ".svg"
      case OutputFormat.SvgRich => ".rich.svg"
      case OutputFormat.GraphMl => ".graphml"
      case OutputFormat.Tei     => ".tei.xml"
      case OutputFormat.Xml     => ".xml"

    basePath + suffix
