package net.collatex.reptilian

import net.collatex.reptilian.ParseArgs.HtmlExtension
import net.collatex.reptilian.display.OutputFormat
import java.nio.file.{Files, Paths}
import ox.Chunk
import ox.flow.Flow
import scala.util.Using

/** Construct output filenames and deliver serialized output. */
object OutputDelivery:

  /** Construct an output filename by appending a format-specific suffix.
    *
    * The base path is preserved literally, including any existing filename extension. The HTML extension affects only
    * HTML output formats. This method performs no filesystem access.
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

  /** Deliver serialized byte chunks directly to a file.
    *
    * Creates the destination file if necessary and overwrites an existing file. Does not create missing parent
    * directories.
    *
    * Consumes the flow incrementally and preserves its bytes exactly. Closes the output stream on completion or
    * nonfatal failure.
    *
    * A failure may leave an empty or partially written destination.
    *
    * @param filename
    *   Complete destination path, including filename extension
    * @param content
    *   Flow of serialized byte chunks
    * @return
    *   Right(()) on success or Left containing an error diagnostic
    */
  def writeToFile(
      filename: String,
      content: Flow[Chunk[Byte]]
  ): Either[String, Unit] =
    Using(Files.newOutputStream(Paths.get(filename))) { stream =>
      content.runForeach(chunk => stream.write(chunk.toArray))
    }.toEither.left.map { error =>
      s"Failed to deliver output to '$filename': ${error.getMessage}"
    }
