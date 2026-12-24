package net.collatex.reptilian

import java.nio.file.{Files, InvalidPathException, Paths}
import org.rogach.scallop.*
import org.rogach.scallop.exceptions.{Help, ScallopException}
import net.collatex.reptilian.display.OutputFormat

object ParseArgs:

  /** Reasons for terminating the collation pipeline early. */
  enum PipelineExit:
    case Help(text: String)
    case Error(message: String)

  enum HtmlExtension(val extension: String):
    case Html extends HtmlExtension("html")
    case Xhtml extends HtmlExtension("xhtml")

  /** Validated, effective command-line options. */
  case class CliOptions(
      manifestFilename: String,
      formats: Set[OutputFormat],
      htmlExtension: HtmlExtension,
      output: Option[String]
  )

  private val htmlExtensionLookup: Map[String, HtmlExtension] =
    HtmlExtension.values.map(value => value.extension -> value).toMap

  /** Accepted spelling, serialization format, and user-facing description. */
  private case class FormatSpec(
      spelling: String,
      format: OutputFormat,
      description: String
  )

  private val formatSpecs = Vector(
    FormatSpec("ribbon", OutputFormat.Ribbon, "Alignment ribbon (HTML)"),
    FormatSpec("table", OutputFormat.TableH, "Plain-text table, horizontal (one row per witness) (default)"),
    FormatSpec("table-h", OutputFormat.TableH, "Synonym for table"),
    FormatSpec("table-v", OutputFormat.TableV, "Plain-text table, vertical (one column per witness)"),
    FormatSpec("html-h", OutputFormat.HtmlH, "HTML table, horizontal (one row per witness)"),
    FormatSpec("html-v", OutputFormat.HtmlV, "HTML table, vertical (one column per witness)"),
    FormatSpec("json", OutputFormat.Json, "JSON output"),
    FormatSpec("dot", OutputFormat.Dot, "Rhine delta (variant graph) in Graphviz DOT format"),
    FormatSpec("svg", OutputFormat.Svg, "Rhine delta (variant graph) as SVG (one reading per token)"),
    FormatSpec(
      "svg-rich",
      OutputFormat.SvgRich,
      "Rhine delta (variant graph) as SVG (one reading per witness per token)"
    ),
    FormatSpec("graphml", OutputFormat.GraphMl, "GraphML XML output"),
    FormatSpec("tei", OutputFormat.Tei, "TEI XML (parallel segmentation)"),
    FormatSpec("xml", OutputFormat.Xml, "XML output")
  )

  private val formatLookup: Map[String, OutputFormat] =
    formatSpecs.map(spec => spec.spelling -> spec.format).toMap

  private val formatDescription: String =
    "Space-separated list of output formats. " +
      "One or more values required if this option is supplied. " +
      "Multiple distinct output formats require an --output value. " +
      "See \"Allowed formats\" below."

  /** Enforce occurrence cardinality without validating format vocabulary. */
  private val formatConverter: ValueConverter[Set[String]] =
    new ValueConverter[Set[String]]:

      override val argType: ArgType.LIST.type = ArgType.LIST

      override def parse(
          occurrences: List[(String, List[String])]
      ): Either[String, Option[Set[String]]] =
        occurrences match
          case Nil =>
            Right(None)

          case (_, Nil) :: Nil =>
            Left("--format requires at least one value")

          case (_, values) :: Nil =>
            Right(Some(values.toSet))

          case _ =>
            Left("--format may be specified only once")

  /** Validate an output base path without modifying it or the filesystem. */
  private def validateOutputPath(value: String): Either[String, Unit] =
    if value.isEmpty then Left("--output requires a non-empty base path")
    else
      try
        val path = Paths.get(value)
        val filename = Option(path.getFileName).map(_.toString)

        if filename.forall(name => name.isEmpty || name.forall(_ == '.')) then
          Left("--output must specify a valid, non-empty filename component")
        else
          val absolutePath = path.toAbsolutePath
          val parent = absolutePath.getParent

          if !Files.exists(parent) then Left(s"--output parent directory does not exist: $parent")
          else if !Files.isDirectory(parent) then Left(s"--output parent path is not a directory: $parent")
          else if !Files.isWritable(parent) then Left(s"--output parent directory is not writable: $parent")
          else Right(())
      catch
        case e: InvalidPathException =>
          Left(s"Invalid --output path: ${e.getReason}")
        case e: SecurityException =>
          Left(s"Cannot access --output path: ${e.getMessage}")

  /** Internal exception used to transfer Scallop's termination outcome. */
  private case class ParsingStopped(outcome: PipelineExit) extends RuntimeException

  private class CliHelpFormatter extends ScallopHelpFormatter:

    private def getFormatsHelp(s: Scallop): String =
      val lines = formatSpecs.map { spec =>
        Right(
          HelpInfo(
            argLine = spec.spelling,
            description = spec.description,
            defaultValue = () => None
          )
        )
      }.toList

      "Allowed formats:\n" +
        Formatter.format(lines, s.helpWidth, false)

    override protected def getTrailingArgsSectionName: String =
      "Manifest:"

    override def getChoiceHelpText(
        description: String,
        choices: Seq[String]
    ): String =
      description

    override def formatHelp(
        s: Scallop,
        subcommandPrefix: String
    ): String =

      val sections = List(
        getTrailingArgsHelp(s).trim,
        "Options:\n" + getOptionsHelp(s),
        getFormatsHelp(s),
        getSubcommandsHelp(s, subcommandPrefix).trim
      ).filter(_.nonEmpty)

      sections
        .mkString("\n\n")
        .split("\n")
        .map(_.stripTrailing())
        .mkString("\n")

  /** Scallop declarations and application-specific validation. */
  private class CliConfig(arguments: Seq[String]) extends ScallopConf(arguments):

    helpFormatter = new CliHelpFormatter

    banner(
      """Usage:
        |  java -cp collatex-reptilian-<version>.jar
        |    net.collatex.reptilian.manifest <manifest-filename> [options]
        |""".stripMargin
    )

    appendDefaultToDescription = false

    val formats: ScallopOption[Set[String]] = opt[Set[String]](
      name = "format",
      short = 'f',
      descr = formatDescription,
      default = Some(Set("table")),
      argName = "format"
    )(using formatConverter)

    val htmlExtension: ScallopOption[String] = choice(
      choices = HtmlExtension.values.toSeq.map(_.extension),
      name = "html-extension",
      short = 'e',
      descr = "Filename extension for HTML output: html (default) or xhtml. " +
        "Ignored unless an HTML output format is requested.",
      default = Some(HtmlExtension.Html.extension),
      argName = "extension"
    )

    val output: ScallopOption[String] = opt[String](
      name = "output",
      short = 'o',
      descr = "Base path for output files. The parent directory must exist " +
        "and be writable. Output filename extensions are appended automatically. " +
        "If omitted, output is written to stdout.",
      argName = "base-path"
    )

    val manifestFilename: ScallopOption[String] = trailArg[String](
      name = "manifest-filename",
      descr = "Manifest path or URL, ending with '.json'.",
      required = true
    )

    /** Normalize validated format spellings and deduplicate aliases. */
    def canonicalFormats: Set[OutputFormat] =
      formats().map(formatLookup)

    addValidation {
      if manifestFilename().endsWith(".json") then Right(())
      else Left("Manifest filename must end with '.json'")
    }

    addValidation {
      val invalid = formats().filterNot(formatLookup.contains)

      if invalid.nonEmpty then
        Left(
          s"Invalid format values: ${invalid.toList.sorted.mkString(", ")}. " +
            s"Allowed values: ${formatSpecs.map(_.spelling).mkString(", ")}"
        )
      else if canonicalFormats.size > 1 && output.toOption.isEmpty then
        Left("Multiple distinct output formats require an --output value")
      else Right(())
    }

    addValidation {
      output.toOption match
        case Some(path) => validateOutputPath(path)
        case None       => Right(())
    }

    override protected def onError(e: Throwable): Unit =
      e match
        case Help(_) =>
          throw ParsingStopped(
            PipelineExit.Help(builder.getFullHelpString())
          )

        case error: ScallopException =>
          throw ParsingStopped(
            PipelineExit.Error(
              s"Error: ${error.getMessage}\n\n${builder.getFullHelpString()}"
            )
          )

        case other =>
          throw other

    verify()

  /** Parse and validate command-line arguments.
    *
    * Right contains the validated, effective CLI options. Left contains either requested help or an error diagnostic.
    *
    * This method neither prints output nor terminates the JVM.
    */
  def parseArgs(
      args: Seq[String]
  ): Either[PipelineExit, CliOptions] =
    try
      val config = new CliConfig(args)

      Right(
        CliOptions(
          manifestFilename = config.manifestFilename(),
          formats = config.canonicalFormats,
          htmlExtension = htmlExtensionLookup(config.htmlExtension()),
          output = config.output.toOption
        )
      )
    catch
      case ParsingStopped(outcome) =>
        Left(outcome)
