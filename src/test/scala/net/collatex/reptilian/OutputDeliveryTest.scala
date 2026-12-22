package net.collatex.reptilian

import net.collatex.reptilian.OutputDelivery.outputFilename
import net.collatex.reptilian.ParseArgs.HtmlExtension
import net.collatex.reptilian.display.OutputFormat
import org.scalatest.funsuite.AnyFunSuite

class OutputDeliveryTest extends AnyFunSuite:

  private val basePath = "collation"

  // Expected filenames for each format with each HTML extension.
  private val expectedFilenames = Vector(
    (OutputFormat.Ribbon,  "collation.ribbon.html",  "collation.ribbon.xhtml"),
    (OutputFormat.TableH,  "collation.table-h.txt",  "collation.table-h.txt"),
    (OutputFormat.TableV,  "collation.table-v.txt",  "collation.table-v.txt"),
    (OutputFormat.HtmlH,   "collation.table-h.html", "collation.table-h.xhtml"),
    (OutputFormat.HtmlV,   "collation.table-v.html", "collation.table-v.xhtml"),
    (OutputFormat.Json,    "collation.json",         "collation.json"),
    (OutputFormat.Dot,     "collation.dot",          "collation.dot"),
    (OutputFormat.Svg,     "collation.svg",          "collation.svg"),
    (OutputFormat.SvgRich, "collation.rich.svg",     "collation.rich.svg"),
    (OutputFormat.GraphMl, "collation.graphml",      "collation.graphml"),
    (OutputFormat.Tei,     "collation.tei.xml",      "collation.tei.xml"),
    (OutputFormat.Xml,     "collation.xml",          "collation.xml")
  )

  for (format, expectedHtml, expectedXhtml) <- expectedFilenames do

    test(s"${format.canonicalName} filename with HTML extension"):
      assert(
        outputFilename(basePath, format, HtmlExtension.Html) ==
          expectedHtml
      )

    test(s"${format.canonicalName} filename with XHTML extension"):
      assert(
        outputFilename(basePath, format, HtmlExtension.Xhtml) ==
          expectedXhtml
      )

  test("Relative base path with parent directory is preserved"):
    assert(
      outputFilename(
        "results/collation",
        OutputFormat.Json,
        HtmlExtension.Html
      ) == "results/collation.json"
    )

  test("Absolute base path is preserved"):
    assert(
      outputFilename(
        "/tmp/collation",
        OutputFormat.SvgRich,
        HtmlExtension.Html
      ) == "/tmp/collation.rich.svg"
    )

  test("Existing output extension is not removed"):
    assert(
      outputFilename(
        "collation.json",
        OutputFormat.Json,
        HtmlExtension.Html
      ) == "collation.json.json"
    )

  test("Existing unrelated extension is not removed"):
    assert(
      outputFilename(
        "collation.v2",
        OutputFormat.Json,
        HtmlExtension.Html
      ) == "collation.v2.json"
    )

  test("Hidden filename is preserved"):
    assert(
      outputFilename(
        ".collation",
        OutputFormat.Json,
        HtmlExtension.Html
      ) == ".collation.json"
    )

  test("Spaces in base path are preserved"):
    assert(
      outputFilename(
        "my results/my collation",
        OutputFormat.Ribbon,
        HtmlExtension.Xhtml
      ) == "my results/my collation.ribbon.xhtml"
    )
