package net.collatex.reptilian.display

import org.scalatest.funsuite.AnyFunSuite

class OutputFormatTest extends AnyFunSuite:

  test("Output formats have unique canonical names"):
    val names = OutputFormat.values.map(_.canonicalName)
    assert(names.distinct.length == names.length)

  test("Canonical names identify exactly the supported serialization formats"):
    val expected = Set(
      "ribbon",
      "table-h",
      "table-v",
      "html-h",
      "html-v",
      "json",
      "dot",
      "svg",
      "svg-rich",
      "graphml",
      "tei",
      "xml"
    )

    assert(
      OutputFormat.values.map(_.canonicalName).toSet == expected
    )
