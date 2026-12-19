package net.collatex.reptilian.display

/* To support svg mimetype (courtesy of Grok):

import sttp.model.MediaType
import sttp.tapir._
val Svg: CodecFormat = new CodecFormat {
  override val mediaType: MediaType = MediaType("image", "svg+xml")
}
 */

/* Distribution of responsibilities
 *
 * User chooses output format, which dictates mimetype/filename-extension based on content
 * Emitter does not need to know mimetype or extension (that is, context), which is handled by caller
 * Give writer to emitter so that it doesn't have to return
 *
 * Issue: What do we do on error? Web service currently returns string, which we can't do if the
 * emitter doesn't return? We could throw an exception and catch it at a higher level, but exceptions
 * are not very functional.
 * */

import net.collatex.reptilian.{
  AlignmentPoint,
  AlignmentRibbon,
  Siglum,
  TokenEnum,
  TokenRange,
  WitId,
  WitnessReadings,
  createDotString,
  createHorizontalRibbons,
  createSvg
}
import ox.Chunk
import ox.flow.Flow

import scala.annotation.{tailrec, unused}
import scala.collection.immutable.ListMap
import scala.collection.mutable.ListBuffer
import scala.xml.*

// JSON output
import ujson.*

// XML output, using Saxon for pretty-printing because Scala XML pretty-printing is broken
import net.sf.saxon.s9api.{DocumentBuilder, Processor, Serializer, XdmNode}

import java.io.{StringReader, StringWriter}
import javax.xml.transform.stream.StreamSource
import scala.xml.{Elem, Node}

object DisplayFunctions {

  /** Serialize an alignment in the requested output format.
    *
    * @param root
    *   AlignmentRibbon
    * @param gTa
    *   Global token array as Vector[TokenEnum]
    * @param displaySigla
    *   List of user-oriented siglum values for output
    * @param displayColors
    *   List of colors for alignment ribbon (user-supplied or default)
    * @param fonts
    *   Optional font specifications for individual witnesses
    * @param format
    *   Serialization format
    * @return
    *   Serialization error or flow of byte chunks
    */
  def displayDispatch(
      root: AlignmentRibbon,
      gTa: Vector[TokenEnum],
      displaySigla: List[Siglum],
      displayColors: List[String],
      fonts: List[Option[String]],
      format: OutputFormat
  ): Either[String, Flow[Chunk[Byte]]] =
    format match {
      case OutputFormat.TableH =>
        emitTableHorizontal(root, displaySigla, gTa)
      case OutputFormat.TableV =>
        emitTableVertical(root, displaySigla, gTa)
      case OutputFormat.HtmlH =>
        // TODO: Support user-specified colors and fonts for HTML tables
        emitTableHorizontalHTML(root, displaySigla, gTa)
      case OutputFormat.HtmlV =>
        emitTableVerticalHTML(root, displaySigla, gTa)
      case OutputFormat.Ribbon =>
        emitAlignmentRibbon(root, displaySigla, displayColors, fonts)
      case OutputFormat.Dot =>
        emitDot(root, displaySigla)
      case OutputFormat.Svg =>
        emitSvgGraph(root, displaySigla)
      case OutputFormat.SvgRich =>
        emitSvgGraph(root, displaySigla, true)
      case OutputFormat.Json =>
        emitJson(root, displaySigla)
      case OutputFormat.GraphMl =>
        emitGraphMl(root, displaySigla)
      case OutputFormat.Tei =>
        emitTeiXml(root, displaySigla)
      case OutputFormat.Xml =>
        emitXml(root, displaySigla)
    }

  /** Helper function (pads right with spaces) for plain text table output
    *
    * @param s
    *   string to pad
    * @param width
    *   desired width as Int
    * @return
    *   padded string
    */
  private def padCell(s: String, width: Int): String =
    s.padTo(width, ' ') // Left-align; pad right with spaces

  private[display] def emitTableHorizontalFlow(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum],
      gTa: Vector[TokenEnum]
  ): Either[String, Flow[Chunk[Byte]]] =
    case class StringWithLength(text: String, length: Int)
    val table: ListBuffer[IndexedSeq[StringWithLength]] = alignment.children.map { e =>
      displaySigla.indices.map { f => // for each witness create sequence of
        val s: String = e
          .asInstanceOf[AlignmentPoint] // confirm that it's an alignment point
          .witnessReadings // check all witnesses
          .getOrElse(f, TokenRange(0, 0, gTa)) // fake empty token range for empty cell
          .tString // get tString value of each witness (including fakes)
        val l: Int = s.length // get the string length
        StringWithLength(s, l) // save both string and length
      }
    }
    val maxSiglaWidth: Int = displaySigla.map(_.value.length).max
    val acc =
      displaySigla.zipWithIndex.map((s, i) => i -> Vector[String](padCell(s.value, maxSiglaWidth)))
    val rotated: ListMap[Int, Vector[String]] = table.foldLeft(ListMap.from(acc))((y, x) =>
      val maxWidth: Int = x.map(_.length).max
      ListMap.from(x.zipWithIndex.map((t, i) => i -> (y(i) :+ padCell(t.text, maxWidth))))
    )
    val stringFlow = Flow
      .fromIterator(
        rotated.values.toSeq
          .map(row => Flow.fromIterator(row.iterator).intersperse(" | "))
          .iterator
      )
      .intersperse(Flow.fromValues("\n"))
      .flatten
      .concat(Flow.fromValues("\n"))
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)

  /** Horizontal plain text table; rows as witnesses, columns as alignment points
    *
    * --format table | --format table-h (default, so also no --format specified)
    *
    * Displays witness sigla as row labels. Takes siglum width into account when padding.
    *
    * Files system output will append '-h.txt' to supplied 'outputBaseFilename'
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    * @param gTa
    *   Global token array (Vector[TokenEnum]); compute readings with tString method
    */
  private[display] def emitTableHorizontal(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum],
      gTa: Vector[TokenEnum]
  ): Either[String, Flow[Chunk[Byte]]] =

    val allWitIds = displaySigla.indices
    val table: ListBuffer[IndexedSeq[String]] = alignment.children.map { e =>
      allWitIds.map { f =>
        e.asInstanceOf[AlignmentPoint]
          .witnessReadings
          .getOrElse(f, TokenRange(0, 0, gTa)) // fake empty token range for empty cell
          .tString
      }
    }
    val numRows = allWitIds.size
    val numCols = table.size
    val rotated = (0 until numRows).map { rowIdx =>
      displaySigla(rowIdx).value +: table.map(_(rowIdx))
    }
    val colWidths = (0 to numCols).map { colIdx =>
      rotated.map(row => row(colIdx).length).max
    }
    val rows =
      rotated.map { row =>
        val padded = row.zip(colWidths).map { (cell, w) => padCell(cell, w) }
        padded.mkString(" | ")
      }
    val stringFlow = Flow
      .fromValues(
        rows.mkString("", "\n", "\n")
      )
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)

  /** Vertical plain text table; rows as alignment points, columns as witnesses
    *
    * --format table-v
    *
    * Displays witness sigla as header row. Takes siglum width into account when padding.
    *
    * Files system output will append '-v.txt' to supplied 'outputBaseFilename'
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    * @param gTa
    *   Global token array (Vector[TokenEnum]); compute readings with tString method
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitTableVertical(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum],
      gTa: Vector[TokenEnum]
  ): Either[String, Flow[Chunk[Byte]]] =
    val allWitIds = displaySigla.indices
    val table = alignment.children.map { e =>
      allWitIds.map { f =>
        e.asInstanceOf[AlignmentPoint]
          .witnessReadings
          .getOrElse(f, TokenRange(0, 0, gTa)) // fake empty token range for empty cell
          .tString
      }
    }
    val header = displaySigla.map(_.value)
    val fullTable = header +: table
    val numCols = allWitIds.size
    val colWidths = (0 until numCols).map { colIdx =>
      fullTable.map(row => row(colIdx).length).max
    }
    val rows =
      fullTable.map { row =>
        val padded = row.zip(colWidths).map { (cell, w) => padCell(cell, w) }
        padded.mkString("|")
      }
    val stringFlow = Flow
      .fromValues(
        rows.mkString("", "\n", "\n")
      )
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)

  /** Horizontal HTML table; rows as witnesses, columns as alignment points
    *
    * --format html-h
    *
    * Displays witness sigla as left column.
    *
    * Files system output will append '-h.html' to supplied 'outputBaseFilename'
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    * @param gTa
    *   Global token array (Vector[TokenEnum]); compute readings with tString method
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitTableHorizontalHTML(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum],
      gTa: Vector[TokenEnum]
  ): Either[String, Flow[Chunk[Byte]]] =
    val allWitIds = displaySigla.indices
    val tableContent = alignment.children.map { e =>
      allWitIds.map { f =>
        e.asInstanceOf[AlignmentPoint]
          .witnessReadings
          .getOrElse(f, TokenRange(0, 0, gTa)) // fake empty TokenRange
          .tString
      }
    }
    val numRows = allWitIds.size
    @unused val numCols = tableContent.size // needed only if thead includes alignment-point numbering
    val rotated = (0 until numRows).map { rowIdx =>
      tableContent.map(_(rowIdx))
    }
    val htmlTable =
      <table>
      <!-- <thead>
        <tr>
          <th>Siglum</th>{
      (0 until numCols).map { i =>
        <th>AP
            {i + 1}
          </th>
      }
    }
        </tr>
      </thead> -->
      <tbody>
        {
        rotated.zip(displaySigla).map { (row, siglum) =>
          <tr>
            <th>
              {siglum.value}
            </th>{
            row.map(cell => <td>
              {cell}
            </td>)
          }
          </tr>
        }
      }
      </tbody>
    </table>
    val htmlDoc =
      <html xmlns="http://www.w3.org/1999/xhtml">
      <head>
        <title>Alignment Table (Horizontal)</title>
        <style type="text/css">
          :root {{background-color: gainsboro;}}
          table, tr, th, td {{border: 1px solid gray;}}
          table {{border-collapse: collapse}}
          th, td {{padding: 2px 3px}}
        </style>
      </head>
      <body>
        <h2>Alignment Table (Witnesses as Rows)</h2>{htmlTable}
      </body>
    </html>
    val xmlDeclaration: String = """<?xml version="1.0" encoding="UTF-8"?>"""
    val doctypeDeclaration: String = """<!DOCTYPE html>"""
    val finalXml: String = s"""$xmlDeclaration\n$doctypeDeclaration\n${htmlDoc.toString}\n"""
    val stringFlow = Flow
      .fromValues(
        finalXml
      )
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)

  /** Vertical HTML table; rows as alignment points, columns as witnesses
    *
    * --format html-v
    *
    * Displays witness sigla as header row.
    *
    * Files system output will append '-v.html' to supplied 'outputBaseFilename'
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    * @param gTa
    *   Global token array (Vector[TokenEnum]); compute readings with tString method
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitTableVerticalHTML(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum],
      gTa: Vector[TokenEnum]
  ): Either[String, Flow[Chunk[Byte]]] =

    val allWitIds = displaySigla.indices
    val tableContent = alignment.children.map { e =>
      allWitIds.map { f =>
        e.asInstanceOf[AlignmentPoint]
          .witnessReadings
          .getOrElse(f, TokenRange(0, 0, gTa))
          .tString
      }
    }

    val htmlTable =
      <table>
      <thead>
        <tr>
          <!--<th>Alignment Point</th>-->{
        displaySigla.map(s => <th>
            {s.value}
          </th>)
      }
        </tr>
      </thead>
      <tbody>
        {
        tableContent.zipWithIndex.map { (row, _) => // second value (idx) used only if APs are numbered
          <tr>
            <!--<td>AP
            {idx + 1}
          </td>-->{
            row.map(cell => <td>
              {cell}
            </td>)
          }
          </tr>
        }
      }
      </tbody>
    </table>

    val htmlDoc =
      <html xmlns="http://www.w3.org/1999/xhtml">
      <head>
        <title>Alignment Table (Vertical)</title>
        <style type="text/css">
          :root {{background-color: gainsboro;}}
          table, tr, th, td {{border: 1px solid gray;}}
          table {{border-collapse: collapse}}
          th, td {{padding: 2px 3px}}
        </style>
      </head>
      <body>
        <h2>Alignment Table (Witnesses as Columns)</h2>{htmlTable}
      </body>
    </html>

    val xmlDeclaration: String = """<?xml version="1.0" encoding="UTF-8"?>"""
    val doctypeDeclaration: String = """<!DOCTYPE html>"""
    val finalXml: String = s"""$xmlDeclaration\n$doctypeDeclaration\n${htmlDoc.toString}\n"""
    val stringFlow = Flow
      .fromValues(
        finalXml
      )
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)

  /** Create alignment ribbon visualization (HTML and SVG)
    *
    * --format ribbon
    *
    * File system output will append value of htmlExtension ('html' or 'xhtml') to outputBaseFilename
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    * @param displayColors
    *   List of colors is same order as 'displaySigla' 'html' or 'xhtml'
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitAlignmentRibbon(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum],
      displayColors: List[String],
      fonts: List[Option[String]]
  ): Either[String, Flow[Chunk[Byte]]] =
    val xmlDeclaration: String = """<?xml version="1.0" encoding="UTF-8"?>"""
    // val doctypeHtml: DocType = DocType("html")
    val doctypeDeclaration: String = """<!DOCTYPE html>"""
    val horizontalRibbons: Node = createHorizontalRibbons(alignment, displaySigla, displayColors, fonts)
    val finalXml: String = s"""$xmlDeclaration\n$doctypeDeclaration\n${horizontalRibbons.toString}\n"""
    val stringFlow = Flow
      .fromValues(
        finalXml
      )
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)

  /** Create graphviz dot output
    *
    * --format dot
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitDot(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum],
      rich: Boolean = false
  ): Either[String, Flow[Chunk[Byte]]] = {
    val dot = createDotString(alignment, displaySigla, rich) + "\n"
    val stringFlow = Flow
      .fromValues(
        dot
      )
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)
  }

  /* Sample output
#https://graphviz.org/doc/info/shapes.html#html
# https://www.renenyffenegger.ch/notes/tools/Graphviz/attributes/label/HTML-like/index
digraph G {
A [shape="plain"; label=<
    <table cellspacing="0" border="0" cellborder="1">
        <tr>
            <td align="left" bgcolor="lightblue">n</td>
            <td align="left" bgcolor="lightblue"><font face="Bukyvede">greeting</font></td>
        </tr>
        <tr>
            <td align="left" bgcolor="gainsboro">59, 61</td>
            <td align="left"><font face="Bukyvede">Приветъ</font></td>
        </tr>
        <tr>
            <td align="left" bgcolor="gainsboro">66, 69</td>
            <td align="left"><font face="Bukyvede">Hello</font></td>
        </tr>
    </table>
>]
}
   */
  /** Create SVG output (not rich)
    *
    * --format svg
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitSvgGraph(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum],
      rich: Boolean = false
  ): Either[String, Flow[Chunk[Byte]]] =
    val dotFile = createDotString(alignment, displaySigla, rich)
    createSvg(dotFile, rich) match
      case Right(svg) => // Left(err) falls through; no need to match
        val stringFlow = Flow
          .fromValues(
            svg
          )
        val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
        Right(byteFlow)
      case Left(error) => Left(error)

  /** GraphML output
    *
    * --format graphml
    *
    * Shows only 'n' value of tokens. Rank = position of alignment point. Id is "n" + rank + "." + (arbitrary) group
    * offset within alignment point (e.g. "n2.1").
    *
    * The number property is a string that combines rank + "." + (arbitrary) group offset within alignment point (e.g.,
    * "2.1"). NB: "number" value was an integer in earlier version of CollateX.
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitGraphMl(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum]
  ): Either[String, Flow[Chunk[Byte]]] =
    val keys = Seq(
      <key id="d0" for="node" attr.name="number" attr.type="string"/>,
      <key id="d1" for="node" attr.name="tokens" attr.type="string"/>,
      <key id="d2" for="node" attr.name="rank" attr.type="int"/>,
      <key id="d3" for="edge" attr.name="number" attr.type="int"/>,
      <key id="d4" for="edge" attr.name="type" attr.type="string"/>,
      <key id="d5" for="edge" attr.name="witnesses" attr.type="string"/>
    )
    val nodeInstances = alignment.children.zipWithIndex.toVector.flatMap { (alignmentUnit, offset) =>
      val point = alignmentUnit.asInstanceOf[AlignmentPoint]
      val nodeData: Vector[GraphMlNodeProperties] = point.witnessGroups.zipWithIndex.toVector.map { (group, gpIdx) =>
        val rank = offset + 1 // Start node is 0, so real nodes start at 1
        val number: String = List(rank, ".", gpIdx).mkString
        val tokens = group.head._2.nString
        val witIds = group.keySet
        GraphMlNodeProperties(number, tokens, rank, witIds)
      }
      nodeData
    }
    val allWits = displaySigla.indices.toSet
    val start = GraphMlNodeProperties(
      "0.0",
      "[Start]",
      0,
      allWits
    )
    val endRank = nodeInstances.last.rank + 1
    val end = GraphMlNodeProperties(
      List(endRank, ".0").mkString,
      "[End]",
      endRank,
      allWits
    )
    val nodes = (start +: nodeInstances :+ end).map(e => <node id={"n" + e.number}>
      <data key="d0">{e.number}</data>
      <data key="d2">{e.rank}</data>
      <data key="d1">{e.content}</data>
    </node>)

    val edgeInstances = createGraphMlEdges(nodeInstances, start, end, displaySigla)
    val edges = edgeInstances.zipWithIndex.map((edgeData, index) =>
      val id = List("e" + index).mkString
      <edge id={id} source={edgeData.source} target={edgeData.target}>
      <data key="d3">{id}</data>
      <data key="d4">path</data>
      <data key="d5">{edgeData.witIds.map(f => displaySigla(f).value).mkString(", ")}</data>
    </edge>
    )
    val root: Elem =
      <graphml xmlns="http://graphml.graphdrawing.org/xmlns"
             xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"
             xsi:schemaLocation="http://graphml.graphdrawing.org/xmlns 
     http://graphml.graphdrawing.org/xmlns/1.0/graphml.xsd">
      {keys}
      <graph id="g0" 
             edgedefault="directed" 
             parse.nodeids="canonical" 
             parse.edgeids="canonical"
             parse.order="nodesfirst">{nodes}{edges}</graph>
    </graphml>
    val rawXmlString = s"""<?xml version="1.0" encoding="UTF-8"?>\n${root.toString()}"""
    val finalOutput = saxonPrettyPrinter(rawXmlString)
    val stringFlow = Flow
      .fromValues(
        finalOutput
      )
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)

  /** Helper to create edges for GraphML output
    *
    * TODO: Combine with function that creates edges for Rhine delta visualization; most code is shared
    *
    * @param nodes
    *   GraphMlNodeProperties instances
    * @param start
    *   Start node is special
    * @param end
    *   End node is special
    * @param displaySigla
    *   List[Siglum] for edge labels
    *
    * @return
    *   Vector of GraphMlEdgeProperties instances
    */
  private[display] def createGraphMlEdges(
      nodes: Vector[GraphMlNodeProperties],
      start: GraphMlNodeProperties,
      end: GraphMlNodeProperties,
      displaySigla: List[Siglum]
  ): Vector[GraphMlEdgeProperties] =
    @tailrec
    def nextNode(
        rgs: Vector[GraphMlNodeProperties],
        rightmost: Map[WitId, GraphMlNodeProperties],
        acc: Vector[GraphMlEdgeProperties]
    ): Vector[GraphMlEdgeProperties] =
      if rgs.isEmpty then {
        acc
      } else {
        val newNode = rgs.head
        val rightmostChanges = rgs.head.witIds.map(k => k -> newNode).toSeq // Update rightMost map
        val newRightmost: Map[WitId, GraphMlNodeProperties] = rightmost ++ rightmostChanges
        // To create edges:
        // 1. Retrieve rightmost nodes for all witnesses in new node
        // 1. Use sourceEdgeGroups to find witnesses associated with each source (for labeling)
        // 1. Retain only witness identifiers that are present in both source and target
        val newEdges = newNode.witIds // all witnesses on newNode
          .map(e => e -> rightmost(e))
          .toMap // sources for new edges (may include duplicates)
          .groupMap(_._2)(_._1)
          .map { case (k, v) => k -> v.toSet }
          .map((k, v) =>
            val label: Seq[WitId] = v.toSeq.sorted
            GraphMlEdgeProperties(List("n", k.number).mkString, List("n", newNode.number).mkString, label)
          )
        val newAcc: Vector[GraphMlEdgeProperties] = acc ++ newEdges
        nextNode(rgs.tail, newRightmost, newAcc)
      }

    val acc = nextNode(nodes :+ end, displaySigla.indices.map(e => e -> start).toMap, Vector())
    acc

  // TODO: Add pointer to documentation of JSON structure in function documentation
  /** JSON output
    *
    * --format json
    *
    * JSON structure documented at TBA
    *
    * Uses reflection to accommodate Token properties other than t, n, w, g, if provided
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitJson(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum]
  ): Either[String, Flow[Chunk[Byte]]] =

    val allWitIds = displaySigla.indices
    val witnessesJson = displaySigla.map(_.value)

    val tableJson = alignment.children.toVector.map { alignmentUnit =>
      val point = alignmentUnit.asInstanceOf[AlignmentPoint]

      val tokenArrays: Seq[Value] = allWitIds.map { witId =>
        point.witnessReadings.get(witId) match
          case Some(tokenRange) =>
            val tokensJson = tokenRange.tokens.collect { case tok: TokenEnum.Token =>
              val orderedFields: Seq[(String, Value)] =
                Seq(
                  "t" -> Str(tok.t),
                  "n" -> Str(tok.n),
                  "w" -> Str(displaySigla(witId).value),
                  "g" -> Num(tok.g)
                ) ++ tok.other.toSeq.sortBy(_._1)

              Obj.from(orderedFields)
            }
            Arr(tokensJson*)
          case None => Arr()
      }

      Arr(tokenArrays*)
    }

    val jsonRoot = Obj(
      "witnesses" -> Arr(witnessesJson.map(Str(_))*),
      "table" -> Arr(tableJson*)
    )

    val renderedJson = ujson.write(jsonRoot, indent = 2) + "\n"
    val stringFlow = Flow
      .fromValues(
        renderedJson
      )

    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)

  /** TEI parallel segmentation
    *
    * --format tei
    *
    * <rdgGrp> for shared 'n' property (missing witnesses have empty 'n' value)
    *
    * NB: If all present witnesses ('t' values) end in space, the space is moved out of the <rdg> and after the <app>,
    * corresponding to where a human tagger would have put a shared inter-token space character. This adds an extra
    * space in the case of missing witnesses, which can be flattened, if desired, in post-processing or by
    * pretty-printing.
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitTeiXml(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum]
  ): Either[String, Flow[Chunk[Byte]]] = {

    val nsCx = "http://interedition.eu/collatex/ns/1.0"
    val nsTei = "http://www.tei-c.org/ns/1.0"
    val siglumOrder: Map[String, Int] = displaySigla.map(_.value).zipWithIndex.toMap
    val allWitIds: Set[Int] = displaySigla.indices.toSet

    val content: Seq[Node] = alignment.children.toSeq.flatMap { ap =>
      val groups: Set[WitnessReadings] = ap.asInstanceOf[AlignmentPoint].witnessGroups
      val presentWitIds = groups.flatMap(_.keys)
      val missingWitIds = allWitIds.diff(presentWitIds)

      val groupElems = groups.toList.map { group =>
        val readings = group.toList.groupBy(_._2.tString)
        val rdgs = readings.toList.map((tString, witEntries) =>
          val sortedSigla = witEntries
            .map((witId, _) => displaySigla(witId))
            .sortBy(s => siglumOrder(s.value))
          val witAttr = sortedSigla.map(s => "#" + s.value).mkString(" ")
          Elem(
            // noinspection IllegalNull
            null,
            "rdg",
            new UnprefixedAttribute("wit", witAttr, xml.Null),
            TopScope,
            minimizeEmpty = true,
            Text(tString)
          )
        )
        val nString = group.headOption.map(_._2.nString).getOrElse("")
        // noinspection IllegalNull
        Elem(null, "rdgGrp", new UnprefixedAttribute("n", nString, xml.Null), TopScope, minimizeEmpty = true, rdgs*)
      }

      val missingGrp =
        if (missingWitIds.nonEmpty) {
          val sortedMissing = missingWitIds.map(displaySigla(_)).toList.sortBy(s => siglumOrder(s.value))
          val witAttr = sortedMissing.map(s => "#" + s.value).mkString(" ")
          val missingRdg =
            Elem(
              // noinspection IllegalNull
              null,
              "rdg",
              new UnprefixedAttribute("wit", witAttr, xml.Null),
              TopScope,
              minimizeEmpty = true
            )
          Some(
            Elem(
              // noinspection IllegalNull
              null,
              "rdgGrp",
              new UnprefixedAttribute("n", "", xml.Null),
              TopScope,
              minimizeEmpty = true,
              missingRdg
            )
          )
        } else None

      val allGrps = (groupElems ++ missingGrp).sortBy { elem =>
        if (elem.attribute("n").exists(_.text.isEmpty)) Int.MaxValue
        else {
          val firstWit = (elem \ "rdg").headOption
            .flatMap(_.attribute("wit"))
            .map(_.text.split(" ").headOption.getOrElse(""))
            .getOrElse("")
          siglumOrder.getOrElse(firstWit.stripPrefix("#"), Int.MaxValue)
        }
      }

      val allRdgs = (allGrps \ "rdg").toList
      val allEndWithSpace = allRdgs.filter(_.text.nonEmpty).forall(_.text.endsWith(" "))

      if (allGrps.size == 1 && missingWitIds.isEmpty) {
        // Uniform reading, no variation, output as plain text
        val txt = allRdgs.headOption.map(_.text).getOrElse("")
        Seq(Text(txt))
      } else {
        // If all present readings end in space, remove it from rdg and move it after app
        val cleanedGroups = if (allEndWithSpace) {
          allGrps.map { grp =>
            val cleanedRdgs = (grp \ "rdg").map { rdg =>
              val cleanedText = if (rdg.text.nonEmpty && rdg.text.endsWith(" ")) rdg.text.dropRight(1) else rdg.text
              rdg.asInstanceOf[Elem].copy(child = Text(cleanedText))
            }
            grp.copy(child = cleanedRdgs)
          }
        } else allGrps

        val trailingSpace = if (allEndWithSpace) Some(Text(" ")) else None

        val appElem = Elem(
          // noinspection IllegalNull
          null,
          "app",
          xml.Null,
          TopScope,
          minimizeEmpty = true,
          cleanedGroups*
        )
        trailingSpace match {
          case Some(space) => Seq(appElem, space)
          case None        => Seq(appElem)
        }
      }
    }

    val root = Elem(
      "cx",
      "apparatus",
      xml.Null,
      NamespaceBinding(
        "cx",
        nsCx,
        NamespaceBinding(
          // noinspection IllegalNull
          null,
          nsTei,
          TopScope
        )
      ),
      minimizeEmpty = true,
      content*
    )

    val rawXmlString = s"""<?xml version="1.0" encoding="UTF-8"?>\n${root.toString()}"""
    val finalOutput = saxonPrettyPrinter(rawXmlString)
    val stringFlow = Flow
      .fromValues(
        finalOutput
      )
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)
  }

  /** Pretty-print XML using Saxon
    *
    * Input and output are stringified XML
    *
    * Scala XML pretty-printing inserts whitespace characters where it shouldn’t, so we use Saxon to ensure proper
    * formatting and wrapping.
    */
  private val saxonPrettyPrinter: String => String = {
    val processor = new Processor(false) // false = non-schema-aware
    val builder: DocumentBuilder = processor.newDocumentBuilder()
    xmlString =>
      // Set up the serializer with indenting enabled
      // Writers maintain state and readers are bound to specific input,
      //   so these have to be created afresh each time the function is called
      val writer = new StringWriter()
      val serializer = processor.newSerializer(writer)
      serializer.setOutputProperty(Serializer.Property.METHOD, "xml")
      serializer.setOutputProperty(Serializer.Property.INDENT, "yes")
      serializer.setOutputProperty(Serializer.Property.OMIT_XML_DECLARATION, "no")

      // Parse the raw XML string into an XdmNode
      val inputDoc: XdmNode = builder.build(new StreamSource(new StringReader(xmlString)))

      // Serialize the document
      serializer.serializeNode(inputDoc)

      writer.toString
  }

  /** XML output (custom CollateX XML)
    *
    * --format xml
    *
    * XML structure documented in general CollateX documentation
    *
    * Uses reflection to accommodate Token properties other than t, n, w, g, if provided
    *
    * @param alignment
    *   AlignmentRibbon; children property is a ListBuffer of AlignmentPoint instances (but defined as AlignmentUnit)
    * @param displaySigla
    *   List of Sigla in output order (List[Siglum])
    *
    * @return
    *   Flow[Chunk[Byte]]
    */
  private[display] def emitXml(
      alignment: AlignmentRibbon,
      displaySigla: List[Siglum]
  ): Either[String, Flow[Chunk[Byte]]] =

    val namespace = "http://interedition.eu/collatex/ns/1.0"
    val rows: Seq[Node] = alignment.children.toVector.map { alignmentUnit =>
      val point = alignmentUnit.asInstanceOf[AlignmentPoint]
      val cells = point.witnessReadings.toSeq.sortBy(_._1).map { (witId, tokenRange) =>
        <cell sigil={displaySigla(witId).value}>{tokenRange.tString}</cell>
      }
      <row>
        {cells}
      </row>
    }
    val xmlRoot: Elem =
      <alignment xmlns={namespace}>
        {rows}
      </alignment>
    val renderedBody = saxonPrettyPrinter(xmlRoot.toString)
    val stringFlow = Flow
      .fromValues(
        renderedBody
      )
    val byteFlow = stringFlow.map(s => Chunk.fromArray(s.getBytes(java.nio.charset.StandardCharsets.UTF_8)))
    Right(byteFlow)

  /** Node data for GraphML output
    *
    * @param number
    *   String composed of rank + "." + (arbitrary) group offset within alignment point
    * @param content
    *   nString
    * @param rank
    *   Offset of AlignmentPoint within AlignmentRibbon
    * @param witIds
    *   Set of WitId values, used to compute edge labels
    */
  private[display] case class GraphMlNodeProperties(
      number: String,
      content: String,
      rank: Int,
      witIds: Set[WitId]
  )

  /** Internal representation of edge metadata for GraphML output.
    *
    * Visibility note:
    *   - Declared `private[display]` so that it can be accessed in unit tests within the `display` package.
    *   - **Not** part of the public API; it is an implementation detail of `DisplayFunctions`.
    */
  private[display] case class GraphMlEdgeProperties(source: String, target: String, witIds: Seq[WitId])
}
