package net.collatex.reptilian

import com.typesafe.scalalogging.{Logger, StrictLogging}
import net.collatex.reptilian.GtaBuilder.{BuildConfig, JsonDataForAlignment, buildFromWitnessData, jsonToWitnessData}
import net.collatex.reptilian.display.DisplayFunctions.*
import net.collatex.reptilian.display.OutputFormat
import ox.*
import sttp.model.HeaderNames
import sttp.shared.Identity
import sttp.tapir.*
import sttp.tapir.generic.auto.*
import sttp.tapir.json.upickle.*
import sttp.tapir.server.ServerEndpoint
import sttp.tapir.server.interceptor.log.DefaultServerLog
import sttp.tapir.server.netty.sync.*
implicit val ujsonValueSchema: Schema[ujson.Value] = Schema.any
import sttp.model.MediaType
import sttp.tapir.CodecFormat

// To call: xh http://localhost:8087/xml < test-manifest.json
// Declarative APIs for endpoints
val jsonPostData: EndpointIO[JsonDataForAlignment] = jsonBody[JsonDataForAlignment]

object CustomCodecs:
  val tei: CodecFormat = new CodecFormat {
    override def mediaType: MediaType = MediaType.unsafeParse("application/tei+xml")
  }
  val graphml: CodecFormat = new CodecFormat {
    override def mediaType: MediaType = MediaType.unsafeParse("application/graphml+xml")
  }
  val xhtml: CodecFormat = new CodecFormat {
    override def mediaType: MediaType = MediaType.ApplicationXhtml
  }
  val svg: CodecFormat = new CodecFormat {
    override def mediaType: MediaType = MediaType.unsafeParse("image/svg+xml")
  }
  val dot: CodecFormat = new CodecFormat {
    override def mediaType: MediaType = MediaType.unsafeParse("text/vnd.graphviz")
  }

def createEndpointId(endpointDataInstance: EndpointDataInstance): sttp.tapir.endpoint.EndpointType[
  Unit, // URL path endpoint (e.g., .in("xml"))
  JsonDataForAlignment, // JSON input supplied by caller (fixed: .in(jsonPostData))
  String, // set codec and mediaType (e.g., .out(streamTextBody(OxStreams)(CodecFormat.Xml())))
  OxStreams.BinaryStream, // fixed header for cache control (.out(header(HeaderNames.CacheControl, "no-cache")))
  OxStreams // fixed error handler (.errorOut(stringBody))
] = endpoint.post
  .in(endpointDataInstance.path) // URL endpoint (e.g., .in("xml"))
  .in(jsonPostData)
  .out(
    streamTextBody(OxStreams)(endpointDataInstance.codec)
  ) // set codec and mediaType (e.g., .out(streamTextBody(OxStreams)(CodecFormat.Xml())))
  .out(
    header(HeaderNames.CacheControl, "no-cache")
  ) // fixed header for cache control (.out(header(HeaderNames.CacheControl, "no-cache")))
  .errorOut(stringBody) // fixed error handler (.errorOut(stringBody))

case class EndpointDataInstance(
    path: String,
    codec: CodecFormat,
    format: OutputFormat
)

val endpointData: Seq[EndpointDataInstance] = Seq(
  EndpointDataInstance("xml", CodecFormat.Xml(), OutputFormat.Xml),
  EndpointDataInstance("tei", CustomCodecs.tei, OutputFormat.Tei),
  EndpointDataInstance("graphml", CustomCodecs.graphml, OutputFormat.GraphMl),
  EndpointDataInstance("svg", CustomCodecs.svg, OutputFormat.Svg),
  EndpointDataInstance("svg-rich", CustomCodecs.svg, OutputFormat.SvgRich),
  EndpointDataInstance("ribbon", CustomCodecs.xhtml, OutputFormat.Ribbon),
  EndpointDataInstance("html-h", CustomCodecs.xhtml, OutputFormat.HtmlH),
  EndpointDataInstance("html-v", CustomCodecs.xhtml, OutputFormat.HtmlV),
  EndpointDataInstance("dot", CustomCodecs.dot, OutputFormat.Dot),
  EndpointDataInstance("json", CodecFormat.Json(), OutputFormat.Json),
  EndpointDataInstance("table-h", CodecFormat.TextPlain(), OutputFormat.TableH),
  EndpointDataInstance("table", CodecFormat.TextPlain(), OutputFormat.TableH),
  EndpointDataInstance("table-v", CodecFormat.TextPlain(), OutputFormat.TableV)
)

object WebServer extends StrictLogging:
  val log: Logger = logger // Alias because logger property is protected
  val serverOptions: NettySyncServerOptions = NettySyncServerOptions.customiseInterceptors
    .serverLog(
      DefaultServerLog[Identity](
        doLogWhenReceived = msg => logger.debug(msg),
        doLogWhenHandled = (msg, ex) => ex.fold(logger.debug(msg))(e => logger.error(msg, e)),
        doLogAllDecodeFailures = (msg, _) => logger.warn(msg),
        doLogExceptions = (msg, ex) => logger.error(msg, ex),
        noLog = ()
      )
    )
    .options

// NB: Extend name of main method because
// main method webServer() plus object WebServer confuses the compiler

@main def webServerMain(): Unit = {

  // TODO: We create one set of configuration values from config.yaml and the other from a default
  // TODO: Fix this by removing the default and depending only on config.yaml
  val config = loadResolvedConfig().getOrElse(throw new Exception("Could not read config.yaml"))
  val cfg = BuildConfig.Default

  def addEndpointTemplate(
      newItem: EndpointDataInstance
  ): ServerEndpoint.Full[Unit, Unit, JsonDataForAlignment, String, OxStreams.BinaryStream, OxStreams, Identity] = {
    val endpointId = createEndpointId(newItem)
    endpointId.handle { jsonInput =>
      if XmlValidator.isUnicodeValid(jsonInput.toString) then // Validates only for Unicode, not for markup
        val results = for { // Gta, List[Siglum]
          witnesses <- jsonToWitnessData(cfg, jsonInput)
          out <- buildFromWitnessData(witnesses, config.defaultColors)
          root = createAlignmentRibbon(out.head)
        } yield (
          root,
          out
        ) // (out = Vector[TokenEnum] (Gta), List[Siglum], List[colors], List[fonts])
        results match {
          case Left(_) =>
            throw new Exception(
              "Computing alignment and Gta failed"
            ) // TODO: Handle correctly for web service
          case Right(x) =>
            val ar = x.head
            val gTa = x._2.head
            val sigla = x._2._2 // TODO: WTF
            displayDispatch(ar, gTa, sigla, config.defaultColors, List(), newItem.format)
        }
      else Left("Input data cannot be expressed as XML (invalid characters)")
    }
  }

  supervised {
    val serverBinding =
      endpointData
        .foldLeft(NettySyncServer(WebServer.serverOptions))(
          (acc: NettySyncServer, endPointData: EndpointDataInstance) =>
            acc.addEndpoint(addEndpointTemplate(endPointData))
        )
        .port(config.serverPort)
        .host("localhost")
        .start()

    // Access the port in NettySyncServerBinding
    val boundPort = serverBinding.port
    val boundHost = serverBinding.hostName

    // println(s"Server started → http://$boundHost:$boundPort/products/stream/xml")
    WebServer.log.info(s"Server started → http://$boundHost:$boundPort")

    // Keep the supervised scope alive until process termination
    never
  }
}
