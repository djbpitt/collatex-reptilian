package net.collatex.reptilian

import ox.*
import ox.flow.*
import sttp.model.{HeaderNames, MediaType}
import sttp.tapir.*
import sttp.tapir.server.netty.sync.*
import sttp.tapir.server.interceptor.log.DefaultServerLog
import sttp.tapir.generic.auto.*
import sttp.tapir.json.upickle.*
import com.typesafe.scalalogging.{Logger, StrictLogging}
import net.collatex.reptilian.GtaBuilder.{BuildConfig, JsonDataForAlignment, buildFromWitnessData, jsonToWitnessData}
import net.collatex.reptilian.TokenEnum.{Token, TokenSep}
import net.collatex.reptilian.display.DisplayFunctions.*
import sttp.shared.Identity
import sttp.tapir.Schema
import sttp.tapir.server.ServerEndpoint
import sttp.tapir.server.netty.sync
implicit val ujsonValueSchema: Schema[ujson.Value] = Schema.any
import sttp.tapir.CodecFormat
import sttp.model.MediaType

import scala.collection.mutable.ListBuffer

// To call: xh POST http://localhost:8087/xml < test-manifest.json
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

def createEndpointId(path: String, codec: sttp.tapir.CodecFormat): sttp.tapir.endpoint.EndpointType[
  Unit, // URL path endpoint (e.g., .in("xml"))
  JsonDataForAlignment, // JSON input supplied by caller (fixed: .in(jsonPostData))
  String, // set codec and mediaType (e.g., .out(streamTextBody(OxStreams)(CodecFormat.Xml())))
  OxStreams.BinaryStream, // fixed header for cache control (.out(header(HeaderNames.CacheControl, "no-cache")))
  OxStreams // fixed error handler (.errorOut(stringBody))
] = endpoint.post
  .in(path) // URL endpoint (e.g., .in("xml"))
  .in(jsonPostData)
  .out(
    streamTextBody(OxStreams)(codec)
  ) // set codec and mediaType (e.g., .out(streamTextBody(OxStreams)(CodecFormat.Xml())))
  .out(
    header(HeaderNames.CacheControl, "no-cache")
  ) // fixed header for cache control (.out(header(HeaderNames.CacheControl, "no-cache")))
  .errorOut(stringBody) // fixed error handler (.errorOut(stringBody))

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

  case class endpointToBind(
      endpointId: sttp.tapir.endpoint.EndpointType[
        Unit, // URL endpoint (e.g., .in("xml"))
        JsonDataForAlignment, // JSON input supplied by caller (.in(jsonPostData))
        String, // set codec and mediaType (e.g., .out(streamTextBody(OxStreams)(CodecFormat.Xml())))
        OxStreams.BinaryStream, // fixed header for cache control (.out(header(HeaderNames.CacheControl, "no-cache")))
        OxStreams // fixed error handler (.errorOut(stringBody))
      ],
      displayString: String
  )
  // TODO: We create one set of configuration values from config.yaml and the other from a default
  // TODO: Fix this by removing the default and depending only on config.yaml
  val config = loadResolvedConfig().getOrElse(throw new Exception("Could not read config.yaml"))
  val cfg = BuildConfig.Default

  def addEndpointTemplate(
      newItem: endpointToBind
  ): ServerEndpoint.Full[Unit, Unit, JsonDataForAlignment, String, OxStreams.BinaryStream, OxStreams, Identity] = {
    newItem.endpointId.handle { jsonInput =>
      if XmlValidator.isUnicodeValid(jsonInput.toString) then // Validates only for Unicode, not for markup
        val results = for { // Gta, List[Siglum]
          witnesses <- jsonToWitnessData(cfg, jsonInput)
          out <- buildFromWitnessData(witnesses, config.defaultColors)
          root = createAlignmentRibbon(out.head, Set(), false)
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
            val xmlResult =
              displayDispatch(
                ar,
                gTa,
                sigla,
                config.defaultColors,
                List(),
                Map("--format" -> Set(newItem.displayString))
              )
            xmlResult
        }
      else Left("Input data cannot be expressed as XML (invalid characters)")
    }
  }

  //TODO: Create helper function to avoid duplicate argument values
  //Alternatively: Flatten out EndpointToBind case class and put everything into the fold
  val endpointsToBind: Seq[endpointToBind] =
    Seq(
      endpointToBind(createEndpointId("xml", CodecFormat.Xml()), "xml"),
      endpointToBind(createEndpointId("tei", CustomCodecs.tei), "tei"),
      endpointToBind(createEndpointId("graphml", CustomCodecs.graphml), "graphml"),
      endpointToBind(createEndpointId("svg", CustomCodecs.svg), "svg"),
      endpointToBind(createEndpointId("svg-rich", CustomCodecs.svg), "svg-rich"),
      endpointToBind(createEndpointId("ribbon", CustomCodecs.xhtml), "ribbon"),
      endpointToBind(createEndpointId("html-h", CustomCodecs.xhtml), "table-html-h"),
      endpointToBind(createEndpointId("html-v", CustomCodecs.xhtml), "table-html-v"),
      endpointToBind(createEndpointId("dot", CustomCodecs.dot), "dot"),
      endpointToBind(createEndpointId("json", CodecFormat.Json()), "json"),
      endpointToBind(createEndpointId("table-h", CodecFormat.TextPlain()), "table-h"),
      endpointToBind(createEndpointId("table", CodecFormat.TextPlain()), "table"),
      endpointToBind(createEndpointId("table-v", CodecFormat.TextPlain()), "table-v")
    )

  supervised {
    val serverBinding =
      endpointsToBind
        .foldLeft(NettySyncServer(WebServer.serverOptions))((acc: NettySyncServer, newEndpoint: endpointToBind) =>
          acc.addEndpoint(addEndpointTemplate(newEndpoint))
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
