package net.collatex.reptilian

import net.collatex.reptilian
import net.collatex.reptilian.ManifestValidator.{validateJson, validateXml}
import net.collatex.reptilian.TokenEnum.{Token, TokenHG, TokenSep}

import java.net.URI
import scala.io.{BufferedSource, Source}
import scala.util.matching.Regex
import scala.xml.Elem
import upickle.default.*
import ujson.Value

import cats.syntax.traverse.*

object GtaBuilder:

  // Shared tokenizer for any content string (JSON or XML)
  def tokenizeContent(text: String, cfg: BuildConfig): Iterator[String] =
    cfg.tokenPattern.findAllMatchIn(text).map(_.matched).take(cfg.tokensPerWitnessLimit)

  // Normalize ‘n’ consistently
  def normalizeToken(s: String): String =
    java.text.Normalizer.normalize(s, java.text.Normalizer.Form.NFC).normalizeSpace.toLowerCase

  // Emit tokens from raw strings (assign w/g, build Token)
  private def emitFromStrings(raws: Iterator[String], witIndex: Int): Vector[TokenEnum] =
    val result = raws.map { rawT =>
      TokenEnum.Token(
        rawT,
        normalizeToken(rawT),
        witIndex,
        -1, // TokenPosition is set at a later stage
        Map.empty
      )
    }.toVector
    result

  // Emit tokens from provided JSON object (ujson.Value of type JSON array)
  // Create `n` if needed, preserve `other`
  private def emitFromProvided(tokens: Seq[Value], witIndex: Int): Vector[TokenEnum] =
    val result = tokens.arr.map { jsonToken =>
      val t: String = jsonToken.obj("t").str
      val n: String =
        jsonToken.obj.get("n").strOpt.getOrElse(normalizeToken(jsonToken.obj("t").str)) // Short for flatMap(_.strOpt)
      val w: Int = witIndex
      val g = -1 // TokenPosition is set at a later stage
      val other = jsonToken.obj.view.filter { case (k, _) => !Set("t", "n", "w", "g")(k) }.toMap
      TokenEnum.Token(t, n, w, g, other)
    }.toVector
    result

  /** Tunable knobs for building GTa. */
  final case class BuildConfig(tokensPerWitnessLimit: Int, tokenPattern: Regex)

  object BuildConfig:
    val Default: BuildConfig =
      BuildConfig(Int.MaxValue, raw"(\w+|[^\w\s])\s*".r)

  /** Main entrypoint with defaults (keeps existing call sites working). */
//  def build(md: ManifestData): Either[String, (Vector[TokenEnum], List[Siglum], List[String])] =
//    build(md, BuildConfig.Default)

  /** Entrypoint that allows callers/tests to supply config. */
  def build(
      md: ManifestData,
      cfg: BuildConfig,
      defaultColors: List[String]
  ): Either[String, (Vector[TokenEnum], List[Siglum], /* colors */ List[String], /* fonts*/ List[Option[String]])] =
    md match
      case ManifestData(source, ManifestFormat.Json) =>
        for
          _ <- validateJson(source)
          json <- retrieveManifestJson(source)
          jd = read[JsonDataForAlignment](json)
          witnesses <- jsonToWitnessData(cfg, jd)
          out <- buildFromWitnessData(witnesses, defaultColors)
        yield out

      case ManifestData(source, ManifestFormat.Xml) =>
        for
          _ <- validateXml(source)
          xml <- retrieveManifestXml(source)
          witnesses <- xmlToWitnessData(xml, md, cfg)
          out <- buildFromWitnessData(witnesses, defaultColors)
        yield out

  private[reptilian] def buildFromWitnessData(
      wits: Seq[WitnessData],
      defaultColors: List[String]
  ): Either[String, (Vector[TokenEnum], List[Siglum], List[String], List[Option[String]])] =
    final case class Acc(
        gta: Vector[TokenEnum],
        sigla: List[Siglum],
        colors: List[String],
        fonts: List[Option[String]]
    )
    if wits.isEmpty then Left("buildFromWitnessData() received unexpected empty sequence of WitnessData instances")
    else
      val init = Acc(Vector.empty, Nil, Nil, Nil)
      val out = wits.zipWithIndex.foldLeft(init) { case (acc0, (witData, witIndex)) =>
        // 1) Insert TokenSep BETWEEN witnesses (not before first)
        val acc1 =
          if witIndex == 0 then acc0
          else {
            val sepG = witIndex
            val sepId = s"sep$sepG"
            val sep = TokenEnum.TokenSep(
              sepId,
              sepId,
              /* w = */ acc0.gta.last.w,
              /* g = */ sepG
            )
            acc0.copy(gta = acc0.gta :+ sep)
          }
        // 2) Siglum + color + font (color is witness.color or palette default)
        // and 3) Emit tokens with w/g
        val siglum = witData.siglum
        val color = witData.color.getOrElse(defaultColors(witIndex % defaultColors.length))
        val font = witData.font
        acc1.copy(sigla = acc1.sigla :+ siglum, colors = acc1.colors :+ color, fonts = acc1.fonts :+ font, gta = acc1.gta ++ witData.tokens)
      }
      // Add token indices to GTA tokens
      Right(out.gta.zipWithIndex.map((tokenEnum: TokenEnum, index: Int) => tokenEnum.match {
        case t: Token => t.copy(g = index)
        case t: TokenSep => t.copy(g = index)
        case t: TokenHG => t.copy(g = index)
      })
      , out.sigla, out.colors, out.fonts)

  /** Convert incoming XML manifest to Seq[WitnessData]
    *
    * Tokenize each witness, creating `n`, `w`, and `g` properties
    *
    * @param manifest
    *   XML manifest as XML Elem
    * @param manifestSource
    *   Contains pointer to manifest location and type (XML or JSON)
    * @param cfg
    *   Configuration case class with tokensPerWitnessLimit and tokenPattern
    * @return
    *   Seq[WitnessData]
    */
  def xmlToWitnessData(
      manifest: Elem,
      manifestSource: ManifestData,
      cfg: BuildConfig
      // TODO: Cannot fail (?), so cannot return Left(); Either to allow use in for-comprehension
  ): Either[String, Seq[WitnessData]] =
    val rootFontOpt: Option[String] = (manifest \ "@font").headOption.map(_.text)
    val results: Seq[WitnessData] =
      val witnessUrlAttr: Seq[String] = (manifest \ "_").map(e => (e \ "@url").head.text)
      val witTokenStrings: Seq[BufferedSource] = witnessUrlAttr map {
        case remote if remote.startsWith("http://") || remote.startsWith("https://") =>
          Source.fromURL(remote)
        case pathLike =>
          manifestSource.source match
            case ManifestSource.Remote(baseUrl) =>
              val resolvedUrl = URI.create(baseUrl.toString).resolve(pathLike).toURL
              Source.fromURL(resolvedUrl)
            case ManifestSource.Local(basePath) =>
              val manifestParent = basePath / os.up
              val resolvedPath = os.Path(pathLike, manifestParent)
              Source.fromFile(resolvedPath.toString)
      }
      val allSigla = (manifest \ "_").map(_ \ "@siglum")
      val out = witTokenStrings.zipWithIndex
        .foldLeft(Vector.empty[WitnessData]) { (acc, current) =>
          val (currentBs, currentWitOffset) = current: (BufferedSource, Int) // current witness data as buffered string
          val currentFont: Option[String] =
            ((manifest \ "_")(currentWitOffset) \ "@font").headOption.map(_.text).orElse(rootFontOpt)
          val currentSiglum: Siglum = Siglum(allSigla(currentWitOffset).head.text) // current siglum
          val currentColor: Option[String] =
            ((manifest \ "_")(currentWitOffset) \ "@color").headOption.map(_.text)
          val ts: Iterator[String] = // raw token strings (t values)
            tokenizeContent(currentBs.mkString, cfg)
          val currentTokens =
            emitFromStrings(
              ts,
              currentWitOffset
            ) // currentWitOffset is, coincidentally and helpfully, also a count of TokenSep instances
          val currentWitnessData = WitnessData(
            currentSiglum,
            currentColor,
            currentFont,
            currentTokens.map(_.asInstanceOf[TokenEnum.Token])
          )
          acc :+ currentWitnessData
        }
      out
    Right(results)

  /** Intermediary WitObj case class for transforming JSON manifest to Seq[WitnessData]
    *
    * @param id
    *   Siglum as String
    * @param font
    *   Optional String
    * @param color
    *   Optional String
    * @param content
    *   Optional string
    * @param tokens
    *   Optional Seq[ujson.Value]
    *
    * NB: Every witness must have either `content` or `tokens`, but not both; this is validated earlier, but we also
    * throw an error here if this condition is not met
    *
    * Tokens are represented as a sequence of JSON values to accommodate the optional `other` property, the keys for
    * which cannot be predicted, and therefore cannot be represented directly as case class property names
    */
  case class WitObj(
      id: String,
      font: Option[String] = None,
      color: Option[String] = None,
      content: Option[String] = None,
      contentFilesystem: Option[String] = None,
      tokens: Option[Seq[ujson.Value]] = None // Value, not Obj
  ) derives ReadWriter
  case class JsonDataForAlignment(font: Option[String] = None, witnesses: Seq[WitObj]) derives ReadWriter

  def jsonToWitnessData(
      cfg: BuildConfig,
      jd: JsonDataForAlignment
  ): Either[String, Seq[WitnessData]] = {
    val rootFontOpt: Option[String] = jd.font
    val out: Either[String, Seq[WitnessData]] = jd
      .witnesses
      .zipWithIndex
      .traverse { current =>
        convertJsonWitnessObjectToWitnessData(cfg, rootFontOpt, current)
      }
    out
  }

  private def convertJsonWitnessObjectToWitnessData(
     cfg: BuildConfig,
     rootFontOpt: Option[String],
     current: (WitObj, WitId))
  : Either[String, WitnessData] = {
    val (currentWitnessObj, currentWitOffset) = current
    val currentSiglum = Siglum(currentWitnessObj.id)
    val currentColor: Option[String] = currentWitnessObj.color
    val currentFont: Option[String] = currentWitnessObj.font.orElse(rootFontOpt)
    val witnessTokens: Either[String, Seq[reptilian.TokenEnum.Token]] = currentWitnessObj match {
      // TODO: Exactly one type of content/tokens/etc. per witness; can we match without all the None position holders?
      case WitObj(_, _, _, Some(content), None, None) =>
        val ts: Iterator[String] = // raw token strings (t values)
          tokenizeContent(content, cfg)
        val currentTokens: Vector[TokenEnum] =
          emitFromStrings(
            ts,
            currentWitOffset,
          ) // currentWitOffset is, coincidentally and helpfully, also a count of TokenSep instances
        Right(currentTokens.map(_.asInstanceOf[reptilian.TokenEnum.Token]))
//      case WitObj(_, _, _, None, Some(contentFilesystem), None) =>
//        val content: String = ???
      case WitObj(_, _, _, None, None, Some(tokens)) => // Only t and option n properties are real
        val emittedTokens = emitFromProvided(
          tokens.take(cfg.tokensPerWitnessLimit),
          currentWitOffset,
        )
        Right(emittedTokens.map(_.asInstanceOf[reptilian.TokenEnum.Token]))
      case _ => Left(s"WitObj should have either content or tokens: $currentWitnessObj")
    }
    witnessTokens.map { tokens =>
      WitnessData(currentSiglum, currentColor, currentFont, tokens)
    }
  }
