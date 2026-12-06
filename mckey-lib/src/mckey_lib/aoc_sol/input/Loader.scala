package mckey_lib.aoc_sol.input

import mckey_lib.aoc_sol.{AOCError, Day, Year}

import java.io.PrintWriter
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.io.Source
import scala.util.{Try, Using}

/*private[aoc_sol] */class Loader(config: Config):
  private val AocBaseUrl = "https://adventofcode.com"
  private val SessionCookieHeader = "Cookie"
  private val UserAgentHeader = "User-Agent"
  private val UserAgent = "://github.com"
  private val SuccessStatusCode = 200
  private val FileCharset = StandardCharsets.UTF_8
  
  private def dataPath(year: Year, day: Day): Path =
    Paths.get(config.dataDir, s"$year", f"day$day%02d.txt")

  def loadData(year: Year, day: Day): Either[AOCError, String] =
    val inputPath = dataPath(year, day)

    if Files.exists(inputPath) then
      readFile(inputPath)
    else if config.loadFromSite then
      requireToken.flatMap(token => downloadAndSave(year, day, token, inputPath))
    else Left(AOCError.DataLoadError(s"Input file not found: $inputPath"))

  private def readFile(path: Path): Either[AOCError, String] =
    Using(Source.fromFile(path.toFile, FileCharset.name()))(_.mkString)
      .toEither
      .left
      .map(ex => AOCError.DataLoadError(s"Failed to read file: ${ex.getMessage}"))

  private def requireToken: Either[AOCError, String] =
    config.aocToken.toRight(AOCError.DataLoadError("AoC token in Config is not present"))

  private def downloadAndSave(year: Year, day: Day, token: String, savePath: Path): Either[AOCError, String] =
    for
      response <- send(buildRequest(year, day, token))
      body <- parseResponse(response)
      _ <- saveBody(savePath, body)
    yield body

  private def buildRequest(year: Year, day: Day, token: String): HttpRequest =
    HttpRequest.newBuilder()
      .uri(URI.create(s"$AocBaseUrl/$year/day/$day/input"))
      .header(SessionCookieHeader, s"session=$token")
      .header(UserAgentHeader, UserAgent)
      .build()

  private def send(request: HttpRequest): Either[AOCError, HttpResponse[String]] =
    Try(HttpClient.newHttpClient().send(request, HttpResponse.BodyHandlers.ofString()))
      .toEither
      .left
      .map(ex => AOCError.DataLoadError(s"Network error during download: ${ex.getMessage}"))

  private def parseResponse(response: HttpResponse[String]): Either[AOCError, String] =
    Either.cond(
      response.statusCode() == SuccessStatusCode,
      response.body(),
      AOCError.DataLoadError(s"AoC site returned status code ${response.statusCode()}: ${response.body()}")
    )

  private def saveBody(savePath: Path, body: String): Either[AOCError, Unit] =
    Try(Files.createDirectories(savePath.getParent))
      .toEither
      .left
      .map(ex => AOCError.DataLoadError(s"Failed to create input directory: ${ex.getMessage}"))
      .flatMap(_ =>
        Using(new PrintWriter(savePath.toFile, FileCharset))(_.print(body))
          .toEither
          .left
          .map(ex => AOCError.DataLoadError(s"Failed to save input file: ${ex.getMessage}"))
      )
