package web

import app.Application
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import io.CsvParser
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{CountDownLatch, ExecutorService, Executors}
import model.*
import scala.util.{Try, Using}
import scala.util.control.NonFatal
import ujson.{Null, Obj, Value}
import validation.{ErrorMessages, LeagueError}

final class LeagueServer private (application: Application, server: HttpServer, executor: ExecutorService):
  private val sessions = new Sessions()
  private val stopped = new CountDownLatch(1)
  val port: Int = server.getAddress.getPort
  private val allowedHosts = Set(s"127.0.0.1:$port", s"localhost:$port")

  private[web] def start(): Unit =
    server.createContext("/", exchange => handle(exchange))
    server.setExecutor(executor)
    server.start()

  def awaitTermination(): Unit = stopped.await()

  def stop(): Unit =
    server.stop(0)
    executor.shutdownNow()
    stopped.countDown()

  private def handle(exchange: HttpExchange): Unit =
    try
      securityHeaders(exchange)
      if !allowedHosts.contains(Option(exchange.getRequestHeaders.getFirst("Host")).getOrElse("")) then
        respond(exchange, 403, Obj("error" -> "Unrecognized host."))
      else if exchange.getRequestURI.getPath.startsWith("/api/") then api(exchange)
      else staticFile(exchange)
    catch
      case NonFatal(_) =>
        Try(respond(exchange, 500, Obj("error" -> "The request could not be completed.")))
    finally exchange.close()

  private def securityHeaders(exchange: HttpExchange): Unit =
    val headers = exchange.getResponseHeaders
    headers.set("X-Content-Type-Options", "nosniff")
    headers.set("Referrer-Policy", "no-referrer")
    headers.set("Cache-Control", "no-store")
    headers.set("Content-Security-Policy", "default-src 'self'; script-src 'self'; style-src 'self'; " +
      "img-src 'self' data:; connect-src 'self'; object-src 'none'; frame-ancestors 'none'; " +
      "base-uri 'none'; form-action 'self'")

  private def api(exchange: HttpExchange): Unit =
    val (sessionId, session, created) = sessions.obtain(cookie(exchange))
    if created then setCookie(exchange, sessionId)
    (exchange.getRequestMethod, exchange.getRequestURI.getPath) match
      case ("GET", "/api/session") => respond(exchange, 200, sessionJson(session))
      case ("GET", "/api/state") => withActor(exchange, session) { actor =>
        val state = JsonViews.state(application.snapshot, actor, application.seasonName, application.now)
        state("csrfToken") = session.csrfToken
        respond(exchange, 200, state)
      }
      case ("POST", path) =>
        if !sameOrigin(exchange) || !sessions.validCsrf(session,
          Option(exchange.getRequestHeaders.getFirst("X-CSRF-Token"))) then
          respond(exchange, 403, Obj("error" -> "Invalid request origin or session token. Reload the page."))
        else readBody(exchange) match
          case Left(error) => failure(exchange, error)
          case Right(json) => post(exchange, path, sessionId, session, json)
      case _ => respond(exchange, 404, Obj("error" -> "API endpoint not found."))

  private def sameOrigin(exchange: HttpExchange): Boolean =
    Option(exchange.getRequestHeaders.getFirst("Origin"))
      .forall(origin => allowedHosts.exists(host => origin == s"http://$host"))

  private def cookie(exchange: HttpExchange): Option[String] =
    Option(exchange.getRequestHeaders.getFirst("Cookie")).toList
      .flatMap(_.split(';').toList.map(_.trim))
      .find(_.startsWith("riversideSession="))
      .map(_.stripPrefix("riversideSession="))

  private def setCookie(exchange: HttpExchange, id: String): Unit =
    exchange.getResponseHeaders.set("Set-Cookie",
      s"riversideSession=$id; HttpOnly; SameSite=Strict; Path=/")

  private def sessionJson(session: SessionState): Obj =
    val league = application.snapshot
    Obj("user" -> session.userId.flatMap(league.findUser).map(JsonViews.user(_, league)).getOrElse(Null),
      "csrfToken" -> session.csrfToken, "attemptsRemaining" -> session.attemptsRemaining,
      "locked" -> session.locked)

  private def withActor(exchange: HttpExchange, session: SessionState)(action: User => Unit): Unit =
    session.userId.flatMap(application.snapshot.findUser) match
      case Some(actor) => action(actor)
      case None => respond(exchange, 401, Obj("error" -> "Please sign in to continue."))

  private def readBody(exchange: HttpExchange): Either[LeagueError, Value] =
    val contentType = Option(exchange.getRequestHeaders.getFirst("Content-Type")).getOrElse("")
    if contentType.takeWhile(_ != ';').trim != "application/json" then
      Left(LeagueError.InvalidInput("Send an application/json request."))
    else
      Try(exchange.getRequestBody.readNBytes(65537)).toEither
        .left.map(_ => LeagueError.InvalidInput("Could not read the request."))
        .flatMap { bytes =>
          if bytes.length > 65536 then Left(LeagueError.InvalidInput("Request is too large."))
          else Try(ujson.read(new String(bytes, UTF_8))).toEither
            .left.map(_ => LeagueError.InvalidInput("Request must contain valid JSON."))
            .flatMap(value => Either.cond(value.objOpt.nonEmpty, value,
              LeagueError.InvalidInput("Request must be a JSON object.")))
        }

  private def post(exchange: HttpExchange, path: String, id: String, session: SessionState, json: Value): Unit =
    path match
      case "/api/login" => login(exchange, id, json)
      case "/api/logout" => withActor(exchange, session) { _ =>
        val (newId, next) = sessions.logout(id)
        setCookie(exchange, newId)
        respond(exchange, 200, sessionJson(next))
      }
      case "/api/players" => withActor(exchange, session)(actor =>
        complete(exchange, register(actor, json), "Player registered and saved."))
      case "/api/results" => withActor(exchange, session)(actor =>
        complete(exchange, record(actor, json), "Result and goal events saved."))
      case "/api/season" => withActor(exchange, session)(actor => newSeason(exchange, actor, json))
      case _ => respond(exchange, 404, Obj("error" -> "API endpoint not found."))

  private def login(exchange: HttpExchange, id: String, json: Value): Unit =
    val credentials = for
      userId <- JsonInput.text(json, "userId")
      password <- JsonInput.text(json, "password")
    yield (userId, password)
    credentials match
      case Left(error) => failure(exchange, error)
      case Right((userId, password)) =>
        val result = sessions.login(id, application.authenticate(userId, password))
        if result.id != id then setCookie(exchange, result.id)
        val response = sessionJson(result.state)
        result.error.foreach(message => response("error") = message)
        respond(exchange, if result.error.isEmpty then 200 else 401, response)

  private def register(actor: User, json: Value): Either[LeagueError, Unit] =
    for
      teamId <- JsonInput.text(json, "teamId")
      name <- JsonInput.text(json, "name")
      birth <- JsonInput.text(json, "dateOfBirth").flatMap(CsvParser.parseDate)
      position <- JsonInput.text(json, "position").flatMap(CsvParser.parsePosition)
      number <- JsonInput.integer(json, "shirtNumber")
      _ <- application.register(actor.id, TeamId(teamId), name, birth, position, number)
    yield ()

  private def record(actor: User, json: Value): Either[LeagueError, Unit] =
    for
      fixtureId <- JsonInput.text(json, "fixtureId").map(FixtureId(_))
      home <- JsonInput.integer(json, "homeGoals")
      away <- JsonInput.integer(json, "awayGoals")
      events <- JsonInput.events(json, fixtureId, application.snapshot)
      _ <- application.record(actor.id, fixtureId, home, away, events)
    yield ()

  private def newSeason(exchange: HttpExchange, actor: User, json: Value): Unit =
    val result = for
      _ <- Either.cond(json.objOpt.flatMap(_.get("confirm")).flatMap(_.boolOpt).contains(true),
        (), LeagueError.InvalidInput("Confirm that the current season should be archived."))
      first <- JsonInput.text(json, "firstSaturday").flatMap(CsvParser.parseDate)
      name <- JsonInput.text(json, "seasonName")
      archive <- application.newSeason(actor.id, first, name)
    yield archive
    result match
      case Left(error) => failure(exchange, error)
      case Right(archive) => respond(exchange, 200,
        Obj("message" -> "Previous season archived; 90 new fixtures saved.", "archive" -> archive.toString))

  private def complete(exchange: HttpExchange, result: Either[LeagueError, Unit], message: String): Unit =
    result match
      case Left(error) => failure(exchange, error)
      case Right(_) => respond(exchange, 200, Obj("message" -> message))

  private def failure(exchange: HttpExchange, error: LeagueError): Unit =
    val status = error match
      case LeagueError.PermissionDenied(_) => 403
      case LeagueError.FileWriteError(_, _) => 500
      case _ => 400
    respond(exchange, status, Obj("error" -> ErrorMessages.text(error)))

  private def staticFile(exchange: HttpExchange): Unit =
    val resources = Map("/" -> ("index.html", "text/html"),
      "/index.html" -> ("index.html", "text/html"),
      "/styles.css" -> ("styles.css", "text/css"),
      "/app.js" -> ("app.js", "application/javascript"))
    if exchange.getRequestMethod != "GET" then
      respond(exchange, 405, Obj("error" -> "Method not allowed."))
    else resources.get(exchange.getRequestURI.getPath) match
      case None => respond(exchange, 404, Obj("error" -> "Page not found."))
      case Some((name, contentType)) =>
        Option(getClass.getResourceAsStream(s"/web/$name")) match
          case None => respond(exchange, 404, Obj("error" -> "Web resources are not available."))
          case Some(stream) =>
            Using(stream)(_.readAllBytes()).fold(
              _ => respond(exchange, 500, Obj("error" -> "Could not read this page.")),
              bytes => send(exchange, 200, contentType, bytes))

  private def respond(exchange: HttpExchange, status: Int, value: Value): Unit =
    send(exchange, status, "application/json", ujson.write(value).getBytes(UTF_8))

  private def send(exchange: HttpExchange, status: Int, contentType: String, bytes: Array[Byte]): Unit =
    exchange.getResponseHeaders.set("Content-Type", s"$contentType; charset=utf-8")
    exchange.sendResponseHeaders(status, bytes.length.toLong)
    exchange.getResponseBody.write(bytes)

object LeagueServer:
  def start(application: Application, port: Int): Either[String, LeagueServer] =
    Try(HttpServer.create(new InetSocketAddress("127.0.0.1", port), 0)).toEither
      .left.map(_ => s"Could not start the local Web server on port $port.")
      .flatMap { server =>
        val executor = Executors.newFixedThreadPool(4)
        val running = new LeagueServer(application, server, executor)
        Try(running.start()).toEither.left.map { _ =>
          running.stop()
          "Could not start the local Web server."
        }.map(_ => running)
      }
