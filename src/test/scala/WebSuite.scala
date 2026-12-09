import app.Application
import java.net.{CookieManager, CookiePolicy, URI}
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}
import java.time.{Clock, Instant, ZoneOffset}
import model.*
import scala.jdk.CollectionConverters.*
import ujson.{Arr, Obj, Value}
import web.LeagueServer

class WebSuite extends munit.FunSuite:
  private val source = Paths.get("data").toAbsolutePath
  private val names = List("teams.csv", "players.csv", "staff.csv", "fixtures.csv", "results.csv", "events.csv", "users.csv")
  private val clock = Clock.fixed(Instant.parse("2026-12-06T12:00:00Z"), ZoneOffset.UTC)

  private final class Client(port: Int):
    private val cookies = new CookieManager(null, CookiePolicy.ACCEPT_ALL)
    private val http = HttpClient.newBuilder().cookieHandler(cookies).build()
    private val base = s"http://127.0.0.1:$port"
    private var csrf = ""

    def get(path: String): (Int, Value) =
      send(HttpRequest.newBuilder(URI.create(base + path)).GET().build())

    def post(path: String, body: Value, token: Option[String] = None,
             origin: Option[String] = None): (Int, Value) =
      val builder = HttpRequest.newBuilder(URI.create(base + path))
        .header("Content-Type", "application/json")
        .header("X-CSRF-Token", token.getOrElse(csrf))
      origin.foreach(builder.header("Origin", _))
      send(builder.POST(HttpRequest.BodyPublishers.ofString(ujson.write(body))).build())

    private def send(request: HttpRequest): (Int, Value) =
      val response = http.send(request, HttpResponse.BodyHandlers.ofString())
      val json = ujson.read(response.body())
      json.objOpt.flatMap(_.get("csrfToken")).foreach(value => csrf = value.str)
      (response.statusCode(), json)

  private def withServer(action: (Application, Client, Path) => Unit): Unit =
    val original = names.map(name => name -> Files.readAllBytes(source.resolve(name))).toMap
    val root = Files.createTempDirectory("riverside-web-test-")
    val data = Files.createDirectory(root.resolve("data"))
    names.foreach(name => Files.copy(source.resolve(name), data.resolve(name)))
    val app = Application.open(data, root.resolve("archive"), clock).toOption.get
    val server = LeagueServer.start(app, 0).toOption.get
    val client = new Client(server.port)
    try
      assertEquals(client.get("/api/session")._1, 200)
      action(app, client, root)
    finally
      server.stop()
      val paths = Files.walk(root)
      try paths.iterator().asScala.toList.sortBy(_.getNameCount).reverse.foreach(Files.delete)
      finally paths.close()
      names.foreach(name => assert(java.util.Arrays.equals(original(name), Files.readAllBytes(source.resolve(name)))))

  private def password(userId: UserId): String =
    Files.readAllLines(source.resolve("users.csv"), UTF_8).asScala
      .map(_.split(",", 2)).find(_(0) == userId.value).get.apply(1)

  private def login(client: Client, user: User): Unit =
    val (status, body) = client.post("/api/login", Obj("userId" -> user.id.value, "password" -> password(user.id)))
    assertEquals(status, 200)
    assertEquals(body("user")("id").str, user.id.value)

  private def role(app: Application, value: Role): User =
    app.snapshot.users.values.toList.sortBy(_.id.value).find(_.role == value).get

  private def playerRequest(teamId: TeamId, shirt: Int = 99): Obj =
    Obj("teamId" -> teamId.value, "name" -> "Test Riverside", "dateOfBirth" -> "2004-01-02",
      "position" -> "Forward", "shirtNumber" -> shirt)

  private def scoreRequest(fixture: model.Fixture, home: Int = 0, away: Int = 0, events: Value = Arr()): Obj =
    Obj("fixtureId" -> fixture.id.value, "homeGoals" -> home, "awayGoals" -> away, "events" -> events)

  test("anonymous users cannot read protected data or mutate records") {
    withServer { (app, client, _) =>
      assertEquals(client.get("/api/state")._1, 401)
      assertEquals(client.post("/api/players", playerRequest(TeamId("T01")))._1, 401)
      assertEquals(app.snapshot.players.size, 160)
    }
  }

  test("CSRF and foreign-origin requests are rejected") {
    withServer { (app, client, _) =>
      val manager = role(app, Role.Manager)
      val credentials = Obj("userId" -> manager.id.value, "password" -> password(manager.id))
      assertEquals(client.post("/api/login", credentials, Some("incorrect"))._1, 403)
      assertEquals(client.post("/api/login", credentials, origin = Some("https://example.invalid"))._1, 403)
      login(client, manager)
    }
  }

  test("three incorrect passwords end the current login flow and logout cannot reset it") {
    withServer { (app, client, _) =>
      val manager = role(app, Role.Manager)
      (1 to 3).foreach { attempt =>
        val (status, body) = client.post("/api/login", Obj("userId" -> manager.id.value, "password" -> "wrong"))
        assertEquals(status, 401)
        assertEquals(body("attemptsRemaining").num.toInt, 3 - attempt)
        assertEquals(body("locked").bool, attempt == 3)
      }
      assertEquals(client.post("/api/login", Obj("userId" -> manager.id.value, "password" -> password(manager.id)))._1, 401)
      assertEquals(client.post("/api/logout", Obj())._1, 401)
    }
  }

  test("authenticated state exposes calculated real data but never password hashes") {
    withServer { (app, client, _) =>
      login(client, role(app, Role.Manager))
      val (status, body) = client.get("/api/state")
      assertEquals(status, 200)
      assertEquals(body("table").arr.size, 10)
      assertEquals(body("table")(0)("team").str, "Inchbeg Harriers")
      assertEquals(body("table")(0)("points").num.toInt, 20)
      assertEquals(body("fixtures").arr.size, 90)
      assertEquals(body("squad").arr.size, 16)
      assertEquals(body("players").arr.size, 0)
      assert(!ujson.write(body).contains("argon2"))
      assert(!ujson.write(body).contains("password"))
      assertEquals(client.post("/api/logout", Obj())._1, 200)
      assertEquals(client.get("/api/state")._1, 401)
    }
  }

  test("state refresh supplies the current account token after another sign-in") {
    withServer { (app, client, _) =>
      login(client, role(app, Role.Manager))
      val previousToken = client.get("/api/state")._2("csrfToken").str
      assertEquals(client.post("/api/logout", Obj())._1, 200)
      val referee = role(app, Role.Referee)
      login(client, referee)
      val (status, state) = client.get("/api/state")
      assertEquals(status, 200)
      assertEquals(state("user")("id").str, referee.id.value)
      val currentToken = state("csrfToken").str
      assert(currentToken.nonEmpty && currentToken != previousToken)
      assertEquals(client.post("/api/logout", Obj(), Some(previousToken))._1, 403)
      assertEquals(client.post("/api/logout", Obj(), Some(currentToken))._1, 200)
    }
  }

  test("manager registration is saved and survives application restart") {
    withServer { (app, client, root) =>
      val manager = role(app, Role.Manager)
      login(client, manager)
      assertEquals(client.post("/api/players", playerRequest(manager.team.get))._1, 200)
      assertEquals(app.snapshot.players.size, 161)
      val restarted = Application.open(root.resolve("data"), root.resolve("archive"), clock).toOption.get
      assertEquals(restarted.snapshot.findPlayer(PlayerId("P0161")).map(_.name), Some("Test Riverside"))
      assertEquals(client.post("/api/players", playerRequest(manager.team.get))._1, 400)
    }
  }

  test("registration rejects invalid date, number and another team without state changes") {
    withServer { (app, client, _) =>
      val manager = role(app, Role.Manager)
      login(client, manager)
      val otherTeam = app.snapshot.teams.keys.find(id => !manager.team.contains(id)).get
      assertEquals(client.post("/api/players", playerRequest(otherTeam))._1, 403)
      val invalidDate = playerRequest(manager.team.get)
      invalidDate("dateOfBirth") = "not-a-date"
      assertEquals(client.post("/api/players", invalidDate)._1, 400)
      val invalidNumber = playerRequest(manager.team.get)
      invalidNumber("shirtNumber") = 1.5
      assertEquals(client.post("/api/players", invalidNumber)._1, 400)
      assertEquals(app.snapshot.players.size, 160)
    }
  }

  test("only assigned referees can record results and own goals count for opponents") {
    withServer { (app, client, _) =>
      val fixture = app.snapshot.fixtures.values.toList.sortBy(_.id.value)
        .find(f => f.status == FixtureStatus.Scheduled && f.kickOff.isBefore(app.now)).get
      val referee = app.snapshot.users(fixture.refereeId)
      login(client, referee)
      val homePlayer = app.snapshot.playersByTeam(fixture.homeTeamId).head
      val awayPlayer = app.snapshot.playersByTeam(fixture.awayTeamId).head
      val events = Arr(
        Obj("minute" -> 10, "playerId" -> homePlayer.playerId.value, "eventType" -> "Goal"),
        Obj("minute" -> 20, "playerId" -> awayPlayer.playerId.value, "eventType" -> "OwnGoal"),
        Obj("minute" -> 30, "playerId" -> awayPlayer.playerId.value, "eventType" -> "PenaltyGoal"))
      val old = app.snapshot
      assertEquals(client.post("/api/results", scoreRequest(fixture, 2, 1, events))._1, 200)
      assertEquals(app.snapshot.findResult(fixture.id).map(r => (r.homeGoals, r.awayGoals)), Some((2, 1)))
      assertEquals(old.findFixture(fixture.id).get.status, FixtureStatus.Scheduled)
      assertEquals(client.post("/api/results", scoreRequest(fixture, 2, 1, events))._1, 400)
    }
  }

  test("wrong referee, future kickoff and mismatched score are rejected") {
    withServer { (app, client, _) =>
      val fixtures = app.snapshot.fixtures.values.toList.sortBy(_.id.value)
      val fixture = fixtures.find(f => f.status == FixtureStatus.Scheduled && f.kickOff.isBefore(app.now)).get
      val other = app.snapshot.users.values.find(u => u.role == Role.Referee && u.id != fixture.refereeId).get
      login(client, other)
      assertEquals(client.post("/api/results", scoreRequest(fixture))._1, 403)
      client.post("/api/logout", Obj())
      login(client, app.snapshot.users(fixture.refereeId))
      assertEquals(client.post("/api/results", scoreRequest(fixture, 1, 0))._1, 400)
      client.post("/api/logout", Obj())
      val future = fixtures.find(_.kickOff.isAfter(app.now)).get
      login(client, app.snapshot.users(future.refereeId))
      assertEquals(client.post("/api/results", scoreRequest(future))._1, 400)
      assertEquals(app.snapshot.results.size, 45)
    }
  }

  test("a valid zero-zero result has no events and persists after restart") {
    withServer { (app, client, root) =>
      val fixture = app.snapshot.fixtures.values.find(f =>
        f.status == FixtureStatus.Scheduled && f.kickOff.isBefore(app.now)).get
      login(client, app.snapshot.users(fixture.refereeId))
      assertEquals(client.post("/api/results", scoreRequest(fixture))._1, 200)
      val restarted = Application.open(root.resolve("data"), root.resolve("archive"), clock).toOption.get
      assertEquals(restarted.snapshot.findResult(fixture.id).map(r => (r.homeGoals, r.awayGoals)), Some((0, 0)))
      assertEquals(restarted.snapshot.findEvents(fixture.id), Nil)
    }
  }

  test("administrator archives originals before switching to a complete empty new season") {
    withServer { (app, client, root) =>
      login(client, role(app, Role.Admin))
      val before = Files.readAllBytes(root.resolve("data/fixtures.csv"))
      val request = Obj("firstSaturday" -> "2027-09-04", "seasonName" -> "2026-27", "confirm" -> true)
      assertEquals(client.post("/api/season", request)._1, 200)
      assertEquals(app.snapshot.fixtures.size, 90)
      assertEquals(app.snapshot.results.size, 0)
      assert(app.snapshot.leagueTable.forall(_.stats.points == 0))
      assert(java.util.Arrays.equals(before, Files.readAllBytes(root.resolve("archive/2026-27/fixtures.csv"))))
      assertEquals(client.post("/api/season", request)._1, 500)
    }
  }

  test("season changes require backend administrator permission and explicit confirmation") {
    withServer { (app, client, _) =>
      login(client, role(app, Role.Manager))
      val request = Obj("firstSaturday" -> "2027-09-04", "seasonName" -> "2026-27", "confirm" -> true,
        "actorId" -> "A001")
      assertEquals(client.post("/api/season", request)._1, 403)
      client.post("/api/logout", Obj())
      login(client, role(app, Role.Admin))
      request("confirm") = false
      assertEquals(client.post("/api/season", request)._1, 400)
      request("confirm") = true
      request("firstSaturday") = "2027-09-05"
      assertEquals(client.post("/api/season", request)._1, 400)
      assertEquals(app.snapshot.results.size, 45)
    }
  }

  test("oversized requests and unknown routes return controlled errors") {
    withServer { (_, client, _) =>
      assertEquals(client.post("/api/login", Obj("password" -> ("x" * 70000)))._1, 400)
      assertEquals(client.get("/api/not-a-route")._1, 404)
    }
  }
