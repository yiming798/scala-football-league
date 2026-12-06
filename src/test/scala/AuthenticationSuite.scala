import auth.Authenticator
import core.League
import io.DataLoader
import model.*
import validation.LeagueError

class AuthenticationSuite extends munit.FunSuite {
  private def value[A](result: Either[LeagueError, A]): A =
    result.fold(_ => fail("Expected a successful operation"), identity)

  private lazy val league: League =
    val loaded = value(DataLoader.loadLeague())
    assertEquals(loaded.errors.size, 0)
    loaded.league

  private lazy val credentials: List[(UserId, String)] =
    val lines = DataLoader.readLines("data/users.csv").getOrElse(fail("Cannot read test credentials"))
    lines.map { line =>
      val fields = line.split(",", 2)
      assertEquals(fields.length, 2)
      val nonempty = fields.forall(_.nonEmpty)
      assert(nonempty, "Test credentials must have an ID and password")
      UserId(fields(0)) -> fields(1)
    }

  test("all seventeen supplied credentials verify against their real Argon2 staff hashes") {
    assertEquals(credentials.size, 17)
    assertEquals(credentials.map(_._1).toSet, league.users.keySet)
    credentials.foreach { case (id, password) =>
      // Compare only IDs: assertion failures must not expose passwords or User.passwordHash.
      val authenticatedId = Authenticator.verify(id, password, league).toOption.map(_.id)
      assertEquals(authenticatedId, Some(id))
    }
  }

  test("unknown users and incorrect passwords return the same permission error") {
    val id = credentials.head._1
    val wrongPassword = Authenticator.verify(id, "definitely-not-the-account-password", league).left.toOption
    val wrongUser = Authenticator.verify(UserId("A999999"), "definitely-not-the-account-password", league).left.toOption
    assertEquals(wrongPassword, Some(LeagueError.PermissionDenied("Invalid user ID or password")))
    assertEquals(wrongUser, wrongPassword)
    assertEquals(Authenticator.verify(UserId(""), "wrong", league).left.toOption, wrongPassword)
  }

  test("an encoded hash is not accepted as the account password") {
    val id = credentials.head._1
    val hash = league.users(id).passwordHash
    val failure = Authenticator.verify(id, hash, league).left.toOption
    assertEquals(failure, Some(LeagueError.PermissionDenied("Invalid user ID or password")))
  }

  test("malformed stored hashes return typed, secret-free errors instead of throwing") {
    val badHashes = List(
      "not-an-encoded-hash",
      "$argon2id$v=19$m=abc,t=3,p=1$c29tZXNhbHQ$YWJjZA",
      "$argon2id$v=19$m=65536,t=0,p=1$c29tZXNhbHQ$YWJjZA",
      "$argon2id$v=19$m=1,t=1,p=8$c29tZXNhbHQ$YWJjZA",
      "$argon2id$v=19$m=65536,t=3,p=1$A$YWJjZA",
      "$argon2id$v=19$m=65536,t=3,p=1$c29tZXNhbHQ$A",
      "$argon2id$v=19$m=999999999999999999999,t=3,p=1$c29tZXNhbHQ$YWJjZA")
    badHashes.foreach { hash =>
      val user = value(User.create(UserId("A001"), "Test Administrator", Role.Admin, None, hash))
      val state = value(League.fromRecords(Nil, Nil, Nil, List(user), Nil, Nil))
      val failure = Authenticator.verify(user.id, "unrelated-test-password", state).left.toOption
      assertEquals(failure, Some(LeagueError.InvalidInput("Stored password hash is malformed")))
    }
  }

  test("authentication uses only the supplied in-memory user, not a plaintext credential lookup") {
    val (id, password) = credentials.find { case (id, _) => league.users(id).role == Role.Admin }
      .getOrElse(fail("An administrator credential is required for this test"))
    val original = league.users(id)
    val isolated = value(League.fromRecords(Nil, Nil, Nil, List(original), Nil, Nil))
    assertEquals(Authenticator.verify(id, password, isolated).toOption.map(_.id), Some(id))
    val plaintextUser = value(User.create(id, original.name, original.role, None, password))
    val invalid = value(League.fromRecords(Nil, Nil, Nil, List(plaintextUser), Nil, Nil))
    assertEquals(Authenticator.verify(id, password, invalid).left.toOption,
      Some(LeagueError.InvalidInput("Stored password hash is malformed")))
  }

  test("empty passwords fail uniformly and attempts are not counted in the authenticator") {
    val (id, password) = credentials.head
    val expected = Some(LeagueError.PermissionDenied("Invalid user ID or password"))
    assertEquals(Authenticator.verify(id, "", league).left.toOption, expected)
    assertEquals(Authenticator.verify(id, null, league).left.toOption, expected)
    assertEquals(Authenticator.verify(id, "wrong-again", league).left.toOption, expected)
    assertEquals(Authenticator.verify(id, password, league).toOption.map(_.id), Some(id))
  }
}
