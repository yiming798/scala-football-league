package web

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import model.{User, UserId}
import validation.LeagueError

private[web] case class SessionState(userId: Option[UserId], failedAttempts: Int, csrfToken: String):
  def locked: Boolean = failedAttempts >= 3
  def attemptsRemaining: Int = (3 - failedAttempts).max(0)

private[web] case class LoginResult(id: String, state: SessionState, error: Option[String])

private[web] final class Sessions:
  private val random = new SecureRandom()
  private var entries = Map.empty[String, SessionState]

  private def token(): String =
    val bytes = new Array[Byte](32)
    random.nextBytes(bytes)
    Base64.getUrlEncoder.withoutPadding().encodeToString(bytes)

  def obtain(cookieId: Option[String]): (String, SessionState, Boolean) = synchronized {
    cookieId.flatMap(id => entries.get(id).map(state => (id, state, false))).getOrElse {
      val (id, state) = create(None)
      (id, state, true)
    }
  }

  private def create(userId: Option[UserId]): (String, SessionState) =
    val id = token()
    val state = SessionState(userId, 0, token())
    entries = entries.updated(id, state)
    (id, state)

  def validCsrf(state: SessionState, supplied: Option[String]): Boolean =
    supplied.exists(value => MessageDigest.isEqual(
      value.getBytes(UTF_8), state.csrfToken.getBytes(UTF_8)))

  def login(id: String, verify: => Either[LeagueError, User]): LoginResult = synchronized {
    entries.get(id) match
      case None => LoginResult(id, SessionState(None, 3, ""), Some("Login session has ended."))
      case Some(state) if state.locked =>
        LoginResult(id, state, Some("Three attempts used. This login session has ended."))
      case Some(state) if state.userId.nonEmpty =>
        LoginResult(id, state, Some("Log out before signing in again."))
      case Some(state) => verify match
        case Left(_) =>
          val next = state.copy(failedAttempts = state.failedAttempts + 1)
          entries = entries.updated(id, next)
          LoginResult(id, next, Some("Invalid user ID or password."))
        case Right(user) =>
          entries = entries.removed(id)
          val (nextId, next) = create(Some(user.id))
          LoginResult(nextId, next, None)
  }

  def logout(id: String): (String, SessionState) = synchronized {
    entries = entries.removed(id)
    create(None)
  }
