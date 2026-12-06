package auth

import com.outr.scalapass.Argon2PasswordFactory
import core.League
import model.{User, UserId}
import validation.LeagueError

import java.util.Base64
import scala.util.Try
import scala.util.control.NonFatal

object Authenticator {
  private val denied = LeagueError.PermissionDenied("Invalid user ID or password")
  private val malformed = LeagueError.InvalidInput("Stored password hash is malformed")
  private val encodedHash =
    """\$argon2id\$v=(16|19)\$m=([1-9][0-9]*),t=([1-9][0-9]*),p=([1-9][0-9]*)\$([A-Za-z0-9+/]+)\$([A-Za-z0-9+/]+)""".r

  def verify(userId: UserId, password: String, league: League): Either[LeagueError, User] =
    league.findUser(userId).toRight(denied).flatMap { user =>
      if !validEncoding(user.passwordHash) then Left(malformed)
      else if password == null then Left(denied)
      else
        try
          Either.cond(Argon2PasswordFactory().verify(password, user.passwordHash), user, denied)
        catch
          // Do not expose exception text: password-library errors may include the encoded hash.
          case NonFatal(_) => Left(malformed)
          case _: LinkageError => Left(LeagueError.InvalidOperation("Password verification is unavailable"))
    }

  private def validEncoding(hash: String): Boolean =
    if hash == null then false
    else hash match
      case encodedHash(_, memory, iterations, parallelism, salt, digest) =>
        Try {
          val lanes = parallelism.toInt
          val memorySize = memory.toInt
          iterations.toInt > 0 && lanes > 0 && lanes <= 0xffffff &&
            memorySize.toLong >= 8L * lanes &&
            Base64.getDecoder.decode(salt).length >= 8 &&
            Base64.getDecoder.decode(digest).length >= 4
        }.getOrElse(false)
      case _ => false
}
