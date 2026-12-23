// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model

import cats.Order
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.numeric.Positive
import eu.timepit.refined.types.numeric.PosLong
import io.circe.Decoder
import io.circe.DecodingFailure
import io.circe.Encoder
import io.circe.Json
import lucuma.core.util.NewRefined
import monocle.Prism

import scala.util.matching.Regex

/**
 * An invitation consists of an id (a positive Long) and a cleartext secret (a 64-char lowercase hex
 * string, which encodes 32 random bytes). Invitations have a canonical string representation
 * `gpp_inv_id_secret` where `id` is in lowercase hex, for example:
 * {{{
 * gpp_inv_10d_3b9e2adc5bffdac72f487a2760061bcfebc44037b69f2085c9a1ba10aa5d2d33
 * }}}
 * Invitations in the old `id.secret` format (with a 96-char secret) were revoked. `fromString` does
 * not accept them; use `parse` to get an error message that reports one.
 */
case class UserInvitation(id: UserInvitation.Id, body: String):
  def show: String =
    s"${UserInvitation.Prefix}${id.show}_$body"

object UserInvitation {

  object Id extends NewRefined[Long, Positive] {

    /** Id from hex string. */
    val fromString: Prism[String, Id] =
      Prism[String, Id] { sid =>
        Either.catchOnly[NumberFormatException](java.lang.Long.parseLong(sid, 16)).flatMap { n =>
          PosLong.from(n).map(Id.apply)
        } .toOption
      } { _.show }

    given Encoder[Id] = id => Json.fromString(Id.fromString.reverseGet(id))
    given Decoder[Id] = hc => hc.as[String].flatMap: s =>
      Id.fromString.getOption(s).toRight(DecodingFailure("Invalid invitation id: $s", hc.history))

  }
  type Id = Id.Type

  extension(id: Id)
    def show: String = id.value.value.toHexString

  extension(invitation: UserInvitation)
    @deprecated("Use `show`", "0.302.2")
    def token: String = invitation.show

	/** The prefix of every invitation key. */
  val Prefix: String = "gpp_inv_"

  private val R: Regex =
    raw"^$Prefix([0-9a-f]{3,})_([0-9a-f]{64})$$".r

  private val Legacy: Regex =
    raw"^[0-9a-f]{3,}\.[0-9a-f]{96}$$".r

  /** The expected format of an invitation key, for error messages. */
  val ExpectedFormat: String =
    s"$Prefix<id>_<secret>, where <id> is lowercase hex and <secret> is 64 lowercase hex characters"

  /** The message for an invitation key in the old format, which was revoked. */
  val RevokedInvitation: String =
    "This invitation uses an old format and was revoked. Ask the PI to send a new invitation."

  /**
   * The message for a string that is not an invitation key. It does not repeat the string, which can
   * contain a secret.
   */
  val MalformedInvitation: String =
    s"Invalid invitation key. The expected format is $ExpectedFormat."

  /** Parse `s` as an invitation key, or give an error message for an invalid format or an old key. */
  def parse(s: String): Either[String, UserInvitation] =
    if Legacy.matches(s) then Left(RevokedInvitation)
    else fromString.getOption(s).toRight(MalformedInvitation)

  val fromString: Prism[String, UserInvitation] =
    Prism[String, UserInvitation] {
      case R(sid, body) => Id.fromString.getOption(sid).map(UserInvitation(_, body))
      case _            => None
     } { _.show }

  given OrderUserInvitation: Order[UserInvitation] =
    Order.by(k => (k.id, k.body))

  given OrderingUserInvitation: Ordering[UserInvitation] =
    OrderUserInvitation.toOrdering

  given Encoder[UserInvitation] =
    Encoder.encodeString.contramap(_.show)

  given Decoder[UserInvitation] =
    Decoder.decodeString.emap(parse)
}
