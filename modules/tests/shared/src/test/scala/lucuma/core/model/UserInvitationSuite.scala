// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.model

import cats.kernel.laws.discipline.OrderTests
import cats.syntax.all.*
import io.circe.Json
import io.circe.testing.CodecTests
import io.circe.testing.instances.arbitraryJson
import lucuma.core.model.arb.*
import monocle.law.discipline.PrismTests
import munit.*

class UserInvitationSuite extends DisciplineSuite {
  import ArbUserInvitation.given

  // Laws
  checkAll("UserInvitation", OrderTests[UserInvitation].order)
  checkAll("UserInvitationCodec", CodecTests[UserInvitation].codec)
  checkAll("UserInvitationPrism", PrismTests(UserInvitation.fromString))

  val Secret: String    = "0123456789abcdef" * 4
  val LegacyKey: String = s"10d.${"0123456789abcdef" * 6}"

  test("fromString accepts and round-trips the gpp_inv_<id>_<secret> format"):
    val s   = s"gpp_inv_10d_$Secret"
    val inv = UserInvitation.fromString.getOption(s)
    assertEquals(inv.map(i => (i.id.value.value, i.body)), Some((0x10dL, Secret)))
    assertEquals(inv.map(_.show), Some(s))

  val Malformed: List[String] =
    List(
      "",
      "not a key",
      s"gpp_10d_$Secret",                   // API key
      s"gpp_inv_10d_${Secret.toUpperCase}", // uppercase
      s"gpp_inv_10d_${Secret.drop(1)}",     // short secret
      s"gpp_inv_10d_${Secret}0",            // long secret
      s"gpp_inv_10d.$Secret",               // wrong separator
      s"gpp_inv_$Secret",                   // no id
      s"gpp_inv_000_$Secret",               // id must be positive
      s"10d_$Secret"                        // no prefix
    )

  test("fromString rejects other formats"):
    (LegacyKey :: Malformed).foreach: s =>
      assertEquals(UserInvitation.fromString.getOption(s), None, s)

  test("parse accepts a valid key, and reports an old-format key and a malformed key"):
    val s = s"gpp_inv_10d_$Secret"
    assertEquals(UserInvitation.parse(s).map(_.show), Right(s))
    assertEquals(UserInvitation.parse(LegacyKey), Left(UserInvitation.RevokedInvitation))
    Malformed.foreach: s =>
      assertEquals(UserInvitation.parse(s), Left(UserInvitation.MalformedInvitation), s)

  test("the decoder reports an old-format key"):
    assertEquals(
      Json.fromString(LegacyKey).as[UserInvitation].leftMap(_.message),
      Left(UserInvitation.RevokedInvitation)
    )
}
