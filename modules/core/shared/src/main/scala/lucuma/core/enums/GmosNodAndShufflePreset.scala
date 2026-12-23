// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.enums

import cats.data.NonEmptyList
import lucuma.core.util.Display
import lucuma.core.util.Enumerated

/**
 * The ways a GMOS observation nods while it shuffles.  A preset stands for a
 * pair of nod positions, see `GmosNodAndShuffleConfig.positions`.  It is not
 * part of an observation: the one in use is the one whose positions the
 * observation has, and positions that match none are a custom setup.
 */
enum GmosNodAndShufflePreset(
  val tag:       String,
  val shortName: String,
  val longName:  String
) derives Enumerated, Display:

  /** Point sources and targets smaller than 5" along the slit. */
  case LongSlitNodAlongSlitCompact  extends GmosNodAndShufflePreset("LongSlitNodAlongSlitCompact",  "Nod along slit, compact",  "Long slit, nod along slit, compact object")

  /** Targets of 5" to 15" along the slit. */
  case LongSlitNodAlongSlitExtended extends GmosNodAndShufflePreset("LongSlitNodAlongSlitExtended", "Nod along slit, extended", "Long slit, nod along slit, extended object")

  /** Extended targets that fill the usable slit. */
  case LongSlitNodToSky             extends GmosNodAndShufflePreset("LongSlitNodToSky",             "Nod to sky",               "Long slit, nod to sky")

  /** Compact targets in short slitlets. */
  case MosMicroShuffleNodAlongSlit  extends GmosNodAndShufflePreset("MosMicroShuffleNodAlongSlit",  "Micro shuffle",            "MOS micro shuffle, nod along slit")

  /** Extended targets that fill their slitlets. */
  case MosNodToSky                  extends GmosNodAndShufflePreset("MosNodToSky",                  "Nod to sky",               "MOS, nod to sky")

  /** Every IFU nod & shuffle observation. */
  case Ifu                          extends GmosNodAndShufflePreset("Ifu",                          "IFU",                      "IFU N&S")

object GmosNodAndShufflePreset:

  // The presets each observing mode offers.  The first is the one a mode
  // starts with: its values are the defaults of whatever is left unset.

  val ForLongSlit: NonEmptyList[GmosNodAndShufflePreset] =
    NonEmptyList.of(LongSlitNodAlongSlitCompact, LongSlitNodAlongSlitExtended, LongSlitNodToSky)

  val ForMos: NonEmptyList[GmosNodAndShufflePreset] =
    NonEmptyList.of(MosMicroShuffleNodAlongSlit, MosNodToSky)

  val ForIfu: NonEmptyList[GmosNodAndShufflePreset] =
    NonEmptyList.one(GmosNodAndShufflePreset.Ifu)
