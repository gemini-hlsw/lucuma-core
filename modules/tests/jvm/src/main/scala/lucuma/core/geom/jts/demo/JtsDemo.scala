// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.core.geom.jts
package demo

import lucuma.core.enums.Flamingos2Fpu
import lucuma.core.enums.Flamingos2LyotWheel
import lucuma.core.enums.GmosNorthFpu
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.PortDisposition
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.jts.interpreter.given
import lucuma.core.geom.jts.jvm.syntax.awt.*
import lucuma.core.geom.offsets.GeometryType
import lucuma.core.geom.syntax.all.*
import lucuma.core.math.Angle
import lucuma.core.math.HourAngle
import lucuma.core.math.Offset
import lucuma.core.math.syntax.int.*
import lucuma.core.model.mos.MosMaskSlit
import lucuma.core.model.sequence.flamingos2.Flamingos2FpuMask

import java.awt.event.*
import java.awt.{List as _, *}
import scala.jdk.CollectionConverters.*

case class ColoredShape(
  shape: ShapeExpression,
  color: Color,
  stroke: Option[BasicStroke] = None,
  geometryType: Option[GeometryType] = None,
  filled: Boolean = false
)

trait InstrumentShapes:
  def shapes: List[ShapeExpression]
  def coloredShapes: List[ColoredShape] = Nil

trait GmosShapes extends InstrumentShapes:
  import lucuma.core.geom.gmos.*
  import lucuma.core.geom.gmos.oiwfs.{probeArm, patrolField}

  val posAngle: Angle =
    145.deg

  val guideStarOffset: Offset =
    Offset(170543999.µas.p, -(24177003.µas.q))

  val offsetPos: Offset =
    Offset(-(60.arcsec.p), 60.arcsec.q)

  def fpu: Either[GmosNorthFpu, GmosSouthFpu]

  val port: PortDisposition =
    PortDisposition.Side

  // Shape to display
  def shapes: List[ShapeExpression] =
    List(
      probeArm.fpuMode.shapeAt(posAngle, guideStarOffset, offsetPos, fpu, port),
      patrolField.fpuMode.patrolFieldAt(posAngle, offsetPos, fpu, port),
      scienceArea.longSlitMode.shapeAt(posAngle, offsetPos, fpu),
      candidatesArea.candidatesAreaAt(posAngle, offsetPos)
    )

trait GmosLSShapes extends GmosShapes:
  override val fpu: Either[GmosNorthFpu, GmosSouthFpu] =
    Right(GmosSouthFpu.LongSlit_5_00)

trait GmosNSShapes extends GmosShapes:
  override val fpu: Either[GmosNorthFpu, GmosSouthFpu] =
    Right(GmosSouthFpu.NsLongSlit_2_00)

trait GmosImagingShapes extends InstrumentShapes:
  import lucuma.core.geom.gmos.*
  import lucuma.core.geom.gmos.oiwfs.{probeArm, patrolField}

  val posAngle: Angle =
    145.deg

  val guideStarOffset: Offset =
    Offset(170543999.µas.p, -(24177003.µas.q))

  val offsetPos: Offset =
    Offset(-(60.arcsec.p), 60.arcsec.q)

  val port: PortDisposition =
    PortDisposition.Side

  // Shape to display
  def shapes: List[ShapeExpression] =
    List(
      probeArm.imaging.shapeAt(posAngle, guideStarOffset, offsetPos, port),
      patrolField.imagingMode.patrolFieldAt(posAngle, offsetPos, port),
      scienceArea.imagingMode.shapeAt(posAngle, offsetPos),
      candidatesArea.candidatesAreaAt(posAngle, offsetPos)
    )

trait GmosMosShapes extends InstrumentShapes:
  import lucuma.core.geom.gmos.{scienceArea, candidatesArea}
  import lucuma.core.geom.gmos.oiwfs.{probeArm, patrolField}

  val posAngle: Angle         = 0.deg
  val offsetPos: Offset       = Offset(-(60.arcsec.p), 60.arcsec.q)
  val guideStarOffset: Offset = Offset(-(140.arcsec.p), 160.arcsec.q)
  val port: PortDisposition   = PortDisposition.Side

  override def coloredShapes: List[ColoredShape] =
    List(
      ColoredShape(scienceArea.imagingMode.shapeAt(posAngle, offsetPos),   new Color(144, 238, 144)),
      ColoredShape(scienceArea.mosModeSouth.shapeAt(posAngle, offsetPos), Color.cyan, Some(new BasicStroke(2f)))
    )

  def shapes: List[ShapeExpression] =
    List(
      probeArm.imaging.shapeAt(posAngle, guideStarOffset, offsetPos, port),
      patrolField.imagingMode.patrolFieldAt(posAngle, offsetPos, port),
      candidatesArea.candidatesAreaAt(posAngle, offsetPos)
    )

// Renders a real mask design read from FITS
trait MosMaskShapes extends InstrumentShapes:
  import cats.effect.SyncIO
  import fs2.io.readClassLoaderResource
  import lucuma.catalog.mos.MosMaskReader
  import lucuma.core.geom.mos.MosMaskGeometry

  def resource: String

  private lazy val (geometry: MosMaskGeometry, maskSlits: List[MosMaskSlit]) =
    val src = readClassLoaderResource[SyncIO](resource)
    (for
      h <- src.through(MosMaskReader.header[SyncIO]).compile.lastOrError
      s <- src.through(MosMaskReader.slits[SyncIO]).compile.toList
    yield MosMaskGeometry.fromMask(h, s).map((_, s)))
      .unsafeRunSync()
      .getOrElse(sys.error(s"cannot orient the design in $resource"))

  override def coloredShapes: List[ColoredShape] =
    ColoredShape(geometry.outline, Color.cyan, Some(new BasicStroke(2f))) ::
      maskSlits.zip(geometry.slits).map { (s, shape) =>
        ColoredShape(shape, if s.isAcquisition then Color.red else Color.blue, filled = true)
      }

  def shapes: List[ShapeExpression] =
    Nil

trait GmosMosMaskShapes extends MosMaskShapes:
  val resource: String = "ngc7796_ODF.fits"

trait Flamingos2MosMaskShapes extends MosMaskShapes:
  val resource: String = "n159_ODF.fits"

// Renders a mask design from the fields a GraphQL MaskDefinition may serve.
// Data is a real GMOS-N design (GN2026AENG051-10) at position angle 180.
trait GmosNorthMaskDataShapes extends InstrumentShapes:
  import lucuma.core.enums.Instrument
  import lucuma.core.enums.MosDispersionDirection
  import lucuma.core.geom.mos.MosMaskGeometry
  import lucuma.core.math.Coordinates

  private def coords(hms: String, dms: String): Coordinates =
    Coordinates.fromHmsDms.getOption(s"$hms $dms").getOrElse(sys.error(s"bad coordinates: $hms $dms"))

  // (acquisition, width, length, ra, dec, x, y, offsetAlongSlit)
  private val rows: List[(Boolean, Double, Double, String, String, Double, Double, Double)] = List(
    (false, 0.75, 5.0, "13:29:55.275878", "+47:10:04.508972", 1459.43994140625, 436.04998779296875, 0.0),
    (true, 2.0, 2.0, "13:29:45.944366", "+47:11:20.259704", 872.125, 904.3690185546875, 0.0),
    (true, 2.0, 2.0, "13:29:44.282684", "+47:12:32.000427", 767.9929809570312, 1347.219970703125, 0.0),
    (true, 2.0, 2.0, "13:29:54.002151", "+47:10:56.996154", 1379.4000244140625, 760.1859741210938, 0.0),
    (false, 0.75, 10.0, "13:30:01.047134", "+47:09:29.517517", 1823.0, 219.9499969482422, 0.0),
    (false, 0.75, 10.0, "13:30:02.413558", "+47:09:48.990783", 1909.1500244140625, 340.08599853515625, -1.5),
    (false, 0.75, 7.0, "13:30:02.760314", "+47:09:56.736145", 1931.0999755859375, 387.97198486328125, 1.0),
    (false, 0.75, 10.0, "13:29:52.927551", "+47:10:35.394287", 1311.6300048828125, 626.7979736328125, 0.0),
    (false, 0.75, 10.0, "13:29:58.774337", "+47:10:52.890014", 1680.0, 734.906982421875, -2.799999),
    (false, 0.75, 10.0, "13:30:00.199127", "+47:11:13.887634", 1769.699951171875, 864.3200073242188, -1.0),
    (false, 0.75, 10.0, "13:29:54.506835", "+47:11:37.425842", 1411.260009765625, 1009.8800048828125, 0.0),
    (false, 0.75, 10.0, "13:30:01.998138", "+47:11:54.317321", 1882.9300537109375, 1114.030029296875, 0.0),
    (false, 0.75, 10.0, "13:29:54.029617", "+47:12:12.774353", 1381.5, 1228.199951171875, -2.0),
    (false, 0.75, 10.0, "13:30:03.697586", "+47:12:20.409851", 1990.050048828125, 1275.1500244140625, 1.5),
    (false, 0.75, 10.0, "13:30:01.054000", "+47:13:05.412597", 1823.5400390625, 1553.1800537109375, 0.0),
    (false, 0.75, 10.0, "13:29:47.053298", "+47:13:40.692443", 942.6270141601562, 1771.5400390625, 2.5),
    (false, 0.75, 10.0, "13:29:58.547744", "+47:14:10.602722", 1665.8399658203125, 1955.8599853515625, 0.0)
  )

  private val geometry: MosMaskGeometry =
    MosMaskGeometry
      .fromSlits(
        Instrument.GmosNorth,
        MosDispersionDirection.Horizontal,
        coords("13:29:57.000000", "+47:11:43.007999"),
        rows.map { (_, w, l, ra, dec, x, y, offAlong) =>
          MosMaskGeometry.Slit(
            coordinates = coords(ra, dec),
            x = x,
            y = y,
            width = Angle.fromDoubleArcseconds(w),
            length = Angle.fromDoubleArcseconds(l),
            offsetAlongSlit = Angle.fromDoubleArcseconds(offAlong),
            offsetAcrossSlit = Angle.Angle0,
            tilt = Angle.Angle0
          )
        }
      )
      .getOrElse(sys.error("cannot orient the design"))

  override def coloredShapes: List[ColoredShape] =
    ColoredShape(geometry.outline, Color.cyan, Some(new BasicStroke(2f))) ::
      rows.zip(geometry.slits).map { (row, shape) =>
        ColoredShape(shape, if row._1 then Color.red else Color.blue, filled = true)
      }

  def shapes: List[ShapeExpression] =
    Nil

trait Flamingos2LSShapes extends InstrumentShapes:
  import lucuma.core.geom.flamingos2.*
  import lucuma.core.geom.flamingos2.oiwfs.{probeArm, patrolField}

  val posAngle: Angle =
    145.deg

  val guideStarOffset: Offset =
    Offset(170543999.µas.p, -(24177003.µas.q))

  val offsetPos: Offset =
    Offset(-(60.arcsec.p), 60.arcsec.q)

  val fpu: Flamingos2FpuMask = Flamingos2FpuMask.Builtin(Flamingos2Fpu.LongSlit8)
  val lyot: Flamingos2LyotWheel = Flamingos2LyotWheel.F16

  val port: PortDisposition =
    PortDisposition.Bottom

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset), // guide star
      probeArm.shapeAt(posAngle, guideStarOffset, offsetPos, lyot, port),
      patrolField.patrolFieldAt(posAngle, offsetPos, lyot, port),
      scienceArea.shapeAt(posAngle, offsetPos, lyot, fpu),
      candidatesArea.candidatesAreaAt(lyot, posAngle, offsetPos)
    )

trait Flamingos2ImagingShapes extends InstrumentShapes:
  import lucuma.core.geom.flamingos2.*
  import lucuma.core.geom.flamingos2.oiwfs.{probeArm, patrolField}

  val posAngle: Angle =
    145.deg

  val guideStarOffset: Offset =
    Offset(170543999.µas.p, -(24177003.µas.q))

  val offsetPos: Offset =
    Offset(-(60.arcsec.p), 60.arcsec.q)

  val lyot: Flamingos2LyotWheel = Flamingos2LyotWheel.F16

  val port: PortDisposition =
    PortDisposition.Bottom

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset), // guide star
      probeArm.shapeAt(posAngle, guideStarOffset, offsetPos, lyot, port),
      patrolField.patrolFieldAt(posAngle, offsetPos, lyot, port),
      scienceArea.shapeAt(posAngle, offsetPos, lyot, Flamingos2FpuMask.Imaging),
      candidatesArea.candidatesAreaAt(lyot, posAngle, offsetPos)
    )

trait Flamingos2MosShapes extends InstrumentShapes:
  import lucuma.core.geom.flamingos2.*
  import lucuma.core.geom.flamingos2.oiwfs.{probeArm, patrolField}

  val posAngle: Angle =
    20.deg

  val guideStarOffset: Offset =
    Offset(170543999.µas.p, -(24177003.µas.q))

  val offsetPos: Offset =
    Offset(-(5.arcsec.p), 5.arcsec.q)

  val lyot: Flamingos2LyotWheel = Flamingos2LyotWheel.F16

  val port: PortDisposition =
    PortDisposition.Bottom

  override def coloredShapes: List[ColoredShape] =
    List(
      ColoredShape(scienceArea.mosMode.shapeAt(posAngle, offsetPos), Color.cyan, Some(new BasicStroke(2f)))
    )

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset), // guide star
      probeArm.shapeAt(posAngle, guideStarOffset, offsetPos, lyot, port),
      patrolField.patrolFieldAt(posAngle, offsetPos, lyot, port),
      candidatesArea.candidatesAreaAt(lyot, posAngle, offsetPos)
    )

// Just pwfs probe
trait PwfsShapes extends InstrumentShapes:
  import lucuma.core.geom.pwfs.*
  import lucuma.core.enums.GuideProbe

  val posAngle: Angle =
    0.deg

  val offsetPos: Offset =
    Offset.Zero

  val guideStarOffset: Offset =
    Offset(50.arcsec.p, 50.arcsec.q)

  val probe: GuideProbe = GuideProbe.PWFS1

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset), // guide star
      patrolField.patrolFieldAt(posAngle, offsetPos),
      probeArm.mirrorAt(probe, guideStarOffset, offsetPos),
      probeArm.mirrorVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armAt(probe, guideStarOffset, offsetPos)
    )

// pwfs probe and gmos LS
trait GmosWithPwfsShapes extends InstrumentShapes:
  import lucuma.core.geom.gmos.scienceArea
  import lucuma.core.geom.pwfs.{patrolField, probeArm}
  import lucuma.core.enums.GuideProbe

  val posAngle: Angle =
    15.deg

  val offsetPos: Offset =
    Offset(-(60.arcsec.p), 60.arcsec.q)

  val guideStarOffset: Offset =
    Offset(270.arcsec.p, 224.arcsec.q)

  val fpu: Either[GmosNorthFpu, GmosSouthFpu] =
    Right(GmosSouthFpu.LongSlit_5_00)

  val probe: GuideProbe = GuideProbe.PWFS2

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset), // guide star
      scienceArea.longSlitMode.shapeAt(posAngle, offsetPos, fpu),
      patrolField.patrolFieldAt(posAngle, offsetPos),
      probeArm.mirrorAt(probe, guideStarOffset, offsetPos),
      probeArm.mirrorVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armAt(probe, guideStarOffset, offsetPos)
    )

/**
 * Throwaway demo code to visualize a shape created using `ShapeExpression`s.
 */
class JtsDemo extends Frame("JTS Demo") {
  this: InstrumentShapes =>

  // Scale
  val arcsecPerPixel: Double =
    1.0

  val gridSize: Angle =
    50.arcsec

  // Pixel width and height
  val canvasSize: Int = 1000

  val hints: Map[RenderingHints.Key, Object] =
    Map(
      RenderingHints.KEY_ANTIALIASING -> RenderingHints.VALUE_ANTIALIAS_ON,
      RenderingHints.KEY_RENDERING    -> RenderingHints.VALUE_RENDER_QUALITY
    )

  def canvas(boundingBox: Boolean) = new Canvas {
    setBackground(Color.lightGray)
    setSize(canvasSize, canvasSize)
    setFocusable(true)
    addKeyListener(new KeyAdapter() {
      override def keyPressed(e: KeyEvent): Unit =
        e.getKeyCode match {
          case KeyEvent.VK_ESCAPE | KeyEvent.VK_Q => System.exit(0)
          case _                                  =>
        }
    })
    // println the position of the mouse in arcsec
    addMouseMotionListener(new MouseMotionAdapter() {
      override def mouseMoved(e: MouseEvent): Unit = {
        val halfCanvas = canvasSize / 2
        val p = -(e.getX - halfCanvas) * arcsecPerPixel
        val q = -(e.getY - halfCanvas) * arcsecPerPixel
        val ra      = HourAngle.fromDoubleDegrees(p / 3600.0)
        val raStr   = HourAngle.fromStringHMS.reverseGet(ra)
        val dec     = Angle.fromDoubleArcseconds(q)
        val decStr  = Angle.fromStringSignedDMS.reverseGet(dec)

        println(f"p: $p%+8.1f\"  q: $q%+8.1f\"  |  RA: $raStr  Dec: $decStr")
      }
    })

    override def paint(g: Graphics): Unit = {
      val halfCanvas = canvasSize / 2
      val g2d        = g.asInstanceOf[Graphics2D]
      g2d.setRenderingHints(hints.asJava)
      g2d.setFont(g2d.getFont.deriveFont(8.0f))
      g2d.translate(halfCanvas, halfCanvas)

      // Cross hair showing center.
      g2d.drawLine(-2, 0, 2, 0)
      g2d.drawLine(0, -2, 0, 2)

      // Pixels in each grid square.
      val gpx = Angle.signedDecimalArcseconds.get(gridSize).toDouble / arcsecPerPixel

      val origStroke = g2d.getStroke

      // Use a light dotted line for the grid.
      g2d.setStroke(
        new BasicStroke(0.5f,
                        BasicStroke.CAP_BUTT,
                        BasicStroke.JOIN_MITER,
                        10.0f,
                        Array(1.0f, 3.0f),
                        0.0f
        )
      )

      // Draw the grid.
      (0 to (canvasSize.toDouble / gpx).floor.toInt / 2).foreach { i =>
        // distance from center in pixels
        val dpx = (i * gpx).round.toInt

        // distance from center in arcsec
        val das = (i * Angle.signedDecimalArcseconds.get(gridSize).toDouble).round

        // Draw the labels (p increasing to the left, q increasing upward)
        g2d.drawString(s"$das", -dpx + 5, -halfCanvas + 10)
        if (das != 0L) g2d.drawString(s"-$das", dpx + 5, -halfCanvas + 10)
        g2d.drawString(s"$das", -halfCanvas + 5, -dpx - 5)
        if (das != 0L) g2d.drawString(s"-$das", -halfCanvas + 5, dpx - 5)

        // Draw the grid lines
        g2d.drawLine(-dpx, -halfCanvas, -dpx, halfCanvas)
        g2d.drawLine(dpx, -halfCanvas, dpx, halfCanvas)
        g2d.drawLine(-halfCanvas, -dpx, halfCanvas, -dpx)
        g2d.drawLine(-halfCanvas, dpx, halfCanvas, dpx)
      }

      val originalColor = g2d.getColor
      if (boundingBox) {
        g2d.setStroke(
          new BasicStroke(1f,
                          BasicStroke.CAP_BUTT,
                          BasicStroke.JOIN_MITER,
                          10.0f,
                          Array(2.0f, 4.0f),
                          1.0f
          )
        )

        // Draw the bounding boxes
        shapes.foreach { shapeExpr =>
          shapeExpr.boundingBox.eval match {
            case box: JtsShape =>
              g2d.setPaint(Color.magenta)
              g2d.draw(box.toAwt(arcsecPerPixel))
            case x             => sys.error(s"Whoa unexpected shape type: $x")
          }
        }
      }

      g2d.setPaint(originalColor)
      g2d.setStroke(origStroke)

      // colored shapes first
      coloredShapes.foreach { cs =>
        cs.shape.eval match {
          case jts: JtsShape =>
            g2d.setColor(cs.color)
            cs.stroke.foreach(g2d.setStroke)
            val awt = jts.toAwt(arcsecPerPixel)
            if (cs.filled) g2d.fill(awt)
            g2d.draw(awt)
            g2d.setStroke(origStroke)
          case x             => sys.error(s"Whoa unexpected shape type: $x")
        }
      }

      // Finally, the basic shapes
      g2d.setColor(Color.BLACK)
      shapes.foreach { shapeExpr =>
        shapeExpr.eval match {
          case jts: JtsShape =>
            g2d.draw(jts.toAwt(arcsecPerPixel))
          case x             => sys.error(s"Whoa unexpected shape type: $x")
        }
      }
    }
  }

  def main(args: Array[String]): Unit = {
    setSize(canvasSize, canvasSize)

    addWindowListener(new WindowAdapter() {
      override def windowClosing(windowEvent: WindowEvent): Unit =
        System.exit(0)
    })

    add(BorderLayout.CENTER, canvas(args.contains("--boxes")))

    setVisible(true)
  }
}

object JtsGmosLSDemo extends JtsDemo with GmosLSShapes

object JtsGmosNSDemo extends JtsDemo with GmosNSShapes

object JtsFlamingos2LSDemo extends JtsDemo with Flamingos2LSShapes

object JtsFlamingos2ImagingDemo extends JtsDemo with Flamingos2ImagingShapes

object JtsFlamingos2MosDemo extends JtsDemo with Flamingos2MosShapes

object JtsGmosImagingDemo extends JtsDemo with GmosImagingShapes

object JtsGmosMosDemo extends JtsDemo with GmosMosShapes

object JtsGmosMosMaskDemo extends JtsDemo with GmosMosMaskShapes:
  override val arcsecPerPixel: Double = 0.4

object JtsFlamingos2MosMaskDemo extends JtsDemo with Flamingos2MosMaskShapes:
  override val arcsecPerPixel: Double = 0.4

object JtsGmosNorthMaskDataDemo extends JtsDemo with GmosNorthMaskDataShapes:
  override val arcsecPerPixel: Double = 0.4

object JtsPwfsDemo extends JtsDemo with PwfsShapes:
  override val arcsecPerPixel: Double = 0.5

object JtsGmosWithPwfsDemo extends JtsDemo with GmosWithPwfsShapes:
  override val arcsecPerPixel: Double = 0.75

trait Igrins2Shapes extends InstrumentShapes:
  import lucuma.core.geom.igrins2.*
  import lucuma.core.geom.pwfs.{patrolField, probeArm}
  import lucuma.core.enums.GuideProbe
  import lucuma.core.enums.PortDisposition

  val port: PortDisposition = PortDisposition.Bottom

  val posAngle: Angle =
    15.deg

  val offsetPos: Offset =
    Offset.Zero

  val guideStarOffset: Offset =
    Offset(270.arcsec.p, 224.arcsec.q)

  val probe: GuideProbe = GuideProbe.PWFS2

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset),
      scienceArea.svcFieldOfView(posAngle, offsetPos),
      scienceArea.scienceSlitFOV(posAngle, offsetPos),
      // pwfs
      patrolField.patrolFieldAt(posAngle, offsetPos),
      probeArm.mirrorAt(probe, guideStarOffset, offsetPos),
      probeArm.mirrorVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armAt(probe, guideStarOffset, offsetPos)
    )

object JtsIgrins2Demo extends JtsDemo with Igrins2Shapes:
  override val arcsecPerPixel: Double = 0.75

trait GhostShapes extends InstrumentShapes:
  import lucuma.core.geom.ghost.all.*
  import lucuma.core.geom.pwfs.{patrolField, probeArm}
  import lucuma.core.enums.GuideProbe

  val posAngle: Angle =
    20.deg

  val offsetPos: Offset =
    Offset.Zero

  val guideStarOffset: Offset =
    Offset(270.arcsec.p, 224.arcsec.q)

  val probe: GuideProbe = GuideProbe.PWFS2

  val ifu1Offset: Offset = Offset(  100.arcsec.p,    30.arcsec.q)
  val ifu2Offset: Offset = Offset(-(120.arcsec.p), -(40.arcsec.q))

  private def ifuMarkerAt(offset: Offset): ShapeExpression =
    ShapeExpression.centeredRectangle(7.arcsec, 7.arcsec).rotate(posAngle) ↗ offset

  override def coloredShapes: List[ColoredShape] =
    List(
      ColoredShape(ifu1PatrolFieldAt(posAngle, offsetPos), new Color(100, 149, 237, 80), filled = true),
      ColoredShape(ifu2PatrolFieldAt(posAngle, offsetPos), new Color(255, 165,   0, 80), filled = true),
      ColoredShape(ifuMarkerAt(ifu1Offset), new Color(100, 149, 237), filled = true),
      ColoredShape(ifuMarkerAt(ifu2Offset), new Color(255, 165,   0), filled = true)
    )

  def shapes: List[ShapeExpression] =
    List(
      fovAt(posAngle, offsetPos),
      ifu1PatrolFieldAt(posAngle, offsetPos),
      ifu2PatrolFieldAt(posAngle, offsetPos),
      patrolField.patrolFieldAt(posAngle, offsetPos),
      probeArm.mirrorAt(probe, guideStarOffset, offsetPos),
      probeArm.armAt(probe, guideStarOffset, offsetPos)
    )

object JtsGhostDemo extends JtsDemo with GhostShapes:
  override val arcsecPerPixel: Double = 1.5

trait GnirsShapes extends InstrumentShapes:
  import lucuma.core.geom.gnirs.*
  import lucuma.core.geom.pwfs.{patrolField, probeArm}
  import lucuma.core.enums.GnirsCamera
  import lucuma.core.enums.GnirsFpuOther
  import lucuma.core.enums.GnirsFpuSlit
  import lucuma.core.enums.GnirsPrism
  import lucuma.core.enums.GuideProbe
  import lucuma.core.model.sequence.gnirs.GnirsFpu

  val posAngle: Angle =
    15.deg

  val offsetPos: Offset =
    Offset.Zero

  val guideStarOffset: Offset =
    Offset(270.arcsec.p, 224.arcsec.q)

  val probe: GuideProbe = GuideProbe.PWFS2

  val longSlitFpu: GnirsFpu =
    GnirsFpu.Spectroscopy.Slit(GnirsFpuSlit.LongSlit_1_00)

  val pinholeFpu: GnirsFpu =
    GnirsFpu.Other(GnirsFpuOther.Pinhole3)

  val fpu = longSlitFpu

  val camera: GnirsCamera = GnirsCamera.ShortBlue

  val prism:  GnirsPrism = GnirsPrism.Mirror

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset),
      patrolField.patrolFieldAt(posAngle, offsetPos),
      probeArm.mirrorAt(probe, guideStarOffset, offsetPos),
      probeArm.mirrorVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armAt(probe, guideStarOffset, offsetPos)
    ) ++ scienceArea.shapeAt(posAngle, offsetPos, fpu, camera, prism).toList

object JtsGnirsDemo extends JtsDemo with GnirsShapes:
  override val arcsecPerPixel: Double = 1.0

trait GnirsImagingShapes extends InstrumentShapes:
  import lucuma.core.geom.gnirs.*
  import lucuma.core.geom.pwfs.{patrolField, probeArm}
  import lucuma.core.enums.GnirsCamera
  import lucuma.core.enums.GnirsFilter
  import lucuma.core.enums.GuideProbe

  val posAngle: Angle =
    15.deg

  val offsetPos: Offset =
    Offset.Zero

  val guideStarOffset: Offset =
    Offset(270.arcsec.p, 224.arcsec.q)

  val probe: GuideProbe = GuideProbe.PWFS2

  val camera: GnirsCamera = GnirsCamera.ShortBlue

  // Order4 (H) is a keyhole filter, so this shows the full keyhole science area.
  // Switch to GnirsFilter.Y/J/K to see the smaller round field.
  val filter: GnirsFilter = GnirsFilter.Order4

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset),
      scienceArea.imagingShapeAt(posAngle, offsetPos, camera, filter),
      patrolField.patrolFieldAt(posAngle, offsetPos),
      probeArm.mirrorAt(probe, guideStarOffset, offsetPos),
      probeArm.mirrorVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armAt(probe, guideStarOffset, offsetPos)
    )

object JtsGnirsImagingDemo extends JtsDemo with GnirsImagingShapes:
  override val arcsecPerPixel: Double = 1.0

trait MaroonXShapes extends InstrumentShapes:
  import lucuma.core.geom.visitors.maroonXScienceArea
  import lucuma.core.geom.pwfs.{patrolField, probeArm}
  import lucuma.core.enums.GuideProbe

  val posAngle: Angle =
    22.deg

  val offsetPos: Offset =
    Offset.Zero

  val guideStarOffset: Offset =
    Offset(50.arcsec.p, 50.arcsec.q)

  val probe: GuideProbe = GuideProbe.PWFS2

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset),
      maroonXScienceArea.shapeAt(posAngle, offsetPos),
      patrolField.patrolFieldAt(posAngle, offsetPos),
      probeArm.mirrorAt(probe, guideStarOffset, offsetPos),
      probeArm.mirrorVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armAt(probe, guideStarOffset, offsetPos)
    )

object JtsMaroonXDemo extends JtsDemo with MaroonXShapes:
  override val arcsecPerPixel: Double = 0.01

trait ScorpioShapes extends InstrumentShapes:
  import lucuma.core.geom.pwfs.{patrolField, probeArm}
  import lucuma.core.enums.GuideProbe

  val posAngle: Angle =
    15.deg

  val offsetPos: Offset =
    Offset.Zero

  val guideStarOffset: Offset =
    Offset(270.arcsec.p, 224.arcsec.q)

  val probe: GuideProbe = GuideProbe.PWFS2

  def scienceShape: ShapeExpression

  def shapes: List[ShapeExpression] =
    List(
      ShapeExpression.centeredRectangle(1.arcsec, 1.arcsec).translate(guideStarOffset),
      scienceShape,
      patrolField.patrolFieldAt(posAngle, offsetPos),
      probeArm.mirrorAt(probe, guideStarOffset, offsetPos),
      probeArm.mirrorVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armVignettedAreaAt(probe, guideStarOffset, offsetPos),
      probeArm.armAt(probe, guideStarOffset, offsetPos)
    )

trait ScorpioLSShapes extends ScorpioShapes:
  import lucuma.core.geom.scorpio.scienceArea
  import lucuma.core.enums.ScorpioFpu

  val fpu: ScorpioFpu = ScorpioFpu.LongSlit_4_32

  def scienceShape: ShapeExpression =
    scienceArea.longSlitMode.shapeAt(posAngle, offsetPos, fpu)

trait ScorpioImagingShapes extends ScorpioShapes:
  import lucuma.core.geom.scorpio.scienceArea

  def scienceShape: ShapeExpression =
    scienceArea.imagingMode.shapeAt(posAngle, offsetPos)

object JtsScorpioLSDemo extends JtsDemo with ScorpioLSShapes:
  override val arcsecPerPixel: Double = 1.0

object JtsScorpioImagingDemo extends JtsDemo with ScorpioImagingShapes:
  override val arcsecPerPixel: Double = 1.0
