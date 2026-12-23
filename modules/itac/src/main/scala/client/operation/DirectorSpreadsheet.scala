// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package itac.operation

import cats.effect.ExitCode
import cats.effect.Sync
import cats.implicits.*
import edu.gemini.tac.qengine.impl.QueueEngine3
import itac.*
import lucuma.core.data.PerSite
import lucuma.core.enums.FacilityObservingModeType
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.Site
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.util.Enumerated
import org.apache.poi.hssf.usermodel.HSSFWorkbook
import org.apache.poi.hssf.usermodel.HSSFWorkbookFactory
import org.apache.poi.ss.usermodel.BorderStyle
import org.apache.poi.ss.usermodel.Cell
import org.apache.poi.ss.usermodel.CellStyle
import org.apache.poi.ss.usermodel.FillPatternType
import org.apache.poi.ss.usermodel.IndexedColors
import org.typelevel.log4cats.Logger

import java.nio.file.Path
import java.nio.file.Paths
import scala.math.BigDecimal.RoundingMode

object DirectorSpreadsheet {

  // ffs
  trait Excel[A] {
    def setValue(c: Cell, a: A): Unit
  }
  object Excel {
    implicit val ExcelInt: Excel[Int] = (c, a) => c.setCellValue(a.toDouble)
    implicit val ExcelDouble: Excel[Double] = (c, a) => c.setCellValue(a)
    implicit val ExcelString: Excel[String] = (c, a) => c.setCellValue(a)
    implicit val ExcelBoolean: Excel[Boolean] = (c, a) => c.setCellValue(if (a) "TRUE" else "")
    given Excel[BigDecimal] = (c, a) => c.setCellValue(a.setScale(1, RoundingMode.HALF_UP).toDouble)
  }

  def apply[F[_]: Sync](
    qe:             QueueEngine3.type,
    siteConfig:     PerSite[Path]
  ): Operation[F] =
    new Operation[F] {
      def run(ws: Workspace[F], log: Logger[F]): F[ExitCode] =
        for {
          wb  <- Sync[F].delay(HSSFWorkbookFactory.createWorkbook())
          _   <- addSheets(wb, qe, siteConfig).run(ws, log)
          cwd <- ws.cwd
          _   <- Sync[F].delay(wb.write(cwd.resolve(Paths.get("director-spreadsheet.xls")).toFile))
        } yield ExitCode.Success
    }

  val Band        = 1
  val ProgId      = 2
  val PIName      = 3
  val Time        = 4
  val Instrument  = 5
  val Title       = 6

  def addSheets[F[_]: Sync](
    wb:             HSSFWorkbook,
    qe:             QueueEngine3.type,
    siteConfig:     PerSite[Path],
  ): Operation[F] =
    new AbstractQueueOperation[F](qe, siteConfig) {
      def run(ws: Workspace[F], log: Logger[F]): F[ExitCode] =
        computeQueue(ws).flatMap { case (ps, qc) =>
          Enumerated[Site].all.traverse { site =>
            Sync[F].delay {
              val sh = wb.createSheet(site.longName)

              // A bold font!
              val font = sh.getWorkbook.createFont
              font.setBold(true)

              // A header style!
              val headerStyle = sh.getWorkbook.createCellStyle
              headerStyle.setFillPattern(FillPatternType.SOLID_FOREGROUND)
              headerStyle.setFillForegroundColor(IndexedColors.GREY_25_PERCENT.getIndex())
              headerStyle.setFont(font)

              // Header
              val h = sh.createRow(0)

              // Helper to create a header cell
              def create(col: Int, value: String, charWidth: Int): Unit = {
                val c = h.createCell(col)
                c.setCellStyle(headerStyle)
                c.setCellValue(value)
                sh.setColumnWidth(col, 256 * charWidth)
              }

              // Create header cells
              create(Band, "Band", 5)
              create(ProgId, "Gemini Id", 18)
              create(PIName, "PI Name", 25)
              create(Time, "Time", 5)
              create(Instrument, "Instrument", 20)
              create(Title, "Title", 100)

              // A style for each band
              val bandStyles: ScienceBand => CellStyle =
                ScienceBand.values.map { b =>
                  val color = b match {
                    case ScienceBand.Band1 => IndexedColors.LIGHT_YELLOW.getIndex
                    case ScienceBand.Band2 => IndexedColors.LIGHT_GREEN.getIndex
                    case ScienceBand.Band3 => IndexedColors.PALE_BLUE.getIndex
                    case ScienceBand.Band4 => IndexedColors.GREY_25_PERCENT.getIndex
                  }
                  val style = sh.getWorkbook.createCellStyle
                  style.setFillPattern(FillPatternType.SOLID_FOREGROUND)
                  style.setFillForegroundColor(color)
                  style.setBorderBottom(BorderStyle.THIN)
                  style.setBorderTop(BorderStyle.THIN)
                  style.setBorderLeft(BorderStyle.THIN)
                  style.setBorderRight(BorderStyle.THIN)
                  style.setBottomBorderColor(IndexedColors.GREY_50_PERCENT.getIndex)
                  style.setTopBorderColor(IndexedColors.GREY_50_PERCENT.getIndex)
                  style.setLeftBorderColor(IndexedColors.GREY_50_PERCENT.getIndex)
                  style.setRightBorderColor(IndexedColors.GREY_50_PERCENT.getIndex)
                  (b -> style)
              } .toMap

              var n = 1      
              ScienceBand.values.foreach { b =>

                val pq = qc.queues(site)(b)
                            
                pq.toList.groupBy(_.parentProposal.programReference).foreach { (pr, ss) =>

                  val r = sh.createRow(n)

                  def addCell[A](col: Int, value: A)(implicit ev: Excel[A]): Unit = {
                    val c = r.createCell(col)
                    c.setCellStyle(bandStyles(b))
                    ev.setValue(c, value)
                  }

                  addCell(Band, b.intValue)
                  addCell(ProgId, pr.label)
                  addCell(PIName, ss.head.parentProposal.piName)
                  addCell(Time, ss.foldMap(s => s.allocation.duration.toHours))
                  addCell(Title, ss.head.parentProposal.title)

                  val insts: List[String] = 
                    ss.flatMap(_.observations).map(_.mode).collect:
                      case m: FacilityObservingModeType => m.instrument.shortName
                      case m: VisitorObservingModeType => m.instrument.shortName

                  addCell(Instrument, insts.mkString(", "))

                  n += 1
                }
              }

            }
          }.as(ExitCode.Success)
        }
      }

}

