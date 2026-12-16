package mdoc.internal.cli

import metaconfig.ConfDecoder
import metaconfig.ConfEncoder
import metaconfig.ConfError
import metaconfig.Configured
import pprint.TPrint
import pprint.TPrintColors

/** Controls which input files are (re-)generated when a `--watch` session starts.
  *
  * This setting only governs the initial, start-up generation. Regardless of the mode, every change
  * detected after start-up is always re-generated.
  */
sealed abstract class WatchMode(val name: String) extends Product with Serializable

object WatchMode {

  /** Generate every input file on start-up (the historical default). */
  case object All extends WatchMode("all")

  /** Generate only files whose input changed since the last run, i.e. files with no up-to-date
    * output. Includes [[New]].
    */
  case object Changed extends WatchMode("changed")

  /** Generate only files that have no output yet (never generated). */
  case object New extends WatchMode("new")

  /** Generate only files that failed to generate in the previous run. */
  case object Failed extends WatchMode("failed")

  val all: List[WatchMode] = List(All, Changed, New, Failed)

  val default: WatchMode = All

  def fromString(value: String): Option[WatchMode] =
    all.find(_.name == value)

  private val names: String = all.map(_.name).mkString(", ")

  implicit val decoder: ConfDecoder[WatchMode] =
    ConfDecoder.stringConfDecoder.flatMap { value =>
      fromString(value) match {
        case Some(mode) => Configured.ok(mode)
        case None =>
          ConfError.message(s"unknown watch mode '$value'. Expected one of: $names").notOk
      }
    }

  implicit val encoder: ConfEncoder[WatchMode] =
    ConfEncoder.StringEncoder.contramap(_.name)

  implicit val tprint: TPrint[WatchMode] =
    new TPrint[WatchMode] {
      def render(implicit tpc: TPrintColors): fansi.Str =
        fansi.Str(all.map(_.name).mkString("|"))
    }
}
