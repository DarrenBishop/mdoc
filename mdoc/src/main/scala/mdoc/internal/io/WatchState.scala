package mdoc.internal.io

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import mdoc.internal.cli.Settings
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.meta.io.AbsolutePath
import scala.util.control.NonFatal

/** Remembers, across `--watch` restarts, which input files failed to generate.
  *
  * A failed markdown file writes no output, so "missing output" alone cannot distinguish a file
  * that failed from one that was never generated. This small sidecar file records the set of input
  * files that failed, so that `--watch-mode failed` can re-generate exactly those on the next
  * start-up.
  *
  * The state lives next to the generated site (see [[WatchState.stateFile]]) so that it is wiped by
  * `--clean-target` and is naturally scoped per output.
  */
final class WatchState private (stateFile: AbsolutePath) {

  private val failed: mutable.Set[AbsolutePath] = mutable.Set.empty

  /** The input files that failed in the previous run. */
  def failedFiles: scala.collection.Set[AbsolutePath] = failed

  /** Load the persisted set, dropping entries whose input no longer exists. */
  def load(): WatchState = {
    failed.clear()
    val path = stateFile.toNIO
    if (Files.isRegularFile(path)) {
      try {
        Files
          .readAllLines(path, StandardCharsets.UTF_8)
          .asScala
          .iterator
          .map(_.trim)
          .filter(_.nonEmpty)
          .foreach { line =>
            try {
              val input = AbsolutePath(line)
              if (Files.exists(input.toNIO)) failed += input
            } catch {
              case NonFatal(_) => () // ignore malformed entries
            }
          }
      } catch {
        case NonFatal(_) => () // a corrupt state file must never break watching
      }
    }
    this
  }

  /** Record the outcome of generating `input`. */
  def record(input: AbsolutePath, hasErrors: Boolean): Unit = {
    if (hasErrors) failed += input
    else failed -= input
  }

  /** Persist the current failed set. Failures here are non-fatal: an unwritable state file only
    * means `--watch-mode failed` is less precise next time.
    */
  def persist(): Unit = {
    try {
      Files.createDirectories(stateFile.toNIO.getParent)
      val contents = failed.toList.map(_.toString).sorted.mkString("\n")
      Files.write(stateFile.toNIO, contents.getBytes(StandardCharsets.UTF_8))
    } catch {
      case NonFatal(_) => ()
    }
  }
}

object WatchState {

  private val fileName = ".mdoc.watch-state"

  /** Where the state is stored: a hidden file inside the first output directory, or next to the
    * output file when `--out` is a single file. Returns `None` when there is no output to anchor it
    * to.
    */
  def stateFile(settings: Settings): Option[AbsolutePath] =
    settings.out.headOption.map { head =>
      val dir = if (head.isDirectory) head else head.parent
      dir.resolve(fileName)
    }

  /** Create and load a [[WatchState]], or `None` when no output is configured. */
  def create(settings: Settings): Option[WatchState] =
    stateFile(settings).map(path => new WatchState(path).load())
}
