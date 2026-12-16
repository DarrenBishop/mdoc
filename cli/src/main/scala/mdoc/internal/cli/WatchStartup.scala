package mdoc.internal.cli

import java.nio.file.Files
import scala.meta.io.AbsolutePath

/** Decides which input files are (re-)generated when a `--watch` session starts, according to the
  * configured [[WatchMode]].
  *
  * This only affects the initial, start-up generation. Every change detected after start-up is
  * re-generated regardless of the selected mode.
  */
object WatchStartup {

  /** @param mode
    *   the configured watch mode.
    * @param files
    *   every input file that `--watch` would observe.
    * @param failed
    *   the input files that failed to generate in the previous run, as recorded by the persisted
    *   watch state. Only consulted by [[WatchMode.Failed]].
    * @return
    *   the subset of `files` to generate on start-up.
    */
  def selectStartupFiles(
      mode: WatchMode,
      files: List[InputFile],
      failed: scala.collection.Set[AbsolutePath]
  ): List[InputFile] =
    mode match {
      case WatchMode.All => files
      case WatchMode.New => files.filter(isNew)
      case WatchMode.Changed => files.filter(isChanged)
      case WatchMode.Failed => files.filter(file => failed.contains(file.inputFile))
    }

  /** A file is "new" when it has produced no output yet. A failed markdown file never writes its
    * output, so a missing output also covers files whose last generation failed.
    */
  def isNew(file: InputFile): Boolean =
    !file.outputFile.isFile

  /** A file is "changed" when it is new, or when its input is newer than the output generated from
    * it.
    */
  def isChanged(file: InputFile): Boolean =
    isNew(file) || isInputNewerThanOutput(file)

  private def isInputNewerThanOutput(file: InputFile): Boolean = {
    val input = file.inputFile.toNIO
    val output = file.outputFile.toNIO
    try {
      Files.getLastModifiedTime(input).toMillis > Files.getLastModifiedTime(output).toMillis
    } catch {
      case _: java.io.IOException =>
        // If we can't stat either file, be conservative and re-generate.
        true
    }
  }
}
