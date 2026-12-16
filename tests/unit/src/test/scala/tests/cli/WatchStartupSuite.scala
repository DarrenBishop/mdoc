package tests.cli

import java.nio.file.Files
import java.nio.file.attribute.FileTime
import mdoc.internal.cli.InputFile
import mdoc.internal.cli.Settings
import mdoc.internal.cli.WatchMode
import mdoc.internal.cli.WatchStartup
import mdoc.internal.io.WatchState
import munit.FunSuite
import scala.meta.io.AbsolutePath
import scala.meta.io.RelativePath

class WatchStartupSuite extends FunSuite {

  private val inDir = new Fixture[AbsolutePath]("in") {
    private var path: AbsolutePath = null
    def apply(): AbsolutePath = path
    override def beforeEach(context: BeforeEach): Unit =
      path = AbsolutePath(Files.createTempDirectory("mdoc-in"))
  }
  private val outDir = new Fixture[AbsolutePath]("out") {
    private var path: AbsolutePath = null
    def apply(): AbsolutePath = path
    override def beforeEach(context: BeforeEach): Unit =
      path = AbsolutePath(Files.createTempDirectory("mdoc-out"))
  }
  override def munitFixtures: Seq[Fixture[AbsolutePath]] = List(inDir, outDir)

  /** Create an input file on disk and return its [[InputFile]]. */
  private def input(name: String): InputFile = {
    val in = inDir().resolve(name)
    Files.createDirectories(in.toNIO.getParent)
    Files.write(in.toNIO, s"# $name".getBytes)
    InputFile(RelativePath(name), in, outDir().resolve(name), inDir(), outDir())
  }

  /** Write an output file, making it either newer or older than the input. */
  private def writeOutput(file: InputFile, fresh: Boolean): Unit = {
    Files.createDirectories(file.outputFile.toNIO.getParent)
    Files.write(file.outputFile.toNIO, "generated".getBytes)
    val inputMillis = Files.getLastModifiedTime(file.inputFile.toNIO).toMillis
    val outputMillis = if (fresh) inputMillis + 10000 else inputMillis - 10000
    Files.setLastModifiedTime(file.outputFile.toNIO, FileTime.fromMillis(outputMillis))
  }

  private def names(files: List[InputFile]): List[String] =
    files.map(_.relpath.toString).sorted

  test("all selects every file regardless of output state") {
    val generated = input("generated.md")
    writeOutput(generated, fresh = true)
    val fresh = input("fresh.md")
    val never = input("never.md")
    val files = List(generated, fresh, never)
    assertEquals(
      names(WatchStartup.selectStartupFiles(WatchMode.All, files, Set.empty)),
      names(files)
    )
  }

  test("new selects only files without output") {
    val built = input("built.md")
    writeOutput(built, fresh = true)
    val never = input("never.md")
    val files = List(built, never)
    assertEquals(
      names(WatchStartup.selectStartupFiles(WatchMode.New, files, Set.empty)),
      List("never.md")
    )
  }

  test("changed selects new files and files whose input is newer than output") {
    val upToDate = input("up-to-date.md")
    writeOutput(upToDate, fresh = true)
    val stale = input("stale.md")
    writeOutput(stale, fresh = false)
    val never = input("never.md")
    val files = List(upToDate, stale, never)
    assertEquals(
      names(WatchStartup.selectStartupFiles(WatchMode.Changed, files, Set.empty)),
      List("never.md", "stale.md")
    )
  }

  test("failed selects only files recorded as failed, by input path") {
    val good = input("good.md")
    writeOutput(good, fresh = true)
    val broken = input("broken.md")
    val files = List(good, broken)
    val failed = Set(broken.inputFile)
    assertEquals(
      names(WatchStartup.selectStartupFiles(WatchMode.Failed, files, failed)),
      List("broken.md")
    )
  }

  private def settings(): Settings =
    Settings(inDir()).copy(in = List(inDir()), out = List(outDir()))

  test("WatchState round-trips the failed set across restarts") {
    val broken = input("broken.md")
    val fixed = input("fixed.md")

    val first = WatchState.create(settings()).get
    first.record(broken.inputFile, hasErrors = true)
    first.record(fixed.inputFile, hasErrors = true)
    first.persist()

    // A fresh instance (as a restart would create) sees both as failed.
    val second = WatchState.create(settings()).get
    assertEquals(
      second.failedFiles.toSet,
      Set(broken.inputFile, fixed.inputFile)
    )

    // Once a file generates cleanly it drops out of the persisted set.
    second.record(fixed.inputFile, hasErrors = false)
    second.persist()
    val third = WatchState.create(settings()).get
    assertEquals(third.failedFiles.toSet, Set(broken.inputFile))
  }

  test("WatchState prunes entries whose input no longer exists") {
    val gone = inDir().resolve("gone.md")
    val present = input("present.md")

    val state = WatchState.create(settings()).get
    state.record(AbsolutePath(gone.toNIO), hasErrors = true)
    state.record(present.inputFile, hasErrors = true)
    state.persist()

    val reloaded = WatchState.create(settings()).get
    assertEquals(reloaded.failedFiles.toSet, Set(present.inputFile))
  }

  test("WatchState.create is None when no output is configured") {
    assertEquals(WatchState.create(settings().copy(out = Nil)), None)
  }
}
