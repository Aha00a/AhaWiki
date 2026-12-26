package com.aha00a.tests

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.nio.file.Path

/** What the server writes, kept in a file for a harness under test/manual/ to draw.
  *
  * A harness has no server to ask. A copy of the server's markup made by hand would go on passing after
  * the server's had changed, so the file is the server's own answer, and the spec that makes the answer
  * fails when the two part. Written again with `AHAWIKI_WRITE_FIXTURES=1 sbt "testOnly *TheSpec"`.
  */
object HarnessFixture {
  /** The file's text, written with `html` first when that is asked for. */
  def read(file: Path, html: String): String = {
    if (sys.env.get("AHAWIKI_WRITE_FIXTURES").contains("1")) Files.write(file, html.getBytes(UTF_8))
    new String(Files.readAllBytes(file), UTF_8)
  }

  /** The clue of a spec whose answer is another than the file's. */
  def writeAgain(spec: Any): String = s"""write it again: AHAWIKI_WRITE_FIXTURES=1 sbt "testOnly *${spec.getClass.getSimpleName}" -- """
}
