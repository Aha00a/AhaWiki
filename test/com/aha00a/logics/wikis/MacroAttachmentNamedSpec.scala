package logics.wikis.macros

import org.scalatest.freespec.AnyFreeSpec

/** Whether a page's text still names one of its attachments: what decides, since 2026-12-01,
  * whether WikiAttachment.deleteAttachment deletes the file or keeps it (WikiAttachmentDeleteSpec). */
class MacroAttachmentNamedSpec extends AnyFreeSpec {
  private val key = "Attachment/1/Board/a.png/a.2026-12-01T10-00-00.png"
  private def named(content: String): Boolean = MacroAttachment.isNamedIn(content, key, 1, "Board")

  "A page names its attachment" - {
    "by the key relative to the page, as an upload hands it out" in {
      assert(named(" * Attachment: [[Attachment(a.png/a.2026-12-01T10-00-00.png)]]"))
    }

    "by the whole key" in {
      assert(named("[[Attachment(Attachment/1/Board/a.png/a.2026-12-01T10-00-00.png)]]"))
    }

    "with a width after the key" in {
      assert(named("[[Attachment(a.png/a.2026-12-01T10-00-00.png, 300px)]]"))
    }

    "by its stored name anywhere, in a macro or not" in {
      assert(named("the diagram is a.2026-12-01T10-00-00.png"))
    }

    "in a block that shows its text rather than drawing it" in {
      assert(named("[[[#!Vim text\n[[Attachment(a.png/a.2026-12-01T10-00-00.png)]]\n]]]"))
    }

    "by a macro written by hand with what the key holds as _, which the page still draws as the file" in {
      val spaced = "Attachment/1/Board/my_photo.png/my_photo.2026-12-01T10-00-00.png"
      assert(MacroAttachment.isNamedIn("[[Attachment(my photo.png/my photo.2026-12-01T10-00-00.png)]]", spaced, 1, "Board"))
    }
  }

  "A page does not name" - {
    "another upload of the same file" in {
      assert(!named("[[Attachment(a.png/a.2026-12-01T10-00-01.png)]]"))
    }

    "the file of a card that is gone from it" in {
      assert(!named("=== ToDo\n==== Keeper ==== #keeper\n===== Property\n * Attachment: [[Attachment(b.png/b.2026-12-01T10-00-00.png)]]\n===== Activity"))
    }
  }
}
