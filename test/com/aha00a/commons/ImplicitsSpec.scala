package com.aha00a.commons

import com.aha00a.commons.Implicits._
import org.scalatest.freespec.AnyFreeSpec

class ImplicitsSpec extends AnyFreeSpec {
  "RichBoolean" - {
    "to01" in {
      assert(false.to01 === "0")
      assert(true.to01 === "1")
    }

    "toYN" in {
      assert(true.toYN === "Y")
      assert(false.toYN === "N")
    }
  }

  "RichString" - {
    "toIntOrZero" in {
      assert("aa".toIntOrZero === 0)
      assert("10".toIntOrZero === 10)
    }

    "toDoubleOrZero" in {
      assert("aa".toDoubleOrZero === 0)
      assert("10".toDoubleOrZero === 10)
      assert(" -1.5e1 ".toDoubleOrZero === -15)
      assert("".toDoubleOrZero === 0)
      assert((null: String).toDoubleOrZero === 0)
    }

    "toBoolGenerously" in {
      val nullString: String = null

      assert(!nullString.toBoolGenerously)

      assert(!"".toBoolGenerously)
      assert(!"0".toBoolGenerously)
      assert(!"2".toBoolGenerously)
      assert(!"10".toBoolGenerously)
      assert(!"Test".toBoolGenerously)

      assert("1".toBoolGenerously)
      assert("t".toBoolGenerously)
      assert("T".toBoolGenerously)
      assert("y".toBoolGenerously)
      assert("Y".toBoolGenerously)
      assert("true".toBoolGenerously)
      assert("True".toBoolGenerously)
      assert("TRUE".toBoolGenerously)

    }

    // One turn of the pattern's group for each line break: with a `+` in it, a hundred thousand took
    // more stack than a thread has.
    "splitLinesSkippingBlank" in {
      assert("a\n\r\n\nb\nc\n".splitLinesSkippingBlank().toSeq === Seq("a", "b", "c"))
      assert(s"a${"\n" * 100000}b${"\r\n" * 100000}c".splitLinesSkippingBlank().toSeq === Seq("a", "b", "c"))
      assert("\na".splitLinesSkippingBlank().toSeq === Seq("", "a"))
    }

    "escapeXml" in {
      assert("""a&b<c>d"e'f""".escapeXml() === "a&amp;b&lt;c&gt;d&quot;e&apos;f")
    }
  }

  "RichStringContext" - {
    val value = "a\n  | b\n|| c\n\t|"

    "sm takes the margin off what is written, and leaves the values as they are" in {
      assert(sm"""|$value
                  |  <i>$value</i> |d
                 ||e
                  |$value$value|""" === s"$value\n  <i>$value</i> |d\n|e\n$value$value|")
      assert(sm"$value" === value)
      // Which is what this one does not do.
      assert(s"""|$value""".stripMargin === "a\n b\n| c\n")
    }

    "sm is as s in the rest: what is computed, escapes, a line with no margin, a text of one line" in {
      assert(sm"""a\tb ${1 + 1}
                 |$$ ${Seq(1, 2).map(i => sm"""<$i>
                                             |""").mkString}
        c""" === "a\tb 2\n$ <1>\n<2>\n\n        c")
      assert(sm"one line" === "one line")
      assert(sm"" === "")
    }
  }
}
