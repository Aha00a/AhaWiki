package com.aha00a.logics.wikis

import logics.wikis.SimilarPageNames
import org.scalatest.freespec.AnyFreeSpec

/** What the not-found page offers under «did you mean»: SimilarPageNames. */
class SimilarPageNamesSpec extends AnyFreeSpec {
  private val names = Seq("AiAgent", "Dev Less", "Dev Logs", "FrontPage", "Api", "ApiV1", "InterpreterVim", "Agent", "한국영화", "한국 드라마")

  "a swapped pair of letters is one edit away" in {
    assert(SimilarPageNames.of("AiAgnet", names).head === "AiAgent")
  }

  "case, spaces, `_` and `-` do not count, and come first" in {
    assert(SimilarPageNames.of("aiagent", names).head === "AiAgent")
    assert(SimilarPageNames.of("Dev_Less", names).head === "Dev Less")
    assert(SimilarPageNames.of("한국드라마", names) === Seq("한국 드라마"))
  }

  "a short name reaches one edit, a longer one more" in {
    assert(SimilarPageNames.of("Apo", names) === Seq("Api"))
    assert(SimilarPageNames.of("Dev Lass", names).take(2).toSet === Set("Dev Less", "Dev Logs"))
  }

  "one name inside the other counts when both are four letters or more, after the near spellings" in {
    assert(SimilarPageNames.of("Interpreter", names) === Seq("InterpreterVim"))
    assert(SimilarPageNames.of("AiAgents", names) === Seq("AiAgent", "Agent"))
  }

  "nothing close is nothing, and the name itself is not offered" in {
    assert(SimilarPageNames.of("Zebra", names) === Seq.empty)
    assert(SimilarPageNames.of("Api", Seq("Api")) === Seq.empty)
    assert(SimilarPageNames.of("", names) === Seq.empty)
  }

  "no more than the limit" in {
    val many = (1 to 20).map(i => s"Page$i")
    assert(SimilarPageNames.of("Page", many, limit = 8).size === 8)
  }

  "a swap is one edit, as is a letter put in, taken out or changed" in {
    assert(SimilarPageNames.distance("ab", "ba") === 1)
    assert(SimilarPageNames.distance("abc", "abd") === 1)
    assert(SimilarPageNames.distance("abc", "ab") === 1)
    assert(SimilarPageNames.distance("kitten", "sitting") === 3)
  }
}
