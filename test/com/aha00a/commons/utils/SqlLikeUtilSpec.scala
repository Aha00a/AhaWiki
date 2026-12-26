package com.aha00a.commons.utils

import org.scalatest.freespec.AnyFreeSpec

class SqlLikeUtilSpec extends AnyFreeSpec {
  "every letter stands for itself" in {
    assert(SqlLikeUtil.containing("위키 wiki") === "%위키 wiki%")
    assert(SqlLikeUtil.containing("a_b") === """%a\_b%""")
    assert(SqlLikeUtil.containing("100%") === """%100\%%""")
    assert(SqlLikeUtil.containing("""C:\Users\""") === """%C:\\Users\\%""")
    assert(SqlLikeUtil.containing("$1") === "%$1%")
    assert(SqlLikeUtil.startingWith("a_b") === """a\_b%""")
  }
}
