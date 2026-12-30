package halotukozak.regex

import language.experimental.captureChecking
import language.experimental.separationChecking

import halotukozak.regex.Regex.*

class RegexRepeatEdgeTest extends munit.FunSuite:
  test("repeating Eps or Empty collapses"):
    assertEquals(Eps.repeat(2, 3), Eps)
    assertEquals(Empty.repeat(0, 3), Eps)
    assertEquals(Empty.repeat(1, 3), Empty)

  test("the star operator is star"):
    val a = Regex.lit('a')
    assertEquals(a.*, a.star)
