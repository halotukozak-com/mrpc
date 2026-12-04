package halotukozak.mrpc

import language.experimental.captureChecking
import language.experimental.separationChecking

class ScaffoldSmokeTest extends munit.FunSuite:
  test("scaffold toolchain compiles and runs tests"):
    assertEquals(1 + 1, 2)
