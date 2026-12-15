package halotukozak.mrpc

import language.experimental.captureChecking

class ScaffoldSmokeTest extends munit.FunSuite:
  test("scaffold toolchain compiles and runs tests"):
    assertEquals(1 + 1, 2)
