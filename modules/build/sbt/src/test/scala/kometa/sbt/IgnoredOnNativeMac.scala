package kometa.sbt

import kyo.*
import kyo.internal.Platform as KyoPlatform
import kyo.test.TestBuilder

private val noBackend = "kyo-net 1.0.0-RC7 has no I/O backend on Scala Native for macOS."

extension (name: String) def ignoredOnNativeMac: TestBuilder = TestBuilder(name).ignoredOnNativeMac

extension (test: TestBuilder)
  /** For tests that open a socket, which kyo-net can't do there. */
  def ignoredOnNativeMac: TestBuilder =
    if KyoPlatform.isNative && KyoPlatform.isMacOrBsd then test.copy(ignore = Present(noBackend)) else test
