# Development

- JVM is Kometa's main target. Scala Native is broken for now (the kyo fix is in an open PR), but the Native path must still be implemented: keep new code in shared sources, don't use JVM-only APIs, and don't remove Native settings or tests. Once kyo is fixed, Native becomes a target again.
- For the development purposes (compilation, running tests etc.), only use the JVM platform. After you're done with the feature, ask user if you can also run tests for Scala Native.
- Run Native tests even before kyo is fixed. Tests that fail only because of the kyo bug (kyo-net has no I/O backend on Scala Native for macOS) are ignored with `.ignoredOnNativeMac`.
- Use the local Kyo and Metals sources in `~/dev/oss` instead of Metals or cellar tools when inspecting their APIs or implementation.
- Using sbt subagent is allowed in this project without user's explicit approval.
- If tests fail with `ClassNotFoundException` or "is not a member of" for test classes, sbt's disk cache restored empty classes: run `sbt --client "<module>/Test/clean; <module>/Test/compile"`, don't investigate.

# Scala style

- Use Scala 3 indentation-based, brace-less syntax.
- Give every `def` an explicit return type, including private methods.
