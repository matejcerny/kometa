# Development

- Use Kometa's own MCP tools (`kometa` server), not Metals or `sbt --client`. This overrides the global Metals rule.
  - Prefer them over bash (`find`, `grep`, `rg`, `sed`, `cat`) whenever one can answer, e.g. `find-symbol` / `get-source` to locate or read Scala definitions.
  - Test scopes take test modules: `server-test`, not `server`.
- Metals isn't used here, not even for code lookups. If Metals MCP is missing, ignore it: don't wait, retry, or ask about the sbt subagent.
- For APIs Kometa doesn't cover (external dependencies, docs), use the `cellar` skill, preferably `cellar get-external`. When delegating to the `jvm-api` subagent, tell it to use cellar only.
- Develop and test against sbt 1.12–1.13 and 2.0–2.1. Other versions are allowed but unverified; sbt 2.0.0 has a diagnostic bug fixed in 2.0.1.
- Connect to sbt directly over its socket, not through a BSP session. Sending sbt's `bsp*` commands over the socket is fine.
- Don't require sbt plugins or build changes in workspaces.
- Stop an sbt server only if Kometa started it; leave user-started servers running.
- JVM is Kometa's main target. Scala Native is broken for now (the kyo fix is in an open PR), but the Native path must still be implemented: keep new code in shared sources, don't use JVM-only APIs, and don't remove Native settings or tests. Once kyo is fixed, Native becomes a target again.
- For the development purposes (compilation, running tests etc.), only use the JVM platform. After you're done with the feature, run tests for Scala Native via the sbt subagent.
- Run Native tests even before kyo is fixed. Tests that fail only because of the kyo bug (kyo-net has no I/O backend on Scala Native for macOS) are ignored with `.ignoredOnNativeMac`.
- Use the local Kyo and Metals sources in `~/dev/oss` instead of Metals or cellar tools when inspecting their APIs or implementation.
- Using sbt subagent is allowed in this project without user's explicit approval.
- If tests fail with `ClassNotFoundException` or "is not a member of" for test classes, sbt's disk cache restored empty classes: run `sbt --client "<module>/Test/clean; <module>/Test/compile"`, don't investigate.

# Scala style

- Use Scala 3 indentation-based, brace-less syntax.
- Give every `def` an explicit return type, including private methods.
