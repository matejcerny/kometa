<p align="center">
  <img src="site/images/kometa-burning.webp" alt="Kometa logo" width="180">
</p>

<h1 align="center">Kometa</h1>

<p align="center">
  An MCP server for Scala projects.<br>
  <sub>Scala 3, Scala 2.13, and sbt only</sub>
</p>

- **Multiple workspaces:** Search and work across repositories and Git worktrees through one MCP connection.
- **Direct sbt:** Build and test through each workspace’s sbt server, without Bloop, a BSP session, or an integration plugin.
- **Focused tools:** Find symbols, inspect a member, retrieve a definition’s source instead of the whole file, or search dependency sources by regex.
- **Source and types:** Indexes workspace Scala sources and dependency Scala and Java sources, and reads TASTy and Scala 2.13 class files for compiled type information.
- **Scala Native:** The primary target, currently blocked by a Kyo issue. Kometa runs on the JVM for now.

## Feature parity with Metals MCP

| Rank | Metals tool      | Purpose                                  | Kometa                          |
|------|------------------|------------------------------------------|---------------------------------|
| 1    | test             | Run a test suite or single test          | ✅ `test` (no single test by name) |
| 2    | format-file      | Run Scalafmt                             | ✅ `format`                     |
| 3    | compile-file     | Compile a file's module                  | ✅ `compile` (scope file)       |
| 4    | compile-module   | Compile a module                         | ✅ `compile` (scope module)     |
| 5    | inspect          | Members and signatures of a symbol       | ✅ `inspect`                    |
| 6    | compile-full     | Compile the project                      | ✅ `compile` (scope all)        |
| 7    | import-build     | Import the build                         | ✅ `import-build`               |
| 8    | get-source       | Source of a symbol, including dependencies | ✅ `get-source`              |
| 9    | list-modules     | List modules                             | ✅ `list-modules`               |
| 10   | find-dep         | Find dependency coordinates and versions | ❌                              |
| 11   | glob-search      | Symbol search, including dependencies    | ◐ `find-symbol` (name search)   |
| 12   | get-docs         | Scaladoc of a symbol                     | ✅ `get-source` (`docs = true`)  |
| 13   | typed-glob-search| Symbol search filtered by kind           | ◐ `find-symbol` (`kinds`, name search) |
| 13   | get-usages       | References to a symbol                   | ❌                              |
| 15   | run-scalafix-rule | Run a Scalafix rule                      | ❌                              |
| 16   | list-scalafix-rules | List Scalafix rules                      | ❌                              |
| 16   | generate-scalafix-rule | Generate a Scalafix rule                | ❌                              |

## Published libraries

`find-symbol`, `inspect`, `get-source` and `search-text` take `artifact` to look up a published library that no workspace depends on, e.g. `org.typelevel::cats-core:2.10.0`. The version is optional. It needs Coursier's `cs` on `PATH`: <https://get-coursier.io/docs/cli-installation>.

`find-symbol` and `get-source` also find Java definitions in sources jars, including Java-only libraries, e.g. `com.google.guava:guava`.

Kometa also has two tools with no direct Metals equivalent:

| Tool | Purpose |
|------|---------|
| `search-text` | Lines matching a `java.util.regex` pattern in dependency sources (`.scala` and `.java`); `(?i)` ignores case |
| `run-command` | Run an sbt command |
