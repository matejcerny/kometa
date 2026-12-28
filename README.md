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

## Build

Use JDK 25:

```sh
sbt server/stage
```

Add Kometa to your MCP config, replacing both paths:

```json
{
  "mcpServers": {
    "kometa": {
      "command": "/path/to/kometa/server/target/universal/stage/bin/kometa",
      "args": ["--workspace", "/path/to/scala-project", "--lazy-sbt-start"],
      "env": { "JAVA_HOME": "/path/to/jdk-25" }
    }
  }
}
```

Omit `--lazy-sbt-start` to start sbt when Kometa launches.

Private repositories go in `COURSIER_REPOSITORIES` in `env`, with `central` listed too.

## Missing Metals MCP features

| Metals tool | Missing feature |
|-------------|-----------------|
| test | Run a single test by name (`test` supports running test suites) |
| get-usages | Find references to a symbol |
| run-scalafix-rule | Run a Scalafix rule |
| list-scalafix-rules | List Scalafix rules |
| generate-scalafix-rule | Generate a Scalafix rule |

Kometa also has two tools with no direct Metals equivalent:

| Tool | Purpose |
|------|---------|
| `search-text` | Lines matching a `java.util.regex` pattern in dependency sources (`.scala` and `.java`); `(?i)` ignores case |
| `run-command` | Run an sbt command |
