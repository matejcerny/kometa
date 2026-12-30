<p align="center">
  <img src="site/images/kometa-burning.webp" alt="Kometa logo" width="180">
</p>

<h1 align="center">Kometa</h1>

<p align="center">
  An MCP server for Scala projects.<br>
  <sub>Scala 3, Scala 2.13, and sbt only</sub><br>
  <a href="https://matejcerny.github.io/kometa/">Website</a>
</p>

- **Multiple workspaces:** Search and work across repositories and Git worktrees through one MCP connection.
- **Direct sbt:** Build and test through each workspace’s sbt server, without Bloop, a BSP session, or an integration plugin.
- **Focused tools:** Find symbols, inspect a member, retrieve a definition’s source instead of the whole file, or search dependency sources by regex.
- **Source and types:** Indexes workspace Scala sources and dependency Scala and Java sources, and reads TASTy and Scala 2.13 class files for compiled type information.
- **Scala Native:** The primary target, currently blocked by a Kyo issue. Kometa ships as a GraalVM native binary for now.

## Install

Supported platforms: macOS arm64, Linux x64, Linux arm64. Linux needs glibc 2.34 or newer (Ubuntu 22.04+, Debian 12+, RHEL 9+, Amazon Linux 2023).

With [Coursier](https://get-coursier.io):

```sh
cs install --contrib kometa
```

Or download a release asset:

| Platform | Asset |
|----------|-------|
| macOS arm64 | `kometa-aarch64-apple-darwin.gz` |
| Linux x64 | `kometa-x86_64-pc-linux.gz` |
| Linux arm64 | `kometa-aarch64-pc-linux.gz` |

```sh
curl -fsSL https://github.com/matejcerny/kometa/releases/latest/download/kometa-aarch64-apple-darwin.gz | gunzip > kometa
chmod +x kometa
```

## Configure

Add Kometa to your MCP config:

```json
{
  "mcpServers": {
    "kometa": {
      "command": "kometa",
      "args": ["--workspace", "/path/to/scala-project", "--lazy-sbt-start"]
    }
  }
}
```

Omit `--lazy-sbt-start` to start sbt when Kometa launches.

MCP apps may not use your shell `PATH`. If `kometa` isn't found, set `command` to its absolute path. The `PATH` Kometa runs with must contain `sbt` and `git`.

The workspace must be a Git repository.

## Build from source

Use JDK 25:

```sh
sbt server/stage
```

Point `command` in the MCP config at the staged script, `server/target/universal/stage/bin/kometa` (with sbt 2, under `target/out/jvm/scala-3.10.1/kometa-server/universal/stage/bin`).

To build the native binary, run sbt on a GraalVM JDK 25:

```sh
sbt server/GraalVMNativeImage/packageBin
```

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
