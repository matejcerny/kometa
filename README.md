<p align="center">
  <img src="site/images/kometa-burning.webp" alt="Kometa logo" width="180">
</p>

<h1 align="center">Kometa</h1>

<p align="center">
  An MCP server for Scala projects.<br>
  <sub>Scala 3, Scala 2.13, and sbt only</sub><br>
  <a href="https://matejcerny.github.io/kometa/">Website</a>
</p>

- **Multiple workspaces:** Work across repos and Git worktrees through one MCP connection.
- **Direct sbt:** Build and test through each workspace's own sbt server. No Bloop, no BSP session, no plugin.
- **Focused tools:** Find symbols, inspect a member, get one definition's source instead of the whole file, or search dependency sources by regex.
- **Source and types:** Indexes Scala sources, plus Scala and Java sources of dependencies, and reads compiled types from TASTy and Scala 2.13 class files.
- **Native binary:** Ships as a GraalVM native binary. A Scala Native build is in the making.

## Install

Runs on macOS arm64, Linux x64 and Linux arm64. Linux needs glibc 2.34 or newer (Ubuntu 22.04+, Debian 12+, RHEL 9+, Amazon Linux 2023).

- **Let your agent do it:** Ask it to follow https://matejcerny.github.io/kometa/install.md.
- **With [Coursier](https://get-coursier.io):** `cs install --contrib kometa`
- **Or download a [release asset](https://github.com/matejcerny/kometa/releases/latest):** `kometa-aarch64-apple-darwin.gz`, `kometa-x86_64-pc-linux.gz` or `kometa-aarch64-pc-linux.gz`

```sh
curl -fsSL https://github.com/matejcerny/kometa/releases/latest/download/kometa-aarch64-apple-darwin.gz | gunzip > kometa
chmod +x kometa
```

On Linux, swap in your platform's asset.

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

- Each workspace must be a Git repository.
- Repeat `--workspace` for each repo or worktree.
- Omit `--lazy-sbt-start` to start sbt when Kometa launches.
- The `PATH` Kometa runs with must contain `sbt` and `git`.
- MCP apps may not use your shell `PATH`. If `kometa` isn't found, set `command` to its absolute path.

## Build from source

Use JDK 25:

```sh
sbt server/stage
```

Point `command` at `server/target/universal/stage/bin/kometa` (with sbt 2, `target/out/jvm/scala-3.10.1/kometa-server/universal/stage/bin/kometa`).

For the native binary, run sbt on a GraalVM JDK 25:

```sh
sbt server/GraalVMNativeImage/packageBin
```
