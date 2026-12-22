# Kometa

An MCP server for Scala projects. Currently supports **Scala 3 and sbt only**.

- **Multiple workspaces:** Search and work across repositories and Git worktrees through one MCP connection.
- **Direct sbt:** Build and test through each workspace’s sbt server, without Bloop, a BSP session, or an integration plugin.
- **Focused tools:** Find symbols, inspect a member, or retrieve a definition’s source instead of the whole file.
- **Source and types:** Indexes workspace and dependency sources and reads TASTy for compiled type information.
- **Scala Native:** The primary target, currently blocked by a Kyo issue. Kometa runs on the JVM for now.
