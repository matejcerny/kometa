# Install Kometa

Kometa is an MCP server for Scala 3 and Scala 2.13 projects built with sbt. Install it, then register it with the MCP client you run in.

## 1. Check prerequisites

Stop and tell the user if any check fails.

- `uname -sm` prints `Darwin arm64`, `Linux x86_64` or `Linux aarch64`.
- On Linux, `ldd --version` reports glibc 2.34 or newer.
- `sbt` and `git` are on `PATH`.

Don't add sbt plugins or change the build. Kometa needs neither.

## 2. Install the binary

If `cs` (Coursier) is on `PATH`:

```sh
cs install --contrib kometa
```

If `kometa` is still not on `PATH`, it is in `~/Library/Application Support/Coursier/bin` on macOS or `~/.local/share/coursier/bin` on Linux.

Without Coursier, download the release asset for the platform:

| `uname -sm` | Asset |
|-------------|-------|
| `Darwin arm64` | `kometa-aarch64-apple-darwin.gz` |
| `Linux x86_64` | `kometa-x86_64-pc-linux.gz` |
| `Linux aarch64` | `kometa-aarch64-pc-linux.gz` |

```sh
mkdir -p ~/.local/bin
curl -fsSL https://github.com/matejcerny/kometa/releases/latest/download/<asset> | gunzip > ~/.local/bin/kometa
chmod +x ~/.local/bin/kometa
```

## 3. Register the MCP server

Add a local stdio server named `kometa` to your client's MCP config, in the client's own format. In the common JSON format:

```json
{
  "mcpServers": {
    "kometa": {
      "command": "/absolute/path/to/kometa",
      "args": ["--workspace", "/absolute/path/to/project", "--lazy-sbt-start"]
    }
  }
}
```

- Set `command` to the binary's absolute path. MCP clients may not use the shell `PATH`.
- Use the current folder as the workspace if it's an sbt project; otherwise ask the user which project to use.
- Repeat `--workspace` for each repo or Git worktree. Workspace folder names must differ.
- `--lazy-sbt-start` starts sbt when a tool first needs it. Omit it to start sbt when Kometa launches.
- If the client starts servers without the shell `PATH`, add the folders of `sbt` and `git` to the server's `PATH`.

## 4. Finish

Tell the user to restart the client or reload its MCP servers, then check that the `kometa` tools are listed.
