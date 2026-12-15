# quil-mcp

A [Model Context Protocol](https://modelcontextprotocol.io) (MCP) server, written in
Common Lisp, that gives LLM agents access to Rigetti's
[quilc](https://github.com/quil-lang/quilc) compiler and
[QVM](https://github.com/quil-lang/qvm) simulator.

An agent can write a quantum circuit in [Quil](https://quil-lang.github.io/),
check it on a noiseless simulator, and see what it costs on hardware, all locally
and without network access.

## Tools

| Tool | What it does |
|---|---|
| `simulate_quil` | Runs a Quil program on the QVM state-vector simulator, starting from \|0…0⟩, and returns every basis state with its probability and amplitude. Up to 24 qubits. |
| `compile_quil` | Compiles a Quil program with quilc for an N-qubit linear-chain chip (native gates RX(±π/2), RZ(θ), CZ), and returns the compiled program with single- and two-qubit gate counts. Up to 64 qubits. |

Both take `quil` (the program text) and `n_qubits`. Example:

```
simulate_quil  quil: "H 0\nCNOT 0 1"  n_qubits: 2
→ |00>  p=0.500000  amplitude=0.707107+0.000000i
  |11>  p=0.500000  amplitude=0.707107+0.000000i
```

Errors in a program (an unknown gate, too many qubits) come back as tool errors
the model can read and fix. Each call has a 60-second time limit.

## Requirements

- [SBCL](https://www.sbcl.org/) with threads (tested with SBCL 2.6.11 on macOS, Apple Silicon)
- [Quicklisp](https://www.quicklisp.org/)
- A C compiler (Xcode Command Line Tools on macOS): CFFI compiles small C helpers while QVM loads
- Recommended: OpenBLAS/LAPACK (`brew install openblas`). MAGICL uses it for the
  linear algebra quilc needs to compile arbitrary gates.
- Current sources of quilc, QVM and MAGICL in `~/quicklisp/local-projects`
  (tested with quilc `aee5115`, QVM `dca3f60`, MAGICL `e30e076`):

  ```bash
  cd ~/quicklisp/local-projects
  git clone https://github.com/quil-lang/quilc.git
  git clone https://github.com/quil-lang/qvm.git
  git clone https://github.com/quil-lang/magicl.git
  ```

Quicklisp fetches the remaining dependencies, including
[jzon](https://github.com/Zulu-Inuoe/jzon) for JSON.

## Build

```bash
git clone <this repository> ~/quicklisp/local-projects/quil-mcp
cd ~/quicklisp/local-projects/quil-mcp
./quil-mcp.sh build
./quil-mcp.sh test
```

`build` produces a standalone executable `quil-mcp` (about 70 MB: SBCL plus quilc,
QVM and the server). `test` sends a short scripted MCP session and prints the
replies. The checkout does not have to live in `local-projects`; `build.lisp`
registers its own directory with ASDF.

To load the server into a running Lisp instead: `(ql:quickload :quil-mcp)`.

## Connect a client

The server speaks MCP over stdio: one JSON-RPC message per line, with logs on stderr.

**Claude Code**

```bash
claude mcp add --scope user quil -- /absolute/path/to/quil-mcp
claude mcp get quil
```

**Other MCP clients** (Claude Desktop, Cursor, …) use the usual configuration:

```json
{
  "mcpServers": {
    "quil": { "command": "/absolute/path/to/quil-mcp" }
  }
}
```

**Emacs / gptel**: `quil-gptel.el` is a small MCP client with no dependencies
beyond [gptel](https://github.com/karthink/gptel). It registers the server's tools
as asynchronous gptel tools (category `quil`) and restarts the server on the next
call if it exits.

```elisp
(with-eval-after-load 'gptel
  (load "/path/to/quil-mcp/quil-gptel.el"))
```

Then `M-x quil-gptel-connect`; `M-x quil-gptel-disconnect` and
`M-x quil-gptel-show-log` do what their names say. You can also register the
binary in `mcp-hub-servers` and use gptel's `gptel-mcp-connect` instead, but not
both: the tool names would clash.

## Managing servers: `quil-mcp.sh`

| Command | What it does |
|---|---|
| `./quil-mcp.sh status` | Lists running servers with PID, memory, uptime and the client that started each |
| `./quil-mcp.sh start [--rebuild\|--source]` | Runs a server in the foreground on stdio; `--source` runs `quil-mcp.lisp` without building |
| `./quil-mcp.sh stop all\|PID…` | Stops servers (SIGTERM, then SIGKILL after 5 s) |
| `./quil-mcp.sh restart all\|PID…` | Rebuilds if the source changed, then stops those servers so their clients start the new binary |
| `./quil-mcp.sh build` | Rebuilds now |
| `./quil-mcp.sh test` | Sends a scripted session and prints the replies |
| `./quil-mcp.sh inspector` | Opens the [MCP Inspector](https://github.com/modelcontextprotocol/inspector) (needs `npx`) |

Each client runs its own server process. Stopping one disconnects that client:
gptel starts a new server on its next tool call; in Claude Code, run `/mcp` and
reconnect `quil`. Rebuilding is safe while servers run: the new binary is written to
`quil-mcp.new`, checked with a ping, and then renamed over `quil-mcp`.

## Resource use

An idle server uses about 80–130 MB of memory and no CPU. A simulation of n qubits
needs 16 × 2ⁿ bytes for the state vector: 16 MB at 20 qubits, 256 MB at the
24-qubit limit. Compiling large circuits with quilc can take seconds and is the
most expensive operation; the 60-second limit applies.

## Files

| File | Purpose |
|---|---|
| `quil-mcp.lisp` | The server: MCP protocol handling and the tools |
| `quil-mcp.asd` | ASDF system definition |
| `build.lisp` | Builds the standalone executable |
| `quil-mcp.sh` | Build, run, stop and inspect servers |
| `quil-gptel.el` | gptel integration for Emacs |

## License

No license has been chosen yet. Until one is added, the default copyright rules
apply and others may not reuse this code.
