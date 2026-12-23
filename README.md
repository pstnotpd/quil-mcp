# quil-mcp

A [Model Context Protocol](https://modelcontextprotocol.io) (MCP) server, written in
Common Lisp, that gives LLM agents access to Rigetti's
[quilc](https://github.com/quil-lang/quilc) compiler and
[QVM](https://github.com/quil-lang/qvm) simulator.

An agent can write a quantum circuit in [Quil](https://quil-lang.github.io/),
check it on a noiseless simulator, and see what it costs on hardware, all locally
and without network access. With an account it can also run the circuit on
[IBM Quantum](https://quantum.cloud.ibm.com/) or QuTech's
[Quantum Inspire](https://www.quantum-inspire.com/): see
[Connect to IBM Quantum](#connect-to-ibm-quantum) and
[Connect to Quantum Inspire](#connect-to-quantum-inspire).

## Tools

| Tool | What it does |
|---|---|
| `simulate_quil` | Runs a Quil program on the QVM state-vector simulator, starting from \|0…0⟩, and returns every basis state with its probability and amplitude. Up to 24 qubits. |
| `compile_quil` | Compiles a Quil program with quilc for an N-qubit linear-chain chip (native gates RX(±π/2), RZ(θ), CZ), and returns the compiled program with single- and two-qubit gate counts. Up to 64 qubits. |
| `run_circuit` | Samples a circuit on a chosen target and returns shot counts; for remote targets only a preview |
| `submit_circuit` | Sends a job to IBM Quantum or Quantum Inspire and returns its id. Needs your approval on every call |
| `list_backends` | Lists a provider's backends with their status; for IBM also the queue and remaining quota |
| `get_job` | Status and result of a submitted job; without an id, the jobs sent from this computer |
| `cancel_job` | Cancels a job |
| `start_training` | Trains a layer of two-qubit gates on the Mac GPU in the background and returns a run id. See [Training quantum layers](#training-quantum-layers) |
| `get_training` | State, loss and QVM check of a run; without an id, all runs |
| `stop_training` | Ends a run early and keeps the layer |
| `verify_layer` | Compares every gate of a trained layer with QVM again |
| `export_gate` | One trained gate as a Quil program, for the tools above |

`simulate_quil` and `compile_quil` take `quil` (the program text) and `n_qubits`. Example:

```
simulate_quil  quil: "H 0\nCNOT 0 1"  n_qubits: 2
→ |00>  p=0.500000  amplitude=0.707107+0.000000i
  |11>  p=0.500000  amplitude=0.707107+0.000000i
```

Errors in a program (an unknown gate, too many qubits) come back as tool errors
the model can read and fix. Each call has a 60-second time limit (85 for `run_circuit`, `submit_circuit`,
`start_training`, `verify_layer` and `export_gate`).

## Run targets

`run_circuit` takes `quil`, `target` and optionally `backend` and `shots`:

| Target | Where it runs | Account |
|---|---|---|
| `qvm` | Ideal simulation on this computer | none |
| `qvm-noisy` | Simulation on this computer with the gate and readout error rates of an IBM backend. Decay of idle qubits is not modelled, so hardware usually does worse. Up to 12 qubits | IBM (reads calibration data, uses no quota) |
| `ibm` | IBM Quantum hardware (Heron processors). Default: the backend with the shortest queue | IBM |
| `quantum-inspire` | QuTech's QX emulator (default) and Tuna chips | Quantum Inspire (previews need none) |

**`run_circuit` never submits anything.** For a remote target its result is a
preview: the compiled circuit, gate counts and, for IBM, the estimated chance
of an error-free shot. `submit_circuit` sends the job, after
[your approval](#approving-jobs). For IBM, `max_seconds` (default 30) limits the QPU time.

quilc maps the circuit to the chip's connections, and on IBM prefers qubits with
low error rates. Quantum Inspire publishes no error rates in its API, but a
backend's status message may name qubits with problems. To choose the qubits yourself, start the program with `PRAGMA INITIAL_REWIRING "NAIVE"`, which
keeps the qubit numbers you write if the connections allow it.

Programs may contain gates and measurements at the end (`MEASURE q ro[i]`). Without
measurements, all used qubits are measured. Control flow, `RESET` and parameters
from memory are not supported.

### Example

Ask the agent, for example: *"Preview a 3-qubit GHZ state on ibm_fez with 200 shots."*
After you approve, it submits the job and gets a job id; later you ask for the result.
The calls behind that:

```
run_circuit  quil: "H 0\nCNOT 0 1\nCNOT 1 2"  target: ibm  backend: ibm_fez  shots: 200
→ PREVIEW: nothing was submitted. ...

submit_circuit  (the same arguments; your client asks you first)
→ Submitted to ibm_fez, 200 shots. Job id: ibm:...

get_job  job_id: "ibm:..."
→ 200 shots. Bits from left to right: ro[2] ro[1] ro[0]
  000      98   49.0%
  111      91   45.5%
  011       5    2.5%
  ...
```

Bit 0 is always the rightmost. In this real run 5.5% of the shots were hardware
errors, while the preview had estimated 1.6%. Treat the estimate as a best case.

### Approving jobs

The server marks `submit_circuit` as needing a person's approval. The *client* does the
asking, so it depends on which one you use:

| Client | What happens |
|---|---|
| Claude Code | Asks before every call, in every permission mode including auto mode, and offers no "don't ask again". Where nobody can answer (`claude -p`, `dontAsk` mode) the call is refused |
| gptel with `quil-gptel.el` | Asks before every call, unless you set `gptel-confirm-tool-calls` to nil |
| Other clients | May ignore the marker; set them to confirm `submit_circuit` |

The prompt shows the provider, backend, shots and program. For Claude Code you can add
a second layer that does not depend on the server, in `~/.claude/settings.json`:

```json
{ "permissions": { "ask": ["mcp__quil__submit_circuit"] } }
```

This guards the tool, not your account: an agent that can run shell commands could
start the `quil-mcp` binary itself and send it a job.

## Training quantum layers

The training tools need [quil-ml](https://github.com/pstnotpd/quil-ml), a separate
project that uses Apple's MLX, and an Apple Silicon Mac. Follow its README, and clone
it next to this project, into `~/quicklisp/local-projects`, or anywhere else with
`QUIL_ML_DIR` set to its directory. The other tools work without it.

```
start_training  blocks: 1024  steps: 500
→ Started run 20261223-100305-23657. Use get_training to follow it.

get_training  run_id: "20261223-100305-23657"
→ Run 20261223-100305-23657: done, step 500 of 500, 0.5 s.
  1024 two-qubit gates, 6144 parameters. Data: outputs of a hidden random layer (a test of training).
  Validation loss: 1.09e-8, from 1.39e+0 at the start.
  QVM check: passed, largest difference in an amplitude 3.98e-7.

export_gate  run_id: "20261223-100305-23657"  block: 0
→ DEFGATE CAYLEY: ...
```

Training runs in its own process, so a crash there does not affect this server, and
it goes on when the server stops. Pass `data`, the absolute path of a safetensors
file, to train on your own data.

## Requirements

- [SBCL](https://www.sbcl.org/) with threads (tested with SBCL 2.6.11 on macOS, Apple Silicon)
- [Quicklisp](https://www.quicklisp.org/)
- A C compiler (Xcode Command Line Tools on macOS): CFFI compiles small C helpers while QVM loads
- `curl` for the remote targets (part of macOS)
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
`(asdf:test-system :quil-mcp)` runs the offline tests; they need no account.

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

## Connect to IBM Quantum

You need an IBM Quantum account, an *instance* and an API key. Do this once per computer.

1. Sign in at [quantum.cloud.ibm.com](https://quantum.cloud.ibm.com/). Check the
   account and region in the page header; the free Open plan uses `us-east`.
2. On the **Instances** page, create an instance if you have none, and copy its
   **CRN**. It starts with `crn:v1:bluemix:public:quantum-computing:`.
3. On the dashboard, create an **API key** and copy it at once; you may not be able
   to see it again.
4. Run this in a terminal and paste both when asked. The key is not shown while you
   paste it.

   ```bash
   ./quil-mcp.sh login ibm
   ```

   `Signed in. Backends: ...` means it worked. The values are checked with IBM first
   and saved only if they are accepted.
5. Ask your agent: *"Which IBM backends are online, and how much quota do I have
   left?"* This uses no quota.

The server exchanges the key for short-lived tokens by itself, so you only repeat
this when you replace the key or want another instance.

Instead of the login command you can set `IBM_QUANTUM_API_KEY` and
`IBM_QUANTUM_CRN`; they take precedence over the saved values. The server must see
them, and applications started from the macOS Dock usually do not read `~/.zshrc`.

Good to know:

- The Open plan gives 10 minutes of QPU time per 28 days; small jobs like the example
  above need a few seconds. `max_seconds` caps each job.
- Only processors with a CZ gate are supported (Heron, such as `ibm_fez`).
- Jobs use IBM's REST API version 2026-04-15 and its server-side `sampler` program.

## Connect to Quantum Inspire

You need a free Quantum Inspire account. There is no API key: you approve the login in
your browser. Do this once per computer.

1. If you have no account, create one at
   [quantum-inspire.com](https://www.quantum-inspire.com/).
2. Run this in a terminal:

   ```bash
   ./quil-mcp.sh login quantum-inspire
   ```

3. Open the link it prints; it is on `quantum-inspire.com`. Sign in, compare the code
   with the one in the terminal, and approve.
4. Leave the command running until it says `Signed in`. If your account has several
   member ids, it asks which one to use.
5. Ask your agent: *"Run a Bell state on Quantum Inspire's QX emulator with 100
   shots."* Listing backends and previews work without a login, so only a job tests it.

The server renews the login by itself. It can lapse after long disuse; the tools then
say so, and you run the command again. The login is separate from that of QuTech's own
`qi` command.

Good to know:

- Backends are the QX emulator (10 qubits, no noise; the default) and the Tuna chips.
  Ask for the list first: the chips can be offline or calibrating. The Ry emulator is
  not supported, because it has no CZ gate.
- The Tuna chips round rotation angles to 5 degrees. The preview warns when that
  changes your circuit.
- Their [terms](https://www.quantum-inspire.com/terms-and-conditions/) allow
  non-commercial use only, and QuTech may reuse the circuits you upload.
- Jobs have been tested on the QX emulator and on Tuna-9 (December 2026).

## Credentials

Both logins happen in a terminal so that keys and tokens never pass through the model;
do not paste them into a chat. They are stored unencrypted in `~/.quil-mcp/` (or
`$QUIL_MCP_HOME`), readable only by your user, and all clients on the computer share
them:

| File | Contents |
|---|---|
| `ibm.json` | API key and CRN |
| `quantum-inspire.json` | Access and refresh tokens |
| `jobs/` | One record per submitted job; `get_job` needs it to label the results |

To sign out, delete the file. For IBM, also delete the API key on their site if you no
longer need it. A login takes effect at once; servers need no restart.

| Message | What to do |
|---|---|
| `Not signed in to ...` | Run the login command it names |
| `IBM sign-in failed: ...` | The API key is wrong, expired or deleted. Create a new one and log in again |
| `The IBM instance CRN is not valid` or `Invalid CRN` | Copy the whole CRN from the Instances page and log in again |
| `The code has expired` | Run the Quantum Inspire login again and approve it sooner |
| `... is offline; nothing was submitted` | Choose another backend |
| The agent has no `run_circuit` tool | The client runs an older server: reconnect it (Claude Code: `/mcp`, then **quil**; gptel: `M-x quil-gptel-disconnect`, then `M-x quil-gptel-connect`) |

## Managing servers: `quil-mcp.sh`

| Command | What it does |
|---|---|
| `./quil-mcp.sh status` | Lists running servers with PID, memory, uptime and the client that started each |
| `./quil-mcp.sh start [--rebuild\|--source]` | Runs a server in the foreground on stdio; `--source` runs the source without building |
| `./quil-mcp.sh stop all\|PID…` | Stops servers (SIGTERM, then SIGKILL after 5 s) |
| `./quil-mcp.sh restart all\|PID…` | Rebuilds if the source changed, then stops those servers so their clients start the new binary |
| `./quil-mcp.sh build` | Rebuilds now |
| `./quil-mcp.sh test` | Sends a scripted session and prints the replies |
| `./quil-mcp.sh login ibm\|quantum-inspire` | Signs in to [IBM Quantum](#connect-to-ibm-quantum) or [Quantum Inspire](#connect-to-quantum-inspire) |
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
| `quil-mcp.lisp` | The server: MCP protocol handling and the local tools |
| `circuit.lisp` | Quil to a chip's native gates, OpenQASM 3 and cQASM 3.0 |
| `sampler.lisp` | The local targets `qvm` and `qvm-noisy` |
| `ibm.lisp`, `quantum-inspire.lisp` | The two providers |
| `targets.lisp` | `run_circuit`, `submit_circuit` and the job tools |
| `ml.lisp` | The training tools, which run quil-ml |
| `http.lisp` | HTTPS through curl, private files |
| `tests.lisp` | Offline tests with a fake server |
| `quil-mcp.asd` | ASDF system definition |
| `build.lisp` | Builds the standalone executable |
| `quil-mcp.sh` | Build, run, stop and inspect servers; sign in to providers |
| `quil-gptel.el` | gptel integration for Emacs |

## License

Licensed under the [Apache License, Version 2.0](LICENSE), the same license as
quilc and QVM.
