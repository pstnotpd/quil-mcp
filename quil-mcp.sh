#!/usr/bin/env bash
# quil-mcp.sh -- start, stop and restart the quil-mcp server
#
# Usage:
#   ./quil-mcp.sh start [--rebuild|--source]
#                        Run a server in the foreground on stdio (type JSON-RPC
#                        lines, Ctrl-D quits). --rebuild builds first if the
#                        source changed; --source runs the source in SBCL.
#   ./quil-mcp.sh status    List running servers, with the client that owns each
#   ./quil-mcp.sh stop all|PID...
#                        Stop every running server, or only the given PIDs
#   ./quil-mcp.sh restart all|PID...
#                        Rebuild if the source changed, then stop those
#                        servers so their clients start the new binary
#   ./quil-mcp.sh build     Rebuild the binary now (safe while servers run)
#   ./quil-mcp.sh test      Send a short scripted session and print the replies
#   ./quil-mcp.sh login ibm|quantum-inspire
#                        Sign in to a provider (credentials go to ~/.quil-mcp)
#   ./quil-mcp.sh inspector Open the MCP Inspector web UI (needs npx)
#   ./quil-mcp.sh help      Show this help
#
# The old forms --rebuild, --source, --test, --inspector still work.
#
# MCP stdio servers belong to the client that started them (Claude Code,
# gptel). Stopping one disconnects that client: gptel's quil tools start a
# new server on the next call; in Claude Code run /mcp and reconnect "quil".
#
# Server logs go to stderr; stdout carries only JSON-RPC messages.

set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
BIN="$DIR/quil-mcp"

die() { echo "quil-mcp.sh: $*" >&2; exit 1; }
say() { echo "$*" >&2; }

# ---------- building ----------

out_of_date() {
  [[ -x "$BIN" ]] || return 0
  local file
  for file in "$DIR"/*.lisp "$DIR"/quil-mcp.asd; do
    [[ "$(basename "$file")" == tests.lisp ]] && continue
    [[ "$file" -nt "$BIN" ]] && return 0
  done
  return 1
}

# Build into quil-mcp.new and rename it over quil-mcp. The rename is atomic,
# and running servers keep the old file open, so they are not disturbed.
build() {
  local new="$DIR/quil-mcp.new"
  say "Building $BIN (about a minute) ..."
  rm -f "$new"
  (cd "$DIR" && QUIL_MCP_OUT=quil-mcp.new sbcl --non-interactive --load build.lisp \
     > "$DIR/build.log" 2>&1) || die "build failed; see $DIR/build.log"
  [[ -x "$new" ]] || die "build produced no binary; see $DIR/build.log"
  # Smoke test before replacing the working binary.
  if ! printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"ping"}' | "$new" 2>/dev/null \
       | grep -q '"result"'; then
    die "new binary does not answer ping; kept the old one ($new left for inspection)"
  fi
  mv -f "$new" "$BIN"
  say "Build done."
}

need_binary() {
  [[ -x "$BIN" ]] || die "no binary at $BIN; run ./quil-mcp.sh build first"
  if out_of_date; then
    say "Warning: the source is newer than the binary; use 'start --rebuild' or 'build'."
  fi
}

# ---------- finding servers ----------

# PIDs of running servers: the built binary, or SBCL running from source.
server_pids() {
  {
    # comm is the path the server was started with (absolute or relative),
    # so match on the file name.
    ps -axo pid=,comm= | awk '{ pid = $1; sub(/^ *[0-9]+ /, ""); n = split($0, p, "/"); if (p[n] == "quil-mcp") print pid }'
    ps -axo pid=,command= | awk '/sbcl/ && /quil-mcp:main/ && !/awk/ { print $1 }'
  } | grep -vx "$$" | sort -un || true
}

client_of() {
  local ppid comm
  ppid=$(ps -o ppid= -p "$1" 2>/dev/null | tr -d ' ') || true
  [[ -n "$ppid" ]] || { echo "?"; return; }
  comm=$(basename "$(ps -o comm= -p "$ppid" 2>/dev/null || echo '?')")
  case "$comm" in
    claude*) echo "Claude Code (pid $ppid)" ;;
    [Ee]macs*) echo "Emacs (pid $ppid)" ;;
    bash|zsh|sh|quil-mcp.sh) echo "shell (pid $ppid)" ;;
    *) echo "$comm (pid $ppid)" ;;
  esac
}

status() {
  local pids
  pids=$(server_pids)
  if [[ -z "$pids" ]]; then
    echo "No quil-mcp servers running."
    return
  fi
  printf '%-7s %-9s %-11s %-6s %s\n' PID MEMORY UPTIME MODE CLIENT
  for pid in $pids; do
    local rss etime mode
    read -r rss etime < <(ps -o rss=,etime= -p "$pid" 2>/dev/null) || continue
    if [[ "$(basename "$(ps -o comm= -p "$pid")")" == quil-mcp ]]; then mode=binary; else mode=source; fi
    printf '%-7s %-9s %-11s %-6s %s\n' "$pid" "$((rss / 1024)) MB" "$etime" "$mode" "$(client_of "$pid")"
  done
}

# Resolve the PIDs to act on: "all", or the given PIDs (checked).
# There is deliberately no default: stopping a server disconnects its client.
targets() {
  local all
  all=$(server_pids)
  [[ $# -gt 0 ]] || die "say which servers: 'all' or one or more PIDs (see: ./quil-mcp.sh status)"
  if [[ $# -eq 1 && "$1" == all ]]; then
    echo "$all"
    return
  fi
  for pid in "$@"; do
    [[ "$pid" =~ ^[0-9]+$ ]] || die "not a PID: $pid"
    grep -qx "$pid" <<< "$all" || die "PID $pid is not a running quil-mcp server (see: ./quil-mcp.sh status)"
    echo "$pid"
  done
}

stop() {
  local pids
  pids=$(targets "$@")
  if [[ -z "$pids" ]]; then
    say "No quil-mcp servers running."
    return
  fi
  for pid in $pids; do
    say "Stopping $pid, used by $(client_of "$pid")"
    kill -TERM "$pid" 2>/dev/null || true
  done
  # Give them 5 seconds to exit cleanly, then force it.
  for _ in $(seq 50); do
    local alive=""
    for pid in $pids; do kill -0 "$pid" 2>/dev/null && alive+="$pid "; done
    [[ -z "$alive" ]] && break
    sleep 0.1
  done
  for pid in $pids; do
    if kill -0 "$pid" 2>/dev/null; then
      say "  $pid did not exit; sending SIGKILL"
      kill -KILL "$pid" 2>/dev/null || true
    fi
  done
  say "Stopped: $(echo $pids)"
  say "Clients reconnect as follows: gptel starts a new server on the next quil tool call;"
  say "in Claude Code run /mcp and reconnect \"quil\" (or start a new session)."
}

restart() {
  targets "$@" > /dev/null              # check the PIDs before a long build
  if out_of_date; then build; else say "Binary is up to date."; fi
  stop "$@"
}

run_test() {
  need_binary
  "$BIN" <<'EOF'
{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"quil-mcp.sh","version":"0"}}}
{"jsonrpc":"2.0","method":"notifications/initialized"}
{"jsonrpc":"2.0","id":2,"method":"tools/list"}
{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"simulate_quil","arguments":{"quil":"H 0\nCNOT 0 1","n_qubits":2}}}
{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"compile_quil","arguments":{"quil":"CNOT 0 2","n_qubits":3}}}
EOF
}

start_foreground() {
  case "${1:-}" in
    "")
      need_binary ;;
    --rebuild)
      if out_of_date; then build; else say "Binary is up to date."; fi ;;
    --source)
      say "Loading quil-mcp from source (this takes a few seconds)..."
      # Loading runs C compilers (CFFI's groveller) whose output goes straight
      # to fd 1. So: keep the real stdout as fd 3 for JSON-RPC
      # (QUIL_MCP_RPC_FD=3) and point fd 1 at stderr for everything else.
      export QUIL_MCP_RPC_FD=3
      exec 3>&1 1>&2
      exec sbcl --noinform --non-interactive \
        --eval '(let ((*standard-output* *error-output*))
                  (unless (find-package :ql)
                    (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
                  (require :asdf)
                  (set (intern "*CENTRAL-REGISTRY*" :asdf)
                       (cons (pathname "'"$DIR"'/") (symbol-value (intern "*CENTRAL-REGISTRY*" :asdf))))
                  (funcall (intern "QUICKLOAD" :ql) :quil-mcp :silent t))' \
        --eval '(quil-mcp:main)' ;;
    *)
      die "unknown start option: $1 (use --rebuild or --source)" ;;
  esac
  say "quil-mcp on stdio. Paste one JSON-RPC message per line; Ctrl-D quits."
  exec "$BIN"
}

cmd="${1:-help}"
[[ $# -gt 0 ]] && shift
case "$cmd" in
  start)            start_foreground "$@" ;;
  --rebuild)        start_foreground --rebuild ;;
  --source)         start_foreground --source ;;
  status)           status ;;
  stop)             stop "$@" ;;
  restart)          restart "$@" ;;
  build)            build ;;
  test|--test)      run_test ;;
  login)
    need_binary
    [[ $# -eq 1 ]] || die "say which provider: ibm or quantum-inspire"
    exec "$BIN" login "$1" ;;
  inspector|--inspector)
    need_binary
    command -v npx > /dev/null || die "npx not found; install Node.js (brew install node)"
    exec npx -y @modelcontextprotocol/inspector "$BIN" ;;
  help|-h|--help)   sed -n '2,27p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//' ;;
  *)                die "unknown command: $cmd (try: ./quil-mcp.sh help)" ;;
esac
