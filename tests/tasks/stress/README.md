# Stress-test the task workflow

## Release suite

Run `tests/tasks/run-tests.sh`
from the Doom config worktree. The command tests the installer with a local HTTP server and fake service
managers, byte-compiles the module, and runs the complete ERT suite in two batch workers, each against its own private
loopback daemon. It uses disposable Git repositories and mock ACP, reviewer,
and forge processes. On macOS it uses the developer-tool Git binary directly.
The full run requires a daemon with the session-role and canvas settlement
contracts. The runner bounds compilation and ERT separately. Run individual batches
with `--suite workflow` or `--suite review`. Set `SELECTOR` to narrow the
ERT selection. Both runners default to `~/.local/bin/scindo-sessions`.
Set `SCINDO_SESSIONS_BIN` to select a different build.

The fault peer is `peer.py`. Send a prompt beginning with `fault:` to select a
scripted turn. Startup cases use the `fault-slow` and `fault-selection` harnesses.
The fixture never invokes an agent binary.

| Scenario | Regression passes when |
| --- | --- |
| `ignore-eof` | The turn completes and Stop closes stdin and reaps the peer even though the peer stays alive after EOF. |
| `grandchild` | Stop reaps the child holding stdout after its parent has exited. |
| `crash` | The turn fails once and the journal retains the partial response. |
| `hang` | The dashboard API responds during a silent turn. Cancellation stops the turn and reaps the peer. |
| `malformed` | The turn fails with an invalid JSON diagnostic. |
| `out-of-order` | A response with a stale request ID and a notification for another session leave the real response intact. |
| `large-output` | All 32 chunks and the final response arrive in order. |
| `large-tool-call` | The journal retains the 512 KiB tool input with its tool call ID. |
| `oversized-output` and `oversized-tool-call` | Each frame above 4 MiB fails with a size diagnostic and stays out of the journal. |
| `permission-exit` | Stop clears the dead peer's permission and withdraws its canvas question. The open canvas removes the answer control. |
| Unlisted selection | The unlisted model and mode survive as session metadata, and a turn still completes. |
| Slow startup | A dashboard request completes within two seconds during startup and the session subsequently completes a turn. |

## Separate load and soak

On macOS, run `tests/tasks/stress/run --duration 7200`.
The duration is in seconds and starts after the load phase. `--updates 8`
reduces the load for a smoke run. The default sends 100 output and canvas
updates per session across five mock sessions per copied project. A read-only
SQLite online backup and disposable repository clones supply the dashboard
data. One headless Emacs reuses Doom's installed package build. Add
`--clean-build` to rebuild from private copies of Doom and the straight
package sources. `STRESS_SOURCE_DB` and `STRESS_DOOM_CORE` override the input locations.

For unattended runs, start the runner in the background and wait for it once.

```sh
tests/tasks/stress/run --duration 7200 >emacs-soak.log 2>&1 &
soak_pid=$!
wait "$soak_pid"
```

The runner prints its evidence directory and one final summary. Resource
samples include Emacs PID, memory, timers, buffers, SSE streams, and GC.
The runner cleans up its own daemon and Emacs when it exits.

For the terminal check, run
`python3 tests/tasks/stress/terminal.py ROOT "$PWD" /Applications/Emacs.app/Contents/MacOS/Emacs "$(command -v emacsclient)"`
while the private run is active.
