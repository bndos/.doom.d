# Stress-test the task workflow

On macOS, run `tests/tasks/stress/run` from the Doom config worktree. It takes a read-only SQLite online backup, clones the registered projects, and opens six Doom dashboard buffers, frames, and workspaces. It drives 30 independent ACP stubs and records command-loop latency during their output and canvas updates. The two-hour soak samples the private Emacs PID, RSS, CPU time, buffers, timers, SSE processes, and GC. The harness prints the evidence directory and cleans up its daemon, GUI, and scratch state.

The harness needs the installed Emacs app, Doom core and straight clones, Python 3.9+, Git, GNU timeout, and a Scindo binary with the current dashboard and session-role routes. Set `SCINDO_SESSIONS_BIN` to a main build when the installed daemon predates those routes. `STRESS_SOURCE_DB`, `STRESS_DOOM_CORE`, and `SCINDO_SESSIONS_FIXTURES` override the input locations. `STRESS_SECONDS=120` shortens the measured soak. A clean straight build runs once per invocation, using private copies of the cached package sources.

While the private GUI is open, use the normal dashboard keys to exercise session and stack operations. The `stress` harness recognizes `stress-daily`, which requests permission to edit an existing `test.txt`, publishes progress, and asks for confirmation on its canvas. Use it in a disposable project with that file. It echoes other prompts. The runner's `reviewer` harness provides deterministic review findings. Real ACP harnesses use the private home and require credentials there.

For the terminal check, run `python3 tests/tasks/stress/terminal.py ROOT "$PWD" /Applications/Emacs.app/Contents/MacOS/Emacs "$(command -v emacsclient)"` while the private run is active. The probe opens a separate PTY and reports the mode, dashboard size, and cursor position after normal command and navigation keys.

Compare the scheduled, enqueued, and handled timestamps in `latency.jsonl`. Scheduled-to-handled includes time spent waiting for the Emacs command loop. Enqueued-to-handled starts when the key enters that loop. Each sample identifies dashboard or typing input.
