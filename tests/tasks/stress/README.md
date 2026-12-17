# Stress-test the task workflow

On macOS, run `tests/tasks/stress/run` from the Doom config worktree. It takes a read-only SQLite online backup, clones the registered projects, and opens their dashboard buffers in one headless Emacs process using the clean Doom package build. It drives 30 independent ACP stubs and verifies delivery of their output and canvas updates. The two-hour soak samples the Emacs PID, RSS, CPU time, buffers, timers, SSE processes, and GC. The harness prints the evidence directory and stops its daemons when the run ends.

The harness needs the installed Emacs app, Doom core and straight clones, Python 3.9+, Git, GNU timeout, and a Scindo binary with the current dashboard and session-role routes. Set `SCINDO_SESSIONS_BIN` to a main build when the installed daemon predates those routes. `STRESS_SOURCE_DB`, `STRESS_DOOM_CORE`, and `SCINDO_SESSIONS_FIXTURES` override the input locations. `STRESS_SECONDS=120` shortens the measured soak. A clean straight build runs once per invocation, using private copies of the cached package sources.

The `stress` harness recognizes `stress-daily`, which requests permission to edit an existing `test.txt`, publishes progress, and asks for confirmation on its canvas. Use it in a disposable project with that file. It echoes other prompts. The runner's `reviewer` harness provides deterministic review findings. Real ACP harnesses use the private home and require credentials there. Close any private GUI frame immediately after a screenshot.

For the terminal check, run `python3 tests/tasks/stress/terminal.py ROOT "$PWD" /Applications/Emacs.app/Contents/MacOS/Emacs "$(command -v emacsclient)"` while the private run is active. The probe opens a separate PTY and reports the mode, dashboard size, and cursor position after normal command and navigation keys.

For a separately recorded GUI key probe, `python3 tests/tasks/stress/latency.py latency.jsonl` summarizes scheduler-to-command and queued-key-to-command latency.
