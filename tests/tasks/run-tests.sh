#!/usr/bin/env bash
# Run the release suite against a disposable Scindo daemon and mock agents.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
emacs=$(command -v "${EMACS:-emacs}")
scindo=${SCINDO_SESSIONS_BIN:-$HOME/.local/bin/scindo-sessions}
fixtures=$here/fixtures
[[ -x $scindo ]] || { echo "Install scindo-sessions or set SCINDO_SESSIONS_BIN" >&2; exit 1; }
timeout=$(command -v timeout || command -v gtimeout)
python=$(command -v python3)
ps=$(command -v ps)

if (($# == 0)); then
  "$timeout" -k 5 20 "$python" "$here/stress/test_seed.py"
  logs=$(mktemp -d)
  workers=()
  finish_release() {
    if ((${#workers[@]})); then
      kill "${workers[@]}" 2>/dev/null || true
      wait "${workers[@]}" 2>/dev/null || true
    fi
    rm -rf "$logs"
  }
  trap finish_release EXIT
  trap 'exit 130' INT TERM
  EMACS="$emacs" "$python" "$here/test-installer.py"
  EMACS="$emacs" "$timeout" -k 5 180 "$here/compile.sh"
  if [[ -n ${SELECTOR:-} ]]; then
    groups=(selected)
  else
    groups=(workflow review)
  fi
  for group in "${groups[@]}"; do
    "$timeout" -k 10 500 "$here/run-tests.sh" --suite "$group" >"$logs/$group.log" 2>&1 &
    workers+=("$!")
  done
  result=0
  for worker in "${workers[@]}"; do
    wait "$worker" || result=$?
  done
  workers=()
  for group in "${groups[@]}"; do
    cat "$logs/$group.log"
  done
  exit "$result"
fi

root=$(mktemp -d)
root=$(cd "$root" && pwd -P)
daemon=
cleanup() {
  if [[ -n $daemon ]]; then
    kill -TERM "$daemon" 2>/dev/null || true
    for _ in {1..50}; do
      kill -0 "$daemon" 2>/dev/null || break
      sleep 0.1
    done
    kill -KILL "$daemon" 2>/dev/null || true
    wait "$daemon" 2>/dev/null || true
  fi
  # A failed process-group test must not leave its fixture running.
  "$python" "$here/stress/peer.py" --markers "$root/faults" --reap-with "$ps" || true
  rm -rf "$root"
}
trap cleanup EXIT
trap 'exit 130' INT TERM

umask 077
mkdir "$root/bin" "$root/home" "$root/workspaces" "$root/faults"
git_program=$(type -P git)
if [[ $git_program == /usr/bin/git && -x /usr/bin/xcrun ]]; then
  git_program=$(/usr/bin/xcrun --find git 2>/dev/null || printf '%s' "$git_program")
fi
ln -s "$git_program" "$root/bin/git"
for command in curl python3 env bash sh cat mkdir rmdir rm sleep ls chmod dirname basename id sed grep true false printf mktemp echo; do
  ln -s "$(type -P "$command")" "$root/bin/$command"
done
install -m 700 "$fixtures/forge.py" "$root/bin/gh"
export PATH="$root/bin"
if command -v hydra-acp || command -v bndos-task || command -v codex-acp || command -v claude-agent-acp; then
  echo "Agent binaries must be absent from the fixture PATH" >&2
  exit 1
fi
unset SCINDO_SESSIONS_TOKEN SCINDO_SESSIONS_URL SCINDO_SESSIONS_DIR SCINDO_SESSIONS_DATABASE_URL
unset SCINDO_SESSION_ID SCINDO_CANVAS_TOKEN SCINDO_CANVAS_URL SCINDO_TOKEN
unset GIT_DIR GIT_WORK_TREE GIT_COMMON_DIR GIT_INDEX_FILE
export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=Fixture GIT_AUTHOR_EMAIL=fixture@example.test
export GIT_COMMITTER_NAME=$GIT_AUTHOR_NAME GIT_COMMITTER_EMAIL=$GIT_AUTHOR_EMAIL
export SCINDO_TEST_FORGE="$root/forge.json"
export BNDOS_TEST_WORKSPACES="$root/workspaces"
export BNDOS_TEST_FAULTS="$root/faults"
export BNDOS_TEST_BUILD_ROOT="${BNDOS_TEST_BUILD_ROOT:-$HOME/.config/emacs/.local/straight}"
export SCINDO_SESSIONS_DIR="$root/state" SCINDO_SESSIONS_BIN="$scindo"
export BNDOS_TEST_FORGE_APPROVAL="$root/approval"
printf '%s\n' 'fixture-only-approval-credential-0123456789' > "$BNDOS_TEST_FORGE_APPROVAL"
printf '%s' '{}' > "$SCINDO_TEST_FORGE"
python3 - "$fixtures/peer.py" "$scindo" "$here/stress/peer.py" "$BNDOS_TEST_FAULTS" > "$root/harnesses.json" <<'PY'
import json
import sys
peer, scindo, fault_peer, markers = sys.argv[1:]
fault = [fault_peer, "--markers", markers]
json.dump({
    "stub": {"protocol": "acp", "program": "python3", "args": [peer, "acp"],
             "allowed_mcp": {"docs": {"transport": "http", "url": "https://fixture.example/mcp"}}},
    "canvas": {"protocol": "acp", "program": "python3", "args": [peer, "acp", scindo]},
    "permission": {"protocol": "acp", "program": "python3", "args": [peer, "acp", "--permission-modes"],
                   "allow_full_access": True, "full_access_mode": "agent-full-access"},
    "reviewer": {"protocol": "codex", "program": "python3", "args": [peer, "codex"]},
    "fault": {"protocol": "acp", "program": "python3", "args": fault},
    "fault-slow": {"protocol": "acp", "program": "python3", "args": [*fault, "--gate-start"]},
    "fault-selection": {"protocol": "acp", "program": "python3", "args": [*fault, "--unknown-selection"]},
}, sys.stdout)
PY
export HOME="$root/home" XDG_CONFIG_HOME="$root/home/.config" XDG_DATA_HOME="$root/home/.local/share"
"$scindo" daemon --listen 127.0.0.1:0 --workspace-root "$root/workspaces" \
  --harnesses "$root/harnesses.json" --default-harness stub \
  --forge-approval-file "$BNDOS_TEST_FORGE_APPROVAL" </dev/null >"$root/daemon.log" 2>&1 &
daemon=$!
for _ in {1..100}; do
  address=$(sed -n 's/.*address=\(127\.0\.0\.1:[0-9]*\).*/\1/p' "$root/daemon.log")
  if [[ -n $address && -s $SCINDO_SESSIONS_DIR/token ]]; then break; fi
  if ! kill -0 "$daemon" 2>/dev/null; then cat "$root/daemon.log" >&2; exit 1; fi
  sleep 0.1
done
[[ -n $address && $address != 127.0.0.1:7358 && -s $SCINDO_SESSIONS_DIR/token ]] ||
  { cat "$root/daemon.log" >&2; exit 1; }
export SCINDO_SESSIONS_URL="http://$address"

if [[ $1 == --private ]]; then
  shift
  "$timeout" -k 5 "${BNDOS_TEST_PRIVATE_TIMEOUT:-90}" "$@" "$emacs"
elif [[ $1 == --suite ]]; then
  [[ -n ${SELECTOR:-} ]] || export BNDOS_REQUIRE_CANVAS_SETTLEMENT=1
  workflow=(-l bndos-core-tests -l bndos-dashboard-roles-tests -l bndos-task-canvas-tests
            -l bndos-task-fault-tests -l bndos-skill-tests -l bndos-dashboard-view-tests)
  review=(-l bndos-diff-review-tests -l bndos-outbox-tests)
  case $2 in
    workflow) libraries=("${workflow[@]}") ;;
    review) libraries=("${review[@]}") ;;
    selected) libraries=("${workflow[@]}" "${review[@]}") ;;
    *) echo "Unknown ERT group $2" >&2; exit 2 ;;
  esac
  "$emacs" -Q --batch --eval '(setq native-comp-jit-compilation nil)' \
    -l "$here/load-path.el" -L "$here" \
    "${libraries[@]}" \
    --eval '(ert-run-tests-batch-and-exit (or (getenv "SELECTOR") t))'
else
  echo "Usage: $0 [--suite workflow|review|selected | --private COMMAND...]" >&2
  exit 2
fi
