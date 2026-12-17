#!/usr/bin/env bash
# Run Emacs against a disposable Scindo daemon and the local ACP and forge fixtures.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
emacs=$(command -v "${EMACS:-emacs}")
scindo=${SCINDO_SESSIONS_BIN:-$HOME/.local/bin/scindo-sessions}
fixtures=$here/fixtures
[[ -x $scindo ]] || { echo "Install scindo-sessions or set SCINDO_SESSIONS_BIN" >&2; exit 1; }
timeout=$(command -v timeout || command -v gtimeout)
if [[ ${1:-} != --private ]]; then
  EMACS="$emacs" python3 "$here/test-installer.py"
fi
root=$(mktemp -d)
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
  rm -rf "$root"
}
trap cleanup EXIT
trap 'exit 130' INT TERM

umask 077
mkdir "$root/bin" "$root/home" "$root/workspaces"
for command in git curl python3 env bash sh cat mkdir rmdir rm sleep ls chmod dirname basename id sed grep true false printf mktemp echo; do
  ln -s "$(type -P "$command")" "$root/bin/$command"
done
install -m 700 "$fixtures/forge.py" "$root/bin/gh"
export PATH="$root/bin"
if command -v hydra-acp || command -v bndos-task; then
  echo "Legacy executables must be absent from the test PATH" >&2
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
export SCINDO_SESSIONS_DIR="$root/state" SCINDO_SESSIONS_BIN="$scindo"
export BNDOS_TEST_FORGE_APPROVAL="$root/approval"
printf '%s\n' 'fixture-only-approval-credential-0123456789' > "$BNDOS_TEST_FORGE_APPROVAL"
printf '%s' '{}' > "$SCINDO_TEST_FORGE"
python3 - "$fixtures/peer.py" "$scindo" > "$root/harnesses.json" <<'PY'
import json
import sys
peer = sys.argv[1]
json.dump({
    "stub": {"protocol": "acp", "program": "python3", "args": [peer, "acp"],
             "allowed_mcp": {"docs": {"transport": "http", "url": "https://fixture.example/mcp"}}},
    "canvas": {"protocol": "acp", "program": "python3", "args": [peer, "acp", sys.argv[2]]},
    "reviewer": {"protocol": "codex", "program": "python3", "args": [peer, "codex"]},
}, sys.stdout)
PY
HOME="$root/home" "$scindo" daemon --listen 127.0.0.1:0 --workspace-root "$root/workspaces" \
  --harnesses "$root/harnesses.json" --default-harness stub \
  --forge-approval-file "$BNDOS_TEST_FORGE_APPROVAL" </dev/null >"$root/daemon.log" 2>&1 &
daemon=$!
for _ in {1..100}; do
  address=$(sed -n 's/.*address=\(127\.0\.0\.1:[0-9]*\).*/\1/p' "$root/daemon.log")
  if [[ -n $address && -s $SCINDO_SESSIONS_DIR/token ]]; then break; fi
  if ! kill -0 "$daemon" 2>/dev/null; then cat "$root/daemon.log" >&2; exit 1; fi
  sleep 0.1
done
[[ -n $address && -s $SCINDO_SESSIONS_DIR/token ]] || { cat "$root/daemon.log" >&2; exit 1; }
export SCINDO_SESSIONS_URL="http://$address"

if [[ ${1:-} == --private ]]; then
  shift
  "$timeout" "${BNDOS_TEST_PRIVATE_TIMEOUT:-90}" "$@" "$emacs"
else
  EMACS="$emacs" "$timeout" 180 "$here/compile.sh"
  "$timeout" 360 "$emacs" -Q --batch -l "$here/load-path.el" -L "$here" \
    -l bndos-scindo-tests -l bndos-task-canvas-tests \
    --eval '(ert-run-tests-batch-and-exit (or (getenv "SELECTOR") t))'
  "$timeout" 120 "$emacs" -Q --batch -l "$here/load-path.el" -L "$here" \
    -l bndos-dashboard-actions-tests \
    --eval '(ert-run-tests-batch-and-exit (or (getenv "SELECTOR") "^bndos-dashboard-actions-"))'
  "$timeout" 180 "$emacs" -Q --batch -l "$here/load-path.el" -L "$here" \
    -l bndos-dashboard-roles-tests \
    --eval '(ert-run-tests-batch-and-exit (or (getenv "SELECTOR") "^bndos-dashboard-roles-"))'
  "$timeout" 720 "$emacs" -Q --batch -l "$here/load-path.el" -L "$here" \
    -l bndos-core-tests -l bndos-review-tests -l bndos-diff-review-tests -l bndos-changes-tests \
    -l bndos-outbox-tests -l bndos-skill-tests -l bndos-dashboard-view-tests \
    --eval '(ert-run-tests-batch-and-exit (or (getenv "SELECTOR") t))'
fi
