"""Create and drive five streaming ACP fixtures per copied project."""

import concurrent.futures
import json
import os
import pathlib
import sqlite3
import subprocess
import sys
import time

root = pathlib.Path(sys.argv[1]).resolve()
turn_updates = int(sys.argv[2]) if len(sys.argv) > 2 else 100
binary = (root / "scindo-bin").read_text().strip()
address = (root / "address").read_text().strip()
assert address.startswith("127.0.0.1:") and address != "127.0.0.1:7358"
environment = {"PATH": os.environ["PATH"], "HOME": str(root / "home"),
               "SCINDO_SESSIONS_DIR": str(root / "state"),
               "SCINDO_SESSIONS_URL": "http://" + address}


def call(*args):
    result = subprocess.run([binary, *args], env=environment,
                            capture_output=True, text=True, timeout=60, check=True)
    return json.loads(result.stdout)


def start(entry):
    project, index = entry
    path = pathlib.Path(project) / ".git" / "stress-cwds" / str(index)
    path.mkdir(parents=True, exist_ok=True)
    session = call("start", "--harness", "stress", "--cwd", str(path),
                   "--title", f"Stress stream {index}")
    return session["id"]


if "--reuse" in sys.argv[3:]:
    sessions = json.loads((root / "load-sessions.json").read_text())
else:
    projects = json.loads((root / "projects.json").read_text())
    with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
        sessions = list(pool.map(start, ((p, i) for p in projects for i in range(5))))
    (root / "load-sessions.json").write_text(json.dumps(sessions))
print(f"Using {len(sessions)} stub sessions", flush=True)


db_path = root / "state" / "sessions.sqlite3"
def read_events(after):
    with sqlite3.connect(db_path.as_uri() + "?mode=ro", uri=True, timeout=2) as db:
        if after is None:
            return dict(db.execute(
                f"SELECT id, cursor FROM agent_sessions WHERE id IN ({','.join('?' for _ in sessions)})",
                sessions,
            ))
        rows = ",".join("(?,?)" for _ in after)
        params = [value for pair in after.items() for value in pair]
        return dict(db.execute(
            f"""WITH batch(id, cursor) AS (VALUES {rows})
                SELECT json_extract(event, '$.type'), count(*)
                FROM agent_session_events JOIN batch ON batch.id = session_id
                WHERE seq > batch.cursor
                GROUP BY 1""",
            params,
        ))


before = read_events(None)


def stream(identity):
    start_time = time.monotonic()
    call("send", identity, f"stress-stream {turn_updates}")
    return round(time.monotonic() - start_time, 3)


with concurrent.futures.ThreadPoolExecutor(max_workers=12) as pool:
    elapsed = list(pool.map(stream, sessions))
expected = turn_updates * len(sessions)
deadline = time.monotonic() + max(60, turn_updates * 0.7)
while time.monotonic() < deadline:
    time.sleep(4)
    try:
        counts = read_events(before)
    except sqlite3.OperationalError as error:
        if "locked" in str(error):
            continue
        raise
    if counts.get("prompt_finished", 0) >= len(sessions):
        break
else:
    raise TimeoutError("Stub sessions did not finish inside the load deadline")
print(json.dumps({"prompts": len(elapsed), "max_submit_seconds": max(elapsed),
                  "expected_updates": expected, "events": counts}), flush=True)
assert counts.get("update") == expected and counts.get("canvas_changed") == expected
