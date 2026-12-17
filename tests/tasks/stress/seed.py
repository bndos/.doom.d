"""Relocate an online backup into disposable checkouts before starting Scindo."""

import concurrent.futures
import json
import os
import pathlib
import sqlite3
import subprocess
import sys

root = pathlib.Path(sys.argv[1]).resolve()
source_path = pathlib.Path(sys.argv[2]).resolve()
(owner_home,) = sys.argv[3:]
destination = root / "state" / "sessions.sqlite3"
if (destination.resolve() == source_path
        or (destination.exists() and destination.samefile(source_path))):
    raise SystemExit("Seed destination must be separate from the source registry")
db = sqlite3.connect(destination)
with sqlite3.connect(source_path.as_uri() + "?mode=ro", uri=True) as source:
    source.backup(db)
db.execute("PRAGMA foreign_keys = ON")

projects = list(db.execute("SELECT id, repo, data FROM session_projects"))
repos = {
    repo: root / "repos" / (pathlib.Path(repo).name + "-" + identity[:6])
    for identity, repo, _ in projects
}
git_env = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               GIT_OPTIONAL_LOCKS="0", GIT_TERMINAL_PROMPT="0")


def git(*args):
    subprocess.run(["git", "-c", "core.hooksPath=/dev/null", *args], env=git_env,
                   stdin=subprocess.DEVNULL, check=True, timeout=180)


def exists(path):
    try:
        path.stat()
    except (FileNotFoundError, NotADirectoryError):
        return False
    return True


def clone(entry):
    source, dest = entry
    checkout = pathlib.Path(source)
    if not exists(checkout):
        return None
    try:
        git("clone", "--quiet", "--local", "--no-hardlinks", "--", source, str(dest))
    except subprocess.CalledProcessError:
        # Registrations can outlive temporary workspaces, including during a backup.
        if not exists(checkout):
            return None
        raise
    git("-C", str(dest), "remote", "set-url", "origin",
        "https://github.com/stress-fixture/" + pathlib.Path(source).name)
    return entry


with concurrent.futures.ThreadPoolExecutor(max_workers=3) as pool:
    copied = dict(entry for entry in pool.map(clone, repos.items()) if entry is not None)
copied_by_id = {identity: copied[repo] for identity, repo, _ in projects if repo in copied}


def relocate(path):
    if not isinstance(path, str) or not path.startswith("/"):
        return path
    for source, dest in repos.items():
        if path == source or path.startswith(source + "/"):
            return str(dest) + path[len(source):]
    # Historical worktrees retain distinct paths and appear as missing unless
    # explicitly recreated. Their original checkouts are outside daemon scope.
    return str(root / "worktrees" / path.removeprefix(owner_home + "/").lstrip("/"))


def relocate_fields(value):
    for field in ("repo", "folder", "worktree", "cwd"):
        if field in value:
            value[field] = relocate(value[field])
    if isinstance(value.get("legacy"), dict):
        relocate_fields(value["legacy"])
    return value


assert db.execute("SELECT count(*) FROM agent_tasks").fetchone() == (0,), (
    "Backup contains legacy agent_tasks. Relocate their composite keys before use."
)
# Journal records stay available for inspection. Historical stack operations
# refer to the old Git journals, so they cannot safely be acted on in the copy.
db.execute("DELETE FROM session_stack_operations")
restored = {}
skipped = []
for identity, project_id, data in list(db.execute("SELECT id, project_id, data FROM session_project_tasks")):
    task = json.loads(data)
    checkout = task.get("worktree")
    if project_id not in copied_by_id or not checkout or not exists(pathlib.Path(checkout, ".git")):
        skipped.append((identity,))
        continue
    relocate_fields(task)
    task["defaults"] = {}
    if not task.get("archived") and restored.get(project_id, 0) < 2:
        repo = copied_by_id[project_id]
        branch = task["branch"]
        branch_ref = f"refs/remotes/origin/{branch}"
        probe = subprocess.run(["git", "-C", str(repo), "show-ref", "--verify", "--quiet", branch_ref],
                               env=git_env, timeout=15)
        if not probe.returncode:
            pathlib.Path(task["worktree"]).parent.mkdir(parents=True, exist_ok=True)
            git("-C", str(repo), "worktree", "add", "--quiet", "--no-track",
                "-b", branch, task["worktree"], branch_ref)
            restored[project_id] = restored.get(project_id, 0) + 1
    db.execute("UPDATE session_project_tasks SET data=? WHERE id=?", (json.dumps(task), identity))
# Review runs reference their task. Session journals remain available separately.
db.executemany("DELETE FROM session_review_runs WHERE task_id=?", skipped)
db.executemany("DELETE FROM session_project_tasks WHERE id=?", skipped)
for identity, repo, data in projects:
    if identity not in copied_by_id:
        db.execute("DELETE FROM session_projects WHERE id=?", (identity,))
        continue
    project = relocate_fields(json.loads(data))
    project["defaults"] = {}
    if project.get("folder"):
        pathlib.Path(project["folder"]).mkdir(parents=True, exist_ok=True)
    db.execute("UPDATE session_projects SET repo=?, data=? WHERE id=?",
               (str(copied[repo]), json.dumps(project), identity))
for identity, cwd, data in list(db.execute("SELECT id, cwd, snapshot FROM agent_sessions")):
    session = relocate_fields(json.loads(data))
    session.update(state="stopped", active_prompt=None, pending=None, queued_prompts=0,
                   launch={}, mcp_servers={})
    db.execute("UPDATE agent_sessions SET cwd=?, snapshot=? WHERE id=?",
               (relocate(cwd), json.dumps(session), identity))
assert db.execute("PRAGMA integrity_check").fetchone() == ("ok",)
assert not db.execute("PRAGMA foreign_key_check").fetchall()
db.commit()
for table in ("session_projects", "session_project_tasks", "agent_sessions", "agent_session_events"):
    print(table, db.execute(f"SELECT count(*) FROM {table}").fetchone()[0])
print("relocated_worktrees", sum(restored.values()))
print("unavailable_projects", len(projects) - len(copied_by_id))
print("unavailable_tasks", len(skipped))
if not copied:
    raise SystemExit("No registered project checkouts are available for load")
(root / "projects.json").write_text(json.dumps([str(path) for path in copied.values()]))
