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
db = sqlite3.connect(root / "state" / "sessions.sqlite3")
with sqlite3.connect(source_path.as_uri() + "?mode=ro", uri=True) as source:
    source.backup(db)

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


def clone(entry):
    source, dest = entry
    try:
        pathlib.Path(source).stat()
    except FileNotFoundError:
        return None
    try:
        git("clone", "--quiet", "--local", "--no-hardlinks", "--", source, str(dest))
    except subprocess.CalledProcessError:
        # Registrations can outlive temporary workspaces, including during a backup.
        try:
            pathlib.Path(source).stat()
        except FileNotFoundError:
            return None
        raise
    git("-C", str(dest), "remote", "set-url", "origin",
        "https://github.com/stress-fixture/" + pathlib.Path(source).name)
    return entry


with concurrent.futures.ThreadPoolExecutor(max_workers=3) as pool:
    copied = dict(entry for entry in pool.map(clone, repos.items()) if entry is not None)
if not copied:
    raise SystemExit("No registered project checkouts are available for load")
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
for identity, repo, data in projects:
    project = relocate_fields(json.loads(data))
    project["defaults"] = {}
    if project.get("folder"):
        pathlib.Path(project["folder"]).mkdir(parents=True, exist_ok=True)
    db.execute("UPDATE session_projects SET repo=?, data=? WHERE id=?",
               (str(repos[repo]), json.dumps(project), identity))
restored = {}
for identity, project_id, data in list(db.execute("SELECT id, project_id, data FROM session_project_tasks")):
    source_worktree = json.loads(data).get("worktree")
    task = relocate_fields(json.loads(data))
    task["defaults"] = {}
    if (project_id in copied_by_id and source_worktree and pathlib.Path(source_worktree, ".git").exists()
            and not task.get("archived") and restored.get(project_id, 0) < 2):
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
print("unavailable_projects", len(repos) - len(copied))
(root / "projects.json").write_text(json.dumps([str(path) for path in copied.values()]))
