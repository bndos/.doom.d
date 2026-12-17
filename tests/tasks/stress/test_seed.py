"""Regression for registrations whose source checkout has disappeared."""

import json
import os
import pathlib
import shutil
import sqlite3
import subprocess
import sys
import tempfile
import unittest


class SeedTests(unittest.TestCase):
    def test_deleted_project_and_checkout_are_skipped_only_in_the_copy(self):
        with tempfile.TemporaryDirectory() as directory:
            root = pathlib.Path(directory)
            existing = root / "available project"
            missing = root / "old temporary project"
            missing_checkout = root / "old worktree"
            seed = pathlib.Path(__file__).with_name("seed.py")
            copy = root / "copy"
            (copy / "state").mkdir(parents=True)
            (copy / "repos").mkdir()
            env = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")
            for repo in (existing, missing, missing_checkout):
                subprocess.run(["git", "init", "-q", str(repo)], env=env, check=True)
            source = root / "source.sqlite3"
            with sqlite3.connect(source) as db:
                db.executescript("""
                    CREATE TABLE session_projects(id TEXT PRIMARY KEY, repo TEXT, data TEXT);
                    CREATE TABLE session_project_tasks(
                        id TEXT PRIMARY KEY, project_id TEXT REFERENCES session_projects(id), data TEXT
                    );
                    CREATE TABLE session_review_runs(id TEXT, task_id TEXT REFERENCES session_project_tasks(id));
                    CREATE TABLE agent_tasks(id TEXT);
                    CREATE TABLE agent_sessions(id TEXT, cwd TEXT, snapshot TEXT);
                    CREATE TABLE agent_session_events(session_id TEXT);
                    CREATE TABLE session_stack_operations(id TEXT, project_id TEXT REFERENCES session_projects(id));
                """)
                for identity, checkout in (("present", existing), ("absent", missing)):
                    db.execute("INSERT INTO session_projects VALUES (?, ?, ?)",
                               (identity, str(checkout), json.dumps({"repo": str(checkout)})))
                for identity, project, checkout in (("kept", "present", existing),
                                                     ("lost-worktree", "present", missing_checkout),
                                                     ("lost-project", "absent", existing)):
                    task = {"worktree": str(checkout), "archived": True}
                    db.execute("INSERT INTO session_project_tasks VALUES (?, ?, ?)",
                               (identity, project, json.dumps(task)))
                    db.execute("INSERT INTO session_review_runs VALUES (?, ?)", (identity, identity))
                db.execute("INSERT INTO session_stack_operations VALUES ('old-stack', 'absent')")
            shutil.rmtree(missing)
            shutil.rmtree(missing_checkout)
            original = source.read_bytes()

            result = subprocess.run([sys.executable, str(seed), str(copy), str(source), str(root)],
                                    env=env, capture_output=True, text=True, timeout=15)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertIn("unavailable_projects 1", result.stdout)
            self.assertIn("unavailable_tasks 2", result.stdout)
            targets = json.loads((copy / "projects.json").read_text())
            self.assertEqual(len(targets), 1)
            self.assertTrue((pathlib.Path(targets[0]) / ".git").is_dir())
            with sqlite3.connect(copy / "state" / "sessions.sqlite3") as db:
                self.assertEqual(db.execute("SELECT id, repo FROM session_projects").fetchall(),
                                 [("present", targets[0])])
                self.assertEqual(db.execute("SELECT id FROM session_project_tasks").fetchall(), [("kept",)])
                self.assertEqual(db.execute("SELECT task_id FROM session_review_runs").fetchall(), [("kept",)])
                self.assertEqual(db.execute("PRAGMA foreign_key_check").fetchall(), [])
            self.assertEqual(source.read_bytes(), original)

    def test_source_registry_cannot_be_used_as_destination(self):
        with tempfile.TemporaryDirectory() as directory:
            root = pathlib.Path(directory)
            source = root / "state" / "sessions.sqlite3"
            source.parent.mkdir()
            with sqlite3.connect(source) as db:
                db.execute("CREATE TABLE fixture(id TEXT)")
            original = source.read_bytes()
            seed = pathlib.Path(__file__).with_name("seed.py")
            result = subprocess.run([sys.executable, str(seed), str(root), str(source), str(root)],
                                    capture_output=True, text=True, timeout=15)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("destination must be separate", result.stderr)
            self.assertEqual(source.read_bytes(), original)


if __name__ == "__main__":
    unittest.main()
