"""Regression for registrations whose source checkout has disappeared."""

import json
import os
import pathlib
import sqlite3
import subprocess
import sys
import tempfile
import unittest


class SeedTests(unittest.TestCase):
    def test_missing_checkout_stays_in_history_but_not_load_targets(self):
        with tempfile.TemporaryDirectory() as directory:
            root = pathlib.Path(directory)
            existing = root / "available project"
            missing = root / "old temporary project"
            seed = pathlib.Path(__file__).with_name("seed.py")
            copy = root / "copy"
            (copy / "state").mkdir(parents=True)
            (copy / "repos").mkdir()
            env = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")
            subprocess.run(["git", "init", "-q", str(existing)], env=env, check=True)
            source = root / "source.sqlite3"
            with sqlite3.connect(source) as db:
                db.executescript("""
                    CREATE TABLE session_projects(id TEXT PRIMARY KEY, repo TEXT, data TEXT);
                    CREATE TABLE session_project_tasks(id TEXT, project_id TEXT, data TEXT);
                    CREATE TABLE agent_tasks(id TEXT);
                    CREATE TABLE agent_sessions(id TEXT, cwd TEXT, snapshot TEXT);
                    CREATE TABLE agent_session_events(session_id TEXT);
                    CREATE TABLE session_stack_operations(id TEXT);
                """)
                for identity, checkout in (("present", existing), ("absent", missing)):
                    db.execute("INSERT INTO session_projects VALUES (?, ?, ?)",
                               (identity, str(checkout), json.dumps({"repo": str(checkout)})))

            result = subprocess.run([sys.executable, str(seed), str(copy), str(source), str(root)],
                                    env=env, check=True, capture_output=True, text=True, timeout=15)
            self.assertIn("unavailable_projects 1", result.stdout)
            targets = json.loads((copy / "projects.json").read_text())
            self.assertEqual(len(targets), 1)
            self.assertTrue((pathlib.Path(targets[0]) / ".git").is_dir())
            with sqlite3.connect(copy / "state" / "sessions.sqlite3") as db:
                relocated, = db.execute("SELECT repo FROM session_projects WHERE id = 'absent'").fetchone()
                self.assertEqual(pathlib.Path(relocated).parent, copy.resolve() / "repos")
                self.assertFalse(pathlib.Path(relocated).exists())
            with sqlite3.connect(source) as db:
                original, = db.execute("SELECT repo FROM session_projects WHERE id = 'absent'").fetchone()
                self.assertEqual(original, str(missing))


if __name__ == "__main__":
    unittest.main()
