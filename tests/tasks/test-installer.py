#!/usr/bin/env python3
"""Exercise the Emacs installer with local release assets and fake supervisors."""

import hashlib
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
import os
from pathlib import Path
import re
import shutil
import subprocess
import tarfile
import tempfile
from threading import Thread
import unittest

LISP = Path(__file__).resolve().parents[2] / "modules/bndos/tasks/lisp"
VERSION = "9.8.7"
MAC_TARGET = "aarch64-apple-darwin"
LINUX_TARGET = "x86_64-unknown-linux-gnu"
LEGACY = re.search(
    r'^\(defconst bndos-scindo--legacy-label "([^"]+)"\)$',
    (LISP / "bndos-scindo-install.el").read_text(),
    re.MULTILINE,
).group(1)

FAKE_BINARY = """#!/bin/sh
if [ "$1" = "--version" ]; then
    echo 'scindo-sessions 9.8.7'
    exit 0
fi
test "$1" = "--state-dir" && test "$2" = "$HOME/.scindo/sessions" || exit 2
shift 2
if [ "$1" = "--url" ] && [ "$3" = "sessions" ]; then
    cat "$HOME/sessions.json"
elif [ "$1 $2" = "service status" ]; then
    echo '{"service":"scindo-fixture","installed":false,"active":false}'
elif [ "$1 $2 $3 $4" = "service install --listen 127.0.0.1:7358" ]; then
    test "$0" = "$HOME/.local/bin/scindo-sessions" || exit 3
    if [ "$TEST_PLATFORM" = darwin ]; then
        launchctl bootstrap "gui/$(id -u)" scindo-fixture || exit
    else
        systemctl --user enable --now scindo-fixture || exit
    fi
    echo '{"installed":true,"active":true}'
else
    exit 4
fi
"""

SUPERVISOR = """#!/bin/sh
echo "${0##*/} $*" >> "$HOME/service.log"
case "$1" in
    print)
        if [ -f "$HOME/legacy-loaded" ]; then exit 0; fi
        echo "Could not find service" >&2
        exit 113 ;;
    bootout) rm "$HOME/legacy-loaded" ;;
esac
"""


class QuietHandler(SimpleHTTPRequestHandler):
    def log_message(self, *args):
        pass


class InstallerTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.home = self.root / "home"
        self.home.mkdir()
        self.bin = self.home / ".local/bin"
        self.bin.mkdir(parents=True)
        self.installed = self.bin / "scindo-sessions"
        for name in ("launchctl", "systemctl"):
            path = self.bin / name
            path.write_text(SUPERVISOR)
            path.chmod(0o755)
        root = self.root

        def handler(*args):
            return QuietHandler(*args, directory=root)

        self.server = ThreadingHTTPServer(("127.0.0.1", 0), handler)
        self.thread = Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()
        self.addCleanup(self.server.server_close)
        self.addCleanup(self.thread.join)
        self.addCleanup(self.server.shutdown)
        self.url = f"http://127.0.0.1:{self.server.server_port}"
        self.release = self.root / f"scindo-sessions-v{VERSION}"
        self.release.mkdir()
        self.platform = "darwin"
        self.target = MAC_TARGET
        self.configuration = "aarch64-apple-darwin"
        (self.home / "sessions.json").write_text("[]")

    def asset(self):
        binary = self.root / "scindo-sessions"
        binary.write_text(FAKE_BINARY)
        asset = self.release / f"scindo-sessions-{VERSION}-{self.target}.tar.gz"
        with tarfile.open(asset, "w:gz") as archive:
            archive.add(binary, arcname=binary.name)
        digest = hashlib.sha256(asset.read_bytes()).hexdigest()
        (self.release / "SHA256SUMS").write_text(f"{digest}  {asset.name}\n")
        return asset, digest

    def install(self, digest, confirm="t"):
        emacs = shutil.which(os.environ.get("EMACS", "emacs"))
        form = f"""
        (let ((bndos-scindo--releases "{self.url}")
              (bndos-scindo--url "{self.url}")
              (bndos-scindo-version "{VERSION}")
              (bndos-scindo-checksums '(("{self.target}" . "{digest}")))
              (system-type '{self.platform})
              (system-configuration "{self.configuration}"))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) {confirm}))
                    ;; The same HTTP listener stands in for manager reachability.
                    ((symbol-function 'bndos-scindo--port-free-p)
                     (lambda () (not (file-exists-p "~/legacy-loaded")))))
            (condition-case err (bndos/scindo-install)
              (error (princ (error-message-string err)) (kill-emacs 1)))))
        """
        return subprocess.run(
            [emacs, "-Q", "--batch", "-L", str(LISP), "-l", "bndos-scindo-install",
             "--eval", form],
            env={**os.environ, "HOME": str(self.home), "TEST_PLATFORM": self.platform,
                 "NO_PROXY": "127.0.0.1", "no_proxy": "127.0.0.1",
                 "PATH": f"{self.bin}:{os.environ['PATH']}"},
            capture_output=True, text=True, timeout=90,
        )

    def legacy(self):
        legacy = self.home / "Library/LaunchAgents" / (LEGACY + ".plist")
        legacy.parent.mkdir(parents=True)
        legacy.write_text("fixture legacy service")
        (self.home / "legacy-loaded").touch()
        return legacy

    def test_install_and_legacy_migration(self):
        legacy = self.legacy()
        _, digest = self.asset()
        result = self.install(digest)
        self.assertEqual(result.returncode, 0, result.stderr + result.stdout)
        self.assertEqual(self.installed.read_text(), FAKE_BINARY)
        self.assertTrue(os.access(self.installed, os.X_OK))
        self.assertFalse(legacy.exists())
        self.assertTrue(legacy.with_suffix(".plist.disabled").exists())
        calls = (self.home / "service.log").read_text()
        self.assertLess(calls.index("bootout"), calls.index("bootstrap"))

    def test_linux_install(self):
        self.platform = "gnu/linux"
        self.target = LINUX_TARGET
        self.configuration = LINUX_TARGET
        _, digest = self.asset()
        result = self.install(digest)
        self.assertEqual(result.returncode, 0, result.stderr + result.stdout)
        self.assertIn("systemctl --user enable --now", (self.home / "service.log").read_text())

    def test_bad_archive_checksum(self):
        asset, digest = self.asset()
        asset.write_bytes(b"corrupt")
        self.installed.write_text("existing binary")
        result = self.install(digest)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("archive checksum mismatch", result.stdout)
        self.assertEqual(self.installed.read_text(), "existing binary")
        self.assertFalse((self.home / "service.log").exists())

    def test_bad_manifest_checksum(self):
        _, digest = self.asset()
        result = self.install("0" * 64)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("manifest disagrees", result.stdout)
        self.assertFalse(self.installed.exists())

    def test_missing_asset(self):
        asset, digest = self.asset()
        asset.unlink()
        result = self.install(digest)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("404", result.stdout)
        self.assertFalse(self.installed.exists())

    def test_unsupported_platform(self):
        self.configuration = "x86_64-apple-darwin"
        result = self.install("0" * 64)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Unsupported Scindo platform", result.stdout)
        self.assertFalse(self.installed.exists())

    def test_declined_migration(self):
        legacy = self.legacy()
        _, digest = self.asset()
        result = self.install(digest, confirm="nil")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("migration cancelled", result.stdout)
        self.assertTrue(legacy.exists())
        self.assertTrue((self.home / "legacy-loaded").exists())
        self.assertFalse(self.installed.exists())

    def test_working_session_defers_restart(self):
        _, digest = self.asset()
        (self.home / "legacy-loaded").touch()
        (self.home / "sessions.json").write_text('[{"state":"working"}]')
        # Accept migration, decline the separate wait prompt.
        result = self.install(digest, confirm='(not (string-match-p "Wait" _))')
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("installation deferred", result.stdout)
        self.assertTrue((self.home / "legacy-loaded").exists())
        self.assertFalse(self.installed.exists())


if __name__ == "__main__":
    unittest.main()
