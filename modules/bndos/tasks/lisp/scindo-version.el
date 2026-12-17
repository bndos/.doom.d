;;; scindo-version.el --- Scindo release pin -*- lexical-binding: t; -*-

(defconst bndos-scindo-version "0.1.0")
(defconst bndos-scindo-checksums
  '(("aarch64-apple-darwin" . nil)
    ("x86_64-unknown-linux-gnu" . nil)
    ("aarch64-unknown-linux-gnu" . nil))
  "SHA-256 digests of the three release archives. Fill from the release build.
A nil digest disables downloads for that target until the pin is available.")

(provide 'scindo-version)
