#!/usr/bin/env python3
"""Local gh stand-in for the PR and comment operations exercised by the tests."""

import json
import os
from pathlib import Path
import sys

args = sys.argv[1:]
fixture = Path(os.environ["SCINDO_TEST_FORGE"])
data = json.loads(fixture.read_text())
posts_file = fixture.with_suffix(".posts")
posts = json.loads(posts_file.read_text()) if posts_file.exists() else []
url = "https://github.com/fixture/repo/pull/17"

if args[:2] == ["pr", "view"] and data:
    branch = data["branch"]
    if len(args) > 2 and args[2] not in (branch, "17", "--json"):
        sys.exit(1)
    merged = data["state"] == "MERGED"
    result = {"number": 17, "url": url, "headRefOid": data["head"], "baseRefOid": data["base"],
              "headRefName": branch, "baseRefName": "main", "state": data["state"],
              "mergedAt": "2026-01-01T00:00:00Z" if merged else None,
              "mergeCommit": {"oid": data["head"]} if merged else None}
elif args[:2] == ["api", "graphql"]:
    result = {"data": {"repository": {"pullRequest": {
        "reviewThreads": {"nodes": [], "pageInfo": {"hasNextPage": False}},
        "reviews": {"nodes": []}, "comments": {"nodes": []},
    }}}}
elif args[:1] == ["api"] and args[-1] == "user":
    result = {"login": "fixture"}
elif args[:1] == ["api"] and "--slurp" in args:
    result = [posts]
elif args[:1] == ["api"] and "--input" in args:
    body = json.load(sys.stdin)["body"]
    result = {"id": len(posts) + 1, "body": body, "user": {"login": "fixture"},
              "html_url": url + "#issuecomment-" + str(len(posts) + 1)}
    posts_file.write_text(json.dumps([*posts, result]))
    if data.get("drop_response"):
        sys.exit(1)
else:
    sys.exit(1)
print(json.dumps(result))
