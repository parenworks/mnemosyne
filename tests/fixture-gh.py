#!/usr/bin/env python3
"""Read-only gh test double. Validate the command contract before emitting pages."""

import json
import os
from pathlib import Path
import sys

args = sys.argv[1:]
changed = bool(os.getenv("CHANGED"))
closed = bool(os.getenv("FIXTURE_CLOSED"))
assert args[:3] == ["api", "--hostname", "github.com"]
if args[3] == "graphql":
    assert args[5].startswith("query=query(") and "mutation" not in args[5]
    fields = dict(arg.split("=", 1) for arg in args[7::2])
    if "pullRequest(number:" in args[5]:
        assert "pullRequest(number:8)" in args[5]
        info = dict(mergeable="CONFLICTING", reviews={"totalCount": 2 if changed else 1},
                    reviewThreads={"totalCount": 1})
        print(json.dumps({"data": {"repository": {"p0": info}}}))
        sys.exit(0)
    assert fields["branch"] == "refs/heads/main"
    flag = Path(__file__).with_name("retry-once")
    if not flag.exists():
        flag.touch()
        sys.exit(124)
    repo = dict(nameWithOwner=fields["owner"] + "/" + fields["repo"],
                ref={"target": {"oid": ("a" if changed else "b") * 40}},
                latestRelease={"tagName": "v2" if changed else "v1"},
                issues={"totalCount": 0 if closed else 1}, pullRequests={"totalCount": 1})
    print(json.dumps({"data": {"repository": repo}}))
    sys.exit(0)

assert args[3:5] == ["--method", "GET"]
endpoint = args[5]
if "/compare/" in endpoint:
    assert endpoint.endswith("..." + ("a" if changed else "b") * 40 + "?per_page=1")
    print(json.dumps(dict(ahead_by=3, behind_by=0)))
    sys.exit(0)

if closed and endpoint.endswith("/issues/1"):
    print(json.dumps(dict(number=1, state="closed", title="Handle resize",
                          updated_at="2026-01-06", comments=1)))
    sys.exit(0)

assert args[6:] == ["--paginate", "--slurp"] and "per_page=100" in endpoint


def event(day, text, **other):
    return dict(created_at=f"2026-01-0{day}", user=dict(login="tester"), body=text, **other)


if "/issues?" in endpoint:
    title = "Unpublished change" if os.getenv("FAIL_REVIEW") else "Improve layout"
    pages = [[dict(number=1, state="open", title="Handle resize", updated_at="2026-01-01",
                   comments=3 if changed else 1)],
             [dict(number=8, state="open", title=title, updated_at="2026-01-03", pull_request={})]]
    if closed:
        pages.pop(0)
elif endpoint.endswith("/reviews?per_page=100"):
    if os.getenv("FAIL_REVIEW"):
        sys.exit(1)
    pages = [[event(2, "Please revise", state="CHANGES_REQUESTED")]]
elif "/pulls/" in endpoint:
    pages = [[event(3, "Inline detail", path="src/screen.lisp")]]
else:
    pages = [[event(1, "First message")], [event(4, "Final message")]]
print(json.dumps(pages))
