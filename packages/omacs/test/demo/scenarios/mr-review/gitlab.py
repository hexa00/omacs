#!/usr/bin/env python3
# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Serve parallel API calls from an ordered queue per request signature."""

import fcntl
import json
import os
from pathlib import Path
import sys


def request(argv):
    if len(argv) < 2 or argv[0] != "api":
        raise SystemExit(f"Unsupported GitLab command: {argv!r}")
    method, path = "GET", None
    options = iter(argv[1:])
    for token in options:
        if token in ("-X", "--method"):
            method = next(options)
        elif token in ("--hostname", "--input", "-H"):
            next(options)
        elif token in ("--include", "--paginate"):
            continue
        elif token.startswith("-") or path is not None:
            raise SystemExit(f"Unsupported GitLab argument: {token}")
        else:
            path = token
    body = sys.stdin.read()
    return {"method": method, "path": path, "request": json.loads(body) if body else None}


def respond(call):
    fixture = json.loads(Path(os.environ["OMACS_FAKE_GLAB_SCRIPT"]).read_text())
    with open(os.environ["OMACS_FAKE_GLAB_LOG"], "a+", encoding="utf-8") as log:
        fcntl.flock(log, fcntl.LOCK_EX)
        log.seek(0)
        seen = sum(json.loads(line) == call for line in log)
        matching = [row for row in fixture if all(row.get(key) == val for key, val in call.items())]
        log.write(json.dumps(call) + "\n")
        if seen >= len(matching):
            raise SystemExit(f"Unexpected GitLab request: {call!r}")
        row = matching[seen]
    status = row["status"]
    reason = {200: "OK", 201: "Created", 204: "No Content"}[status]
    body = "" if status == 204 else json.dumps(row["response"])
    sys.stdout.write(f"HTTP/1.1 {status} {reason}\r\nContent-Type: application/json\r\n\r\n{body}")


if __name__ == "__main__":
    respond(request(sys.argv[1:]))
