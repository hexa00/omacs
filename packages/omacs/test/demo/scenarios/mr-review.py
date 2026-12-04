# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Review a Markdown export change and publish one inline GitLab comment."""

import hashlib
import json
from pathlib import Path
import shutil

from scenarios.conversation import MODEL
from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait

FILE = "export.py"
PROJECT = "fieldnotes/trail-notes"
HOST = "gitlab.com"
TITLE = "Add export heading"
ISSUE = "An empty notebook cannot be exported"
COMMENT = "Check for empty notes before reading the first title."
BRANCH = "export-heading"
ROUTE = "projects/:fullpath/merge_requests/18"

BASE = '''"""Export trail notes as Markdown."""


def markdown(notes):
    """Render notes in their original order."""
    if not notes:
        return "No notes yet.\\n"
    return "\\n".join(notes) + "\\n"


def export_notebook(notebook):
    """Render a notebook, including a newly created one."""
    return markdown(notebook.get("notes", []))
'''
HEAD = BASE.replace('    if not notes:', '    heading = notes[0]\n    if not notes:').replace(
    '    return "\\n".join(notes) + "\\n"',
    '    body = "\\n".join(notes)\n    return f"# {heading}\\n\\n{body}\\n"')
LINE = 6


def prepare_git(workspace):
    workspace.write(FILE, BASE)
    base = workspace.commit("Export a notebook as Markdown")
    workspace.git("switch", "-q", "--detach")
    workspace.write(FILE, HEAD)
    head = workspace.commit(TITLE)
    remote = workspace.root / "origin.git"
    workspace.git("init", "-q", "--bare", str(remote))
    workspace.git("push", "-q", str(remote), "main", f"{head}:refs/heads/{BRANCH}",
                  f"{head}:refs/merge-requests/18/head")
    workspace.git("switch", "-q", "main")
    workspace.git("remote", "add", "origin", f"git@{HOST}:{PROJECT}.git")
    ssh = workspace.root / "bin" / "git-ssh"
    ssh.write_text('''#!/bin/sh
exec git upload-pack "$OMACS_DEMO_LOCAL_ORIGIN"
''', encoding="utf-8")
    ssh.chmod(0o700)
    workspace.env.update(GIT_SSH_COMMAND=str(ssh), GIT_SSH_VARIANT="simple",
                         OMACS_DEMO_LOCAL_ORIGIN=str(remote))
    return base, head


def prepare_gitlab(workspace, base, head):
    author = {"id": 21, "username": "mira", "name": "Mira Chen"}
    reviewer = {"id": 34, "username": "jonah", "name": "Jonah Park"}
    date = "2026-12-04T04:00:00Z"
    triple = {"base_sha": base, "start_sha": base, "head_sha": head}
    mr = {"iid": 18, "title": TITLE, "description": "Use the first note's title in the export heading.",
          "web_url": f"https://{HOST}/{PROJECT}/-/merge_requests/18", "state": "opened",
          "project_id": 46, "source_project_id": 46, "target_project_id": 46,
          "source_branch": BRANCH, "target_branch": "main", "diff_refs": triple,
          "references": {"full": f"{PROJECT}!18"}, "sha": head, "updated_at": date,
          "author": author, "reviewers": [reviewer], "assignees": [], "draft": False,
          "detailed_merge_status": "mergeable", "user_notes_count": 0}
    diff = workspace.git("diff", base, head, "--", FILE)
    patch = diff[diff.index("@@"):]
    position = triple | {"position_type": "text", "old_path": FILE, "new_path": FILE,
                         "new_line": LINE}
    draft = {"id": 73, "note": COMMENT, "position": position,
             "line_code": f"{hashlib.sha1(FILE.encode()).hexdigest()}_{LINE}_{LINE}"}
    discussion = {"id": "export-heading-discussion", "notes": [
        {"id": 149, "body": COMMENT, "author": reviewer, "position": position,
         "created_at": date, "resolvable": True, "resolved": False}]}

    def response(path, body, *, method="GET", status=200, request=None):
        row = {"method": method, "path": path, "status": status, "response": body}
        if request is not None:
            row["request"] = request
        return row

    def get(suffix, body):
        return response(ROUTE + suffix, body)

    list_route = "projects/:fullpath/merge_requests?scope=all&state=opened&order_by=updated_at&sort=desc&per_page=100"
    threads = "/discussions?per_page=100"
    pending = "/draft_notes?per_page=100"
    user = response("user", reviewer)
    metadata = get("", mr)
    fixture = [
        user, response(list_route, [mr]), metadata, get(threads, []),
        metadata, get("/diffs?per_page=100", [{"old_path": FILE, "new_path": FILE, "diff": patch}]),
        get(threads, []),
        user, metadata, get(pending, []),
        user, metadata, metadata, get(pending, []), get(threads, []),
        response(ROUTE + "/draft_notes", draft, method="POST", status=201,
                 request={"note": COMMENT, "position": position}),
        get(pending, [draft]), response(ROUTE + "/draft_notes/bulk_publish", None, method="POST", status=204),
        get(threads, [discussion]),
        user, metadata, get(pending, []), get(threads, [discussion]),
    ]
    script = workspace.root / "gitlab.json"
    script.write_text(json.dumps(fixture), encoding="utf-8")
    glab = workspace.root / "bin" / "glab"
    shutil.copyfile(Path(__file__).with_suffix("") / "gitlab.py", glab)
    workspace.env.update(OMACS_FAKE_GLAB_SCRIPT=str(script),
                         OMACS_FAKE_GLAB_LOG=str(workspace.root / "gitlab.log"))


def prepare_review(base, head):
    issue = {
        "title": ISSUE, "severity": "important", "file": FILE,
        "line_start": LINE, "line_end": LINE,
        "explanation": "A new notebook has no notes. The export reads the first title before checking for an empty list, so it raises `IndexError` instead of rendering the empty message.",
        "flow": "New notebook → empty list → first title raises IndexError",
        "walkthrough": [
            {"claim": "A new notebook supplies an empty list.", "file": FILE,
             "line_start": 15, "line_end": 15, "note": "A notebook without notes takes the default list."},
            {"claim": "Heading generation reads the first item.", "file": FILE,
             "line_start": LINE, "line_end": LINE,
             "note": "Indexing the empty list raises before the guard can return."},
        ],
        "suggestion": "Move the heading calculation below the empty-list guard.",
    }
    result = {
        "summary": "Markdown exports now use the first note as a heading.",
        "verdict": "Keep empty notebooks exportable before merging.",
        "positives": ["The note body still uses the original order."],
        "issues": [issue], "previous": [],
    }
    script = Script(model=MODEL)
    script.prompt("Review merge request !18: add a heading to Markdown exports.")
    script.start_assistant(delay=0.45)
    script.text("I’ll trace the export from a newly created notebook to the new heading.",
                chars_per_second=50)
    script.tool("task", "review-export", {"agent": "review-agent",
                "task": f"Read round-1.md, then review git diff {base[:8]}...{head[:8]}."},
                "Found one issue in export.py: the heading reads the first item before the empty check.",
                details={"results": [{"agent": "review-agent", "exitCode": 0, "durationMs": 3200,
                                      "structuredOutput": {"status": "valid", "data": result}}]}, delay=1.05)
    script.start_assistant(delay=0.4)
    script.text("One issue: exporting an empty notebook now fails before it can show the empty message.",
                chars_per_second=53)
    script.finish()
    return script


def setup(workspace):
    base, head = prepare_git(workspace)
    prepare_gitlab(workspace, base, head)
    return prepare_review(base, head)


def issue_is(state):
    return f'''(cl-some (lambda (window)
      (with-current-buffer (window-buffer window)
        (and (bound-and-true-p omacs-mr-review-mode)
             (let ((issue (omacs-mr--issue-by-id (omacs-mr--document omacs-mr--current) "I1")))
               (eq (plist-get issue :state) '{state})))))
      (window-list))'''


def published_issue():
    return '''(with-current-buffer (omacs-mr--review-document omacs-mr--current)
      (let ((issue (omacs-mr--issue-by-id (omacs-mr--document omacs-mr--current) "I1")))
        (and (eq (plist-get issue :state) 'SENT)
             (equal (plist-get issue :note-id) 149)
             (equal (plist-get issue :discussion-id) "export-heading-discussion"))))'''


SCENARIO = Scenario(
    project="trail-notes",
    entry=FILE,
    setup=setup,
    steps=(
        pause(0.65, "Review a change to Markdown exports"),
        evaluate(f'''(setq omacs-layout 'right
                            omacs-conversation-width 0.37
                            omacs-composer-height 5
                            omacs-mr-hosts '("{HOST}")
                            omacs-mr-repository-roots '("~/src/")
                            omacs-mr-directory "~/reviews/"
                            omacs-mr-worktree-directory nil
                            omacs-mr-refresh-interval nil
                            python-shell-interpreter "python3")'''),
        evaluate("(require 'omacs)"),
        evaluate("(require 'omacs-mr)"),
        evaluate("(require 'markdown-mode)"),
        keys("C-c j v", "List the project’s open merge requests"),
        wait(f'''(and (eq major-mode 'omacs-mr-list-mode)
                      (save-excursion (goto-char (point-min)) (search-forward "{TITLE}" nil t)))'''),
        pause(1.9),
        keys("n RET", "Open the merge request in its review workspace"),
        wait('''(and (bound-and-true-p omacs-mr-review-mode)
                     (string-match-p "not reviewed yet" (omacs-mr--review-header))
                     (omacs-mr--review-threads omacs-mr--current)
                     (let ((session (omacs-mr-agent-session (omacs-mr--review-ref omacs-mr--current))))
                       (and session (omacs-session-startup-ready session))))'''),
        pause(1.5),
        keys("r", "Run the first review round"),
        wait(issue_is("OPEN")),
        wait('''(not (omacs-mr--round-in-flight-p omacs-mr--current))'''),
        keys("M-< n", "Unfold the issue and show its line in the worktree"),
        wait(f'''(and (bound-and-true-p omacs-mr-review-mode)
                      (looking-at ".*{ISSUE}")
                      (cl-some (lambda (window)
                                (with-current-buffer (window-buffer window)
                                  (and buffer-file-name (string-suffix-p "/trail-notes-mr-18/{FILE}" buffer-file-name)
                                       (save-excursion (goto-char (window-point window))
                                                       (= (line-number-at-pos) {LINE})))))
                               (window-list)))'''),
        keys("C-l C-l", "Bring the issue explanation into view"),
        pause(3),
        keys("e", "Write a comment for the issue"),
        wait('(bound-and-true-p omacs-mr-comment-mode)'),
        type_text(COMMENT, "Draft an inline comment", interval=0.058),
        pause(0.65),
        keys("C-c C-c", "Store the comment as a draft"),
        wait(issue_is("DRAFT")),
        wait('(bound-and-true-p omacs-mr-review-mode)'),
        pause(0.85),
        keys("v", "Preview the comment and its GitLab placement"),
        wait('''(and (eq major-mode 'omacs-mr-preview-mode)
                     (equal "jonah" (omacs-mr--preview-account omacs-mr--preview))
                     (save-excursion (goto-char (point-min)) (search-forward "on the diff" nil t)))'''),
        pause(3),
        # Keep the real key events together; an emacsclient probe can block
        # while the GitLab process callback waits in the minibuffer.
        keys("C-c C-c y", "Check the merge request and account, then confirm", interval=2),
        wait(published_issue()),
        wait('''(and (eq major-mode 'omacs-mr-preview-mode)
                     (not (omacs-mr--review-send omacs-mr--current)))'''),
        keys("q", "Return to the review with the issue marked SENT"),
        wait('(bound-and-true-p omacs-mr-review-mode)'),
        pause(3.2),
    ),
)
