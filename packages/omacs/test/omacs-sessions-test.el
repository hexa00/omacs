;;; omacs-sessions-test.el --- Session store tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Exercise lifecycle commands, the session-store reader, and lease checks.
;; The two journal fixtures are unmodified prefixes through the first
;; prompt from the omp 19.1.1 scratch-session probes.
;; Branching scenarios use recorded session gates and snapshots.  Refusals
;; missing from those captures are explicit derived fixture exchanges.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'omacs-test)
(require 'omacs-sessions)

(defconst omacs-sessions-test--fixtures
  (expand-file-name "fixtures/sessions" (file-name-directory load-file-name)))

(cl-defmacro omacs-sessions-test--with-store ((dir) &body body)
  (declare (indent 1) (debug ((symbolp) body)))
  `(let* ((,dir (make-temp-file "omacs-sessions-" t))
          (omacs-sessions-directory (expand-file-name "sessions" ,dir)))
     (unwind-protect
         (progn
           (make-directory omacs-sessions-directory)
           ,@body)
       (delete-directory ,dir t))))

(defun omacs-sessions-test--write (file data &optional mtime)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region data nil file nil 'silent))
  (when mtime (set-file-times file (seconds-to-time mtime)))
  file)

(defun omacs-sessions-test--header (id cwd &optional title)
  (concat (json-serialize `(:type "session" :version 3 :id ,id
                            :timestamp "2026-11-26T19:00:00.000Z"
                            :cwd ,cwd :title ,title)
                          :null-object nil)
          "\n"))

(defun omacs-sessions-test--journal (bucket id cwd mtime &optional title)
  (let ((directory (expand-file-name bucket omacs-sessions-directory)))
    (make-directory directory t)
    (omacs-sessions-test--write (expand-file-name (concat id ".jsonl") directory)
                                (omacs-sessions-test--header id cwd title) mtime)))

(defconst omacs-sessions-test--user-line
  "{\"type\":\"message\",\"message\":{\"role\":\"user\",\"content\":\"A scratch prompt\"}}\n")

(ert-deftest omacs-sessions-bucket-name-matches-omp-scopes ()
  (let* ((process-environment (copy-sequence process-environment))
         (home (expand-file-name "~"))
         (temp (expand-file-name "scratch-temp" home)))
    (setenv "TMPDIR" temp)
    (setenv "TEMP" temp)
    (should (equal (omacs-sessions-bucket-name (expand-file-name "one/two:three/" home))
                   "-one-two-three"))
    (should (equal (omacs-sessions-bucket-name home) "-"))
    (should (equal (omacs-sessions-bucket-name (expand-file-name "one/two" temp))
                   "-tmp-one-two"))
    (should (equal (omacs-sessions-bucket-name temp) "-tmp"))
    (unless (eq system-type 'windows-nt)
      (should (equal (omacs-sessions-bucket-name "/opt/omacs:bucket/check/")
                     "--opt-omacs-bucket-check--")))))

(ert-deftest omacs-sessions-bucket-follows-directory-symlinks ()
  (skip-unless (not (eq system-type 'windows-nt)))
  (omacs-sessions-test--with-store (dir)
    (let* ((real (expand-file-name "real" dir))
           (alias (expand-file-name "alias" dir))
           (bucket (omacs-sessions-bucket-name real)))
      (make-directory real)
      (make-symbolic-link real alias)
      (let ((file (omacs-sessions-test--journal bucket "alias-session" alias 100)))
        (should (equal (omacs-sessions-bucket-name alias) bucket))
        (should (equal (mapcar (lambda (row) (plist-get row :file)) (omacs-sessions-list real))
                       (list file)))))))

(ert-deftest omacs-sessions-read-real-title-slot-header-and-user-text ()
  (let* ((file (expand-file-name "titled.jsonl" omacs-sessions-test--fixtures))
         (row (omacs-sessions-read-file file)))
    (should (equal (plist-get row :file) file))
    (should (equal (plist-get row :title) "Lease owner"))
    (should (equal (plist-get row :id) "01a2194c-fea9-75b8-a426-3b2660c5deeb"))
    (should (equal (plist-get row :timestamp) "2026-11-26T19:20:06.057Z"))
    (should (equal (plist-get row :cwd) "/tmp/omacs-probe/sessions/work"))
    (should (equal (plist-get row :first-user-text) "Reply exactly pong. Do not call tools or delegate."))
    (should (= (plist-get row :size) 2557))
    (should (time-equal-p (plist-get row :mtime) (file-attribute-modification-time (file-attributes file)))))
  (let ((row (omacs-sessions-read-file (expand-file-name "untitled.jsonl" omacs-sessions-test--fixtures))))
    (should-not (plist-get row :title))
    (should (equal (plist-get row :first-user-text)
                   "Use read on /tmp/omacs-probe/sessions/work/pixel.png exactly once; then reply seen. Do not delegate."))))

(ert-deftest omacs-sessions-read-legacy-header-before-first-user-text ()
  (omacs-sessions-test--with-store (dir)
    (let* ((file (expand-file-name "legacy.jsonl" dir))
           (header (omacs-sessions-test--header "legacy" dir "Legacy α"))
           (assistant "{\"type\":\"message\",\"message\":{\"role\":\"assistant\",\"content\":\"Not a prompt\"}}\n"))
      (omacs-sessions-test--write file (concat header assistant omacs-sessions-test--user-line))
      (let ((row (omacs-sessions-read-file file)))
        (should (equal (plist-get row :title) "Legacy α"))
        (should (equal (plist-get row :first-user-text) "A scratch prompt"))))))

(ert-deftest omacs-sessions-empty-title-slot-clears-legacy-title ()
  (omacs-sessions-test--with-store (dir)
    (let* ((file (expand-file-name "cleared.jsonl" dir))
           (record "{\"type\":\"title\",\"v\":1,\"title\":\"\",\"updatedAt\":\"2026-11-26T19:00:00Z\",\"pad\":\"")
           (slot (concat record (make-string (- 253 (length record)) ?\s) "\"}\n")))
      (omacs-sessions-test--write
       file (concat slot (omacs-sessions-test--header "cleared" dir "Stale title")
                    omacs-sessions-test--user-line))
      (should (equal (omacs-sessions--row-title (omacs-sessions-read-file file))
                     "A scratch prompt")))))

(ert-deftest omacs-sessions-damaged-journal-still-lists-by-file-and-date ()
  (omacs-sessions-test--with-store (dir)
    (let* ((bucket (expand-file-name (omacs-sessions-bucket-name dir) omacs-sessions-directory))
           (file (expand-file-name "damaged.jsonl" bucket)))
      (make-directory bucket)
      (omacs-sessions-test--write file "not a journal\n{\"type\":\"session\",\n" 100)
      (let ((rows (omacs-sessions-list dir)))
        (should (= (length rows) 1))
        (let ((row (car rows)))
          (should (equal (file-name-nondirectory (plist-get row :file)) "damaged.jsonl"))
          (should (time-equal-p (plist-get row :mtime) (seconds-to-time 100)))
          (should-not (plist-get row :id))
          (should-not (plist-get row :title)))))))

(ert-deftest omacs-sessions-prefix-limit-is-in-utf8-bytes ()
  (omacs-sessions-test--with-store (dir)
    (let* ((file (expand-file-name "long.jsonl" dir))
           (header (omacs-sessions-test--header "long" dir "Before cut"))
           ;; The complete prompt is within 4096 characters but outside 4096 bytes.
           (padding (concat "{\"type\":\"custom\",\"data\":\"" (make-string 1600 ?界) "\"}\n")))
      (omacs-sessions-test--write file (concat header padding omacs-sessions-test--user-line))
      (let ((row (omacs-sessions-read-file file)))
        (should (equal (plist-get row :title) "Before cut"))
        (should-not (plist-get row :first-user-text))))))

(ert-deftest omacs-sessions-list-filters-collisions-and-falls-back ()
  (omacs-sessions-test--with-store (dir)
    (let* ((root (expand-file-name "proj-one" dir))
           (collision (expand-file-name "proj/one" dir))
           (bucket (omacs-sessions-bucket-name root))
           (fallback-root (expand-file-name "project-with-old-bucket" dir))
           (local (omacs-sessions-test--journal bucket "local" (file-name-as-directory root) 103))
           (other (omacs-sessions-test--journal bucket "other" collision 102))
           (fallback (omacs-sessions-test--journal "legacy" "legacy" fallback-root 101)))
      (make-directory (file-name-sans-extension local))
      (omacs-sessions-test--write (expand-file-name "child.jsonl" (file-name-sans-extension local))
                                  (omacs-sessions-test--header "child" root))
      (should (equal bucket (omacs-sessions-bucket-name collision)))
      (should (equal (mapcar (lambda (row) (plist-get row :file)) (omacs-sessions-list root))
                     (list local)))
      (should (equal (mapcar (lambda (row) (plist-get row :file)) (omacs-sessions-list fallback-root))
                     (list fallback)))
      (should (equal (mapcar (lambda (row) (plist-get row :file)) (omacs-sessions-list root t))
                     (list local other fallback))))))

(ert-deftest omacs-sessions-list-is-pinned-first-then-newest ()
  (omacs-sessions-test--with-store (dir)
    (let* ((bucket (omacs-sessions-bucket-name dir))
           (pins (expand-file-name "session-pins.json" dir)))
      (omacs-sessions-test--journal bucket "older-pinned" dir 100)
      (omacs-sessions-test--journal bucket "newer-pinned" dir 101)
      (omacs-sessions-test--journal bucket "older" dir 102)
      (omacs-sessions-test--journal bucket "newer" dir 103)
      (omacs-sessions-test--write pins "[\"older-pinned\",\"newer-pinned\"]\n")
      (should (equal (mapcar (lambda (row) (plist-get row :id)) (omacs-sessions-list dir))
                     '("newer-pinned" "older-pinned" "newer" "older")))
      (omacs-sessions-test--write pins "{broken JSON")
      (should (equal (mapcar (lambda (row) (plist-get row :id)) (omacs-sessions-list dir))
                     '("newer" "older" "newer-pinned" "older-pinned"))))))

(ert-deftest omacs-sessions-cache-refreshes-after-mtime-or-size-change ()
  (omacs-sessions-test--with-store (dir)
    (let* ((bucket (omacs-sessions-bucket-name dir))
           (file (omacs-sessions-test--journal bucket "edited" dir 100 "One")))
      (should (equal (plist-get (car (omacs-sessions-list dir)) :title) "One"))
      (omacs-sessions-test--write file (omacs-sessions-test--header "edited" dir "Two") 101)
      (should (equal (plist-get (car (omacs-sessions-list dir)) :title) "Two"))
      (omacs-sessions-test--write file (omacs-sessions-test--header "edited" dir "Three") 101)
      (should (equal (plist-get (car (omacs-sessions-list dir)) :title) "Three")))))

(ert-deftest omacs-sessions-lease-batches-ids-and-distinguishes-states ()
  (skip-unless (file-executable-p "/bin/sh"))
  (omacs-sessions-test--with-store (dir)
    (let* ((omacs-omp-program (expand-file-name "lease-probe" dir))
           (held (omacs-sessions-test--journal "probe" "-held" dir 100))
           (unknown (omacs-sessions-test--journal "probe" "unknown" dir 100))
           (free (omacs-sessions-test--journal "probe" "free" dir 100))
           (damaged (omacs-sessions-test--write (expand-file-name "damaged.jsonl" dir) "invalid\n")))
      (omacs-sessions-test--write
       omacs-omp-program
       (concat "#!/bin/sh\n"
               "[ \"$#\" -eq 7 ] && [ \"$1 $2 $3 $4\" = 'session lease --json --' ] || exit 2\n"
               "for id in -held unknown free; do\n"
               "  case \" $5 $6 $7 \" in *\" $id \"*) ;; *) exit 3 ;; esac\n"
               "done\n"
               "printf '%s\\n' '{\"held\":[\"-held\"],\"unknown\":[\"unknown\"]}'\n"))
      (set-file-modes omacs-omp-program #o700)
      (let ((leases (omacs-sessions-leases (list held unknown free damaged))))
        (should (eq (gethash held leases) 'held))
        (should (eq (gethash unknown leases) 'unknown))
        (should (eq (gethash free leases) 'free))
        (should (eq (gethash damaged leases) 'unknown))))))

(ert-deftest omacs-sessions-lease-times-out-as-unknown ()
  (skip-unless (file-executable-p "/bin/sh"))
  (omacs-sessions-test--with-store (dir)
    (let* ((omacs-omp-program (expand-file-name "lease-timeout" dir))
           (omacs-sessions--open-lease-seconds 0.05)
           (file (omacs-sessions-test--journal "probe" "slow" dir 100)))
      ;; The child waits for input; the host must cut off the query itself.
      (omacs-sessions-test--write omacs-omp-program "#!/bin/sh\nread -r line\n")
      (set-file-modes omacs-omp-program #o700)
      (with-timeout (2 (ert-fail "Lease process did not time out"))
        (should (eq (omacs-sessions-lease file) 'unknown))))))

(ert-deftest omacs-sessions-single-lease-check-allows-slow-cli-startup ()
  (skip-unless (file-executable-p "/bin/sh"))
  (omacs-sessions-test--with-store (dir)
    (let ((omacs-omp-program (expand-file-name "lease-slow" dir))
          (file (omacs-sessions-test--journal "probe" "slow-owner" dir 100)))
      (omacs-sessions-test--write
       omacs-omp-program
       (concat "#!/bin/sh\nsleep 1\n"
               "printf '%s\\n' '{\"held\":[\"slow-owner\"],\"unknown\":[]}'\n"))
      (set-file-modes omacs-omp-program #o700)
      (with-timeout (4 (ert-fail "Lease process did not finish"))
        (should (eq (omacs-sessions-lease file) 'held))))))

(ert-deftest omacs-sessions-ensure-honors-start-behavior-and-reuses-live ()
  (dolist (sample '((new nil nil) (continue nil t) (ask t t) (ask nil nil)))
    (pcase-let ((`(,behavior ,answer ,continues) sample))
      (omacs-test-with-replay ("sessions-owner.jsonl")
        (let ((omacs-start-behavior behavior)
              (questions 0))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (_prompt) (cl-incf questions) answer)))
            (let ((session (omacs-ensure-session omacs-test-project-directory)))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              (should (eq (omacs-ensure-session omacs-test-project-directory) session))
              (let ((argv (append (omacs-get (car (omacs-test-received)) "argv") nil)))
                (should (eq (and (member "--continue" argv) t) continues))
                (should-not (member "--resume" argv)))
              (should (= questions (if (eq behavior 'ask) 1 0))))))))))

(ert-deftest omacs-sessions-new-starts-another-process-on-prefix-or-while-busy ()
  (dolist (prefix '(nil (4)))
    (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
      (let* ((root (make-temp-file (expand-file-name "named-project-" default-directory) t))
             (session (omacs-session-start root))
             (omacs-buffer-session session)
             shown)
        (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
        (unless prefix
          (omacs-session-prompt session "Use the long-running scratch command.")
          (should (omacs-test-wait-until (lambda () (eq (omacs-session-activity session) 'working)))))
        (cl-letf (((symbol-function 'omacs-show-conversation) (lambda (value) (setq shown value))))
          (let ((second (let ((process-environment (copy-sequence process-environment)))
                          (setenv "OMACS_FAKE_LOG" (expand-file-name "second-received.jsonl" root))
                          (omacs-new-session prefix))))
            (should (omacs-test-wait-until (lambda () (omacs-test-ready-p second))))
            (should (eq shown second))
            (should-not (eq (omacs-session-rpc session) (omacs-session-rpc second)))
            (should (omacs-session-live-p session))
            (should (equal (omacs-session-label second) (concat (omacs-session-label session) "<2>")))
            (should-not (omacs-test-received "new_session"))))))))

(ert-deftest omacs-sessions-picker-shows-live-and-journal-rows-and-warns-before-open ()
  (omacs-test-with-session (session "sessions-owner.jsonl")
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (omacs-sessions-test--with-store (dir)
      (let* ((bucket (expand-file-name "recorded" omacs-sessions-directory))
             (saved (expand-file-name "untitled.jsonl" bucket))
             (omacs-buffer-session session)
             (answer nil)
             (chosen 0)
             shown questions)
        (make-directory bucket)
        (dolist (name '("titled.jsonl" "untitled.jsonl"))
          (copy-file (expand-file-name name omacs-sessions-test--fixtures)
                     (expand-file-name name bucket)))
        (should (equal (mapcar (lambda (row) (plist-get row :session))
                               (omacs-sessions--picker-rows omacs-test-project-directory nil))
                       (list session)))
        (cl-letf (((symbol-function 'omacs-sessions--lease-report)
                   (lambda (ids _seconds)
                     (should (equal ids (list (plist-get (omacs-sessions-read-file saved) :id))))
                     (json-parse-string (json-serialize (list :held (vconcat ids) :unknown [])))))
                  ((symbol-function 'omacs-show-conversation) (lambda (value) (setq shown value)))
                  ((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (push prompt questions) answer))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _)
                     (let* ((candidates (all-completions "" table))
                            (metadata (completion-metadata "" table nil))
                            (annotation (completion-metadata-get metadata 'annotation-function))
                            (group (completion-metadata-get metadata 'group-function))
                            (live (car candidates))
                            (saved (cadr candidates)))
                       (should (eq (completion-metadata-get metadata 'category) 'omacs-session))
                       (should (= (length candidates) 2))
                       (should (equal live "Lease owner"))
                       (should (string-prefix-p "Use read on " saved))
                       (should (equal (funcall group live nil) "Live"))
                       (should (equal (funcall group saved nil) "Saved"))
                       (should (string-match-p " ago .*B +live" (funcall annotation live)))
                       (should (string-match-p " ago .*B +in use" (funcall annotation saved)))
                       (nth chosen candidates)))))
          (should (eq (omacs-resume '(4)) session))
          (should (eq shown session))
          (should-not questions)
          (setq chosen 1)
          (should-not (omacs-resume '(4)))
          (should-not (omacs-test-received "switch_session"))
          (should (string-search "Another omp owns" (car questions)))
          (setq answer t)
          (let ((process-environment (copy-sequence process-environment))
                (omacs-test--received-file (expand-file-name "second-received.jsonl" dir)))
            (setenv "OMACS_FAKE_LOG" omacs-test--received-file)
            (let ((second (omacs-resume '(4))))
              (should-not (eq second session))
              (should (eq shown second))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p second))))
              (let ((argv (append (omacs-get (car (omacs-test-received)) "argv") nil)))
                (should (equal (cadr (member "--resume" argv)) saved)))
              (should (= (length questions) 2)))))))))

(ert-deftest omacs-sessions-unknown-lease-asks-before-opening ()
  (omacs-test-with-replay ("sessions-owner.jsonl")
    (omacs-sessions-test--with-store (_dir)
      (let* ((root omacs-test-project-directory)
             (file (omacs-sessions-test--journal
                    (omacs-sessions-bucket-name root) "saved" root 100 "Unverified lease"))
             answer questions)
        (cl-letf (((symbol-function 'omacs-sessions--lease-report) #'ignore)
                  ((symbol-function 'omacs-show-conversation) #'ignore)
                  ((symbol-function 'completing-read) (lambda (&rest _) "Unverified lease"))
                  ((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (push prompt questions) answer)))
          (should-not (omacs-resume))
          (should-not (omacs-test-received))
          (should (string-search "Could not check" (car questions)))
          (setq answer t)
          (let ((session (omacs-resume)))
            (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
            (should (= (length questions) 2))
            (let ((argv (append (omacs-get (car (omacs-test-received)) "argv") nil)))
              (should (equal (cadr (member "--resume" argv)) file)))))))))

(defun omacs-sessions-test--replay-switch-first ()
  ;; Keep startup and make the captured switch the first user action.
  (let ((source (getenv "OMACS_FAKE_FIXTURE"))
        (replay (expand-file-name "switch-first.jsonl" default-directory)))
    (with-temp-file replay
      (insert-file-contents source)
      (goto-char (point-min))
      (should (search-forward "\"frame\":{\"type\":\"ready\"" nil t))
      (forward-line)
      (let ((start (point)))
        (should (re-search-forward "^.*\"dir\":\"out\".*\"type\":\"switch_session\"" nil t))
        (delete-region start (line-beginning-position))))
    (setenv "OMACS_FAKE_FIXTURE" replay)))

(ert-deftest omacs-sessions-new-and-resume-reuse-a-starting-process ()
  (dolist (resume '(nil t))
    (omacs-test-with-replay ("sessions-run.jsonl")
      (omacs-sessions-test--with-store (_dir)
        (when resume (omacs-sessions-test--replay-switch-first))
        (let* ((root omacs-test-project-directory)
               (saved (omacs-sessions-test--journal
                       (omacs-sessions-bucket-name root) "saved" root 100 "Saved target"))
               (session (omacs-session-start root))
               (omacs-buffer-session session)
               (connection (omacs-session-rpc session))
               (command (if resume "switch_session" "new_session"))
               resynced
               (omacs-session-change-functions
                (cons (lambda (owner what data)
                        (when (and (eq owner session) (eq what 'resync) (eq data 'end))
                          (setq resynced t)))
                      omacs-session-change-functions)))
          (should-not (omacs-test-ready-p session))
          (cl-letf (((symbol-function 'omacs-show-conversation) #'ignore)
                    ((symbol-function 'omacs-sessions-leases) (lambda (_) (make-hash-table :test #'equal)))
                    ((symbol-function 'omacs-sessions-lease) (lambda (_) 'free))
                    ((symbol-function 'completing-read) (lambda (&rest _) "Saved target")))
            (should (eq session (if resume (omacs-resume) (omacs-new-session)))))
          (should (omacs-test-wait-until (lambda () resynced)))
          (let ((types (mapcar (lambda (frame) (omacs-get frame "type")) (omacs-test-received))))
            (should (< (cl-position "get_available_commands" types :test #'equal)
                       (cl-position command types :test #'equal))))
          (should (eq connection (omacs-session-rpc session)))
          (when resume
            (should (equal (omacs-get (car (omacs-test-received command)) "sessionPath") saved))))))))

(ert-deftest omacs-sessions-toggle-and-resume-retain-a-crashed-conversation ()
  (let ((omacs-session--registry nil))
    (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
      (omacs-sessions-test--with-store (_dir)
        (let* ((root omacs-test-project-directory)
               (file (omacs-sessions-test--journal
                      (omacs-sessions-bucket-name root) "saved" root 100 "Stopped run"))
               (session (omacs-session-start root :resume file))
               (connection (omacs-session-rpc session))
               (draft "Keep this draft after the crash")
               (omacs-layout 'left))
          (save-window-excursion
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (setq default-directory root)
              (unwind-protect
                  (progn
                    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
                    (omacs-toggle)
                    (omacs-session-prompt session "Start the recorded run.")
                    (should (omacs-test-wait-until
                             (lambda () (eq (omacs-session-activity session) 'working))))
                    (omacs-composer-set-text session draft)
                    (omacs-rpc-kill connection)
                    (should (omacs-test-wait-until
                             (lambda () (eq (omacs-session-activity session) 'stopped))))
                    (omacs-toggle)
                    (should-not (get-buffer-window (omacs-session-composer-buffer session)))
                    (omacs-toggle)
                    (should (eq (window-buffer (selected-window))
                                (omacs-session-composer-buffer session)))
                    (should (equal (omacs-composer-text session) draft))
                    (omacs-toggle)
                    (cl-letf (((symbol-function 'completing-read)
                               (lambda (_prompt table &rest _)
                                 (let* ((candidates (all-completions "" table))
                                        (metadata (completion-metadata "" table nil))
                                        (annotate
                                         (completion-metadata-get metadata 'annotation-function)))
                                   (should (= (length candidates) 1))
                                   (should (string-search "  stopped"
                                                          (funcall annotate (car candidates))))
                                   (car candidates)))))
                      (should (eq (omacs-resume) session)))
                    (should-not (omacs-session-live-p session))
                    (let ((transcript (omacs-session-transcript-buffer session)))
                      (should (get-buffer-window transcript))
                      (omacs-transcript-flush transcript)
                      (with-current-buffer transcript
                        (goto-char (point-max))
                        (should (search-backward "[Restart omp]" nil t))
                        (button-activate (should (button-at (point))))))
                    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
                    (should-not (eq connection (omacs-session-rpc session)))
                    (should (equal (omacs-composer-text session) draft))
                    (should (equal (omacs-session-file session) file))
                    (let* ((launches (seq-filter (lambda (frame) (omacs-get frame "argv"))
                                                 (omacs-test-received)))
                           (args (append (omacs-get (cadr launches) "argv") nil)))
                      (should (= (length launches) 2))
                      (should (equal (cadr (member "--resume" args)) file))
                      (should (= (length (omacs-test-received "prompt")) 1)))
                    (omacs-rpc-kill (omacs-session-rpc session))
                    (should (omacs-test-wait-until
                             (lambda () (eq (omacs-session-activity session) 'stopped))))
                    (should (eq (omacs-session-current root) session))
                    (let ((new (omacs-new-session)))
                      (should-not (eq new session))
                      (should-not (get-buffer-window (omacs-session-transcript-buffer session)))
                      (should (eq (omacs-session-current root) new))
                      (should (string-empty-p (omacs-composer-text new)))
                      (should (equal (omacs-composer-text session) draft)))
                    (omacs-kill-session session)
                    (should-not (memq session (omacs-sessions t))))
                (dolist (owned (cons session omacs-session--registry))
                  (dolist (buffer (list (omacs-session-composer-buffer owned)
                                        (omacs-session-transcript-buffer owned)))
                    (when (buffer-live-p buffer) (kill-buffer buffer))))))))))))

(ert-deftest omacs-sessions-toggle-retries-a-failed-start-and-keeps-draft ()
  (skip-unless (file-executable-p "/bin/sh"))
  (omacs-test-with-replay ("sessions-owner.jsonl")
    (omacs-sessions-test--with-store (dir)
      (let* ((replay omacs-omp-program)
             (omacs-omp-program (expand-file-name "startup-failure" dir))
             (attempts (expand-file-name "attempts" dir))
             (reason "Not logged in: run omp login first")
             (draft "Keep this draft after startup fails")
             (omacs-layout 'left)
             (omacs-start-behavior 'new)
             session)
        (omacs-sessions-test--write
         omacs-omp-program
         (concat "#!/bin/sh\n"
                 "if [ \"$1\" = --version ]; then printf '%s\\n' 'omp/19.1.1'; exit; fi\n"
                 "printf '%s\\n' attempt >> \"$OMACS_STARTUP_ATTEMPTS\"\n"
                 "if [ \"$OMACS_STARTUP_REFUSE\" = 1 ]; then\n"
                 "  printf '%s\\n' 'Not logged in: run omp login first' >&2; exit 1\n"
                 "fi\n"
                 "exec \"$OMACS_STARTUP_REPLAY\" \"$@\"\n"))
        (set-file-modes omacs-omp-program #o700)
        (setenv "OMACS_STARTUP_ATTEMPTS" attempts)
        (setenv "OMACS_STARTUP_REFUSE" "1")
        (setenv "OMACS_STARTUP_REPLAY" replay)
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq default-directory omacs-test-project-directory)
            (unwind-protect
                (progn
                  (omacs-toggle)
                  (setq session omacs-buffer-session)
                  (should (omacs-test-wait-until
                           (lambda () (eq (omacs-session-activity session) 'stopped))))
                  (omacs-composer-set-text session draft)
                  (let ((transcript (omacs-session-transcript-buffer session)))
                    (omacs-transcript-flush transcript)
                    (should (string-search reason (omacs-sessions-test--contents transcript)))
                    (should-not (string-search "[Restart omp]"
                                               (omacs-sessions-test--contents transcript)))
                    (should (string-search "[Start omp]" (omacs-sessions-test--contents transcript))))
                  (should-not (omacs-session-file session))
                  (should-error (omacs-resume) :type 'user-error)
                  (let ((failed (omacs-session-rpc session)))
                    (omacs-toggle)
                    (omacs-toggle)
                    (should (eq omacs-buffer-session session))
                    (should-not (eq failed (omacs-session-rpc session)))
                    (should (omacs-test-wait-until
                             (lambda () (eq (omacs-session-activity session) 'stopped)))))
                  (should (equal (with-temp-buffer
                                   (insert-file-contents attempts)
                                   (buffer-string))
                                 "attempt\nattempt\n"))
                  (setenv "OMACS_STARTUP_REFUSE" nil)
                  (let ((omacs-start-behavior 'ask)
                        questions)
                    (cl-letf (((symbol-function 'y-or-n-p)
                               (lambda (question) (push question questions) t)))
                      (omacs-composer-send))
                    (should (equal (nreverse questions)
                                   '("Omp has no saved session; start it again? "
                                     "Continue the last omp session in this project? "))))
                  (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
                  (should (equal (omacs-composer-text session) draft))
                  (should-not (omacs-test-received "prompt"))
                  (should (seq-contains-p (omacs-get (car (omacs-test-received)) "argv")
                                          "--continue")))
              (when session
                (omacs-test--cleanup-session session)
                (dolist (buffer (list (omacs-session-composer-buffer session)
                                      (omacs-session-transcript-buffer session)))
                  (when (buffer-live-p buffer) (kill-buffer buffer)))))))))))

(ert-deftest omacs-sessions-idle-stop-leaves-a-saved-row-and-toggle-starts-again ()
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-store (_dir)
      (let* ((root omacs-test-project-directory)
             (file (omacs-sessions-test--journal
                    (omacs-sessions-bucket-name root) "saved" root 100 "Idle journal"))
             (omacs-layout 'left)
             (omacs-start-behavior 'continue)
             (session (omacs-session-start root :resume file))
             next)
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq default-directory root)
            (unwind-protect
                (progn
                  (should (omacs-test-wait-until (lambda () (omacs-session-idle-p session))))
                  (should (equal (omacs-session-file session) file))
                  (omacs-toggle)
                  (let ((omacs-idle-timeout 0.05))
                    (omacs-toggle)
                    ;; Batch Emacs does not redisplay to deliver this window hook.
                    (run-hook-with-args 'window-state-change-functions (selected-frame))
                    (should (omacs-test-wait-until
                             (lambda () (eq (omacs-session-activity session) 'stopped)))))
                  (cl-letf (((symbol-function 'omacs-sessions--lease-report) #'ignore)
                            ((symbol-function 'completing-read)
                             (lambda (_prompt table &rest _)
                               (let* ((choices (all-completions "" table))
                                      (metadata (completion-metadata "" table nil))
                                      (group (completion-metadata-get metadata 'group-function)))
                                 (should (equal choices '("Idle journal")))
                                 (should (equal (funcall group (car choices) nil) "Saved"))
                                 (signal 'quit nil)))))
                    (should (eq (condition-case nil (omacs-resume) (quit 'cancelled))
                                'cancelled)))
                  (omacs-toggle)
                  (setq next omacs-buffer-session)
                  (should-not (eq next session))
                  (should (omacs-test-wait-until (lambda () (omacs-test-ready-p next))))
                  (let* ((launches (seq-filter (lambda (frame) (omacs-get frame "argv"))
                                               (omacs-test-received)))
                         (argv (omacs-get (cadr launches) "argv")))
                    (should (= (length launches) 2))
                    (should (seq-contains-p argv "--continue"))
                    (should-not (seq-contains-p argv "--resume"))))
              (dolist (owned (delq nil (list session next)))
                (omacs-test--cleanup-session owned)
                (let ((composer (omacs-session-composer-buffer owned))
                      (transcript (omacs-session-transcript-buffer owned)))
                  (when (buffer-live-p composer) (kill-buffer composer))
                  (when (buffer-live-p transcript) (kill-buffer transcript)))))))))))

(defun omacs-sessions-test--dispose (&rest sessions)
  "Stop SESSIONS and kill their two views."
  (dolist (session (delq nil sessions))
    (omacs-test--cleanup-session session)
    (dolist (buffer (list (omacs-session-composer-buffer session)
                          (omacs-session-transcript-buffer session)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun omacs-sessions-test--launches ()
  "Return the argument lists of the omp processes started so far, oldest first."
  (seq-keep (lambda (frame)
              (when-let* ((argv (omacs-get frame "argv")))
                (append argv nil)))
            (omacs-test-received)))

(ert-deftest omacs-sessions-single-conversation-opens-other-processes ()
  (omacs-test-with-replay ("sessions-owner.jsonl")
    (omacs-sessions-test--with-store (_dir)
      (let* ((root omacs-test-project-directory)
             (file (omacs-sessions-test--journal
                    (omacs-sessions-bucket-name root) "saved-target" root 100 "Saved target"))
             (session (omacs-session-start root))
             (composer (omacs-composer-buffer session t))
             (connection (omacs-session-rpc session))
             shown)
        (unwind-protect
            (progn
              (should (omacs-test-wait-until (lambda () (omacs-session-idle-p session))))
              (let ((id (omacs-session-id session))
                    (journal (omacs-session-file session)))
                (should (stringp id))
                (should (stringp journal))
                (should-not (omacs-session-single-conversation-p session))
                (omacs-session-put session :single-conversation t)
                (omacs-composer-set-text session "Keep my draft")
                (should (omacs-session-single-conversation-p session))
                (cl-letf (((symbol-function 'omacs-show-conversation)
                           (lambda (opened) (setq shown opened)))
                          ((symbol-function 'omacs-sessions-leases)
                           (lambda (_) (make-hash-table :test #'equal)))
                          ((symbol-function 'omacs-sessions-lease) (lambda (_) 'free))
                          ((symbol-function 'completing-read) (lambda (&rest _) "Saved target")))
                  (let ((new (with-current-buffer composer (omacs-new-session))))
                    (should (eq new shown))
                    (should-not (eq new session))
                    (should (omacs-test-wait-until (lambda () (omacs-session-idle-p new))))
                    (should-not (eq connection (omacs-session-rpc new))))
                  (let ((resumed (with-current-buffer composer (omacs-resume))))
                    (should (eq resumed shown))
                    (should-not (eq resumed session))
                    (should (omacs-test-wait-until (lambda () (omacs-session-idle-p resumed))))
                    (should-not (eq connection (omacs-session-rpc resumed)))))
                (let ((launches (omacs-sessions-test--launches)))
                  (should (= 3 (length launches)))
                  (should-not (member "--resume" (nth 1 launches)))
                  (should (equal (cadr (member "--resume" (nth 2 launches))) file)))
                (should (omacs-session-live-p session))
                (should (eq connection (omacs-session-rpc session)))
                (should (equal id (omacs-session-id session)))
                (should (equal journal (omacs-session-file session)))
                (should (equal (omacs-composer-text session) "Keep my draft"))
                (should-not (omacs-test-received "new_session"))
                (should-not (omacs-test-received "switch_session"))))
          (kill-buffer composer))))))

(ert-deftest omacs-sessions-open-hook-claims-before-either-default-opener ()
  (omacs-test-with-replay ("sessions-owner.jsonl")
    (omacs-sessions-test--with-store (_dir)
      (let* ((root omacs-test-project-directory)
             (file (omacs-sessions-test--journal
                    (omacs-sessions-bucket-name root) "claim-this" root 100 "Claim this"))
             seen
             (omacs-sessions-open-functions
              (list (lambda (journal source)
                      (push (list 'pass source journal) seen)
                      nil)
                    (lambda (journal source)
                      (push (list 'claim source journal) seen)
                      t)
                    (lambda (&rest _) (ert-fail "A claim did not stop the hook")))))
        (cl-letf (((symbol-function 'omacs-project-root) (lambda () root))
                  ((symbol-function 'completing-read) (lambda (&rest _) "Claim this"))
                  ((symbol-function 'omacs-show-conversation)
                   (lambda (&rest _) (ert-fail "The picker displayed the claimed session itself")))
                  ((symbol-function 'omacs-sessions-leases) (lambda (_) (make-hash-table :test #'equal)))
                  ((symbol-function 'omacs-sessions-lease)
                   (lambda (_) (ert-fail "The picker tried the default opener"))))
          (should-not (omacs-resume))
          (should-not (omacs-sessions-reopen root file)))
        (should (equal seen `((claim reopen ,file) (pass reopen ,file)
                              (claim picker ,file) (pass picker ,file))))
        (should-not (omacs-test-received))))))

(cl-defmacro omacs-sessions-test--with-last-session ((root file) &body body)
  "Run BODY as an Emacs without conversations that re-opens the last one.
Bind ROOT to the test project and FILE to an existing session file in it."
  (declare (indent 1))
  `(let* ((,root omacs-test-project-directory)
          (,file (expand-file-name "../saved.jsonl" ,root))
          (omacs-session--registry nil)
          (omacs-sessions--last-noted nil)
          (omacs-sessions--reopen-scheduled nil)
          (omacs-last-session-file (expand-file-name "../last-session" ,root))
          (omacs-reopen-last-session t)
          (omacs-layout 'left))
     (write-region "" nil ,file nil 'silent)
     (save-window-excursion
       ,@body)))

(defun omacs-sessions-test--note (root file &optional pid label)
  "Write ROOT and FILE down as the last conversation of the Emacs process PID.
Without PID, it is this Emacs.  LABEL names its session; it has a default."
  (write-region (json-serialize (vector root file (or pid (emacs-pid)) (or label "noted")))
                nil omacs-last-session-file nil 'silent))

(defun omacs-sessions-test--noted ()
  "Return the root and the session file written down as the last conversation."
  (take 2 (omacs-sessions--last-record)))

(defun omacs-sessions-test--ended-process ()
  "Return the number of a process that has run and is gone."
  (let* ((process (start-process "omacs-test-gone" nil "true"))
         (pid (process-id process)))
    (should (omacs-test-wait-until (lambda () (not (process-live-p process)))))
    (should (omacs-test-wait-until (lambda () (not (process-attributes pid)))))
    pid))

(defun omacs-sessions-test--other-emacs ()
  "Start another Emacs that stays for a while, and return its process."
  (let ((process (start-process "omacs-test-other-emacs" nil
                                (expand-file-name invocation-name invocation-directory)
                                "-Q" "--batch" "--eval" "(sleep-for 60)")))
    ;; The system names the process after its program once it has started it.
    (should (omacs-test-wait-until
             (lambda () (omacs-sessions--other-emacs-p (process-id process)))))
    process))

(ert-deftest omacs-sessions-reopens-the-conversation-shown-last ()
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let ((omacs-default-model "example/model-for-new-sessions")
            first second reused)
        (unwind-protect
            (progn
              ;; One Emacs shows a conversation and goes away.
              (setq first (omacs-session-start root :resume file))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p first))))
              (should (equal (omacs-sessions--last-record)
                             (list root file (emacs-pid) (omacs-session-label first))))
              (omacs-test--cleanup-session first)
              ;; The next Emacs knows no conversation and has written nothing.
              ;; The system gave the number of the first to another program.
              (setq omacs-session--registry nil
                    omacs-sessions--last-noted nil
                    reused (start-process "omacs-test-reused" nil "sleep" "60"))
              ;; It was the second conversation of its project there.
              (omacs-sessions-test--note root file (process-id reused) "kept<2>")
              ;; The next one has no conversation yet: the same one comes back.
              (setq second (omacs-sessions-reopen-last))
              (should second)
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p second))))
              (should (equal (omacs-session-root second) root))
              (should (equal (omacs-session-file second) file))
              (should (get-buffer-window (omacs-session-transcript-buffer second)))
              ;; Under its name, by which saved windows know its buffers.
              (should (equal (omacs-session-label second) "kept<2>"))
              ;; As after a restart, the session file decides the model.
              (pcase-let ((`(,started ,reopened) (omacs-sessions-test--launches)))
                (should (member "--model" started))
                (should (equal (cadr (member "--resume" reopened)) file))
                (should-not (member "--model" reopened)))
              ;; The conversation is now written down as open in this Emacs.
              (should (= (nth 2 (omacs-sessions--last-record)) (emacs-pid)))
              ;; Nothing is re-opened next to a conversation that exists.
              (should-not (omacs-sessions-reopen-last))
              (should (= 2 (length (omacs-sessions-test--launches)))))
          (when reused (delete-process reused))
          (omacs-sessions-test--dispose first second))))))

(ert-deftest omacs-sessions-reopens-nothing-without-a-usable-last-conversation ()
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let ((other-emacs (omacs-sessions-test--other-emacs)))
        (unwind-protect
            (progn
              ;; Nothing is written down.
              (should-not (omacs-sessions-reopen-last))
              ;; Another Emacs shows the conversation.  omp gives no lease
              ;; for that before the first write.
              (omacs-sessions-test--note root file (process-id other-emacs))
              (cl-letf (((symbol-function 'omacs-sessions-leases)
                         (lambda (_files) (ert-fail "The lease was asked for"))))
                (should-not (omacs-sessions-reopen-last))
                ;; Nor does a saved session that names the conversation
                ;; start it, as a second Emacs beside the first loads one.
                (should-not (omacs-sessions-reopen root file :label "kept")))
              ;; Another omp has the session open.
              (omacs-sessions-test--note root file)
              (cl-letf (((symbol-function 'omacs-sessions-leases)
                         (lambda (files)
                           (let ((leases (make-hash-table :test #'equal)))
                             (puthash (car files) 'held leases)
                             leases))))
                (should-not (omacs-sessions-reopen-last)))
              ;; The project is gone.
              (omacs-sessions-test--note (expand-file-name "../gone/" root) file)
              (should-not (omacs-sessions-reopen-last))
              ;; A remote name is refused without a connection attempt.
              (omacs-sessions-test--note root "/ssh:example.invalid:/tmp/saved.jsonl")
              (should-not (omacs-sessions-reopen-last))
              (omacs-sessions-test--note "/ssh:example.invalid:/tmp/project/" file)
              (should-not (omacs-sessions-reopen-last))
              ;; The state file is damaged.
              (write-region "[\"half" nil omacs-last-session-file nil 'silent)
              (should-not (omacs-sessions-reopen-last))
              ;; In none of these cases was omp started.
              (should-not (omacs-sessions-test--launches))
              (should-not (omacs-sessions t)))
          (delete-process other-emacs))))))

(ert-deftest omacs-sessions-reopens-a-conversation-that-said-nothing-as-a-new-one ()
  ;; omp names a session file when a conversation starts and writes it
  ;; with the first message.  Emacs was left before that.
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let ((omacs-default-model "example/model-for-new-sessions")
            (unwritten (concat file ".unwritten"))
            session other)
        (unwind-protect
            (progn
              (omacs-sessions-test--note root unwritten)
              (setq session (omacs-sessions-reopen-last))
              (should session)
              (should (equal (omacs-session-root session) root))
              (should (get-buffer-window (omacs-session-transcript-buffer session)))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              ;; There is nothing to resume: a new session, with the
              ;; defaults for new sessions.
              (pcase-let ((`(,launched) (omacs-sessions-test--launches)))
                (should-not (member "--resume" launched))
                (should (member "example/model-for-new-sessions" launched)))
              ;; Asked again, it is that session, whatever file was named.
              ;; Other tests leave buffers that hold labels, so take its own.
              (let* ((label (omacs-session-label session))
                     (other-label (concat label " other")))
                (should (eq (omacs-sessions-reopen root unwritten :label label) session))
                (should (eq (omacs-sessions-reopen root nil :label label) session))
                (should (equal (omacs-sessions t) (list session)))
                ;; Another label is another conversation of the project.
                (setq other (omacs-sessions-reopen root unwritten :label other-label))
                (should-not (eq other session))
                (should (equal (omacs-session-label other) other-label))))
          (omacs-sessions-test--dispose session other))))))

(ert-deftest omacs-sessions-reopen-uses-a-session-of-the-same-file-again ()
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let ((continued (concat file ".continued"))
            (other-emacs (omacs-sessions-test--other-emacs))
            session)
        (unwind-protect
            (progn
              ;; Another Emacs shows another conversation: that holds nothing back.
              (omacs-sessions-test--note root (concat file ".other") (process-id other-emacs))
              (setq session (omacs-sessions-reopen root file :label "kept"))
              (should (equal (omacs-session-label session) "kept"))
              ;; The two buffers of a conversation ask one after the other.
              (should (eq (omacs-sessions-reopen root file :label "kept") session))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              (should (equal (cadr (member "--resume" (car (omacs-sessions-test--launches))))
                             file))
              ;; A conversation that runs here is used, whatever is written down.
              (omacs-sessions-test--note root file (process-id other-emacs))
              (should (eq (omacs-sessions-reopen root file) session))
              ;; omp may move a resumed conversation to a file beside it.
              (write-region "" nil continued nil 'silent)
              (setf (omacs-session-file session) continued)
              (should (eq (omacs-sessions-reopen root file) session))
              ;; A name that is not of this machine starts nothing.
              (should-not (omacs-sessions-reopen "/ssh:example.invalid:/tmp/p/" nil))
              (should-not (omacs-sessions-reopen root "relative.jsonl"))
              (should (equal (omacs-sessions t) (list session)))
              (should (= 1 (length (omacs-sessions-test--launches)))))
          (delete-process other-emacs)
          (omacs-sessions-test--dispose session))))))

(ert-deftest omacs-sessions-reopen-asked-twice-at-once-starts-one-session ()
  ;; A saved Doom session and the record of the last conversation both name
  ;; a conversation.  Emacs waits for omp's answer about the lease, and the
  ;; timer of the other one runs during that wait.
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let ((ask-omp (symbol-function 'omacs-sessions-leases))
            waited other session)
        (unwind-protect
            (cl-letf (((symbol-function 'omacs-sessions-leases)
                       (lambda (files)
                         (unless waited
                           (setq waited t
                                 other (omacs-sessions-reopen root file :label "kept")))
                         (funcall ask-omp files))))
              (setq session (omacs-sessions-reopen root file :label "kept"))
              (should other)
              (should (eq session other))
              (should (equal (omacs-sessions t) (list session)))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              (should (= 1 (length (omacs-sessions-test--launches)))))
          (apply #'omacs-sessions-test--dispose (omacs-sessions t)))))))

(ert-deftest omacs-sessions-reopen-revives-a-stopped-conversation-in-its-buffers ()
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let (session transcript)
        (unwind-protect
            (progn
              (setq session (omacs-sessions-reopen root file :label "kept")
                    transcript (omacs-transcript-buffer session t))
              (omacs-composer-buffer session t)
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              (omacs-composer-set-text session "An unsent draft")
              ;; The user stops it: the session is forgotten, its buffers stay
              ;; and keep their names.
              (omacs-kill-session session)
              (should (omacs-test-wait-until (lambda () (not (omacs-sessions t)))))
              (should (buffer-live-p transcript))
              ;; Re-opened, it is that conversation again, running, in the
              ;; buffers that saved windows know.  No second one is started.
              (should (eq (omacs-sessions-reopen root file :label "kept") session))
              (should (omacs-session-live-p session))
              (should (equal (omacs-sessions t) (list session)))
              (should (eq (omacs-transcript-buffer session) transcript))
              (should (equal (omacs-composer-text session) "An unsent draft"))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              (pcase-let ((`(,_first ,again) (omacs-sessions-test--launches)))
                (should (equal (cadr (member "--resume" again)) file)))
              (should (= 2 (length (omacs-sessions-test--launches)))))
          (omacs-sessions-test--dispose session))))))

(ert-deftest omacs-sessions-reopen-leaves-a-stopped-conversation-that-another-omp-holds ()
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let (session asked)
        (unwind-protect
            (progn
              (setq session (omacs-sessions-reopen root file :label "kept"))
              (omacs-transcript-buffer session t)
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              ;; While it runs here, its omp may hold the lease itself:
              ;; nobody is asked.
              (cl-letf (((symbol-function 'omacs-sessions-leases)
                         (lambda (_files) (ert-fail "The lease was asked for"))))
                (should (eq (omacs-sessions-reopen root file) session)))
              (omacs-kill-session session)
              (should (omacs-test-wait-until (lambda () (not (omacs-sessions t)))))
              ;; Another omp took the conversation up meanwhile.  No second
              ;; omp is run on its session file.
              (cl-letf (((symbol-function 'omacs-sessions-leases)
                         (lambda (files)
                           (let ((leases (make-hash-table :test #'equal)))
                             (setq asked files)
                             (puthash (car files) 'held leases)
                             leases))))
                (should-not (omacs-sessions-reopen root file :label "kept")))
              (should (equal asked (list file)))
              (should-not (omacs-session-live-p session))
              (should-not (omacs-sessions t))
              (should (= 1 (length (omacs-sessions-test--launches)))))
          (omacs-sessions-test--dispose session))))))

(ert-deftest omacs-sessions-notes-the-conversation-shown-last ()
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let ((other (expand-file-name "../other.jsonl" root))
            (omacs-reopen-last-session nil)
            first second)
        (write-region "" nil other nil 'silent)
        (unwind-protect
            (progn
              ;; Not asked to, omacs writes nothing down.
              (setq first (omacs-session-start root :resume file))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p first))))
              (should-not (file-exists-p omacs-last-session-file))
              ;; Asked to, it notes the conversation shown most recently.
              (setq omacs-reopen-last-session t)
              (setq second (omacs-session-start root :resume other))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p second))))
              (should (equal (omacs-sessions-test--noted) (list root other)))
              (omacs-session-set-current first)
              (should (equal (omacs-sessions-test--noted) (list root file)))
              ;; A conversation the user stops is not one to re-open.
              (omacs-kill-session first)
              (should (omacs-test-wait-until
                       (lambda () (not (memq first (omacs-sessions t))))))
              (should (equal (omacs-sessions-test--noted) (list root other)))
              (omacs-kill-session second)
              (should (omacs-test-wait-until (lambda () (not (omacs-sessions t)))))
              (should-not (file-exists-p omacs-last-session-file)))
          (omacs-sessions-test--dispose first second))))))

(ert-deftest omacs-sessions-reopens-after-startup-once-and-only-when-asked ()
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let (idle session)
        (omacs-sessions-test--note root file (omacs-sessions-test--ended-process))
        (unwind-protect
            (cl-letf (((symbol-function 'run-with-idle-timer)
                       (lambda (_seconds _repeat function &rest _)
                         (push function idle))))
              (cl-flet ((start-emacs ()
                          ;; The test runs in a batch Emacs, where nothing is re-opened.
                          (let ((noninteractive nil))
                            (omacs-sessions-reopen-last-after-startup))))
                (omacs-sessions-reopen-last-after-startup)
                (should-not idle)
                ;; Not asked to, the startup of Emacs re-opens nothing.
                (let ((omacs-reopen-last-session nil))
                  (start-emacs))
                (should-not idle)
                ;; Asked to, it waits for an idle Emacs, and it does so once.
                (start-emacs)
                (start-emacs)
                (should (= 1 (length idle))))
              (should-not (omacs-sessions t))
              ;; An omp that cannot be run is reported, not signaled.
              (let ((omacs-omp-program (expand-file-name "../no-such-omp" root)))
                (should (string-search "could not re-open" (funcall (car idle)))))
              (should-not (omacs-sessions t))
              (setq session (funcall (car idle)))
              (should (equal (omacs-session-file session) file)))
          (omacs-sessions-test--dispose session))))))

(defun omacs-sessions-test--pending-reopens ()
  "Return the idle timers that would re-open the last conversation."
  (seq-filter (lambda (timer)
                (memq (timer--function timer)
                      '(omacs-sessions--reopen-last-for-client
                        omacs-sessions--reopen-last-reporting)))
              timer-idle-list))

(ert-deftest omacs-sessions-reopens-nothing-in-an-emacs-asked-for-a-file ()
  (require 'server)
  (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
    (omacs-sessions-test--with-last-session (root file)
      (let ((asked (find-file-noselect (expand-file-name "asked.txt" root)))
            (listing (dired-noselect root))
            (server-after-make-frame-hook nil)
            (server-switch-hook nil)
            (omacs-sessions--client-timer nil))
        (omacs-sessions-test--note root file (omacs-sessions-test--ended-process))
        (unwind-protect
            (cl-flet ((start-emacs (daemon)
                        (let ((noninteractive nil)
                              (omacs-sessions--reopen-scheduled nil))
                          (cl-letf (((symbol-function 'daemonp) (lambda () daemon)))
                            (omacs-sessions-reopen-last-after-startup)))))
              ;; The command line named a file or a directory: Emacs shows
              ;; that only.
              (switch-to-buffer asked)
              (start-emacs nil)
              (switch-to-buffer listing)
              (start-emacs nil)
              (should-not (omacs-sessions-test--pending-reopens))
              ;; Asked for nothing, it re-opens the conversation.
              (switch-to-buffer (get-buffer-create "*scratch*"))
              (start-emacs nil)
              (should (= 1 (length (omacs-sessions-test--pending-reopens))))
              (mapc #'cancel-timer (omacs-sessions-test--pending-reopens))
              ;; A daemon waits for a client.  The server shows the files of
              ;; a client after the hook for its frame, and says that it did.
              (start-emacs t)
              (should-not (omacs-sessions-test--pending-reopens))
              (run-hooks 'server-after-make-frame-hook)
              (run-hooks 'server-switch-hook)
              (should-not (omacs-sessions-test--pending-reopens))
              ;; The first client that asks for no file gets the conversation.
              (run-hooks 'server-after-make-frame-hook)
              (should (= 1 (length (omacs-sessions-test--pending-reopens))))
              ;; It is re-opened once: later clients get nothing.
              (cl-letf (((symbol-function 'omacs-sessions--reopen-last-reporting) #'ignore))
                (timer-event-handler (car (omacs-sessions-test--pending-reopens))))
              (run-hooks 'server-after-make-frame-hook)
              (should-not (omacs-sessions-test--pending-reopens)))
          (mapc #'cancel-timer (omacs-sessions-test--pending-reopens))
          (kill-buffer asked)
          (kill-buffer listing))))))

(defun omacs-sessions-test--refuse-first-switch (file)
  ;; Derive one rejected switch and give its picker the recorded role rows.
  (let* ((source (getenv "OMACS_FAKE_FIXTURE"))
         (replay (expand-file-name "model-refusal.jsonl" default-directory))
         (picker (seq-find
                  (lambda (frame) (equal (omacs-get frame "data" "rows" 0 "role") "smol"))
                  (omacs-test-fixture-frames "prompt-lifecycle-main.jsonl" "in"))))
    (should picker)
    (with-temp-buffer
      (insert-file-contents source)
      (goto-char (point-min))
      (should (re-search-forward "^.*\"dir\":\"out\".*\"type\":\"switch_session\"" nil t))
      (beginning-of-line)
      (insert
       (json-serialize `(:t 0 :dir "out" :frame (:type "switch_session" :id "refusal" :sessionPath ,file)))
       "\n"
       (json-serialize '(:t 0 :dir "in" :frame
                            (:type "response" :id "refusal" :command "switch_session" :success :false
                                   :error "Could not restore model old/removed")) :false-object :false)
       "\n"
       (json-serialize `(:t 0 :dir "out" :frame
                            (:type "get_model_picker" :id ,(omacs-get picker "id"))))
       "\n"
       (json-serialize `(:t 0 :dir "in" :frame ,picker) :null-object nil)
       "\n")
      (write-region (point-min) (point-max) replay nil 'silent))
    (setenv "OMACS_FAKE_FIXTURE" replay)))

(defun omacs-sessions-test--exercise-switch (refusal)
  (omacs-test-with-replay ("sessions-run.jsonl")
    (omacs-sessions-test--with-store (_dir)
      (let* ((root omacs-test-project-directory)
             (bucket (omacs-sessions-bucket-name root))
             (saved (omacs-sessions-test--journal bucket "saved-user" root 100 "Saved target"))
             resyncs (model "@smol openai-codex/gpt-6.1-sol"))
        (when refusal (omacs-sessions-test--refuse-first-switch saved))
        (let* ((session (omacs-session-start root))
               (omacs-buffer-session session)
               (connection (omacs-session-rpc session))
               (omacs-session-change-functions
                (list (lambda (_ what data) (when (eq what 'resync) (push data resyncs))))))
          (cl-letf (((symbol-function 'omacs-show-conversation) #'ignore)
                    ((symbol-function 'omacs-sessions--lease-report) #'ignore)
                    ((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'completing-read)
                     (lambda (prompt table &rest _)
                       (if (equal prompt "Resume omp session: ") "Saved target"
                         (should (string-search "old/removed" prompt))
                         (should (member model (all-completions "" table)))
                         model))))
            (should (omacs-test-wait-until (lambda () (omacs-session-idle-p session))))
            (let ((initial-id (omacs-session-id session)))
              (should (eq (omacs-new-session) session))
              (should (omacs-test-wait-until (lambda () (equal resyncs '(end history start)))))
              (should-not (equal initial-id (omacs-session-id session))))
            (let ((expected-id (omacs-session-id session))
                  (expected-file (omacs-session-file session))
                  (ticket (omacs-session-prompt session "Reply exactly pong. Do not call tools or delegate.")))
              (should (omacs-test-wait-until
                       (lambda ()
                         (and (eq (omacs-ticket-state ticket) 'completed) (omacs-session-idle-p session)))))
              (omacs-session-request session "set_label" '(:entryId "3c960b73" :label "test"))
              (omacs-session-request session "fork")
              (should (omacs-test-wait-until (lambda () (= (length resyncs) 6))))
              (should-not (equal expected-id (omacs-session-id session)))
              (should (eq (omacs-resume) session))
              (should (omacs-test-wait-until
                       (lambda () (equal resyncs '(end history start end history start end history start)))))
              (should (equal expected-id (omacs-session-id session)))
              (should (equal expected-file (omacs-session-file session)))
              (should (eq connection (omacs-session-rpc session)))
              (should (omacs-session-messages session))
              (should (= (length (omacs-test-received "get_messages_page")) 3))
              (let ((switches (omacs-test-received "switch_session")))
                (should (equal (omacs-get (car switches) "sessionPath") saved))
                (should-not (omacs-get (car switches) "provider"))
                (should (= (length switches) (if refusal 2 1)))
                (when refusal
                  (should (equal (omacs-get (cadr switches) "sessionPath") saved))
                  (should (equal (omacs-get (cadr switches) "provider") "openai-codex"))
                  (should (equal (omacs-get (cadr switches) "modelId") "gpt-6.1-sol"))
                  (should (eq (gethash "role" (cadr switches) 'absent) 'absent))))
              (should-not (omacs-test-received "set_model")))))))))

(ert-deftest omacs-sessions-new-and-resume-reuse-the-idle-connection ()
  (omacs-sessions-test--exercise-switch nil))

(ert-deftest omacs-sessions-resume-retries-with-selected-model-after-refusal ()
  (omacs-sessions-test--exercise-switch t))

(defconst omacs-sessions-test--prompt "Reply exactly pong. Do not call tools or delegate.")
(defconst omacs-sessions-test--prompt-id "3c960b73")
(defconst omacs-sessions-test--draft "Keep this unsent draft")

(defun omacs-sessions-test--idle (session)
  (should (omacs-test-wait-until (lambda () (omacs-session-idle-p session)))))

(defun omacs-sessions-test--run-first-turn (session)
  (omacs-sessions-test--idle session)
  (omacs-session-request session "new_session")
  (omacs-sessions-test--idle session)
  (let ((ticket (omacs-session-prompt session omacs-sessions-test--prompt)))
    (should (omacs-test-wait-until
             (lambda () (eq (omacs-ticket-state ticket) 'completed))))
    (omacs-sessions-test--idle session)))

(defun omacs-sessions-test--contents (buffer)
  (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max))))

(defun omacs-sessions-test--wait-text (buffer text)
  (should (omacs-test-wait-until
           (lambda () (string-search text (omacs-sessions-test--contents buffer))))))

(defun omacs-sessions-test--at-text (text)
  (goto-char (point-min))
  (should (search-forward text nil t))
  (beginning-of-line))

(defun omacs-sessions-test--tree-key (tree text key &optional yes)
  (with-current-buffer tree
    (omacs-sessions-test--at-text text)
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (prompt)
                 (should (string-match-p "project files stay unchanged" prompt))
                 yes)))
      (call-interactively (key-binding (kbd key))))))

(defun omacs-sessions-test--last-wire (command entry)
  (let ((frame (car (last (omacs-test-received command)))))
    (should frame)
    (should (equal (omacs-get frame "entryId") entry))
    frame))

(defun omacs-sessions-test--set-draft (session)
  (omacs-composer-buffer session t)
  (omacs-composer-set-text session omacs-sessions-test--draft))

(ert-deftest omacs-sessions-tree-label-fork-rewind-and-branch ()
  (omacs-test-with-session (session "sessions-run.jsonl")
    (omacs-sessions-test--run-first-turn session)
    (let* ((file (omacs-session-file session))
           (identity (omacs-session-id session))
           (connection (omacs-session-rpc session))
           (sentinel (omacs-sessions-test--write
                      (expand-file-name "keep.txt" omacs-test-project-directory) "unchanged\n"))
           (tree (save-window-excursion (omacs-tree session))))
      (unwind-protect
          (progn
            (omacs-sessions-test--wait-text tree omacs-sessions-test--prompt)
            (should (equal (omacs-sessions-test--contents tree)
                           (concat "- " omacs-sessions-test--prompt "\n  Current leaf\n")))
            (should (buffer-local-value 'buffer-read-only tree))
            (should (omacs-test-received "get_tree"))
            (omacs-sessions-test--set-draft session)
            (let ((pages (length (omacs-test-received "get_messages_page"))))
              (dolist (label '("start" ""))
                (with-current-buffer tree
                  (omacs-sessions-test--at-text omacs-sessions-test--prompt)
                  (cl-letf (((symbol-function 'read-string)
                             (lambda (_prompt initial &rest _)
                               (should (equal initial (unless (equal label "start") "start")))
                               label)))
                    (call-interactively (key-binding (kbd "L")))))
                (should (omacs-test-wait-until
                         (lambda ()
                           (string-prefix-p (if (equal label "start") "- [start]" "- Reply")
                                            (omacs-sessions-test--contents tree)))))
                (let ((label-frame (omacs-sessions-test--last-wire
                                    "set_label" omacs-sessions-test--prompt-id)))
                  (if (equal label "start")
                      (should (equal (omacs-get label-frame "label") "start"))
                    (should (eq (gethash "label" label-frame 'absent) 'absent)))))
              (should (= pages (length (omacs-test-received "get_messages_page")))))
            (omacs-sessions-test--tree-key tree omacs-sessions-test--prompt "F" t)
            (omacs-sessions-test--idle session)
            (omacs-sessions-test--last-wire "fork" omacs-sessions-test--prompt-id)
            (should (equal (omacs-session-id session) "01a2194d-0796-756d-9dfb-e6b0a9eb8322"))
            (should-not (equal (omacs-session-file session) file))
            (should (equal (omacs-composer-text session) omacs-sessions-test--draft))
            (omacs-session-request session "switch_session" (list :sessionPath file))
            (omacs-sessions-test--idle session)
            ;; The first recorded navigation lands on the assistant entry.
            (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
              (omacs-rewind session "e7c10b11"))
            (omacs-sessions-test--idle session)
            (omacs-sessions-test--wait-text tree "Current leaf")
            (let ((queries (length (omacs-test-received "get_tree"))))
              (should (omacs-test-wait-until
                       (lambda ()
                         (with-current-buffer tree
                           (not omacs-sessions--tree-request)))))
              (omacs-sessions-test--tree-key tree omacs-sessions-test--prompt "RET")
              (omacs-sessions-test--idle session)
              (should (omacs-test-wait-until
                       (lambda () (> (length (omacs-test-received "get_tree")) queries)))))
            (let ((frame (omacs-sessions-test--last-wire "navigate_tree" omacs-sessions-test--prompt-id)))
              (should (null (gethash "summarize" frame 'missing))))
            (should (equal (omacs-session-id session) identity))
            (should-not (seq-find (lambda (message) (equal (omacs-message-role message) "user"))
                                  (omacs-session-messages session)))
            (should (equal (omacs-composer-text session)
                           (concat omacs-sessions-test--prompt "\n\n" omacs-sessions-test--draft)))
            (should (omacs-test-wait-until
                     (lambda ()
                       (string-prefix-p "Current leaf\n- Reply" (omacs-sessions-test--contents tree)))))
            (omacs-sessions-test--tree-key tree omacs-sessions-test--prompt "B")
            (should-not (omacs-test-received "branch"))
            (omacs-composer-set-text session omacs-sessions-test--draft)
            (with-current-buffer (omacs-composer-buffer session)
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (prompt)
                           (should (string-search "Branch conversation" prompt))
                           (should (string-search "project files stay unchanged" prompt))
                           t))
                        ((symbol-function 'completing-read)
                         (lambda (prompt table &rest _)
                           (should (string-search "Branch conversation from" prompt))
                           (should (eq (completion-metadata-get
                                        (completion-metadata "" table nil) 'category)
                                       'omacs-branch-message))
                           (let ((choices (all-completions "" table)))
                             (should (equal choices
                                            (list (concat "1. " omacs-sessions-test--prompt))))
                             (car choices)))))
                (call-interactively #'omacs-branch)))
            (omacs-sessions-test--idle session)
            (omacs-sessions-test--last-wire "branch" omacs-sessions-test--prompt-id)
            (should (equal (omacs-session-id session) "01a2194d-07f7-7284-b7a3-5b444a1cce7e"))
            (should (eq connection (omacs-session-rpc session)))
            (should (equal (omacs-composer-text session)
                           (concat omacs-sessions-test--prompt "\n\n" omacs-sessions-test--draft)))
            (with-temp-buffer
              (insert-file-contents sentinel)
              (should (equal (buffer-string) "unchanged\n"))))
        (kill-buffer tree)))))

(ert-deftest omacs-sessions-rewind-summarizes-from-transcript-user-message ()
  (omacs-test-with-session (session "sessions-summary-navigation.jsonl")
    (omacs-sessions-test--idle session)
    ;; The recording begins by forking an existing conversation to a scratch session.
    (omacs-session-request session "fork")
    (omacs-sessions-test--idle session)
    (let ((identity (omacs-session-id session))
          (transcript (omacs-transcript-buffer session t))
          (tree (save-window-excursion (omacs-tree session))))
      (unwind-protect
          (progn
            (omacs-sessions-test--wait-text tree "[start] Reply")
            (should (string-search "\n  - /plan\n" (omacs-sessions-test--contents tree)))
            (omacs-sessions-test--set-draft session)
            (with-current-buffer transcript
              (omacs-transcript-flush)
              (omacs-sessions-test--at-text omacs-sessions-test--prompt)
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (prompt)
                           (should (string-search "Summarize the abandoned branch?" prompt))
                           t)))
                (call-interactively #'omacs-rewind)))
            (omacs-sessions-test--idle session)
            (should (eq (omacs-get (omacs-sessions-test--last-wire
                                    "navigate_tree" omacs-sessions-test--prompt-id)
                                   "summarize")
                        t))
            (should (omacs-test-received "get_branch_messages"))
            (should (equal (omacs-session-id session) identity))
            (should (equal (omacs-composer-text session)
                           (concat omacs-sessions-test--prompt "\n\n" omacs-sessions-test--draft)))
            (omacs-transcript-flush transcript)
            (should (string-search "Branch summary" (omacs-sessions-test--contents transcript)))
            (should (seq-find (lambda (message)
                                (and (equal (omacs-message-role message) "branchSummary")
                                     (string-search "returned here" (omacs-get (omacs-message-data message)
                                                                              "summary"))))
                              (omacs-session-messages session)))
            (omacs-sessions-test--wait-text tree "\nCurrent leaf\n"))
        (kill-buffer tree)))))

(ert-deftest omacs-sessions-busy-fork-is-not-sent-and-rewind-refusal-is-reported ()
  (omacs-test-with-session (session "sessions-more.jsonl")
    (omacs-sessions-test--idle session)
    (dolist (params '((:op "create" :objective "Tiny probe" :token_budget 1000)
                      (:op "pause") (:op "drop")))
      (omacs-session-request session "goal" params))
    (omacs-session-prompt session "/plan")
    (should (omacs-test-wait-until (lambda () (eq (omacs-session-activity session) 'working))))
    (omacs-sessions-test--set-draft session)
    (let ((tree (save-window-excursion (omacs-tree session))))
      (unwind-protect
          (progn
            (omacs-sessions-test--wait-text tree omacs-sessions-test--prompt)
            (let* ((identity (omacs-session-id session))
                   (pages (length (omacs-test-received "get_messages_page")))
                   (contents (omacs-sessions-test--contents tree))
                   refusal
                   (omacs-session-change-functions
                    (cons (lambda (_ what data)
                            (when (and (eq what 'notice)
                                       (equal (plist-get data :source) "navigate_tree"))
                              (setq refusal (plist-get data :text))))
                          omacs-session-change-functions)))
              (let ((error (should-error
                            (omacs-sessions-test--tree-key tree omacs-sessions-test--prompt "F" t)
                            :type 'user-error)))
                (should (string-search "busy" (error-message-string error))))
              (should-not (omacs-test-received "fork"))
              (omacs-sessions-test--tree-key tree omacs-sessions-test--prompt "RET" t)
              (should (omacs-test-wait-until (lambda () refusal)))
              (should (string-search "Cannot navigate the session tree" refusal))
              (omacs-sessions-test--last-wire "navigate_tree" omacs-sessions-test--prompt-id)
              (should (equal (omacs-session-id session) identity))
              (should (= pages (length (omacs-test-received "get_messages_page"))))
              (should (equal (omacs-composer-text session) omacs-sessions-test--draft))
              (should (equal (omacs-sessions-test--contents tree) contents))))
        (kill-buffer tree)))))

(defun omacs-sessions-test--captured-ask-answer ()
  (seq-some
   (lambda (frame)
     (when (and (equal (omacs-get frame "type") "message_end")
                (equal (omacs-get frame "message" "toolName") "ask"))
       (omacs-get frame "message")))
   (omacs-test-fixture-frames "host-ui-forms.jsonl" "in")))

(defun omacs-sessions-test--ask-leaf-snapshot ()
  (let* ((data (seq-some
                (lambda (frame)
                  (when (equal (omacs-get frame "id") "probe-7") (omacs-get frame "data")))
                (omacs-test-fixture-frames "sessions-run.jsonl" "in")))
         (answer (omacs-sessions-test--captured-ask-answer))
         (entry (make-hash-table :test #'equal))
         (leaf "test-ask-answer"))
    (should answer)
    (puthash "id" leaf entry)
    (puthash "type" "message" entry)
    (puthash "parentId" (omacs-get data "leafId") entry)
    (puthash "message" answer entry)
    (list :entries (vconcat (omacs-get data "entries") (vector entry)) :leafId leaf)))

(defun omacs-sessions-test--refusal-replay ()
  ;; Keep the recorded first turn.  Add the captured answer as a tree leaf
  ;; and exercise the upstream reply shapes absent from the capture corpus.
  (let ((source (getenv "OMACS_FAKE_FIXTURE"))
        (replay (expand-file-name "tree-refusals.jsonl" default-directory)))
    (with-temp-buffer
      (insert-file-contents source)
      (goto-char (point-min))
      (should (search-forward "\"id\":\"probe-16\",\"type\":\"set_label\"" nil t))
      (delete-region (line-beginning-position) (point-max))
      (dolist (record
               `(("out" :type "get_entries" :id "test-entries")
                 ("in" :type "response" :command "get_entries" :id "test-entries"
                  :success t :data ,(omacs-sessions-test--ask-leaf-snapshot))
                 ("out" :type "navigate_tree" :id "test-ask")
                 ("in" :type "response" :command "navigate_tree" :id "test-ask" :success :false
                  :code "ask_reanswer_unsupported"
                  :error "Re-answering an ask is not available over RPC; select another entry")
                 ("out" :type "fork" :id "test-busy")
                 ("in" :type "response" :command "fork" :id "test-busy" :success :false
                  :code "session_busy" :error "Cannot fork while session maintenance or user work is still running")
                 ("out" :type "branch" :id "test-cancel")
                 ("in" :type "response" :command "branch" :id "test-cancel" :success t
                  :data (:cancelled t :text "Do not insert text from a vetoed transition"))
                 ("out" :type "navigate_tree" :id "test-summary")
                 ("out" :type "abort_branch_summary" :id "test-abort")
                 ("in" :type "response" :command "abort_branch_summary" :id "test-abort" :success t)
                 ("in" :type "response" :command "navigate_tree" :id "test-summary" :success t
                  :data (:cancelled t :aborted t))))
        (insert (decode-coding-string
                 (json-serialize (list :t 0 :dir (car record) :frame (cdr record))
                                 :null-object nil :false-object :false)
                 'utf-8-unix)
                "\n"))
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region (point-min) (point-max) replay nil 'silent)))
    (setenv "OMACS_FAKE_FIXTURE" replay)))

(ert-deftest omacs-sessions-tree-refusals-and-aborted-summary-do-not-move-conversation ()
  (omacs-test-with-replay ("sessions-run.jsonl")
    (omacs-sessions-test--refusal-replay)
    (let ((session (omacs-session-start default-directory)))
      (omacs-sessions-test--run-first-turn session)
      (omacs-sessions-test--set-draft session)
      (let ((tree (save-window-excursion (omacs-tree session))))
        (unwind-protect
            (progn
              (omacs-sessions-test--wait-text tree "Current leaf · answered ask")
              (let* ((identity (omacs-session-id session))
                     (messages (omacs-session-messages session))
                     (pages (length (omacs-test-received "get_messages_page")))
                     (contents (omacs-sessions-test--contents tree))
                     notices
                     (omacs-session-change-functions
                      (cons (lambda (_ what data)
                              (when (eq what 'notice) (push (plist-get data :text) notices)))
                            omacs-session-change-functions)))
                (omacs-sessions-test--tree-key tree "answered ask" "RET")
                (omacs-sessions-test--idle session)
                (should (string-search "Re-answering an ask is not available" (car notices)))
                (omacs-sessions-test--last-wire "navigate_tree" "test-ask-answer")
                (omacs-sessions-test--tree-key tree omacs-sessions-test--prompt "F" t)
                (omacs-sessions-test--idle session)
                (should (string-search "Cannot fork while session maintenance" (car notices)))
                (omacs-sessions-test--last-wire "fork" omacs-sessions-test--prompt-id)
                (omacs-sessions-test--tree-key tree omacs-sessions-test--prompt "B" t)
                (omacs-sessions-test--idle session)
                (should (string-search "cancelled" (car notices)))
                (omacs-sessions-test--last-wire "branch" omacs-sessions-test--prompt-id)
                (omacs-sessions-test--tree-key tree omacs-sessions-test--prompt "RET" t)
                (omacs-interrupt session)
                (omacs-sessions-test--idle session)
                (should (omacs-test-received "abort_branch_summary"))
                (should (eq t (omacs-get (omacs-sessions-test--last-wire
                                           "navigate_tree" omacs-sessions-test--prompt-id)
                                          "summarize")))
                (should (string-search "cancelled" (car notices)))
                (should (equal (omacs-session-id session) identity))
                (should (eq (omacs-session-messages session) messages))
                (should (= pages (length (omacs-test-received "get_messages_page"))))
                (should (equal (omacs-composer-text session) omacs-sessions-test--draft))
                (should (equal (omacs-sessions-test--contents tree) contents))))
          (kill-buffer tree))))))

(provide 'omacs-sessions-test)
;;; omacs-sessions-test.el ends here
