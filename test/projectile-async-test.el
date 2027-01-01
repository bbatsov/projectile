;;; projectile-async-test.el --- Tests for asynchronous project indexing -*- lexical-binding: t -*-

;; Copyright © 2011-2026 Bozhidar Batsov

;; Author: Bozhidar Batsov <bozhidar@batsov.dev>

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see `http://www.gnu.org/licenses/'.

;;; Commentary:

;; Tests for the asynchronous file-indexing primitives:
;; `projectile-files-via-ext-command-async', `projectile-dir-files-alien-async'
;; and `projectile-index-project-async'.

;;; Code:

(require 'projectile-test-helpers)

;; A captured (FILES . ERROR) result from an async callback, plus a `done'
;; flag so `projectile-test-wait-for' knows when the sentinel has fired.
(defmacro projectile-test-with-async-result (result-var &rest body)
  "Bind RESULT-VAR to a fresh result cell and evaluate BODY.
The cell is a list (DONE FILES ERROR); pass `(lambda (files err) ...)'
that stores into it as the async callback."
  (declare (indent 1) (debug (sexp &rest form)))
  `(let ((,result-var (list nil nil nil)))
     ,@body))

(describe "projectile-files-via-ext-command-async"
  (it "returns the parsed NUL-separated file list to the callback"
    (projectile-test-with-async-result result
      (projectile-files-via-ext-command-async
       temporary-file-directory "printf 'a.el\\0b/c.el\\0'"
       (lambda (files err)
         (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t)))
      (expect (projectile-test-wait-for (lambda () (nth 0 result))) :to-be-truthy)
      (expect (nth 1 result) :to-equal '("a.el" "b/c.el"))
      (expect (nth 2 result) :to-be nil)))

  (it "strips a leading ./ from each record"
    (projectile-test-with-async-result result
      (projectile-files-via-ext-command-async
       temporary-file-directory "printf './x\\0./y/z\\0'"
       (lambda (files err)
         (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t)))
      (expect (projectile-test-wait-for (lambda () (nth 0 result))) :to-be-truthy)
      (expect (nth 1 result) :to-equal '("x" "y/z"))))

  (it "runs under a POSIX shell, not the user's `shell-file-name'"
    ;; Regression for #2042: the `{ ...; } 2>file' wrapper is POSIX-sh syntax
    ;; and broke under a csh/tcsh/fish `shell-file-name'.  We force /bin/sh, so
    ;; even a bogus `shell-file-name' must not affect indexing.
    (projectile-test-with-async-result result
      (let ((shell-file-name "/no/such/shell")
            (shell-command-switch "-c"))
        (projectile-files-via-ext-command-async
         temporary-file-directory "printf 'x\\0y\\0'"
         (lambda (files err)
           (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t))))
      (expect (projectile-test-wait-for (lambda () (nth 0 result))) :to-be-truthy)
      (expect (nth 1 result) :to-equal '("x" "y"))
      (expect (nth 2 result) :to-be nil)))

  (it "appends shell-quoted pathspecs to the command"
    (projectile-test-with-async-result result
      (projectile-files-via-ext-command-async
       temporary-file-directory "printf '%s/x\\0'"
       (lambda (files err)
         (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t))
       '("src dir" "test"))
      (expect (projectile-test-wait-for (lambda () (nth 0 result))) :to-be-truthy)
      (expect (nth 1 result) :to-equal '("src dir/x" "test/x"))))

  (it "keeps the listing to the pathspecs when the command widens them"
    (projectile-test-with-async-result result
      (projectile-files-via-ext-command-async
       temporary-file-directory "printf '%s\\0' src/a other/b ."
       (lambda (files err)
         (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t))
       '("src"))
      (expect (projectile-test-wait-for (lambda () (nth 0 result))) :to-be-truthy)
      (expect (nth 1 result) :to-equal '("src/a"))))

  (it "reports an error (and leaves files nil) when the command exits non-zero"
    (projectile-test-with-async-result result
      (projectile-files-via-ext-command-async
       temporary-file-directory "echo boom >&2; exit 3"
       (lambda (files err)
         (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t)))
      (expect (projectile-test-wait-for (lambda () (nth 0 result))) :to-be-truthy)
      (expect (nth 1 result) :to-be nil)
      (expect (nth 2 result) :to-match "exit code 3")
      ;; stderr was captured into the shared errors buffer
      (expect (with-current-buffer "*projectile-files-errors*" (buffer-string))
              :to-match "boom")))

  (it "uses the output when the command exits non-zero but still produced some"
    ;; A non-zero exit with output (e.g. fd hitting an unreadable dir) must be
    ;; treated as success, not a failure - see #2042.
    (projectile-test-with-async-result result
      (projectile-files-via-ext-command-async
       temporary-file-directory "printf 'foo\\0bar\\0'; exit 1"
       (lambda (files err)
         (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t)))
      (expect (projectile-test-wait-for (lambda () (nth 0 result))) :to-be-truthy)
      (expect (nth 1 result) :to-equal '("foo" "bar"))
      (expect (nth 2 result) :to-be nil)))

  (it "invokes the callback with an empty list for a disabled (nil/empty) command"
    (projectile-test-with-async-result result
      (expect (projectile-files-via-ext-command-async
               temporary-file-directory ""
               (lambda (files err)
                 (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t)))
              :to-be nil)
      ;; called synchronously, no process spawned
      (expect (nth 0 result) :to-be-truthy)
      (expect (nth 1 result) :to-be nil)
      (expect (nth 2 result) :to-be nil)))

  (it "does not report failure for a process aborted mid-flight"
    ;; When a consumer (e.g. the responsive await on C-g) marks the process
    ;; aborted and kills it, the sentinel must clean up silently rather than
    ;; invoke the callback with a spurious failure.
    (let ((called nil))
      (let ((proc (projectile-files-via-ext-command-async
                   temporary-file-directory "echo boom >&2; exit 1"
                   (lambda (&rest _) (setq called t)))))
        ;; `process-put' happens before any sentinel can run (sentinels fire
        ;; from the event loop, not synchronously from make-process).
        (process-put proc 'projectile-aborted t)
        (projectile-test-wait-for
         (lambda () (memq (process-status proc) '(exit signal))))
        (accept-process-output nil 0.05)
        (expect called :to-be nil))))

  (it "reports an error when the process cannot be started (e.g. remote unsupported)"
    ;; A file-name handler may decline make-process and return nil; we must
    ;; still honour the callback contract instead of going silent.
    (spy-on 'make-process :and-return-value nil)
    (projectile-test-with-async-result result
      (expect (projectile-files-via-ext-command-async
               temporary-file-directory "echo hi"
               (lambda (files err)
                 (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t)))
              :to-be nil)
      (expect (nth 0 result) :to-be-truthy)
      (expect (nth 1 result) :to-be nil)
      (expect (nth 2 result) :to-be-truthy)))

  (it "declines (never spawns) when no POSIX shell is available"
    ;; #2116: on Windows without `sh' on `exec-path' there is no POSIX shell to
    ;; run the wrapper under.  We must decline like the remote-unsupported case
    ;; - return nil and report an error - so the caller falls back to the
    ;; synchronous runner instead of erroring out of `make-process'.
    (spy-on 'projectile--posix-shell :and-return-value nil)
    (spy-on 'make-process :and-call-through)
    (projectile-test-with-async-result result
      (expect (projectile-files-via-ext-command-async
               temporary-file-directory "echo hi"
               (lambda (files err)
                 (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t)))
              :to-be nil)
      (expect 'make-process :not :to-have-been-called)
      (expect (nth 0 result) :to-be-truthy)
      (expect (nth 1 result) :to-be nil)
      (expect (nth 2 result) :to-be-truthy)))

  (it "traps a spawn error and declines instead of propagating it"
    ;; #2116: even when a shell is resolved, a bad interpreter makes
    ;; `make-process' signal `file-error'.  That must be caught and turned into
    ;; the same decline path, not thrown at the caller.
    (spy-on 'make-process :and-call-fake
            (lambda (&rest _) (signal 'file-error '("Spawning child process" "Invalid argument"))))
    (projectile-test-with-async-result result
      (expect (projectile-files-via-ext-command-async
               temporary-file-directory "echo hi"
               (lambda (files err)
                 (setf (nth 1 result) files (nth 2 result) err (nth 0 result) t)))
              :to-be nil)
      (expect (nth 0 result) :to-be-truthy)
      (expect (nth 1 result) :to-be nil)
      (expect (nth 2 result) :to-be-truthy))))

(describe "projectile--posix-shell"
  (it "uses /bin/sh on non-Windows platforms"
    (let ((system-type 'gnu/linux))
      (expect (projectile--posix-shell) :to-equal "/bin/sh")))

  (it "looks up `sh' on `exec-path' on Windows"
    (let ((system-type 'windows-nt))
      (spy-on 'executable-find :and-return-value "C:/Git/usr/bin/sh.exe")
      (expect (projectile--posix-shell) :to-equal "C:/Git/usr/bin/sh.exe")
      (expect 'executable-find :to-have-been-called-with "sh")))

  (it "returns nil on Windows when no `sh' is found"
    (let ((system-type 'windows-nt))
      (spy-on 'executable-find :and-return-value nil)
      (expect (projectile--posix-shell) :to-be nil)))

  (it "uses the remote host's /bin/sh for a remote directory on Windows"
    ;; Loaded first: loading it with `system-type' bound to `windows-nt'
    ;; would call w32-only functions.
    (require 'tramp)
    (let ((system-type 'windows-nt)
          (default-directory "/ssh:example.com:/project/"))
      (spy-on 'executable-find :and-return-value "C:/Git/usr/bin/sh.exe")
      (expect (projectile--posix-shell) :to-equal "/bin/sh")
      (expect 'executable-find :not :to-have-been-called))))

(describe "projectile-dir-files-alien-async"
  (it "assembles main + submodule files and removes deleted ones (git)"
    (spy-on 'projectile-get-ext-command :and-return-value "the-command")
    (spy-on 'projectile-fd-executable-for :and-return-value nil)
    (spy-on 'projectile--restricted-sub-projects-files :and-return-value '("sub.el"))
    (spy-on 'projectile-git-deleted-files :and-return-value '("gone.el"))
    ;; Stand in for the real process: invoke the callback synchronously.
    (spy-on 'projectile-files-via-ext-command-async :and-call-fake
            (lambda (_dir _command callback &optional _pathspecs)
              ;; Build the list with `list' (not a quoted literal): the git
              ;; assembly `nconc's onto it, which must not mutate a constant.
              (funcall callback (list "keep.el" "gone.el") nil)
              'fake-process))
    (let (captured)
      (projectile-dir-files-alien-async
       "/root/" (lambda (files err) (setq captured (cons files err))) 'git)
      ;; "gone.el" dropped, "sub.el" appended
      (expect (car captured) :to-equal '("keep.el" "sub.el"))
      (expect (cdr captured) :to-be nil)))

  (it "propagates an error from the underlying command (git)"
    (spy-on 'projectile-get-ext-command :and-return-value "the-command")
    (spy-on 'projectile-fd-executable-for :and-return-value nil)
    (spy-on 'projectile--restricted-sub-projects-files)
    (spy-on 'projectile-git-deleted-files)
    (spy-on 'projectile-files-via-ext-command-async :and-call-fake
            (lambda (_dir _command callback &optional _pathspecs)
              (funcall callback nil "kaboom")
              'fake-process))
    (let (captured)
      (projectile-dir-files-alien-async
       "/root/" (lambda (files err) (setq captured (cons files err))) 'git)
      (expect (car captured) :to-be nil)
      (expect (cdr captured) :to-equal "kaboom")
      ;; we never bother computing submodule/deleted files on failure
      (expect 'projectile-git-deleted-files :not :to-have-been-called)))

  (it "runs the bare command for a non-git VCS without git post-processing"
    (spy-on 'projectile-get-ext-command :and-return-value "the-command")
    (spy-on 'projectile-files-via-ext-command-async :and-call-fake
            (lambda (_dir _command callback &optional _pathspecs)
              (funcall callback '("a.txt") nil)
              'fake-process))
    (spy-on 'projectile-git-deleted-files)
    (let (captured)
      (projectile-dir-files-alien-async
       "/root/" (lambda (files err) (setq captured (cons files err))) 'none)
      (expect (car captured) :to-equal '("a.txt"))
      (expect 'projectile-git-deleted-files :not :to-have-been-called))))

(describe "projectile-index-project-async"
  (before-each
    (clrhash projectile--async-index-processes))

  (it "caches the indexed files on success and clears the registry"
    (spy-on 'projectile-dir-files-alien-async :and-call-fake
            (lambda (_root callback &rest _)
              (funcall callback '("f1.el" "f2.el") nil)
              nil))
    (let ((projectile-indexing-method 'alien)
          (projectile-enable-caching 'transient)
          (projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-projects-cache-time (make-hash-table :test 'equal)))
      (projectile-index-project-async "/proj/")
      (expect (gethash "/proj/" projectile-projects-cache) :to-equal '("f1.el" "f2.el"))
      (expect (gethash "/proj/" projectile--async-index-processes) :to-be nil)))

  (it "does not cache when the background command fails"
    (spy-on 'projectile-dir-files-alien-async :and-call-fake
            (lambda (_root callback &rest _)
              (funcall callback nil "boom")
              nil))
    (let ((projectile-indexing-method 'alien)
          (projectile-enable-caching 'transient)
          (projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-projects-cache-time (make-hash-table :test 'equal)))
      (projectile-index-project-async "/proj/")
      (expect (gethash "/proj/" projectile-projects-cache) :to-be nil)))

  (it "is a no-op under native indexing"
    (spy-on 'projectile-dir-files-alien-async)
    (let ((projectile-indexing-method 'native)
          (projectile-enable-caching 'transient))
      (expect (projectile-index-project-async "/proj/") :to-be nil)
      (expect 'projectile-dir-files-alien-async :not :to-have-been-called)))

  (it "is a no-op when caching is disabled"
    (spy-on 'projectile-dir-files-alien-async)
    (let ((projectile-indexing-method 'alien)
          (projectile-enable-caching nil))
      (expect (projectile-index-project-async "/proj/") :to-be nil)
      (expect 'projectile-dir-files-alien-async :not :to-have-been-called)))

  (it "refuses to start a second index while one is already running"
    (spy-on 'projectile-dir-files-alien-async)
    (spy-on 'process-live-p :and-return-value t)
    (puthash "/proj/" 'pretend-process projectile--async-index-processes)
    (let ((projectile-indexing-method 'alien)
          (projectile-enable-caching 'transient))
      (expect (projectile-index-project-async "/proj/") :to-be nil)
      (expect 'projectile-dir-files-alien-async :not :to-have-been-called)))

  (it "discards a stale result whose registry entry was cleared mid-run"
    (let ((projectile-indexing-method 'alien)
          (projectile-enable-caching 'transient)
          (projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-projects-cache-time (make-hash-table :test 'equal))
          captured)
      ;; Capture the callback without invoking it, and look like a real
      ;; process so the result is registered.
      (spy-on 'projectile-dir-files-alien-async :and-call-fake
              (lambda (_root callback &rest _) (setq captured callback) 'fake-proc))
      (spy-on 'processp :and-return-value t)
      (projectile-index-project-async "/proj/")
      (expect (gethash "/proj/" projectile--async-index-processes) :to-equal 'fake-proc)
      ;; Simulate an invalidation clearing the registry while it ran.
      (remhash "/proj/" projectile--async-index-processes)
      (funcall captured '("stale.el") nil)
      ;; The stale result must not repopulate the cleared cache.
      (expect (gethash "/proj/" projectile-projects-cache) :to-be nil))))

(describe "projectile-invalidate-cache with a background index"
  (before-each
    (clrhash projectile--async-index-processes))

  (it "cancels an in-flight background index for the invalidated project"
    (let ((projectile-enable-caching 'transient)
          (projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-projects-cache-time (make-hash-table :test 'equal)))
      (spy-on 'projectile-project-root :and-return-value "/proj/")
      (spy-on 'process-live-p :and-return-value t)
      (spy-on 'delete-process)
      (puthash "/proj/" 'fake-proc projectile--async-index-processes)
      (projectile-invalidate-cache nil)
      (expect 'delete-process :to-have-been-called-with 'fake-proc)
      (expect (gethash "/proj/" projectile--async-index-processes) :to-be nil)))

  (it "projectile-invalidate-cache-all cancels in-flight background indexes"
    (let ((projectile-enable-caching 'transient)
          (projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-projects-cache-time (make-hash-table :test 'equal)))
      (spy-on 'projectile-known-projects :and-return-value '("/proj/"))
      (spy-on 'process-live-p :and-return-value t)
      (spy-on 'delete-process)
      (puthash "/proj/" 'fake-proc projectile--async-index-processes)
      (projectile-invalidate-cache-all)
      (expect 'delete-process :to-have-been-called-with 'fake-proc)
      (expect (gethash "/proj/" projectile--async-index-processes) :to-be nil))))

(describe "projectile--dir-files-alien-await"
  (it "returns the same files as the synchronous indexer (real git repo)"
    (projectile-test-with-sandbox
     (projectile-test-with-files
      ("project/" "project/src/" "project/a.el" "project/src/b.el")
      (let ((default-directory (projectile-test-project-root))
            (projectile-git-use-fd nil))
        (call-process "git" nil nil nil "init")
        (call-process "git" nil nil nil "add" "-A")
        (let ((sync (projectile-dir-files-alien default-directory))
              (async (projectile--dir-files-alien-await default-directory)))
          (expect async :to-have-same-items-as sync)
          (expect async :to-contain "a.el")
          (expect async :to-contain "src/b.el"))))))

  (it "falls back to the synchronous indexer when no process can be started"
    ;; e.g. a remote handler that declines make-process: the async runner
    ;; returns nil and calls back with an error; we must still produce files.
    (spy-on 'projectile-dir-files-alien-async :and-call-fake
            (lambda (_dir callback &rest _)
              (funcall callback nil "could not start the indexing process")
              nil))
    (spy-on 'projectile-dir-files-alien :and-return-value '("fallback.el"))
    (expect (projectile--dir-files-alien-await "/proj/") :to-equal '("fallback.el"))
    (expect 'projectile-dir-files-alien :to-have-been-called))

  (it "lets a queued sentinel deliver the result before stepping in (#2118)"
    (let (finish-calls)
      (spy-on 'projectile-dir-files-alien-async :and-call-fake
              (lambda (_dir callback &rest _)
                (let ((proc (make-process :name "projectile-test-index"
                                          :command '("sh" "-c" "exit 0")
                                          :noquery t
                                          :sentinel
                                          (lambda (p _e)
                                            (when (memq (process-status p) '(exit signal))
                                              (funcall callback '("from-sentinel.el") nil))))))
                  (process-put proc 'projectile-finish
                               (lambda (_p) (push 'finish finish-calls)))
                  proc)))
      (expect (projectile--dir-files-alien-await "/proj/")
              :to-equal '("from-sentinel.el"))
      ;; the sentinel got there first, so we never took over
      (expect finish-calls :to-be nil)))

  (it "delivers the result itself when the sentinel never runs (#2118)"
    ;; The reported hang: the indexing command finishes and is reaped, but
    ;; its sentinel isn't run while we wait, so the callback never fires
    ;; and the progress reporter spins forever.  Simulated here by a
    ;; process whose sentinel does nothing at all.
    (let (proc)
      (spy-on 'projectile-dir-files-alien-async :and-call-fake
              (lambda (_dir callback &rest _)
                (setq proc (make-process :name "projectile-test-index"
                                         :command '("sh" "-c" "exit 0")
                                         :noquery t
                                         :sentinel #'ignore))
                (process-put proc 'projectile-finish
                             (lambda (_p) (funcall callback '("a.el" "src/b.el") nil)))
                proc))
      (let ((projectile-async-index-sentinel-timeout 0.05))
        (expect (projectile--dir-files-alien-await "/proj/")
                :to-equal '("a.el" "src/b.el")))))

  (it "indexes synchronously when no result can be had at all (#2118)"
    ;; Same as above, but nothing knows how to deliver the result either -
    ;; report the project's files the slow way rather than claim it's empty.
    (spy-on 'projectile-dir-files-alien-async :and-call-fake
            (lambda (_dir _callback &rest _)
              (make-process :name "projectile-test-index"
                            :command '("sh" "-c" "exit 0")
                            :noquery t
                            :sentinel #'ignore)))
    (spy-on 'projectile-dir-files-alien :and-return-value '("fallback.el"))
    (let ((projectile-async-index-sentinel-timeout 0.05))
      (expect (projectile--dir-files-alien-await "/proj/") :to-equal '("fallback.el"))))

  (it "signals a user-error, and kills the process, when indexing fails"
    (let ((proc (start-process "projectile-test-sleep" nil "sleep" "30")))
      ;; Hand back a live process (so the await path, not the can't-start
      ;; fallback, runs) but report failure straight away - deterministic,
      ;; no timer race.
      (spy-on 'projectile-dir-files-alien-async :and-call-fake
              (lambda (_dir callback &rest _)
                (funcall callback nil "exit code 1: cmd")
                proc))
      (expect (projectile--dir-files-alien-await "/proj/") :to-throw 'user-error)
      ;; the await must not leave its process running
      (expect (process-live-p proc) :to-be nil))))

(describe "projectile--dir-files-alien-maybe-async"
  (it "uses the synchronous indexer when async indexing is disabled"
    (spy-on 'projectile--dir-files-alien-await)
    (spy-on 'projectile-dir-files-alien :and-return-value '("x"))
    (let ((projectile-async-indexing nil))
      (expect (projectile--dir-files-alien-maybe-async "/proj/") :to-equal '("x")))
    (expect 'projectile--dir-files-alien-await :not :to-have-been-called))

  (it "uses the synchronous indexer in batch / macro contexts even when enabled"
    ;; The test process itself runs with `noninteractive' non-nil, which is
    ;; exactly the batch guard we want to exercise.
    (spy-on 'projectile--dir-files-alien-await)
    (spy-on 'projectile-dir-files-alien :and-return-value '("x"))
    (let ((projectile-async-indexing t))
      (expect (projectile--dir-files-alien-maybe-async "/proj/") :to-equal '("x")))
    (expect 'projectile--dir-files-alien-await :not :to-have-been-called))

  (it "uses the responsive async indexer when enabled and interactive"
    (spy-on 'projectile--dir-files-alien-await :and-return-value '("async"))
    (spy-on 'projectile-dir-files-alien :and-return-value '("sync"))
    ;; Pretend we're interactive by clearing the batch flag for the call.
    (let ((projectile-async-indexing t)
          (noninteractive nil)
          (executing-kbd-macro nil))
      (expect (projectile--dir-files-alien-maybe-async "/proj/") :to-equal '("async")))
    (expect 'projectile-dir-files-alien :not :to-have-been-called)))

(describe "projectile-project-files-producer"
  (it "describes the external indexing command for the project"
    (spy-on 'projectile-project-vcs :and-return-value 'git)
    (spy-on 'projectile-get-ext-command :and-return-value "git ls-files -zco")
    (let* ((projectile-alien-honors-ignores nil)
           (producer (projectile-project-files-producer "/proj/")))
      (expect (plist-get producer :directory) :to-equal "/proj/")
      (expect (plist-get producer :vcs) :to-equal 'git)
      (expect (plist-get producer :command) :to-equal "git ls-files -zco")
      (expect (plist-get producer :separator) :to-equal "\0")))

  (it "passes the resolved VCS to the command builder"
    (spy-on 'projectile-project-vcs :and-return-value 'hg)
    (spy-on 'projectile-get-ext-command :and-return-value "hg locate -0")
    (projectile-project-files-producer "/proj/")
    (expect 'projectile-get-ext-command
            :to-have-been-called-with 'hg "/proj/"))

  (it "reports a nil command when external indexing is disabled"
    (spy-on 'projectile-project-vcs :and-return-value 'none)
    (spy-on 'projectile-get-ext-command :and-return-value nil)
    (expect (plist-get (projectile-project-files-producer "/proj/") :command)
            :to-be nil))

  (it "folds Projectile's ignore rules into the command as exclusions"
    ;; external finders driving :command themselves must get the same
    ;; file set `projectile-find-file' would show
    (spy-on 'projectile-project-vcs :and-return-value 'git)
    (spy-on 'projectile-get-ext-command :and-return-value "git ls-files -zco")
    (spy-on 'projectile--project-ignore-globs :and-return-value '("node_modules/"))
    (expect (plist-get (projectile-project-files-producer "/proj/") :command)
            :to-equal
            (concat "git ls-files -zco -- "
                    (shell-quote-argument ":(exclude,glob)**/node_modules/**"))))

  (it "has no post-process when Projectile lists every name the command prints"
    (spy-on 'projectile-project-vcs :and-return-value 'git)
    (spy-on 'projectile-get-ext-command :and-return-value "git ls-files -zco")
    (spy-on 'projectile-get-project-directories :and-return-value '("/proj/"))
    (let ((projectile-indexing-method 'alien)
          (projectile-alien-honors-ignores nil))
      (expect (plist-get (projectile-project-files-producer "/proj/") :post-process)
              :to-be nil)))

  (it "post-processes to the kept directories and the ignore rules under hybrid"
    (projectile-test-with-project ((".projectile" . "+src\n+/lib\n-src/gen/\n"))
      (let ((projectile-indexing-method 'hybrid))
        (expect (funcall (plist-get (projectile-project-files-producer default-directory)
                                    :post-process)
                         '("src/a.el" "src/gen/b.el" "lib/c.el" "test/d.el" "srcx/e.el"))
                :to-equal '("src/a.el" "lib/c.el")))))

  (it "leaves the ignore rules to an alien command that carries them"
    (projectile-test-with-project ((".projectile" . "-gen/\n"))
      (let ((projectile-indexing-method 'alien)
            (projectile-alien-honors-ignores t))
        (spy-on 'projectile--alien-command-excludes-p :and-return-value t)
        (expect (plist-get (projectile-project-files-producer default-directory)
                           :post-process)
                :to-be nil)
        (spy-on 'projectile--alien-command-excludes-p :and-return-value nil)
        (expect (funcall (plist-get (projectile-project-files-producer default-directory)
                                    :post-process)
                         '("a.el" "gen/b.el"))
                :to-equal '("a.el")))))

  (it "drops the names the global ignore regexps match under native indexing only"
    (projectile-test-with-project ()
      (let ((projectile-globally-ignored-file-regexps '("\\.log\\'")))
        (let ((projectile-indexing-method 'native))
          (expect (funcall (plist-get (projectile-project-files-producer default-directory)
                                      :post-process)
                           '("a.el" "b.log"))
                  :to-equal '("a.el")))
        (let ((projectile-indexing-method 'hybrid))
          (expect (funcall (plist-get (projectile-project-files-producer default-directory)
                                      :post-process)
                           '("a.el" "b.log"))
                  :to-equal '("a.el" "b.log"))))))

  (it "drops what the native walker never reaches inside an ignored directory"
    (projectile-test-with-project ((".projectile" . "-build/\n!build/keep.el\n"))
      (let ((projectile-globally-ignored-file-regexps '("/tmp\\'")))
        (let ((projectile-indexing-method 'native))
          (expect (funcall (plist-get (projectile-project-files-producer default-directory)
                                      :post-process)
                           '("a.el" "build/keep.el" "build/x.o" "tmp/y.el" "tmpx/z.el"))
                  :to-equal '("a.el" "tmpx/z.el")))
        ;; Hybrid filters the listing name by name, so the ensure entry wins.
        (let ((projectile-indexing-method 'hybrid))
          (expect (funcall (plist-get (projectile-project-files-producer default-directory)
                                      :post-process)
                           '("a.el" "build/keep.el" "build/x.o"))
                  :to-equal '("a.el" "build/keep.el"))))))

  (it "tests no kept directory or what is above it, as native walks start inside them"
    (projectile-test-with-project ((".projectile" . "+src/sub\n+build\n-build/\n!build/keep.el\n"))
      (let ((projectile-indexing-method 'native)
            (projectile-globally-ignored-file-regexps '("/src\\'")))
        (expect (funcall (plist-get (projectile-project-files-producer default-directory)
                                    :post-process)
                         '("a.el" "src/b.el" "src/sub/c.el" "src/sub/src/d.el"
                           "build/keep.el" "build/x.o"))
                :to-equal '("src/sub/c.el" "build/keep.el")))))

  (it "reads the project's settings when the producer is made"
    ;; A streaming finder calls it from a process filter, in whatever
    ;; buffer is current, where the project's dir-locals don't apply.
    (projectile-test-with-project ()
      (let ((projectile-indexing-method 'hybrid)
            post-process)
        (with-temp-buffer
          (setq-local projectile-globally-ignored-directories '("custom"))
          (setq post-process (plist-get (projectile-project-files-producer
                                         (projectile-test-project-root))
                                        :post-process)))
        (expect (funcall post-process '("a.el" "custom/b.el")) :to-equal '("a.el")))))

  (it "defaults to the current project when no root is given"
    (spy-on 'projectile-acquire-root :and-return-value "/current/")
    (spy-on 'projectile-project-vcs :and-return-value 'git)
    (spy-on 'projectile-get-ext-command :and-return-value "git ls-files -z")
    (expect (plist-get (projectile-project-files-producer) :directory)
            :to-equal "/current/")))

;;; projectile-async-test.el ends here
