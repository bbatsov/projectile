;;; projectile-core-test.el --- Tests for core utilities (dispatch, naming, paths, mode) -*- lexical-binding: t -*-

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

;; Tests for core utilities (dispatch, naming, paths, mode).

;;; Code:

(require 'projectile-test-helpers)

;; Embark and Marginalia aren't dependencies, so their registries are usually
;; unbound here.  Declare them special so the integration specs can `let'-bind
;; them dynamically and watch the setup functions write to them.
(defvar embark-transformer-alist)
(defvar embark-keymap-alist)
(defvar embark-general-map)
(defvar marginalia-annotators)
(defvar marginalia-annotator-registry)

(describe "projectile-dispatch"
  (it "is defined as a command when transient is available"
    (assume (require 'transient nil t) "transient is not available")
    (expect (commandp 'projectile-dispatch) :to-be-truthy)))

(describe "projectile-project-name"
  (it "return projectile-project-name when present"
    (let ((projectile-project-name "name"))
      (expect (projectile-project-name) :to-equal "name")
      (expect (projectile-project-name "other") :to-equal "name")))
  (it "uses projectile-project-name-function to get the project name from the project dir"
    (let ((projectile-project-name-function (lambda (dir) dir)))
      (expect (projectile-project-name "some/dir") :to-equal "some/dir")))
  (it "acts on the current project is not passed a project dir explicitly"
    (spy-on 'projectile-project-root :and-return-value "current/project")
    (let ((projectile-project-name-function (lambda (dir) dir)))
      (expect (projectile-project-name) :to-equal "current/project"))))

(describe "projectile-uniquify-dirname-transform"
  (it "splices the project name into a directory inside a project"
    (spy-on 'projectile-project-root :and-return-value "/home/me/work/checkout-42/")
    (spy-on 'projectile-project-name :and-return-value "myproject")
    (expect (projectile-uniquify-dirname-transform "/home/me/work/checkout-42/src/")
            :to-equal "/home/me/work/checkout-42/myproject/src/"))
  (it "returns the directory unchanged outside a project"
    (spy-on 'projectile-project-root :and-return-value nil)
    (expect (projectile-uniquify-dirname-transform "/tmp/not-a-project/")
            :to-equal "/tmp/not-a-project/")))

(describe "projectile-prepend-project-name"
  (it "prepends the project name to its parameter"
    (spy-on 'projectile-project-name :and-return-value "project")
    (expect (projectile-prepend-project-name "Test") :to-equal "[project] Test")))

(describe "projectile-expand-root"
  (it "expands a relative path into an absolute path within a project"
    (spy-on  'projectile-project-root :and-return-value "/path/to/project")
    (expect (projectile-expand-root "foo") :to-equal "/path/to/project/foo")
    (expect (projectile-expand-root "foo/bar") :to-equal "/path/to/project/foo/bar")
    (expect (projectile-expand-root "./foo/bar") :to-equal "/path/to/project/foo/bar")))

(describe "projectile--project-relative-name"
  (it "spells an absolute path relative to a matching root"
    (expect (projectile--project-relative-name
             "/home/me/project/src/foo.el" "/home/me/project/")
            :to-equal "src/foo.el"))
  (it "signals a divergent spelling with a leading ../ segment"
    (expect (string-prefix-p
             ".." (projectile--project-relative-name
                   "/elsewhere/foo.el" "/home/me/project/"))
            :to-be t)))

(describe "projectile--known-project-root"
  (it "abbreviates the root and guarantees a trailing slash"
    (spy-on 'abbreviate-file-name :and-call-fake #'identity)
    (expect (projectile--known-project-root "/home/me/project")
            :to-equal "/home/me/project/")
    (expect (projectile--known-project-root "/home/me/project/")
            :to-equal "/home/me/project/")))

(describe "projectile-expand-file-name-wildcard"
  (it "expands a filename not containing wildcards"
    (expect (projectile-expand-file-name-wildcard "test" "/path/to/project/")
            :to-equal "/path/to/project/test"))
  (it "does not try to resolve wildcards if there are none in the pattern"
    (spy-on 'file-expand-wildcards)
    (expect (projectile-expand-file-name-wildcard "foo" "/path/to/project/")
            :to-equal "/path/to/project/foo")
    (expect (spy-calls-any 'file-expand-wildcards) :to-equal nil))
  (it "returns the first wildcard result if any exist"
    (spy-on 'file-expand-wildcards
            :and-return-value '("/path/to/project/one"
                                "/path/to/project/two"))
    (expect (projectile-expand-file-name-wildcard "*" "/path/to/project")
            :to-equal "/path/to/project/one"))
  (it "returns the expanded result if the are no wildcard results"
    (expect (projectile-expand-file-name-wildcard "*" "/path/to/project-b")
            :to-equal "/path/to/project-b/*")))

(describe "projectile-mode"
  (before-each
    (spy-on 'projectile--cleanup-known-projects)
    (spy-on 'projectile-discover-projects-in-search-path))
  (it "sets up hook functions"
    (projectile-mode 1)
    (expect (memq 'projectile-find-file-hook-function find-file-hook) :to-be-truthy)
    (projectile-mode -1)
    (expect (memq 'projectile-find-file-hook-function find-file-hook) :not :to-be-truthy))
  (it "forgets the last-seen project when disabled"
    (spy-on 'projectile--teardown-all-watches)
    (setq projectile--current-project "/some/project/")
    (projectile-mode -1)
    (expect projectile--current-project :to-be nil)))

(describe "projectile-default-mode-line"
  (it "includes the project name and type when in a project"
    (spy-on 'projectile-project-name :and-return-value "foo")
    (spy-on 'projectile-project-type :and-return-value "bar")
    (expect (projectile-default-mode-line) :to-equal " Projectile[foo:bar]"))
  (it "returns also a - if called outside a project"
    (spy-on 'projectile-project-name :and-return-value nil)
    (spy-on 'projectile-project-type :and-return-value nil)
    (expect (projectile-default-mode-line) :to-equal " Projectile[-]"))
  (it "respects the value of projectile-mode-line-prefix"
    (spy-on 'projectile-project-name :and-return-value "foo")
    (spy-on 'projectile-project-type :and-return-value "bar")
    (let ((projectile-mode-line-prefix " Pro"))
      (expect (projectile-default-mode-line) :to-equal " Pro[foo:bar]"))))

(describe "projectile-mode-line-prefix"
  ;; The minor-mode lighter is the variable `projectile--mode-line', not a
  ;; computation, so a buffer that never recomputes it shows whatever the
  ;; prefix was when Projectile loaded.  That is every buffer when
  ;; `projectile-dynamic-mode-line' is off - precisely the configuration the
  ;; option's docstring is about - so customizing it has to move the lighter
  ;; too.
  (after-each
    (customize-set-variable 'projectile-mode-line-prefix " Projectile"))

  (it "is what a buffer that never recomputes its lighter displays"
    (with-temp-buffer
      (expect projectile--mode-line :to-equal projectile-mode-line-prefix)))

  (it "moves the lighter of such buffers when customized"
    (customize-set-variable 'projectile-mode-line-prefix " Prj")
    (with-temp-buffer
      (expect projectile--mode-line :to-equal " Prj"))))

(describe "projectile-purge-file-from-cache"
  (it "serializes the updated cache without the purged file"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-enable-caching 'persistent))
      (puthash "/project/" '("foo.el" "bar.el" "baz.el") projectile-projects-cache)
      (spy-on 'projectile-project-root :and-return-value "/project/")
      (spy-on 'projectile-serialize)
      (spy-on 'projectile-project-cache-file :and-return-value "/tmp/cache.eld")
      (projectile-purge-file-from-cache "bar.el")
      ;; The in-memory cache should be updated
      (expect (gethash "/project/" projectile-projects-cache) :to-equal '("foo.el" "baz.el"))
      ;; projectile-serialize should be called with the updated list, not the stale one
      (expect 'projectile-serialize :to-have-been-called-with '("foo.el" "baz.el") "/tmp/cache.eld")))
  (it "re-derives file-notify watches from the updated cache"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-enable-caching t))
      (puthash "/project/" '("foo.el" "bar.el") projectile-projects-cache)
      (spy-on 'projectile-project-root :and-return-value "/project/")
      (spy-on 'projectile--maybe-watch-project)
      (projectile-purge-file-from-cache "bar.el")
      (expect 'projectile--maybe-watch-project
              :to-have-been-called-with "/project/" '("foo.el")))))

(describe "the delete-file advice"
  :var (projectile-projects-cache projectile--pending-cache-flush-timers)
  (before-each
    (setq projectile-projects-cache (make-hash-table :test 'equal)
          projectile--pending-cache-flush-timers (make-hash-table :test 'equal))
    (spy-on 'file-truename :and-call-fake #'identity)
    (spy-on 'projectile--maybe-watch-project)
    (spy-on 'projectile-serialize)
    (spy-on 'projectile--schedule-cache-flush))

  (it "purges the file from its own project, whatever buffer is current"
    (let ((projectile-enable-caching t)
          (projectile-auto-update-cache t)
          (default-directory "/elsewhere/"))
      (puthash "/project/" '("foo.el" "src/bar.el") projectile-projects-cache)
      (puthash "/other/" '("src/bar.el") projectile-projects-cache)
      (spy-on 'projectile-project-root)
      (delete-file-projectile-remove-from-cache "/project/src/bar.el")
      (expect (gethash "/project/" projectile-projects-cache) :to-equal '("foo.el"))
      (expect (gethash "/other/" projectile-projects-cache) :to-equal '("src/bar.el"))
      (expect 'projectile-project-root :not :to-have-been-called)))

  (it "purges the file from an enclosing project that lists it too"
    (let ((projectile-enable-caching t)
          (projectile-auto-update-cache t))
      (puthash "/mono/" '("app/a.el" "README") projectile-projects-cache)
      (puthash "/mono/app/" '("a.el") projectile-projects-cache)
      (delete-file-projectile-remove-from-cache "/mono/app/a.el")
      (expect (gethash "/mono/" projectile-projects-cache) :to-equal '("README"))
      (expect (gethash "/mono/app/" projectile-projects-cache) :to-be nil)))

  (it "leaves the caches alone for a file outside every cached project"
    (let ((projectile-enable-caching t)
          (projectile-auto-update-cache t))
      (puthash "/project/" '("foo.el") projectile-projects-cache)
      (delete-file-projectile-remove-from-cache "/tmp/scratch123")
      (expect (gethash "/project/" projectile-projects-cache) :to-equal '("foo.el"))
      (expect 'projectile--maybe-watch-project :not :to-have-been-called)))

  (it "does not resolve symlinks when nothing is cached"
    (let ((projectile-enable-caching t)
          (projectile-auto-update-cache t))
      (delete-file-projectile-remove-from-cache "/tmp/scratch123")
      (expect 'file-truename :not :to-have-been-called)))

  (it "does nothing when the cache is not kept up to date"
    (let ((projectile-enable-caching t)
          (projectile-auto-update-cache nil))
      (puthash "/project/" '("foo.el") projectile-projects-cache)
      (delete-file-projectile-remove-from-cache "/project/foo.el")
      (expect (gethash "/project/" projectile-projects-cache) :to-equal '("foo.el"))))

  (it "leaves the write of a persistent cache for when Emacs is idle"
    (let ((projectile-enable-caching 'persistent)
          (projectile-auto-update-cache t))
      (puthash "/project/" '("foo.el" "bar.el") projectile-projects-cache)
      (delete-file-projectile-remove-from-cache "/project/foo.el")
      (expect 'projectile-serialize :not :to-have-been-called)
      (expect 'projectile--schedule-cache-flush
              :to-have-been-called-with "/project/"))))

(describe "the delete-file advice and awkward file names"
  :var (projectile-projects-cache)
  (before-each
    (setq projectile-projects-cache (make-hash-table :test 'equal))
    (spy-on 'projectile--maybe-watch-project)
    (puthash "/Project/" '("foo.el") projectile-projects-cache))

  (it "does not signal when the directory cannot be resolved"
    (let ((projectile-enable-caching t)
          (projectile-auto-update-cache t))
      (spy-on 'file-truename :and-throw-error 'file-error)
      (expect (delete-file-projectile-remove-from-cache "/Project/foo.el")
              :not :to-throw)
      (expect (gethash "/Project/" projectile-projects-cache) :to-be nil)))

  (it "matches a root spelled in another case on a case-insensitive filesystem"
    (let ((projectile-enable-caching t)
          (projectile-auto-update-cache t))
      (spy-on 'file-truename :and-call-fake #'identity)
      (spy-on 'file-name-case-insensitive-p :and-return-value t)
      (delete-file-projectile-remove-from-cache "/project/foo.el")
      (expect (gethash "/Project/" projectile-projects-cache) :to-be nil)))

  (it "does not on a case-sensitive one"
    (let ((projectile-enable-caching t)
          (projectile-auto-update-cache t))
      (spy-on 'file-truename :and-call-fake #'identity)
      (spy-on 'file-name-case-insensitive-p :and-return-value nil)
      (delete-file-projectile-remove-from-cache "/project/foo.el")
      (expect (gethash "/Project/" projectile-projects-cache)
              :to-equal '("foo.el")))))

(describe "projectile--flush-cache"
  (it "does not write nil over the cache file of a project no longer in memory"
    (let ((projectile-projects-cache (make-hash-table :test 'equal)))
      (spy-on 'projectile-serialize)
      (projectile--flush-cache "/gone/")
      (expect 'projectile-serialize :not :to-have-been-called)))

  (it "writes an empty list for a project whose last file was removed"
    (let ((projectile-projects-cache (make-hash-table :test 'equal)))
      (puthash "/project/" nil projectile-projects-cache)
      (spy-on 'projectile-serialize)
      (spy-on 'projectile-project-cache-file :and-return-value "/tmp/cache.eld")
      (projectile--flush-cache "/project/")
      (expect 'projectile-serialize
              :to-have-been-called-with nil "/tmp/cache.eld"))))

(describe "projectile--flush-pending-caches"
  (it "writes out every cache with a pending idle write and cancels the timers"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          (projectile--pending-cache-flush-timers (make-hash-table :test 'equal))
          (timer (run-with-idle-timer 3600 nil #'ignore)))
      (puthash "/project/" '("foo.el") projectile-projects-cache)
      (puthash "/project/" timer projectile--pending-cache-flush-timers)
      (spy-on 'projectile-serialize)
      (spy-on 'projectile-project-cache-file :and-return-value "/tmp/cache.eld")
      (projectile--flush-pending-caches)
      (expect 'projectile-serialize
              :to-have-been-called-with '("foo.el") "/tmp/cache.eld")
      (expect (memq timer timer-idle-list) :to-be nil)
      (expect (hash-table-count projectile--pending-cache-flush-timers)
              :to-equal 0)))

  (it "skips a remote project it would have to reconnect to"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          (projectile--pending-cache-flush-timers (make-hash-table :test 'equal)))
      (puthash "/ssh:host:/project/" '("foo.el") projectile-projects-cache)
      (puthash "/ssh:host:/project/" (run-with-idle-timer 3600 nil #'ignore)
               projectile--pending-cache-flush-timers)
      (spy-on 'file-remote-p :and-call-fake
              (lambda (_file &optional _id connected) (not connected)))
      (spy-on 'projectile-serialize)
      (projectile--flush-pending-caches)
      (expect 'projectile-serialize :not :to-have-been-called))))

(describe "projectile-purge-dir-from-cache"
  (it "removes files under the directory from the in-memory cache"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-enable-caching t))
      (puthash "/project/"
               '("src/foo.el" "src/sub/bar.el" "test/baz.el")
               projectile-projects-cache)
      (spy-on 'projectile-project-root :and-return-value "/project/")
      (projectile-purge-dir-from-cache "src/")
      (expect (gethash "/project/" projectile-projects-cache)
              :to-equal '("test/baz.el"))))
  (it "serializes the updated cache when persistent caching is enabled"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-enable-caching 'persistent))
      (puthash "/project/"
               '("src/foo.el" "src/sub/bar.el" "test/baz.el")
               projectile-projects-cache)
      (spy-on 'projectile-project-root :and-return-value "/project/")
      (spy-on 'projectile-serialize)
      (spy-on 'projectile-project-cache-file :and-return-value "/tmp/cache.eld")
      (projectile-purge-dir-from-cache "src/")
      (expect 'projectile-serialize
              :to-have-been-called-with '("test/baz.el") "/tmp/cache.eld")))
  (it "does not touch disk when persistent caching is disabled"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-enable-caching t))
      (puthash "/project/"
               '("src/foo.el" "test/baz.el")
               projectile-projects-cache)
      (spy-on 'projectile-project-root :and-return-value "/project/")
      (spy-on 'projectile-serialize)
      (projectile-purge-dir-from-cache "src/")
      (expect 'projectile-serialize :not :to-have-been-called)))
  (it "re-derives file-notify watches from the updated cache"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          (projectile-enable-caching t))
      (puthash "/project/" '("src/foo.el" "test/baz.el") projectile-projects-cache)
      (spy-on 'projectile-project-root :and-return-value "/project/")
      (spy-on 'projectile--maybe-watch-project)
      (projectile-purge-dir-from-cache "src/")
      (expect 'projectile--maybe-watch-project
              :to-have-been-called-with "/project/" '("test/baz.el")))))

(describe "projectile-sort-by-modification-time"
  (it "sorts files by modification time in descending order"
    (projectile-test-with-sandbox
      (projectile-test-with-files
        ("old.el" "new.el")
        ;; Touch old.el first, then new.el with a delay to ensure different mtimes
        (spy-on 'projectile-project-root :and-return-value default-directory)
        (let ((now (current-time))
              (old-time (time-subtract (current-time) 100)))
          (spy-on 'file-attributes :and-call-fake
                  (lambda (file &rest _)
                    (let ((attrs (make-list 12 nil)))
                      ;; Set modification time (index 5)
                      (setf (nth 5 attrs) (if (string-match-p "old" file) old-time now))
                      attrs)))
          (expect (projectile-sort-by-modification-time '("old.el" "new.el"))
                  :to-equal '("new.el" "old.el"))))))
  (it "handles deleted files (nil file-attributes) without error"
    (spy-on 'projectile-project-root :and-return-value "/project/")
    (spy-on 'file-attributes :and-return-value nil)
    (expect (projectile-sort-by-modification-time '("gone.el" "also-gone.el"))
            :not :to-throw)))

(describe "projectile-parent"
  (it "returns the parent directory of a file path"
    (expect (projectile-parent "/a/b/c.el") :to-equal "/a/b"))
  (it "returns the parent directory of a directory path with a trailing slash"
    (expect (projectile-parent "/a/b/") :to-equal "/a"))
  (it "treats a slash-less directory the same as one with a trailing slash"
    (expect (projectile-parent "/a/b") :to-equal "/a")))

(describe "projectile--directory-ancestors"
  (it "returns the file's directory and every ancestor, outermost first"
    (expect (projectile--directory-ancestors "src/foo/bar.el")
            :to-equal '("src/" "src/foo/")))
  (it "walks an absolute path up to the root"
    (expect (projectile--directory-ancestors "/a/b/c")
            :to-equal '("/" "/a/" "/a/b/")))
  (it "returns nil for a bare file name with no directory part"
    (expect (projectile--directory-ancestors "foo.el") :to-equal nil)))

(describe "projectile-default-project-name"
  (it "uses the last path segment as the project name"
    (expect (projectile-default-project-name "/home/me/projects/projectile/")
            :to-equal "projectile"))
  (it "does not care whether the root has a trailing slash"
    (expect (projectile-default-project-name "/home/me/projects/projectile")
            :to-equal "projectile")))

(describe "projectile-make-relative-to-root"
  (it "rewrites absolute project files as paths relative to the root"
    (spy-on 'projectile-project-root :and-return-value "/home/me/project/")
    (expect (projectile-make-relative-to-root
             '("/home/me/project/src/foo.el" "/home/me/project/README.md"))
            :to-equal '("src/foo.el" "README.md"))))

(describe "projectile-completing-read"
  (before-each
    ;; avoid resolving a real project name for the prompt
    (spy-on 'projectile-prepend-project-name :and-call-fake #'identity))

  (it "reads with completing-read by default and applies the action"
    (let ((projectile-completion-system 'default))
      (spy-on 'completing-read :and-return-value "picked")
      (expect (projectile-completing-read "Prompt" '("a" "b") :action #'upcase)
              :to-equal "PICKED")
      (expect 'completing-read :to-have-been-called)))

  (it "calls a custom function when `projectile-completion-system' is one"
    (let ((projectile-completion-system (lambda (_prompt choices) (car choices))))
      (expect (projectile-completing-read "Prompt" '("first" "second"))
              :to-equal "first")))

  (it "falls back to completing-read for removed legacy values like `ido'"
    (let ((projectile-completion-system 'ido))
      (spy-on 'completing-read :and-return-value "x")
      (expect (projectile-completing-read "Prompt" '("x")) :to-equal "x")
      (expect 'completing-read :to-have-been-called)))

  ;; The completion metadata category is what marginalia and embark key off
  ;; to annotate and act on candidates, so it must reflect what they are.
  (it "advertises the project-file category by default"
    (let ((projectile-completion-system 'default) table)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt coll &rest _) (setq table coll) "x"))
      (projectile-completing-read "Prompt" '("a"))
      (expect (alist-get 'category (cdr (funcall table "" nil 'metadata)))
              :to-be 'project-file)))

  (it "honors an explicit :category"
    (let ((projectile-completion-system 'default) table)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt coll &rest _) (setq table coll) "x"))
      (projectile-completing-read "Prompt" '("a") :category 'buffer)
      (expect (alist-get 'category (cdr (funcall table "" nil 'metadata)))
              :to-be 'buffer)))

  (it "omits the category when :category is nil"
    (let ((projectile-completion-system 'default) table)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt coll &rest _) (setq table coll) "x"))
      (projectile-completing-read "Prompt" '("a") :category nil)
      (expect (assq 'category (cdr (funcall table "" nil 'metadata)))
              :to-be nil)))

  (it "buffer switching advertises the buffer category"
    (let (table)
      (spy-on 'projectile-project-buffer-names :and-return-value '("b1" "b2"))
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt coll &rest _) (setq table coll) "b1"))
      (projectile-read-buffer-to-switch "Switch: ")
      (expect (alist-get 'category (cdr (funcall table "" nil 'metadata)))
              :to-be 'buffer))))

;; A prompt for a name must not claim its candidates are project files, or
;; marginalia annotates them as files and embark offers to open them.
(describe "prompts that offer names"
  :var (category)
  (before-each
    (setq category 'unset)
    (spy-on 'projectile-prepend-project-name :and-call-fake #'identity)
    (spy-on 'completing-read :and-call-fake
            (lambda (_prompt table &rest _)
              (setq category
                    (assq 'category (cdr (funcall table "" nil 'metadata))))
              (car (all-completions "" table)))))

  (it "advertise no category for tasks"
    (spy-on 'projectile-acquire-root :and-return-value "/proj/")
    (spy-on 'projectile-project-tasks :and-return-value '(("lint" . "make lint")))
    (spy-on 'projectile--run-task)
    (projectile-run-task nil)
    (expect category :to-be nil))

  (it "advertise no category for file kinds"
    (spy-on 'projectile--file-kinds :and-return-value '((:controller . spec)))
    (expect (projectile--read-file-kind "Kind: ") :to-equal '(:controller . spec))
    (expect category :to-be nil))

  (it "advertise no category for the kinds of related files"
    (spy-on 'projectile--related-files-kinds :and-return-value '(:test :impl))
    (spy-on 'projectile--related-files :and-return-value '("a.el"))
    (spy-on 'projectile-expand-root :and-call-fake #'identity)
    (projectile--find-related-file "b.el")
    (expect category :to-be nil))

  (it "advertise no category for the targets of a related file toggle"
    (spy-on 'projectile--related-file-candidates :and-return-value
            '((:model . "m.rb") (:view . "v.erb")))
    (projectile--read-related-file-target "c.rb")
    (expect category :to-be nil)))

(describe "projectile-completing-read defaults"
  (before-each
    (spy-on 'projectile-prepend-project-name :and-call-fake
            (lambda (prompt) (concat "[proj] " prompt))))

  (it "hands the default to completing-read and shows it in the prompt"
    (let (prompt default)
      (spy-on 'completing-read :and-call-fake
              (lambda (p &rest rest) (setq prompt p default (nth 5 rest)) "b"))
      (projectile-completing-read "Pick: " '("a" "b") :default "b")
      (expect default :to-equal "b")
      (expect prompt :to-equal "[proj] Pick (default b): ")))

  (it "leaves the prompt alone without a default"
    (let (prompt default)
      (spy-on 'completing-read :and-call-fake
              (lambda (p &rest rest) (setq prompt p default (nth 5 rest)) "a"))
      (projectile-completing-read "Pick: " '("a" "b"))
      (expect default :to-be nil)
      (expect prompt :to-equal "[proj] Pick: ")))

  (it "defaults a buffer switch to the most recent other project buffer"
    (let (default)
      (spy-on 'projectile-project-buffer-names :and-return-value
              (list (buffer-name) "recent" "older"))
      (spy-on 'completing-read :and-call-fake
              (lambda (_p &rest rest) (setq default (nth 5 rest)) "recent"))
      (projectile-read-buffer-to-switch "Switch: ")
      (expect default :to-equal "recent"))))

(describe "projectile--suggestions-before-completions"
  (it "puts the suggestions between the default and the candidates"
    (spy-on 'minibuffer-selected-window :and-call-fake #'selected-window)
    (spy-on 'minibuffer-default-add-completions :and-return-value
            '("default" "a" "b" "c"))
    (let ((minibuffer-default "default"))
      (expect (funcall (projectile--suggestions-before-completions
                        (lambda () '("c" "a"))))
              :to-equal '("default" "c" "a" "b"))))

  (it "asks for the suggestions in the buffer the prompt came from"
    (spy-on 'minibuffer-default-add-completions :and-return-value nil)
    (let ((origin (selected-window)) asked-in)
      (spy-on 'minibuffer-selected-window :and-return-value origin)
      (with-temp-buffer
        (funcall (projectile--suggestions-before-completions
                  (lambda () (setq asked-in (current-buffer)) nil))))
      (expect asked-in :to-be (window-buffer origin))))

  (it "is installed in the minibuffer without being called"
    (spy-on 'projectile-prepend-project-name :and-call-fake #'identity)
    (let (called installed)
      (spy-on 'completing-read :and-call-fake
              (lambda (&rest _)
                ;; what entering the minibuffer would do
                (with-temp-buffer
                  (run-hooks 'minibuffer-setup-hook)
                  (setq installed
                        (and (local-variable-p 'minibuffer-default-add-function)
                             minibuffer-default-add-function)))
                "a"))
      (projectile-completing-read "Pick: " '("a")
                                  :suggestions (lambda () (setq called t) '("s")))
      (expect called :to-be nil)
      (spy-on 'minibuffer-selected-window :and-call-fake #'selected-window)
      (spy-on 'minibuffer-default-add-completions :and-return-value '("a"))
      (expect (funcall installed) :to-equal '("s" "a"))))

  (it "leaves the minibuffer alone without suggestions"
    (spy-on 'projectile-prepend-project-name :and-call-fake #'identity)
    (let ((installed 'unset))
      (spy-on 'completing-read :and-call-fake
              (lambda (&rest _)
                (with-temp-buffer
                  (run-hooks 'minibuffer-setup-hook)
                  (setq installed
                        (local-variable-p 'minibuffer-default-add-function)))
                "a"))
      (projectile-completing-read "Pick: " '("a"))
      (expect installed :to-be nil))))

(describe "projectile--read-cached-project"
  (it "defaults to the current project when it has a cache"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          prompt default)
      (puthash "/a/" '("x") projectile-projects-cache)
      (puthash "/b/" '("y") projectile-projects-cache)
      (spy-on 'projectile-project-root :and-return-value "/b/")
      (spy-on 'completing-read :and-call-fake
              (lambda (p &rest rest) (setq prompt p default (nth 5 rest)) "/b/"))
      (projectile--read-cached-project "Remove cache for")
      (expect default :to-equal "/b/")
      (expect prompt :to-equal "Remove cache for (default /b/): ")))

  (it "has no default when the current project is not cached"
    (let ((projectile-projects-cache (make-hash-table :test 'equal))
          (default 'unset))
      (puthash "/a/" '("x") projectile-projects-cache)
      (spy-on 'projectile-project-root :and-return-value "/b/")
      (spy-on 'completing-read :and-call-fake
              (lambda (_p &rest rest) (setq default (nth 5 rest)) "/a/"))
      (projectile--read-cached-project "Remove cache for")
      (expect default :to-be nil))))

(describe "Embark integration"
  (it "resolves a project-file target that exists under the root"
    (spy-on 'projectile-project-root :and-return-value "/proj/")
    (spy-on 'file-exists-p :and-return-value t)
    (expect (projectile--embark-project-file-target "src/foo.el")
            :to-equal '(file . "/proj/src/foo.el")))

  (it "declines (returns nil) outside a project, so Embark's own handling wins"
    (spy-on 'projectile-project-root :and-return-value nil)
    (expect (projectile--embark-project-file-target "src/foo.el") :to-be nil))

  (it "declines when the target does not live under the project root"
    (spy-on 'projectile-project-root :and-return-value "/proj/")
    (spy-on 'file-exists-p :and-return-value nil)
    (expect (projectile--embark-project-file-target "src/foo.el") :to-be nil))

  (it "defers to Embark's previous transformer when Projectile declines"
    ;; augment, never replace: a non-Projectile project-file target must reach
    ;; whatever transformer Embark already had
    (spy-on 'projectile-project-root :and-return-value nil)
    (let ((projectile--embark-project-file-prev-transform
           (lambda (_type target) (cons 'file (concat "/other/" target)))))
      (expect (projectile--embark-project-file-transform 'project-file "x")
              :to-equal '(file . "/other/x"))))

  (it "leaves the target unchanged when neither Projectile nor a prior transformer resolves it"
    (spy-on 'projectile-project-root :and-return-value nil)
    (let ((projectile--embark-project-file-prev-transform nil))
      (expect (projectile--embark-project-file-transform 'project-file "x")
              :to-equal '(project-file . "x"))))

  (it "binds project actions in the project action keymap"
    (expect (keymapp projectile-embark-project-map) :to-be-truthy)
    (expect (lookup-key projectile-embark-project-map "s")
            :to-be 'projectile-embark-switch-project)
    (expect (lookup-key projectile-embark-project-map "D")
            :to-be 'projectile-remove-known-project))

  (it "the switch action delegates to projectile-switch-project-by-name"
    (spy-on 'projectile-switch-project-by-name)
    (projectile-embark-switch-project "/proj/")
    (expect 'projectile-switch-project-by-name :to-have-been-called-with "/proj/"))

  (it "registers the transformer and the keymap, preserving Embark's own transformer"
    (let* ((prev (lambda (type target) (cons type target)))
           (embark-general-map (make-sparse-keymap))
           (embark-transformer-alist (list (cons 'project-file prev)))
           (embark-keymap-alist nil)
           (projectile--embark-project-file-prev-transform nil))
      (projectile--embark-setup)
      (expect (alist-get 'project-file embark-transformer-alist)
              :to-be #'projectile--embark-project-file-transform)
      (expect projectile--embark-project-file-prev-transform :to-be prev)
      (expect (alist-get 'projectile-project embark-keymap-alist)
              :to-be 'projectile-embark-project-map)
      ;; Worktree candidates are project directories too, so they get the
      ;; same actions.
      (expect (alist-get 'projectile-worktree embark-keymap-alist)
              :to-be 'projectile-embark-project-map)
      (expect (keymap-parent projectile-embark-project-map)
              :to-be embark-general-map)))

  (it "is idempotent, so re-loading Projectile doesn't wrap its own wrapper"
    (let* ((prev (lambda (type target) (cons type target)))
           (embark-general-map (make-sparse-keymap))
           (embark-transformer-alist (list (cons 'project-file prev)))
           (embark-keymap-alist nil)
           (projectile--embark-project-file-prev-transform nil))
      (projectile--embark-setup)
      (let ((registered (length embark-keymap-alist)))
        (projectile--embark-setup)
        (expect projectile--embark-project-file-prev-transform :to-be prev)
        (expect (length embark-keymap-alist) :to-equal registered)))))

(describe "Marginalia integration"
  (it "registers the file annotator for project candidates"
    ;; the registry Marginalia actually ships today
    (let ((marginalia-annotators '((file marginalia-annotate-file builtin none))))
      (projectile--marginalia-setup)
      (expect (alist-get 'projectile-project marginalia-annotators)
              :to-equal '(marginalia-annotate-file builtin none))))

  (it "also registers with the registry name older Marginalia releases used"
    (let ((marginalia-annotator-registry '((file marginalia-annotate-file builtin none))))
      (projectile--marginalia-setup)
      (expect (alist-get 'projectile-project marginalia-annotator-registry)
              :to-equal '(marginalia-annotate-file builtin none))))

  (it "does nothing when neither registry exists, instead of erroring"
    (expect (projectile--marginalia-setup) :not :to-throw)))

(describe "projectile-sort-files"
  (it "returns the files unchanged for the default sort order"
    (let ((projectile-sort-order 'default))
      (expect (projectile-sort-files '("b" "a")) :to-equal '("b" "a"))))

  (it "supports a custom sort function"
    (let ((projectile-sort-order
           (lambda (files) (seq-sort-by #'length #'< files))))
      (expect (projectile-sort-files '("dir/long.el" "a.el" "med.el"))
              :to-equal '("a.el" "med.el" "dir/long.el"))))

  (it "leaves the files unsorted for an unrecognized value"
    ;; A typo'd sort order must not present the project as empty.
    (let ((projectile-sort-order 'no-such-order))
      (expect (projectile-sort-files '("b" "a")) :to-equal '("b" "a")))))

(describe "projectile-verbose"
  ;; The line it draws: Projectile stays quiet about what it does off its
  ;; own bat, and still answers for what you asked it to do.

  (describe "caching the file you just opened"
    (it "says nothing when the find-file hook did it"
      (projectile-test-with-project (("main.el" . ";; x"))
        (let ((projectile-verbose nil)
              (projectile-enable-caching t)
              (root (projectile-project-root)))
          (puthash root '("other.el") projectile-projects-cache)
          (spy-on 'message)
          (with-temp-buffer
            (setq buffer-file-name (expand-file-name "main.el" root))
            (projectile-cache-current-file root))
          ;; it still cached the file...
          (expect (gethash root projectile-projects-cache) :to-contain "main.el")
          ;; ...without announcing it
          (expect 'message :not :to-have-been-called))))

    (it "still answers when you invoke it yourself"
      (projectile-test-with-project (("main.el" . ";; x"))
        (let ((projectile-verbose nil)
              (projectile-enable-caching t)
              (root (projectile-project-root)))
          (puthash root '("other.el") projectile-projects-cache)
          (spy-on 'message)
          (spy-on 'called-interactively-p :and-return-value t)
          (with-temp-buffer
            (setq buffer-file-name (expand-file-name "main.el" root))
            (projectile-cache-current-file root))
          (expect 'message :to-have-been-called)))))

  (describe "a search path entry that doesn't exist"
    (it "says nothing during the automatic scan"
      (let ((projectile-verbose nil))
        (spy-on 'message)
        (projectile-discover-projects-in-directory "/no/such/directory/")
        (expect 'message :not :to-have-been-called)))

    (it "still says so when you run the command"
      (let ((projectile-verbose nil))
        (spy-on 'message)
        (spy-on 'called-interactively-p :and-return-value t)
        (projectile-discover-projects-in-directory "/no/such/directory/")
        (expect 'message :to-have-been-called))))

  (describe "an indexing command that exits non-zero with output"
    (it "keeps the note to itself, but still uses the output"
      (projectile-test-with-sandbox
       (projectile-test-with-files ("project/" "project/.projectile")
         (let ((default-directory (projectile-test-project-root))
               (projectile-verbose nil))
           (spy-on 'message)
           (expect (projectile-files-via-ext-command
                    default-directory "printf 'a.el\\0'; echo boom >&2; exit 1")
                   :to-equal '("a.el"))
           (expect 'message :not :to-have-been-called)))))

    (it "mentions it when asked to be verbose"
      (projectile-test-with-sandbox
       (projectile-test-with-files ("project/" "project/.projectile")
         (let ((default-directory (projectile-test-project-root))
               (projectile-verbose t))
           (spy-on 'message)
           (projectile-files-via-ext-command
            default-directory "printf 'a.el\\0'; echo boom >&2; exit 1")
           (expect 'message :to-have-been-called))))))

  (describe "a session file from another format version"
    (it "is skipped silently, since restore-all can meet a directory of them"
      (projectile-test-with-temp-files ((file ".eld"))
        (let ((projectile-verbose nil))
          (projectile-serialize '(:projectile-session-version 0 :tabs nil) file)
          (spy-on 'message)
          (expect (projectile-session--read-file file) :to-be nil)
          (expect 'message :not :to-have-been-called))))

    (it "says which file it skipped when asked to be verbose"
      (projectile-test-with-temp-files ((file ".eld"))
        (let ((projectile-verbose t))
          (projectile-serialize '(:projectile-session-version 0 :tabs nil) file)
          (spy-on 'message)
          (expect (projectile-session--read-file file) :to-be nil)
          (expect 'message :to-have-been-called)))))

  (describe "what it deliberately does not cover"
    (it "leaves a command's own answer alone"
      ;; `projectile-invalidate-cache' exists to be invoked; saying nothing
      ;; would leave you wondering whether it ran.
      (projectile-test-with-project (("main.el" . ";; x"))
        (let ((projectile-verbose t)
              (root (projectile-project-root)))
          (puthash root '("main.el") projectile-projects-cache)
          (spy-on 'message)
          (projectile-invalidate-cache nil)
          (expect 'message :to-have-been-called))))))

(describe "Projectile's message prefix"
  (describe "projectile--message"
    (it "marks the message as Projectile's"
      (let ((projectile-verbose t))
        (spy-on 'message)
        (projectile--message "watch on %s stopped" "src/")
        (expect 'message :to-have-been-called-with
                "%s%s" "[Projectile] " "watch on src/ stopped")))

    (it "says nothing at all when verbosity is off"
      (let ((projectile-verbose nil))
        (spy-on 'message)
        (projectile--message "watch on %s stopped" "src/")
        (expect 'message :not :to-have-been-called))))

  (describe "projectile--message-always"
    (it "marks the message and speaks regardless of verbosity"
      ;; For what arrives out of a sentinel or a timer: you asked for it,
      ;; so it must report - but by then only the prefix says who is talking.
      (let ((projectile-verbose nil))
        (spy-on 'message)
        (projectile--message-always "finished indexing %s" "/proj/")
        (expect 'message :to-have-been-called-with
                "%s%s" "[Projectile] " "finished indexing /proj/"))))

  (describe "the boundary it draws"
    (it "prefixes what the watch layer reports unprompted"
      (let ((projectile-verbose t)
            (projectile--watch-skipped-projects (make-hash-table :test 'equal)))
        (spy-on 'message)
        (projectile--watch-skipped-once "/proj/" "cannot watch %s" "/proj/")
        (expect (car (spy-calls-args-for 'message 0)) :to-equal "%s%s")
        (expect (nth 1 (spy-calls-args-for 'message 0))
                :to-equal "[Projectile] ")))

    (it "leaves a command answering for itself unprefixed"
      ;; You just pressed the key; the echo area is narrow.
      (projectile-test-with-temp-files ((file ".eld"))
        (let ((projectile-known-projects-file file)
              (projectile-known-projects nil))
          (spy-on 'message)
          (projectile-cleanup-known-projects)
          (expect (car (spy-calls-args-for 'message 0))
                  :not :to-match "Projectile"))))

    (it "keeps the project-name prefix, which says something else"
      (spy-on 'projectile-project-name :and-return-value "webstore")
      (spy-on 'projectile-project-buffers :and-return-value nil)
      (spy-on 'message)
      (projectile-save-project-buffers)
      (expect (car (spy-calls-args-for 'message 0)) :to-match "\\[%s\\]")))

  (describe "what the manual asks for"
    (it "pairs the indexing notice with a done"
      (projectile-test-with-sandbox
       (projectile-test-with-files ("project/" "project/.projectile" "project/a.el")
         (let* ((root (projectile-test-project-root))
                (projectile-indexing-method 'native)
                (projectile-enable-caching t)
                (projectile-projects-cache-time (make-hash-table :test 'equal))
                seen)
           (spy-on 'projectile-project-root :and-return-value root)
           (spy-on 'message :and-call-fake
                   (lambda (fmt &rest args) (push (apply #'format fmt args) seen)))
           (projectile-project-files root)
           (let ((msgs (nreverse seen)))
             (expect (car msgs) :to-match "\\.\\.\\.\\'")
             (expect (car (last msgs)) :to-match "\\.\\.\\.done\\'")
             ;; no space before the ellipsis, which the manual calls out
             (expect (car msgs) :not :to-match " \\.\\.\\."))))))

    (it "leaves no terminal punctuation on a prefixed message"
      (let ((projectile-verbose t)
            said)
        (spy-on 'message :and-call-fake
                (lambda (fmt &rest args) (setq said (apply #'format fmt args))))
        (projectile--message "Cleared the project root cache")
        (expect said :not :to-match "[.!]\\'")))))

(describe "where Projectile keeps its state"
  ;; `locate-user-emacs-file' honours `~/.config/emacs' when the configuration
  ;; lives there, which a hand-rolled `user-emacs-directory' path does not.
  (it "resolves the known projects file through locate-user-emacs-file"
    (expect (eval (car (get 'projectile-known-projects-file 'standard-value)) t)
            :to-equal (locate-user-emacs-file "projectile-bookmarks.eld")))

  (it "resolves the frecency file through locate-user-emacs-file"
    (expect (eval (car (get 'projectile-frecency-file 'standard-value)) t)
            :to-equal (locate-user-emacs-file "projectile-frecency.eld")))

  (it "resolves the session directory through locate-user-emacs-file"
    (expect (eval (car (get 'projectile-session-directory 'standard-value)) t)
            :to-equal (locate-user-emacs-file "projectile-sessions/")))

  (it "keeps the session directory a directory name"
    ;; It is expanded against, so losing the trailing slash would put the
    ;; session files beside it rather than inside it.
    (let ((dir (eval (car (get 'projectile-session-directory 'standard-value)) t)))
      (expect (directory-name-p dir) :to-be-truthy)))

  (it "still lands in user-emacs-directory for a stock configuration"
    ;; The common case must be unchanged - this is a fix for the XDG one.
    (let ((user-emacs-directory "~/.emacs.d/"))
      (expect (locate-user-emacs-file "projectile-bookmarks.eld")
              :to-equal "~/.emacs.d/projectile-bookmarks.eld"))))

(describe "renamed configuration options"
  ;; The old names are obsolete aliases, so a configuration written against
  ;; them keeps working.  Setting one must reach the new option.
  (it "keeps the old name working as an alias for the new one"
    (dolist (pair '((projectile-auto-discover . projectile-auto-discover-projects)
                    (projectile-global-ignore-file-patterns
                     . projectile-globally-ignored-file-regexps)
                    (projectile-related-files-fn-function
                     . projectile-related-files-function)
                    (projectile-cmd-hist-ignoredups
                     . projectile-command-history-ignore-duplicates)
                    (projectile-replace-max-matches . projectile-search-max-matches)
                    (projectile-replace-async . projectile-search-async)
                    (projectile-replace-scan-chunk-size
                     . projectile-search-scan-chunk-size)
                    (projectile-track-known-projects-automatically
                     . projectile-auto-track-known-projects)
                    (projectile-ignored-project-patterns
                     . projectile-ignored-project-regexps)
                    (projectile-watch-directory-limit
                     . projectile-watch-max-directories)
                    (projectile-dashboard-recent-files
                     . projectile-dashboard-max-recent-files)
                    (projectile-session-autosave . projectile-session-auto-save)))
      (expect (indirect-variable (car pair)) :to-be (cdr pair))
      (expect (get (car pair) 'byte-obsolete-variable) :not :to-be nil))))

(describe "the project.el backend"
  (it "answers `project-root' for a Projectile project"
    (expect (project-root (cons 'projectile "/projects/foo/"))
            :to-equal "/projects/foo/"))
  (it "hands project.el the root Projectile found"
    (spy-on 'projectile-project-root :and-return-value "/projects/foo/")
    (expect (project-root (project-projectile "/projects/foo/src/"))
            :to-equal "/projects/foo/")))

(describe "autoload cookies"
  (it "sit on public definitions only"
    ;; A helper inserted between a cookie and its command inherits the
    ;; cookie, and the command silently loses it.
    (let (private)
      (dolist (file (directory-files
                     (file-name-directory (locate-library "projectile.el" t))
                     t "\\`projectile.*\\.el\\'"))
        (with-temp-buffer
          (insert-file-contents file)
          (while (re-search-forward
                  "^;;;###autoload\n(\\(?:cl-\\)?def[a-z-]+ \\(projectile--[^ \n]+\\)" nil t)
            (push (match-string 1) private))))
      (expect private :to-be nil)))

  (it "covers projectile-run-test-at-point"
    (with-temp-buffer
      (insert-file-contents (locate-library "projectile-tasks.el" t))
      (expect (re-search-forward
               "^;;;###autoload\n(defun projectile-run-test-at-point " nil t)
              :to-be-truthy))))

;;; projectile-core-test.el ends here
