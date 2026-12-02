;;; projectile-tasks.el --- Project commands and tasks for Projectile -*- lexical-binding: t -*-

;; Copyright © 2011-2026 Bozhidar Batsov

;; Author: Bozhidar Batsov <bozhidar@batsov.dev>
;; URL: https://github.com/bbatsov/projectile
;; Keywords: project, convenience

;; This file is part of the Projectile package; it carries no
;; `Package-Requires' header of its own so it isn't mistaken for a
;; standalone package.

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, see
;; <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Building and running a project: the configure, compile, test, install,
;; package and run commands and how each resolves what to run, the tasks
;; a project defines in its Makefile, justfile and the like, running the
;; test at point, and repeating the last command or task.
;;
;; `projectile' loads this file itself, so there is nothing to require.
;;
;;; Code:

(require 'projectile)

;; Only available on Emacs 29+ built with tree-sitter support; every call
;; site is guarded at runtime (see `projectile-run-test-at-point').
(declare-function treesit-available-p "treesit.c")
(declare-function treesit-parser-list "treesit.c")
(declare-function treesit-node-at "treesit")
(declare-function treesit-node-parent "treesit.c")
(declare-function treesit-node-type "treesit.c")
(declare-function treesit-node-child "treesit.c")
(declare-function treesit-node-child-by-field-name "treesit.c")
(declare-function treesit-node-prev-sibling "treesit.c")
(declare-function treesit-node-children "treesit")
(declare-function treesit-node-text "treesit")

;;; Lifecycle command plumbing
;;
;; What the configure/compile/test/install/package/run commands are made of,
;; as opposed to the commands themselves (see `;;; Lifecycle commands'): the
;; per-project caches of the last command used, the dirconfig overrides, and
;; the phase descriptors that tie the two together.

(defvar projectile-configure-cmd-map
  (make-hash-table :test 'equal)
  "A mapping between projects and the last configure command used on them.")

(defvar projectile-compilation-cmd-map
  (make-hash-table :test 'equal)
  "A mapping between projects and the last compilation command used on them.")

(defvar projectile-install-cmd-map
  (make-hash-table :test 'equal)
  "A mapping between projects and the last install command used on them.")

(defvar projectile-package-cmd-map
  (make-hash-table :test 'equal)
  "A mapping between projects and the last package command used on them.")

(defvar projectile-test-cmd-map
  (make-hash-table :test 'equal)
  "A mapping between projects and the last test command used on them.")

(defvar projectile-run-cmd-map
  (make-hash-table :test 'equal)
  "A mapping between projects and the last run command used on them.")

(defconst projectile--lifecycle-phases
  '((:name configure :prompt "Configure command: " :save-buffers t
     :cmd-map projectile-configure-cmd-map
     :dir-local-var projectile-project-configure-cmd
     :default-fn projectile--expand-configure-command
     :command-fn projectile-configure-command)
    (:name compile :prompt "Compile command: " :save-buffers t
     :cmd-map projectile-compilation-cmd-map
     :dir-local-var projectile-project-compilation-cmd
     :default-fn projectile-default-compilation-command
     :command-fn projectile-compilation-command)
    (:name test :prompt "Test command: " :save-buffers t
     :cmd-map projectile-test-cmd-map
     :dir-local-var projectile-project-test-cmd
     :default-fn projectile-default-test-command
     :command-fn projectile-test-command)
    (:name install :prompt "Install command: " :save-buffers t
     :cmd-map projectile-install-cmd-map
     :dir-local-var projectile-project-install-cmd
     :default-fn projectile-default-install-command
     :command-fn projectile-install-command)
    (:name package :prompt "Package command: " :save-buffers t
     :cmd-map projectile-package-cmd-map
     :dir-local-var projectile-project-package-cmd
     :default-fn projectile-default-package-command
     :command-fn projectile-package-command)
    (:name run :prompt "Run command: " :save-buffers nil
     :cmd-map projectile-run-cmd-map
     :dir-local-var projectile-project-run-cmd
     :default-fn projectile-default-run-command
     :command-fn projectile-run-command))
  "Descriptors for the project lifecycle phases.

Each entry is a plist with the phase symbol (`:name', also used as the
command type for the per-type command history), the variable caching
the last command per project (`:cmd-map'), the .dir-locals.el override
variable (`:dir-local-var'), a function of the project type returning
the default command (`:default-fn'), the public command resolver
\(`:command-fn'), the prompt prefix (`:prompt') and whether to save the
project's buffers before running the command (`:save-buffers').")

(defun projectile--phase-descriptor (phase)
  "Return the lifecycle descriptor for PHASE (a symbol like `compile')."
  (or (seq-find (lambda (descriptor) (eq (plist-get descriptor :name) phase))
                projectile--lifecycle-phases)
      (error "Unknown project lifecycle phase `%s'" phase)))

;;;###autoload
(defun projectile-discard-command-cache ()
  "Discard the cached lifecycle commands for the current project.

Projectile caches the last command used for each of the configure,
compile, test, install, package, and run actions and prefers it over the
value from `.dir-locals.el' or the project type's default.  After
editing those, run this command so the next invocation re-reads them.
Handy on `after-save-hook' for `.dir-locals.el' buffers.

This only clears the cached commands, not the command history offered at
the prompt.  See also `projectile-discard-root-cache'."
  (interactive)
  (let ((root (projectile-acquire-root)))
    (dolist (descriptor projectile--lifecycle-phases)
      (let ((command-map (symbol-value (plist-get descriptor :cmd-map))))
        (dolist (dir (hash-table-keys command-map))
          (when (string-prefix-p root dir)
            (remhash dir command-map)))))
    ;; Give feedback when invoked interactively; stay quiet when used
    ;; programmatically (e.g. from `after-save-hook') unless verbose.
    (if (called-interactively-p 'interactive)
        (message "Discarded the command cache for %s" root)
      (projectile--message "Discarded the command cache for %s" root))))

(defvar projectile-project-enable-cmd-caching t
  "Enables command caching for the project.  Set to nil to disable.
Should be set via .dir-locals.el.")
(put 'projectile-project-enable-cmd-caching 'safe-local-variable #'booleanp)

(defun projectile--cache-project-commands-p ()
  "Whether to cache project commands.
The variable `projectile-project-enable-cmd-caching' is typically
set via .dir-locals.el, which applies it buffer-locally in file
buffers."
  projectile-project-enable-cmd-caching)

(defvar projectile-project-configure-cmd nil
  "The command to use with `projectile-configure-project'.
It takes precedence over the default command for the project type when set.
Should be set via .dir-locals.el.")
(put 'projectile-project-configure-cmd 'safe-local-variable #'stringp)

(defvar projectile-project-compilation-cmd nil
  "The command to use with `projectile-compile-project'.
It takes precedence over the default command for the project type when set.
Should be set via .dir-locals.el.")
(put 'projectile-project-compilation-cmd 'safe-local-variable #'stringp)

(defvar projectile-project-compilation-dir nil
  "The directory to use with `projectile-compile-project'.
The directory path is relative to the project root.
Should be set via .dir-locals.el.")
(put 'projectile-project-compilation-dir 'safe-local-variable #'stringp)

(defvar projectile-project-test-cmd nil
  "The command to use with `projectile-test-project'.
It takes precedence over the default command for the project type when set.
Should be set via .dir-locals.el.")
(put 'projectile-project-test-cmd 'safe-local-variable #'stringp)

(defvar projectile-project-install-cmd nil
  "The command to use with `projectile-install-project'.
It takes precedence over the default command for the project type when set.
Should be set via .dir-locals.el.")
(put 'projectile-project-install-cmd 'safe-local-variable #'stringp)

(defvar projectile-project-package-cmd nil
  "The command to use with `projectile-package-project'.
It takes precedence over the default command for the project type when set.
Should be set via .dir-locals.el.")
(put 'projectile-project-package-cmd 'safe-local-variable #'stringp)

(defvar projectile-project-run-cmd nil
  "The command to use with `projectile-run-project'.
It takes precedence over the default command for the project type when set.
Should be set via .dir-locals.el.")
(put 'projectile-project-run-cmd 'safe-local-variable #'stringp)

;;; Project tasks
;;
;; A project's named tasks, both the ones configured in `projectile-tasks'
;; and the ones discovered from the build tool.  Running them lives in
;; `;;; Tasks, and repeating what you ran last'.

(defun projectile-tasks-safe-p (value)
  "Return non-nil if VALUE is a safe directory-local `projectile-tasks'.
Only an alist mapping task-name strings to command strings is
considered safe.  Function commands are rejected: a .dir-locals.el
travels with the project, so a function value could execute arbitrary
code the moment a task is run."
  (let ((safe t))
    (while (and safe (consp value))
      (let ((entry (car value)))
        (setq safe (and (consp entry)
                        (stringp (car entry))
                        (stringp (cdr entry)))))
      (setq value (cdr value)))
    (and safe (null value))))

(defcustom projectile-tasks nil
  "An alist of named tasks that can be run with `projectile-run-task'.

Each entry has the form (TASK-NAME . COMMAND), where TASK-NAME is a
string and COMMAND is either a shell command string or a function
called with no arguments (and `default-directory' set to the project
root) that returns such a string.

Command strings support the same `%p' placeholder as the lifecycle
commands; it's replaced with the project name at execution time.

The variable can be set globally, per project type (see the `:tasks'
keyword of `projectile-register-project-type'), or per project via
.dir-locals.el, which makes the tasks shareable through your VCS.
Entries here override same-named tasks defined by the project type
\(see `projectile-project-tasks').

Note that only string commands are safe as a directory-local value;
tasks with function commands have to be defined globally or via a
project type."
  :group 'projectile
  :type '(alist :key-type (string :tag "Task name")
                :value-type (choice (string :tag "Shell command")
                                    (function :tag "Function returning a shell command")))
  :safe #'projectile-tasks-safe-p
  :package-version '(projectile . "3.1.0"))

;;;; Task discovery
;;
;; Most projects already describe their tasks somewhere - npm scripts,
;; Makefile targets, justfile recipes - and retyping those into
;; `projectile-tasks' is busy-work.  A provider reads one such file and
;; turns it into tasks, which are offered alongside the configured ones.
;;
;; Providers are deliberately simple readers rather than full parsers:
;; they only need the task names, and they must not shell out (that
;; would make `projectile-run-task' pay for a process launch, and go
;; wrong over TRAMP).

(defcustom projectile-discover-tasks t
  "Whether to offer the tasks a project's own tooling defines.

When non-nil `projectile-run-task' also lists the tasks found by
`projectile-task-providers' - npm scripts, Makefile targets and so on -
in addition to the tasks configured via `projectile-tasks' and the
project type.  Discovered tasks are named after the tool that defines
them (e.g. `npm:build'), so they never collide with configured ones."
  :group 'projectile
  :type 'boolean
  :package-version '(projectile . "3.3.0"))

(defcustom projectile-task-providers
  '(projectile-tasks-from-npm
    projectile-tasks-from-deno
    projectile-tasks-from-composer
    projectile-tasks-from-just
    projectile-tasks-from-taskfile
    projectile-tasks-from-rake
    projectile-tasks-from-make)
  "Functions that discover the tasks a project's tooling defines.

Each function is called with the project root and should return an
alist of (TASK-NAME . COMMAND), both strings, or nil when the project
has nothing it recognizes.  A function that signals is ignored, so a
malformed manifest can't break `projectile-run-task'.

Task names should carry a tool prefix (`npm:build', `make:test'), which
is what keeps the providers from colliding with each other and with the
configured tasks."
  :group 'projectile
  :type '(repeat function)
  :package-version '(projectile . "3.3.0"))

(defvar projectile--task-entry-set nil
  "Entries of the project root being scanned for tasks, or nil.
Bound by `projectile-discovered-tasks' so the providers can answer
\"is this manifest here?\" from a single directory listing instead of
stat-ing every candidate name (see `projectile--directory-entry-set').")

(defun projectile--task-file (project-root name)
  "Return NAME under PROJECT-ROOT when it exists as a readable file."
  (when (or (null projectile--task-entry-set)
            (gethash name projectile--task-entry-set))
    (let ((file (expand-file-name name project-root)))
      (and (file-readable-p file)
           (not (file-directory-p file))
           file))))

(defun projectile--first-task-file (project-root names)
  "Return the first of NAMES that exists under PROJECT-ROOT."
  (seq-some (lambda (name) (projectile--task-file project-root name)) names))

(defun projectile--tasks-named (names prefix command-format)
  "Turn NAMES into tasks called `PREFIX:NAME'.
Each task runs COMMAND-FORMAT with the name substituted for its `%s'."
  (mapcar (lambda (name)
            (cons (format "%s:%s" prefix name) (format command-format name)))
          names))

(defun projectile--json-tasks (file key prefix command-format)
  "Return the tasks under KEY in the JSON object in FILE.
Each key of that object becomes a task named `PREFIX:KEY', running
COMMAND-FORMAT with the key substituted for its `%s'."
  (when-let* ((json (projectile--read-json-file file
                                                :object-type 'alist
                                                :array-type 'list
                                                :null-object nil
                                                :false-object nil))
              ;; A JSON document that isn't an object parses to something
              ;; `alist-get' would choke on.
              (object (and (consp json) json))
              (entries (alist-get key object)))
    (projectile--tasks-named (mapcar (lambda (entry) (symbol-name (car entry))) entries)
                             prefix command-format)))

(defun projectile--npm-runner (project-root)
  "Return the package manager command to use in PROJECT-ROOT.
Derived from the lock file present, so it holds regardless of which
project type won detection."
  (cond ((projectile--task-file project-root "pnpm-lock.yaml") "pnpm")
        ((projectile--task-file project-root "yarn.lock") "yarn")
        ((projectile--first-task-file project-root projectile--bun-lock-names) "bun")
        (t "npm")))

(defun projectile-tasks-from-npm (project-root)
  "Return the npm scripts of the project in PROJECT-ROOT as tasks.
The scripts run through whichever package manager the project's lock
file points at."
  (when-let* ((file (projectile--task-file project-root "package.json")))
    (let ((runner (projectile--npm-runner project-root)))
      (projectile--json-tasks file 'scripts runner (concat runner " run %s")))))

(defun projectile-tasks-from-deno (project-root)
  "Return the Deno tasks of the project in PROJECT-ROOT."
  (when-let* ((file (projectile--first-task-file
                     project-root projectile--deno-config-names)))
    (projectile--json-tasks file 'tasks "deno" "deno task %s")))

(defun projectile-tasks-from-composer (project-root)
  "Return the Composer scripts of the project in PROJECT-ROOT."
  (when-let* ((file (projectile--task-file project-root "composer.json")))
    (projectile--json-tasks file 'scripts "composer" "composer run-script %s")))

(defun projectile--matches-in-file (file regexp)
  "Return the first capture group of every match of REGEXP in FILE.
Matching is case-sensitive and the results keep their order, with
duplicates dropped."
  (let (names)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let ((case-fold-search nil))
        (while (re-search-forward regexp nil t)
          (let ((name (match-string 1)))
            (unless (member name names)
              (push name names))))))
    (nreverse names)))

(defun projectile--just-modules (file)
  "Return the modules the justfile FILE declares, as (NAME . PATH) pairs.
PATH is the module's explicit source path, or nil when it has none."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((case-fold-search nil)
          modules)
      ;; `mod NAME' or `mod? NAME', optionally followed by a quoted path
      ;; and a comment.  Anchoring at the end of the line keeps a recipe
      ;; called `mod' that takes a parameter from reading as a module.
      (while (re-search-forward
              (concat "^mod\\??[ \t]+\\([a-zA-Z_][a-zA-Z0-9_-]*\\)"
                      "\\(?:[ \t]+\\(?:'\\([^'\n]*\\)'\\|\"\\([^\"\n]*\\)\"\\)\\)?"
                      "[ \t]*\\(?:#.*\\)?$")
              nil t)
        (push (cons (match-string 1) (or (match-string 2) (match-string 3)))
              modules))
      (nreverse modules))))

(defun projectile--just-module-file (directory name path)
  "Return the source file of the just module NAME declared in DIRECTORY.
PATH is the module's explicit path, or nil.  Like just itself, look for
NAME.just, then for `mod.just' or a justfile in the NAME directory; an
explicit PATH that names a directory is searched the same way."
  (let* ((names (cons "mod.just" projectile--justfile-names))
         (candidates
          (if path
              (let ((file (expand-file-name path directory)))
                (if (file-directory-p file)
                    (mapcar (lambda (name) (expand-file-name name file)) names)
                  (list file)))
            (cons (expand-file-name (concat name ".just") directory)
                  (let ((module-directory (expand-file-name name directory)))
                    (mapcar (lambda (name) (expand-file-name name module-directory))
                            names))))))
    (seq-find (lambda (file)
                (and (file-readable-p file) (not (file-directory-p file))))
              candidates)))

(defun projectile--just-recipes (file &optional prefix seen)
  "Return the recipes of the justfile FILE and of the modules it declares.
The recipes of a module are qualified with its path the way just names
them (`foo::build').  PREFIX is the module path of FILE itself, and SEEN
lists the files already read, so a module that loops back is skipped."
  (let ((seen (cons file seen))
        (directory (file-name-directory file)))
    (append
     ;; A recipe starts in column zero, may be marked quiet with `@' and
     ;; may take parameters.  The lookahead keeps `:=', which is an
     ;; assignment, from reading as a recipe.
     (mapcar (lambda (recipe) (concat prefix recipe))
             (projectile--matches-in-file
              file "^@?\\([a-zA-Z_][a-zA-Z0-9_-]*\\)[^:\n]*:\\(?:[^=\n]\\|$\\)"))
     (mapcan (lambda (module)
               (when-let* ((module-file (projectile--just-module-file
                                         directory (car module) (cdr module)))
                           ((not (member module-file seen))))
                 (projectile--just-recipes module-file
                                           (concat prefix (car module) "::")
                                           seen)))
             (projectile--just-modules file)))))

(defun projectile-tasks-from-just (project-root)
  "Return the recipes of the justfile in PROJECT-ROOT as tasks.
The recipes of the modules it declares with `mod' are included too,
qualified with the module's name (`just:foo::build')."
  (when-let* ((file (projectile--first-task-file
                     project-root projectile--justfile-names)))
    (projectile--tasks-named (projectile--just-recipes file) "just" "just %s")))

(defun projectile--taskfile-task-names (file)
  "Return the keys of the top-level `tasks:' mapping in the Taskfile FILE.
Those are the lines indented exactly one level under it; anything deeper
belongs to a task rather than naming one."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((case-fold-search nil)
          names)
      (when (re-search-forward "^tasks:[ \t]*$" nil t)
        (forward-line 1)
        (let ((indent (current-indentation)))
          (while (and (not (eobp))
                      (or (looking-at-p "^[ \t]*$")
                          (< 0 (current-indentation))))
            (when (and (= (current-indentation) indent)
                       (looking-at "[ \t]+\\([a-zA-Z0-9_.:-]+\\):"))
              (let ((name (match-string 1)))
                (unless (member name names)
                  (push name names))))
            (forward-line 1))))
      (nreverse names))))

(defun projectile-tasks-from-taskfile (project-root)
  "Return the tasks of the go-task Taskfile in PROJECT-ROOT."
  (when-let* ((file (projectile--first-task-file
                     project-root projectile--taskfile-names)))
    (projectile--tasks-named (projectile--taskfile-task-names file)
                             "task" "task %s")))

(defun projectile-tasks-from-make (project-root)
  "Return the targets of the Makefile in PROJECT-ROOT as tasks.
Only plain named targets are offered - pattern rules, file targets and
the special dot-targets aren't things you'd run by hand."
  (when-let* ((file (projectile--first-task-file
                     project-root projectile--makefile-names)))
    (projectile--tasks-named
     (projectile--matches-in-file
      file "^\\([a-zA-Z0-9][a-zA-Z0-9_-]*\\)[ \t]*:\\(?:[^=\n]\\|$\\)")
     "make" "make %s")))

(defun projectile--rake-task-files (project-root)
  "Return the files rake tasks may be defined in under PROJECT-ROOT.
That's the project's Rakefile plus the `.rake' files in the usual task
directories (see `projectile--rake-task-directories').  Returns nil when
the project has no Rakefile, since without one there's nothing for rake
to run - which also keeps this provider free for non-Ruby projects."
  (when-let* ((rakefile (projectile--first-task-file
                         project-root projectile--rakefile-names)))
    (cons rakefile
          (mapcan (lambda (dir)
                    (let ((dir (expand-file-name dir project-root)))
                      (when (file-directory-p dir)
                        (ignore-errors
                          (directory-files dir t "\\.rake\\'" 'nosort)))))
                  projectile--rake-task-directories))))

(defun projectile--rake-task-names (file)
  "Return the names of the rake tasks defined in FILE.

Only tasks whose name is written out literally are returned: a name
built from a variable (`task type, [:id]') can't be known without
running rake, which this deliberately doesn't do.  Names are qualified
with the `namespace' blocks they sit in, so a task is returned under the
name you'd actually invoke it by."
  (let ((names nil)
        ;; Stack of (INDENT . NAME) for the `namespace' blocks we're in.
        (namespaces nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let ((case-fold-search nil))
        (while (not (eobp))
          (let ((indent (current-indentation)))
            (cond
             ;; Leaving a block: drop the namespace it opened, if any.
             ((looking-at "[ \t]*end\\_>")
              (when (and namespaces (<= indent (caar namespaces)))
                (pop namespaces)))
             ((looking-at "[ \t]*namespace[ \t]+[:'\"]?\\([a-zA-Z0-9_][a-zA-Z0-9_-]*\\)")
              (push (cons indent (match-string 1)) namespaces))
             ;; `task' followed by whitespace - not `task.files = ...',
             ;; which is a method call on a block argument.
             ((looking-at
               (concat "[ \t]*\\(?:multi\\)?task[ \t]+"
                       ;; :symbol | 'string' | "string" | bare-word:
                       "\\(?::\\([a-zA-Z0-9_][a-zA-Z0-9_:-]*\\)"
                       "\\|[\"']\\([^\"'\n]+\\)[\"']"
                       "\\|\\([a-zA-Z0-9_][a-zA-Z0-9_-]*\\):\\)"))
              (let* ((name (or (match-string 1) (match-string 2) (match-string 3)))
                     (qualified (string-join
                                 (append (reverse (mapcar #'cdr namespaces))
                                         (list name))
                                 ":")))
                (unless (member qualified names)
                  (push qualified names))))))
          (forward-line 1))))
    (nreverse names)))

(defun projectile-tasks-from-rake (project-root)
  "Return the rake tasks of the project in PROJECT-ROOT.
The tasks are read out of the project's Rakefile and `.rake' files
rather than by running `rake -T', which would load the whole
application."
  (when-let* ((files (projectile--rake-task-files project-root)))
    (let ((runner (if (projectile--task-file project-root "Gemfile")
                      "bundle exec rake"
                    "rake")))
      (projectile--tasks-named
       (delete-dups (mapcan #'projectile--rake-task-names files))
       "rake" (concat runner " %s")))))

(defun projectile-discovered-tasks (&optional project-root)
  "Return the tasks discovered in the project at PROJECT-ROOT.
PROJECT-ROOT defaults to the current project's root.  The tasks come
from `projectile-task-providers'; a provider that signals is skipped."
  (when projectile-discover-tasks
    (when-let* ((root (or project-root (projectile-project-root)))
                ;; One listing of the root answers every provider's
                ;; "does this manifest exist?" question.
                (projectile--task-entry-set (projectile--directory-entry-set root)))
      (seq-mapcat (lambda (provider)
                    (condition-case err
                        (funcall provider root)
                      (error
                       (projectile--message "Task provider %s failed: %s"
                                            provider (error-message-string err))
                       nil)))
                  projectile-task-providers))))

(defun projectile--merge-tasks (&rest task-lists)
  "Merge TASK-LISTS into one alist, earlier lists winning on name."
  (let (merged)
    (dolist (tasks task-lists)
      (dolist (task tasks)
        (unless (assoc (car task) merged)
          (push task merged))))
    (nreverse merged)))

(defun projectile-project-tasks (&optional project-type project-root)
  "Return the effective tasks alist for the current project.

That's the PROJECT-TYPE's `:tasks' table (PROJECT-TYPE defaults to the
current project's type) merged with `projectile-tasks', whose entries -
set globally or per project via .dir-locals.el - override same-named
project-type tasks, and with the tasks discovered in PROJECT-ROOT by
`projectile-task-providers', which lose to both."
  (let ((type-tasks (projectile-project-type-attribute
                     (or project-type (projectile-project-type)) 'tasks)))
    (projectile--merge-tasks projectile-tasks
                             type-tasks
                             (projectile-discovered-tasks project-root))))

(defun projectile-default-generic-command (project-type command-type)
  "Generic retrieval of COMMAND-TYPEs default cmd-value for PROJECT-TYPE.

If found, checks if value is symbol or string.  In case of symbol
resolves to function `funcall's.  Return value of function MUST
be string to be executed as command."
  (let ((command (plist-get (alist-get project-type projectile-project-types) command-type)))
    (cond
     ((not command) nil)
     ((stringp command) command)
     ((functionp command)
      (funcall command))
     (t
      (error "The value for: %s in project-type: %s was neither a function nor a string" command-type project-type)))))

(defun projectile-default-configure-command (project-type)
  "Retrieve default configure command for PROJECT-TYPE."
  (projectile-default-generic-command project-type 'configure-command))

(defun projectile-default-compilation-command (project-type)
  "Retrieve default compilation command for PROJECT-TYPE."
  (projectile-default-generic-command project-type 'compile-command))

(defun projectile-default-compilation-dir (project-type)
  "Retrieve default compilation directory for PROJECT-TYPE."
  (projectile-default-generic-command project-type 'compilation-dir))

(defun projectile-default-test-command (project-type)
  "Retrieve default test command for PROJECT-TYPE."
  (projectile-default-generic-command project-type 'test-command))

(defun projectile-default-install-command (project-type)
  "Retrieve default install command for PROJECT-TYPE."
  (projectile-default-generic-command project-type 'install-command))

(defun projectile-default-package-command (project-type)
  "Retrieve default package command for PROJECT-TYPE."
  (projectile-default-generic-command project-type 'package-command))

(defun projectile-default-run-command (project-type)
  "Retrieve default run command for PROJECT-TYPE."
  (projectile-default-generic-command project-type 'run-command))

(defun projectile--expand-configure-command (project-type)
  "Default configure command for PROJECT-TYPE with the project root filled in.
The command may contain a `%s' placeholder which is replaced with
the project root."
  (when-let* ((cmd-format-string (projectile-default-configure-command project-type)))
    (format cmd-format-string (projectile-project-root))))

(defun projectile--phase-command (phase compile-dir)
  "Resolve the command to run for lifecycle PHASE in COMPILE-DIR.
Checks the phase's command cache first, then its .dir-locals.el
override variable and finally the default command for the current
project type."
  (let ((descriptor (projectile--phase-descriptor phase)))
    (or (gethash compile-dir (symbol-value (plist-get descriptor :cmd-map)))
        (symbol-value (plist-get descriptor :dir-local-var))
        (funcall (plist-get descriptor :default-fn) (projectile-project-type)))))

(defun projectile-configure-command (compile-dir)
  "Retrieve the configure command for COMPILE-DIR.
Checks `projectile-configure-cmd-map' for the last configure command
that was invoked on the project, then `projectile-project-configure-cmd'
supplied via .dir-locals.el and finally the default configure command
for a project of that type."
  (projectile--phase-command 'configure compile-dir))

;;; Compilation buffers, and resolving a command
;;
;; Where a lifecycle command's output goes and what it's called, plus the
;; per-phase readers that resolve which command to run.


(defvar projectile--compilation-command-type nil
  "Lifecycle command type of the compilation being started, or nil.
Bound by `projectile--run-project-cmd' for the duration of the call, so
`projectile-compilation-buffer-name' - which `compile' calls with nothing
but the mode name - can tell a test run from a build.")

(defun projectile-compilation-buffer-scope ()
  "Return the aspects a compilation buffer's name is qualified by.
A list of `project' and/or `command'.  Normalizes the t shorthand of
`projectile-compilation-buffer-scope' and folds in the two obsolete
booleans it replaced, for a configuration that still sets one."
  (let ((scope (if (eq projectile-compilation-buffer-scope t)
                   '(project command)
                 projectile-compilation-buffer-scope)))
    (with-no-warnings
      (append (unless (memq 'project scope)
                (and projectile-per-project-compilation-buffer '(project)))
              (unless (memq 'command scope)
                (and projectile-per-command-compilation-buffer '(command)))
              scope))))

(defun projectile-compilation-buffer-name (compilation-mode)
  "Meant to be used for `compilation-buffer-name-function'.
Argument COMPILATION-MODE is the name of the major mode used for the
compilation buffer.

The name is qualified by the project and/or the lifecycle command type,
according to `projectile-compilation-buffer-scope'."
  (let* ((scope (projectile-compilation-buffer-scope))
         (qualifiers
          (delq nil
                (list (and (memq 'project scope)
                           (projectile-project-p)
                           (projectile-project-name))
                      (and (memq 'command scope)
                           projectile--compilation-command-type
                           (symbol-name projectile--compilation-command-type))))))
    (concat "*" (downcase compilation-mode) "*"
            (if qualifiers
                (concat "<" (string-join qualifiers ":") ">")
              ""))))

(defun projectile-current-project-buffer-p ()
  "Meant to be used for `compilation-save-buffers-predicate`.
This indicates whether the current buffer is in the same project as the current
window (including returning true if neither is in a project)."
  (let ((root (with-current-buffer (window-buffer) (projectile-project-root))))
    (or (not root)
        (projectile-project-buffer-p (current-buffer) root))))

(defun projectile-compilation-command (compile-dir)
  "Retrieve the compilation command for COMPILE-DIR.
Checks `projectile-compilation-cmd-map' for the last compile command
that was invoked on the project, then `projectile-project-compilation-cmd'
supplied via .dir-locals.el and finally the default compilation command
for a project of that type."
  (projectile--phase-command 'compile compile-dir))

(defun projectile-test-command (compile-dir)
  "Retrieve the test command for COMPILE-DIR.
Checks `projectile-test-cmd-map' for the last test command that was
invoked on the project, then `projectile-project-test-cmd' supplied
via .dir-locals.el and finally the default test command for a project
of that type."
  (projectile--phase-command 'test compile-dir))

(defun projectile-install-command (compile-dir)
  "Retrieve the install command for COMPILE-DIR.
Checks `projectile-install-cmd-map' for the last install command that
was invoked on the project, then `projectile-project-install-cmd'
supplied via .dir-locals.el and finally the default install command
for a project of that type."
  (projectile--phase-command 'install compile-dir))

(defun projectile-package-command (compile-dir)
  "Retrieve the package command for COMPILE-DIR.
Checks `projectile-package-cmd-map' for the last package command that
was invoked on the project, then `projectile-project-package-cmd'
supplied via .dir-locals.el and finally the default package command
for a project of that type."
  (projectile--phase-command 'package compile-dir))

(defun projectile-run-command (compile-dir)
  "Retrieve the run command for COMPILE-DIR.
Checks `projectile-run-cmd-map' for the last run command that was
invoked on the project, then `projectile-project-run-cmd' supplied
via .dir-locals.el and finally the default run command for a project
of that type."
  (projectile--phase-command 'run compile-dir))

(defvar projectile--command-tasks-directory nil
  "Directory whose tasks a command prompt suggests, when not the project root.
Bound by the subproject commands to the subproject: its command runs
there, so the root's Make targets are of no use to it.")

(defun projectile--command-suggestions (command command-type root)
  "Return commands worth offering at a prompt that starts out with COMMAND.

COMMAND-TYPE is what the prompt is for - a lifecycle phase such as
`compile' or `test', or anything else for a prompt that is not for one.
The suggestions are the default command of the project's type for that
phase, followed by the commands of the tasks of the project at ROOT
\(see `projectile-project-tasks'), the tasks named after the phase
first.  COMMAND itself is left out: it is in the prompt already.

Only commands that are plain strings are suggested.  A type or a task
whose command is a function is meant to be called when it is run - the
CMake preset pickers ask a question - and not to fill in a prompt.

Nothing is suggested for a remote ROOT, where discovering the tasks
means reading several files over TRAMP before the prompt can show."
  (unless (file-remote-p root)
    (let* ((phase (and command-type (symbolp command-type) command-type))
           (default (and phase
                         (plist-get (alist-get (projectile-project-type)
                                               projectile-project-types)
                                    (intern (format "%s-command" phase)))))
           (tasks (seq-filter (lambda (task) (stringp (cdr task)))
                              (ignore-errors (projectile-project-tasks nil root))))
           ;; a compile prompt is after the "build" task as much as after
           ;; one called "compile"
           (wanted (and phase
                        (concat "\\(?:\\`\\|[^[:alnum:]]\\)"
                                (if (eq phase 'compile)
                                    "\\(?:build\\|compile\\)"
                                  (regexp-quote (symbol-name phase)))
                                "\\(?:[^[:alnum:]]\\|\\'\\)")))
           (named (and wanted
                       (seq-filter (lambda (task)
                                     (string-match-p wanted (car task)))
                                   tasks))))
      (delete-dups
       (remove command
               (append (and (stringp default) (list default))
                       (mapcar #'cdr named)
                       (mapcar #'cdr tasks)))))))

(defun projectile-read-command (prompt command &optional command-type)
  "Adapted from the function `compilation-read-command'.

COMMAND-TYPE, when non-nil, selects the per-type command history
\(see `projectile--get-command-history') as the minibuffer history.

\\`M-p' goes back through that history, and \\`M-n' forward through what
the project itself suggests running (see
`projectile--command-suggestions')."
  (let* ((root (projectile-acquire-root))
         (compile-history
          ;; fetch the command history for the current project
          (ring-elements (projectile--get-command-history root command-type))))
    (read-shell-command prompt command
                        (if (equal (car compile-history) command)
                            '(compile-history . 1)
                          'compile-history)
                        (projectile--command-suggestions
                         command command-type
                         (or projectile--command-tasks-directory root)))))

;;; Lifecycle commands
;;
;; Configure, compile, test, install, package and run: the six phases a
;; project is driven through from Projectile.  Each resolves its command
;; the same way (cache, then .dir-locals.el, then the project type's
;; default), remembers what you ran, and hands it to `compile'.  The
;; subproject variants at the end of the section are the same six, scoped
;; to the part of a monorepo you're in.


(defun projectile-compilation-dir (&optional base)
  "Retrieve the compilation directory for this project.

BASE, when non-nil, is the directory the project type's compilation
directory is resolved against instead of the project root - a
subproject's root, say, so a Meson module builds in its own `build'
directory rather than the repository's."
  (let* ((base (or base (projectile-acquire-root)))
         (type (projectile-project-type base))
         (comp-dir (or projectile-project-compilation-dir
                       (projectile-default-compilation-dir type))))
    (if comp-dir
        (expand-file-name (file-name-as-directory comp-dir) base)
      base)))

(defun projectile-maybe-read-command (arg default-cmd prompt &optional command-type)
  "Prompt user for command unless DEFAULT-CMD is an Elisp function.
COMMAND-TYPE is forwarded to `projectile-read-command' to pick the
per-type command history."
  (if (and (or (stringp default-cmd) (null default-cmd))
           (or compilation-read-command arg))
      (projectile-read-command prompt default-cmd command-type)
    default-cmd))

(defun projectile-run-compilation (cmd &optional use-comint-mode)
  "Run external or Elisp compilation command CMD."
  (if (functionp cmd)
      (funcall cmd)
    (compile cmd use-comint-mode)))

(defvar projectile-project-command-history (make-hash-table :test 'equal)
  "The history of last executed project commands, per project.

Indexed by whatever `projectile--command-history-key' makes of a project
root, which is the repository the project is a checkout of when that can
be established and the root itself otherwise.")

(defun projectile--command-history-key (project-root)
  "Return the key PROJECT-ROOT's command history is stored under.

That's PROJECT-ROOT itself, unless `projectile-command-history-scope' asks
for a repository-wide history and the repository can be identified - then
it's a spelling of the repository, so that every checkout of it reaches the
same history.

The upstream is preferred over the repository directory because it is the
broader of the two: worktrees of one repository agree on it, and so do
separate clones, which is the same arrangement done by hand.  A repository
with no upstream falls back to the directory its checkouts share, which
still covers its worktrees.

Two consequences worth knowing.  The key follows the remote, so pointing a
repository at a new upstream moves it to a fresh history.  And this picks
one of the two keys where `projectile-same-repo-p' accepts either, so
checkouts that disagree about having a remote at all - an `hg share'
working directory whose source configures a `default' path and which
doesn't - are one repository for switching purposes but keep separate
histories."
  (or (and (eq projectile-command-history-scope 'repository)
           (let ((identity (projectile-repo-identity project-root)))
             (or (plist-get identity :remote)
                 (plist-get identity :repo))))
      project-root))

(defun projectile--get-command-history (project-root &optional command-type)
  "Return the command history ring for PROJECT-ROOT.

With COMMAND-TYPE non-nil (one of the lifecycle command type
symbols, e.g. `compile' or `test', or a (task . TASK-NAME) cons
for named tasks) return the history specific to that command
type, so histories of different types don't bleed into each
other's prompts.  With COMMAND-TYPE nil return the combined history,
which is what `projectile-repeat-last-command' reads.

Which history that is depends on `projectile--command-history-key' - by
default the repository's rather than this one checkout's."
  (let* ((root-key (if command-type (cons project-root command-type) project-root))
         (key (if command-type
                  ;; The per-type histories are the ones you browse at a
                  ;; prompt, so sharing them is all upside: pressing M-p in
                  ;; a fresh worktree offers the commands this project is
                  ;; actually built with.
                  (cons (projectile--command-history-key project-root) command-type)
                ;; The combined history stays this checkout's own.
                ;; `projectile-repeat-last-command' replays its most recent
                ;; entry without asking, and a command typed in another
                ;; checkout can carry absolute paths back into it - being
                ;; handed somebody else's build unasked is no fun.
                project-root)))
    (or (gethash key projectile-project-command-history)
        ;; The per-type histories used to be keyed by root, and they're
        ;; persisted, so an upgrade would otherwise walk into a project you
        ;; have been building for years with nothing in hand.  Adopt this
        ;; root's history as the repository's instead.
        (unless (equal key root-key)
          (when-let* ((inherited (gethash root-key projectile-project-command-history)))
            (remhash root-key projectile-project-command-history)
            (puthash key inherited projectile-project-command-history)))
        (puthash key
                 (make-ring 16)
                 projectile-project-command-history))))

(defun projectile--command-history-insert (history command)
  "Insert COMMAND into the ring HISTORY.
Duplicates are handled according to
`projectile-command-history-ignore-duplicates'."
  (cond
   ((eq projectile-command-history-ignore-duplicates t)
    (unless (string= (car-safe (ring-elements history)) command)
      (ring-insert history command)))
   ((eq projectile-command-history-ignore-duplicates 'erase)
    (let ((idx (ring-member history command)))
      (while idx
        (ring-remove history idx)
        (setq idx (ring-member history command))))
    (ring-insert history command))
   (t (ring-insert history command))))

(cl-defun projectile--run-project-cmd
    (command command-map &key command-type directory show-prompt prompt-prefix save-buffers use-comint-mode buffer-name-function no-cache)
  "Run a project COMMAND, typically a test- or compile command.

Cache the COMMAND for later use inside the hash-table COMMAND-MAP.
With NO-CACHE non-nil the command is not stored in COMMAND-MAP (though
its result still enters the command history) unless the user edited it
at the prompt.  This is for function-derived commands, which must be
re-resolved on every run so they can prompt again - but an edit is the
user overriding that function, and overriding it once shouldn't have to
be repeated on every run (issue #2097).

COMMAND-TYPE, when non-nil, is the lifecycle command type symbol
\(e.g. `compile' or `test') and is used to keep a per-type command
history for the prompt, in addition to the combined per-project one.

DIRECTORY, when non-nil, is where the command runs; it defaults to
`projectile-compilation-dir'.  The caller passes it when it has already
resolved the directory, so the command it looked up and the directory it
runs in can't diverge.

Normally you'll be prompted for a compilation command, unless
variable `compilation-read-command'.  You can force the prompt
by setting SHOW-PROMPT.  The prompt will be prefixed with PROMPT-PREFIX.

If SAVE-BUFFERS is non-nil save all projectile buffers before
running the command.

BUFFER-NAME-FUNCTION, when non-nil, is used as the
`compilation-buffer-name-function' for the compilation, taking
precedence over the `projectile-compilation-buffer-scope' naming.

The placeholder `%p' in COMMAND is replaced with the project name.

The command actually run is returned."
  (let* ((project-root (projectile-acquire-root))
         (default-directory (or directory (projectile-compilation-dir)))
         ;; What the caller resolved, before the user got a say - the two
         ;; differing is how we know the command was edited at the prompt.
         (derived-command command)
         (command (projectile-maybe-read-command show-prompt
                                                 command
                                                 prompt-prefix
                                                 command-type))
         (compilation-buffer-name-function compilation-buffer-name-function)
         (compilation-save-buffers-predicate compilation-save-buffers-predicate)
         ;; `compile' calls the buffer-name function with just the mode
         ;; name, so the command type has to reach it this way.
         (projectile--compilation-command-type command-type))
    (when command-map
      ;; A function-derived command (NO-CACHE) is re-resolved on every run so
      ;; it can prompt again (e.g. a CMake preset picker); don't freeze its
      ;; result in the cache, only feed it to the history below.  An edit at
      ;; the prompt is a different matter: the user has overridden the
      ;; function, so remember that instead of offering the function's
      ;; answer again next time (issue #2097).  `projectile-discard-command-cache'
      ;; hands the project back to the function.
      (unless (and no-cache (equal command derived-command))
        (puthash default-directory command command-map))
      ;; Record into the combined per-project history (read by
      ;; `projectile-repeat-last-command') and, when known, into the
      ;; per-type history used for this command's prompt.
      (projectile--command-history-insert
       (projectile--get-command-history project-root) command)
      (when command-type
        (projectile--command-history-insert
         (projectile--get-command-history project-root command-type) command)))
    (when save-buffers
      (save-some-buffers (not compilation-ask-about-save)
                         (lambda ()
                           (projectile-project-buffer-p (current-buffer)
                                                        project-root))))
    (let ((scope (projectile-compilation-buffer-scope)))
      (when (memq 'project scope)
        (setq compilation-save-buffers-predicate #'projectile-current-project-buffer-p))
      (cond (buffer-name-function
             (setq compilation-buffer-name-function buffer-name-function))
            (scope
             (setq compilation-buffer-name-function
                   #'projectile-compilation-buffer-name))))
    (unless command
      (user-error "No %scommand configured for project type `%s'"
                  (or prompt-prefix "") (projectile-project-type)))
    (unless (file-directory-p default-directory)
      (make-directory default-directory t))
    ;; Substitute placeholders: %p -> project name
    (when (string-match-p "%p" command)
      (setq command (string-replace "%p" (projectile-project-name project-root) command)))
    (projectile-run-compilation command use-comint-mode)
    command))

(defcustom projectile-use-comint-mode nil
  "Which of the commands Projectile runs get an interactive output buffer.

Projectile reports through `compilation-mode', which is read-only.  For a
command covered here it uses `comint-mode' instead, so a build that asks a
question, a test runner that drops into a debugger, or a task that wants a
sudo password can be typed at.

The value is nil (nothing is interactive), t (everything is), or a list
naming what is - the lifecycle phases `configure', `compile', `test',
`install', `package' and `run', and `task' for the named tasks run by
`projectile-run-task'."
  :group 'projectile
  :type '(choice (const :tag "Nothing" nil)
                 (const :tag "Everything" t)
                 (set :tag "Selected commands"
                      (const :tag "Configure" configure)
                      (const :tag "Compile" compile)
                      (const :tag "Test" test)
                      (const :tag "Install" install)
                      (const :tag "Package" package)
                      (const :tag "Run" run)
                      (const :tag "Tasks" task)))
  :package-version '(projectile . "3.4.0"))

;; Remove in 4.0, this block and the fallback in
;; `projectile-use-comint-mode-p' together.  Superseded by the single
;; `projectile-use-comint-mode', which folds them in.
(defvar projectile-configure-use-comint-mode nil
  "Make the output buffer of `projectile-configure-project' interactive.")
(defvar projectile-compile-use-comint-mode nil
  "Make the output buffer of `projectile-compile-project' interactive.")
(defvar projectile-test-use-comint-mode nil
  "Make the output buffer of `projectile-test-project' interactive.")
(defvar projectile-install-use-comint-mode nil
  "Make the output buffer of `projectile-install-project' interactive.")
(defvar projectile-package-use-comint-mode nil
  "Make the output buffer of `projectile-package-project' interactive.")
(defvar projectile-run-use-comint-mode nil
  "Make the output buffer of `projectile-run-project' interactive.")

(defconst projectile--obsolete-comint-vars
  '((configure . projectile-configure-use-comint-mode)
    (compile   . projectile-compile-use-comint-mode)
    (test      . projectile-test-use-comint-mode)
    (install   . projectile-install-use-comint-mode)
    (package   . projectile-package-use-comint-mode)
    (run       . projectile-run-use-comint-mode))
  "The per-phase option `projectile-use-comint-mode' replaced, by phase.")

(dolist (var projectile--obsolete-comint-vars)
  (make-obsolete-variable (cdr var) "use `projectile-use-comint-mode' instead."
                          "3.4.0"))

(defun projectile-use-comint-mode-p (phase)
  "Return non-nil when PHASE's output buffer should be interactive.
PHASE is a lifecycle phase symbol such as `compile', or `task' for the
named tasks - which run through the same machinery and are covered by the
same option (see issue #2156).  Reads `projectile-use-comint-mode',
falling back to the obsolete per-phase option it replaced for a
configuration that still sets one; the tasks never had one of those."
  ;; Normalized to a boolean: `memq' would otherwise hand the caller the
  ;; tail of the option's list, which then travels all the way into
  ;; `compile' as its COMINT argument.
  (and (or (eq projectile-use-comint-mode t)
           (memq phase projectile-use-comint-mode)
           (when-let* ((var (alist-get phase projectile--obsolete-comint-vars)))
             (symbol-value var)))
       t))

(defun projectile--phase-command-dynamic-p (phase)
  "Non-nil when PHASE's command comes from a function for the current project.
A project type can register a lifecycle command as a function (e.g. the
CMake preset pickers, or a user's own `:test'/`:run' function).  Such a
command is meant to be re-invoked - and may prompt - on every run, so its
result must not be frozen in the command cache after the first run.  A
`.dir-locals.el' override always wins and is a plain string, so it is
never treated as dynamic."
  (let ((descriptor (projectile--phase-descriptor phase)))
    (and (not (symbol-value (plist-get descriptor :dir-local-var)))
         (functionp
          (plist-get (alist-get (projectile-project-type) projectile-project-types)
                     (intern (format "%s-command" phase)))))))

(defun projectile--lifecycle-prompt (descriptor base)
  "Return the command prompt for the lifecycle phase DESCRIPTOR.
When BASE is non-nil the command runs somewhere other than the project
root, and the prompt says where - there's no other way to tell a
subproject build from a whole-project one at the prompt."
  (let ((prompt (plist-get descriptor :prompt)))
    (if (null base)
        prompt
      (format "%s in %s: "
              (string-trim-right prompt "[ :]+")
              (file-relative-name base (projectile-acquire-root))))))

(defun projectile--run-lifecycle-phase (phase show-prompt &optional base)
  "Run the current project's command for lifecycle PHASE.
PHASE is a symbol naming an entry of `projectile--lifecycle-phases'.
With SHOW-PROMPT non-nil force prompting for the command, as in
`projectile--run-project-cmd'.  BASE, when non-nil, is the directory the
phase's compilation directory is resolved against instead of the project
root (see `projectile-compilation-dir')."
  (let* ((descriptor (projectile--phase-descriptor phase))
         (directory (projectile-compilation-dir base))
         (command (funcall (plist-get descriptor :command-fn) directory))
         (command-map (if (projectile--cache-project-commands-p)
                          (symbol-value (plist-get descriptor :cmd-map)))))
    (projectile--run-project-cmd command command-map
                                 :command-type phase
                                 :directory directory
                                 :show-prompt show-prompt
                                 :prompt-prefix (projectile--lifecycle-prompt descriptor base)
                                 :save-buffers (plist-get descriptor :save-buffers)
                                 :no-cache (projectile--phase-command-dynamic-p phase)
                                 :use-comint-mode (projectile-use-comint-mode-p phase))))

;;;###autoload
(defun projectile-configure-project (arg)
  "Run project configure command.

Normally you'll be prompted for a compilation command, unless
variable `compilation-read-command'.  You can force the prompt
with a prefix ARG."
  (interactive "P")
  (projectile--run-lifecycle-phase 'configure arg))

;;;###autoload
(defun projectile-compile-project (arg)
  "Run project compilation command.

Normally you'll be prompted for a compilation command, unless
variable `compilation-read-command'.  You can force the prompt
with a prefix ARG.  Per project default command can be set through
`projectile-project-compilation-cmd'."
  (interactive "P")
  (projectile--run-lifecycle-phase 'compile arg))

;;;###autoload
(defun projectile-test-project (arg)
  "Run project test command.

Normally you'll be prompted for a compilation command, unless
variable `compilation-read-command'.  You can force the prompt
with a prefix ARG."
  (interactive "P")
  (projectile--run-lifecycle-phase 'test arg))

;;;###autoload
(defun projectile-install-project (arg)
  "Run project install command.

Normally you'll be prompted for a compilation command, unless
variable `compilation-read-command'.  You can force the prompt
with a prefix ARG."
  (interactive "P")
  (projectile--run-lifecycle-phase 'install arg))

;;;###autoload
(defun projectile-package-project (arg)
  "Run project package command.

Normally you'll be prompted for a compilation command, unless
variable `compilation-read-command'.  You can force the prompt
with a prefix ARG."
  (interactive "P")
  (projectile--run-lifecycle-phase 'package arg))

;;;###autoload
(defun projectile-run-project (arg)
  "Run project run command.

Normally you'll be prompted for a compilation command, unless
variable `compilation-read-command'.  You can force the prompt
with a prefix ARG."
  (interactive "P")
  (projectile--run-lifecycle-phase 'run arg))

(defun projectile--run-subproject-phase (phase show-prompt)
  "Run lifecycle PHASE in the nearest subproject of the current file.
SHOW-PROMPT is as in `projectile--run-lifecycle-phase', which does the
actual work - the subproject is just the directory the phase resolves
its compilation directory against."
  (let* ((subproject (projectile-subproject-root))
         ;; `projectile--phase-command' falls back to the default command
         ;; for `(projectile-project-type)'; bind it to the member's own
         ;; type so a Rust crate in a JavaScript repo runs `cargo test'
         ;; rather than the repository's `npm test'.  The dir-local
         ;; override and the per-directory command cache still win over it.
         (projectile-project-type (projectile-subproject-type subproject))
         (projectile--command-tasks-directory subproject))
    (projectile--run-lifecycle-phase phase show-prompt subproject)))

(defmacro projectile--define-subproject-commands (&rest phases)
  "Define a subproject variant of the lifecycle command of each of PHASES.
Each variant runs the phase command in the nearest subproject rather than
at the project root; see `projectile--run-subproject-phase'."
  `(progn
     ,@(mapcar
        (lambda (phase)
          (let ((name (intern (format "projectile-%s-subproject" phase))))
            `(defun ,name (arg)
               ,(format "Run the %s command of the project in the nearest subproject.

Find the closest project manifest (e.g. pom.xml, Cargo.toml) between the
current directory and the project root, and run the command there instead
of over the whole repository.  In a monorepo that is the module being
worked on.  The command itself is unchanged - only the directory it runs
in - so a project type that builds in a subdirectory (Meson in `build',
say) still does, relative to the subproject.

Normally you will be prompted for the command, unless variable
`compilation-read-command'.  You can force the prompt with a prefix ARG."
                        phase)
               (interactive "P")
               (projectile--run-subproject-phase ',phase arg))))
        phases)))

;;;###autoload (autoload 'projectile-configure-subproject "projectile-tasks" nil t)
;;;###autoload (autoload 'projectile-compile-subproject "projectile-tasks" nil t)
;;;###autoload (autoload 'projectile-test-subproject "projectile-tasks" nil t)
;;;###autoload (autoload 'projectile-install-subproject "projectile-tasks" nil t)
;;;###autoload (autoload 'projectile-package-subproject "projectile-tasks" nil t)
;;;###autoload (autoload 'projectile-run-subproject "projectile-tasks" nil t)
(projectile--define-subproject-commands configure compile test install package run)

;;; Running the test at point
;;
;; Run just the test the cursor is in, rather than the whole suite.  A rule
;; per major mode says how to recognise a test in that language's syntax
;; tree and how to name it on the command line; `projectile-test-at-point-rules'
;; ties them together and is where a language gets added.


(defun projectile-test-at-point-python-name (node)
  "Return the test name for the Python `function_definition' NODE.
Return nil unless the function's name starts with \"test_\"."
  (when-let* ((name-node (treesit-node-child-by-field-name node "name"))
              (name (treesit-node-text name-node t)))
    (when (string-prefix-p "test_" name)
      name)))

(defun projectile-test-at-point-python-command (test-name file-name)
  "Return a pytest command running TEST-NAME in FILE-NAME.
TEST-NAME and FILE-NAME are shell-quoted: a test name comes from the
buffer's own source and a file name from the repository, so an
unquoted interpolation would let a hostile project inject shell code."
  (format "python -m pytest %s::%s"
          (shell-quote-argument file-name)
          (shell-quote-argument test-name)))

(defun projectile-test-at-point-go-name (node)
  "Return the test name for the Go `function_declaration' NODE.
Return nil unless the function's name is one `go test' would run:
\"Test\" followed by a non-lowercase character (or nothing)."
  (when-let* ((name-node (treesit-node-child-by-field-name node "name"))
              (name (treesit-node-text name-node t)))
    (let ((case-fold-search nil))
      (when (string-match-p "\\`Test\\([^[:lower:]]\\|\\'\\)" name)
        name))))

(defun projectile-test-at-point-go-command (test-name file-name)
  "Return a `go test' command running TEST-NAME from FILE-NAME's package.
The command targets exactly the package containing FILE-NAME (e.g.
`./pkg/foo' for `pkg/foo/foo_test.go'); the recursive `./pkg/foo/...'
form would also build every nested package and run any same-named
tests they contain."
  (let ((dir (file-name-directory file-name)))
    ;; TEST-NAME and the package directory are shell-quoted to keep a
    ;; hostile repository from injecting shell code.  The `^...$'
    ;; regexp anchors stay inside the quoting so `-run' still gets one
    ;; anchored pattern.
    (format "go test -run %s %s"
            (shell-quote-argument (concat "^" test-name "$"))
            (shell-quote-argument
             (if dir (concat "./" (directory-file-name dir)) ".")))))

(defun projectile-test-at-point-jest-name (node)
  "Return the test name for the JS/TS `call_expression' NODE.
Matches `it'/`test'/`describe' calls (including member calls like
`it.only' or `test.each') whose first argument is a string literal,
returning that string without the surrounding quotes.  Return nil
otherwise."
  (let* ((fn (treesit-node-child-by-field-name node "function"))
         (fn-name (when fn
                    (pcase (treesit-node-type fn)
                      ("identifier" (treesit-node-text fn t))
                      ("member_expression"
                       (when-let* ((object (treesit-node-child-by-field-name
                                            fn "object")))
                         (when (equal (treesit-node-type object) "identifier")
                           (treesit-node-text object t))))))))
    (when (member fn-name '("it" "test" "describe"))
      (when-let* ((args (treesit-node-child-by-field-name node "arguments"))
                  (arg (treesit-node-child args 0 t)))
        (when (member (treesit-node-type arg) '("string" "template_string"))
          ;; Strip the surrounding quotes/backticks.
          (substring (treesit-node-text arg t) 1 -1))))))

(defun projectile-test-at-point-jest-command (test-name file-name)
  "Return a jest command running TEST-NAME in FILE-NAME.
TEST-NAME and FILE-NAME are shell-quoted: the test name is arbitrary
source text (JS strings can contain any character), so an unquoted
interpolation would let a hostile project inject shell code."
  (format "npx jest %s -t %s"
          (shell-quote-argument file-name)
          (shell-quote-argument test-name)))

(defun projectile-test-at-point-ruby-name (node)
  "Return the test name for the Ruby NODE at point.
Handles both dialects: an RSpec `it'/`describe' call whose first
argument is a string, and a Minitest `def test_foo' method."
  (pcase (treesit-node-type node)
    ("method"
     (when-let* ((name-node (treesit-node-child-by-field-name node "name"))
                 (name (treesit-node-text name-node t)))
       (when (string-prefix-p "test_" name)
         name)))
    ((or "call" "method_call")
     (when-let* ((method (treesit-node-child-by-field-name node "method"))
                 (method-name (treesit-node-text method t)))
       (when (member method-name '("it" "describe" "context" "specify"))
         (when-let* ((args (treesit-node-child-by-field-name node "arguments"))
                     (arg (treesit-node-child args 0 t)))
           (when (equal (treesit-node-type arg) "string")
             ;; Strip the surrounding quotes.
             (let ((text (treesit-node-text arg t)))
               (if (> (length text) 1) (substring text 1 -1) text)))))))))

(defun projectile-test-at-point-ruby-command (test-name file-name)
  "Return a command running Ruby\\='s TEST-NAME in FILE-NAME.

Which runner to use is decided by the project type rather than by the
buffer, since both dialects are written in the same major mode: an
`rspec\\=' project gets `rspec -e\\=', anything else the Minitest
invocation.  TEST-NAME and FILE-NAME are shell-quoted, as a test name is
arbitrary source text."
  (if (memq (projectile-project-type) '(rails-rspec ruby-rspec))
      (format "bundle exec rspec %s -e %s"
              (shell-quote-argument file-name)
              (shell-quote-argument test-name))
    (format "bundle exec ruby -Itest %s -n %s"
            (shell-quote-argument file-name)
            (shell-quote-argument test-name))))

(defun projectile-test-at-point-rust-name (node)
  "Return the test name for the Rust `function_item' NODE.
Return nil unless the function carries a `#[test]\\=' (or
`#[tokio::test]\\=', and friends) attribute, since an ordinary function
isn\\='t something `cargo test\\=' would run."
  (when-let* ((name-node (treesit-node-child-by-field-name node "name"))
              (name (treesit-node-text name-node t)))
    ;; Attributes are siblings preceding the function item.
    (let ((sibling (treesit-node-prev-sibling node))
          (test nil))
      (while (and sibling
                  (equal (treesit-node-type sibling) "attribute_item"))
        (when (projectile--test-at-point-annotated-p
               (treesit-node-text sibling t) '("test"))
          (setq test t))
        (setq sibling (treesit-node-prev-sibling sibling)))
      (when test name))))

(defun projectile-test-at-point-rust-command (test-name _file-name)
  "Return a `cargo test\\=' command running TEST-NAME.
Cargo selects tests by name filter rather than by file, so the file
isn\\='t part of the command.  `--\\=' separates the filter from cargo\\='s own
arguments and `--exact\\=' keeps a short name from also matching longer
ones."
  (format "cargo test -- --exact %s" (shell-quote-argument test-name)))

(defun projectile-test-at-point-elixir-name (node)
  "Return the test name for the Elixir `call' NODE.
Matches an ExUnit `test\\='/`describe\\=' call whose first argument is a
string."
  (when-let* ((target (treesit-node-child-by-field-name node "target"))
              (target-name (treesit-node-text target t)))
    (when (member target-name '("test" "describe"))
      (when-let* ((args (treesit-node-child-by-field-name node "arguments"))
                  (arg (treesit-node-child args 0 t)))
        (when (equal (treesit-node-type arg) "string")
          (let ((text (treesit-node-text arg t)))
            (if (> (length text) 1) (substring text 1 -1) text)))))))

(defun projectile-test-at-point-elixir-command (_test-name file-name)
  "Return a `mix test\\=' command running the test at point in FILE-NAME.

ExUnit has no way to select a test by name from the command line, so it
is addressed by line instead - the `FILE:LINE\\=' form.  The line is the
one point is on, which is where the test was found in the first place."
  (format "mix test %s"
          (shell-quote-argument (format "%s:%d" file-name (line-number-at-pos)))))

(defun projectile-test-at-point-java-name (node)
  "Return the test name for the Java `method_declaration' NODE.
Return nil unless the method carries a `@Test\\=' annotation (JUnit\\='s
`@ParameterizedTest\\=' and `@RepeatedTest\\=' count too)."
  (when-let* ((name-node (treesit-node-child-by-field-name node "name"))
              (name (treesit-node-text name-node t))
              (modifiers (treesit-node-child node 0 t)))
    (when (and (equal (treesit-node-type modifiers) "modifiers")
               (projectile--test-at-point-annotated-p
                (treesit-node-text modifiers t)
                '("Test" "ParameterizedTest" "RepeatedTest")))
      name)))

(defun projectile-test-at-point-java-command (test-name file-name)
  "Return a command running Java\\='s TEST-NAME from FILE-NAME.

JUnit addresses a test as `Class#method\\=', and Java requires the public
class to be named after its file, so the class comes from FILE-NAME.
Gradle and Maven spell the selector differently, so the project type
decides which one to emit."
  (let ((class (file-name-base file-name)))
    (if (memq (projectile-project-type) '(gradle gradlew))
        (format "./gradlew test --tests %s"
                (shell-quote-argument (format "%s.%s" class test-name)))
      (format "mvn test -Dtest=%s"
              (shell-quote-argument (format "%s#%s" class test-name))))))

(defun projectile--test-at-point-annotated-p (text names)
  "Return non-nil when TEXT mentions one of NAMES as a whole word.

Deliberately not the symbol-boundary operators: those consult the
buffer's syntax table, under which the `<' and `>' of an F# `[<Fact>]'
count as part of the symbol, so the boundary never matches.  Bracketing
on non-alphanumerics is the same test without the dependency."
  (string-match-p
   (format "\\(?:^\\|[^[:alnum:]_]\\)\\(?:%s\\)\\(?:$\\|[^[:alnum:]_]\\)"
           (mapconcat #'regexp-quote names "\\|"))
   text))

(defun projectile-test-at-point-erlang-name (node)
  "Return the test name for the Erlang `fun_decl\\=' NODE.
EUnit picks up functions whose name ends in `_test\\=' (a plain test) or
`_test_\\=' (a test generator), which is the only thing marking one out
from any other function."
  (when-let* ((clause (treesit-node-child-by-field-name node "clause"))
              (name-node (treesit-node-child-by-field-name clause "name"))
              (name (treesit-node-text name-node t)))
    (when (or (string-suffix-p "_test" name)
              (string-suffix-p "_test_" name))
      name)))

(defun projectile-test-at-point-erlang-command (test-name file-name)
  "Return a `rebar3 eunit\\=' command running TEST-NAME from FILE-NAME.
EUnit addresses a test as `module:function\\=', and an Erlang module is
named after its file, so the module comes from FILE-NAME."
  (format "rebar3 eunit --test=%s"
          (shell-quote-argument
           (format "%s:%s" (file-name-base file-name) test-name))))

(defun projectile-test-at-point-fsharp-name (node)
  "Return the test name for the F# `function_or_value_defn\\=' NODE.

Return nil unless the binding carries a test attribute - xUnit\\='s
`[<Fact>]\\=' or `[<Theory>]\\=', NUnit\\='s `[<Test>]\\=' or FsCheck\\='s
`[<Property>]\\='.  The attributes are a sibling of the definition under
its enclosing `declaration_expression\\=', not a child of it.

A name written between double backticks - which is how F# tests usually
get readable names - is returned without them, since that is what the
test framework sees."
  (when-let* ((parent (treesit-node-parent node))
              ;; `attributes' is a positional child of the enclosing
              ;; `declaration_expression', not a field of it.
              (attributes
               (seq-find (lambda (child)
                           (equal (treesit-node-type child) "attributes"))
                         (treesit-node-children parent t))))
    (when (projectile--test-at-point-annotated-p
           (treesit-node-text attributes t)
           '("Fact" "Theory" "Test" "TestCase" "Property"))
      (when-let* ((left (treesit-node-child node 0 t))
                  (name (treesit-node-text (treesit-node-child left 0 t) t)))
        (if (and (string-prefix-p "``" name) (string-suffix-p "``" name))
            (substring name 2 -2)
          name)))))

(defun projectile-test-at-point-fsharp-command (test-name _file-name)
  "Return a `dotnet test\\=' command running TEST-NAME.
The .NET test runners select by a filter expression rather than by file,
so the file plays no part.  `FullyQualifiedName~\\=' matches on a
substring, which keeps the filter working without the namespace."
  (format "dotnet test --filter %s"
          (shell-quote-argument (format "FullyQualifiedName~%s" test-name))))

(defcustom projectile-test-at-point-rules
  (let ((jest-rule '(:node-types ("call_expression")
                     :name-fn projectile-test-at-point-jest-name
                     :command-fn projectile-test-at-point-jest-command)))
    `((python-ts-mode
       :node-types ("function_definition")
       :name-fn projectile-test-at-point-python-name
       :command-fn projectile-test-at-point-python-command)
      (go-ts-mode
       :node-types ("function_declaration")
       :name-fn projectile-test-at-point-go-name
       :command-fn projectile-test-at-point-go-command)
      (js-ts-mode ,@jest-rule)
      (typescript-ts-mode ,@jest-rule)
      (tsx-ts-mode ,@jest-rule)
      (ruby-ts-mode
       ;; RSpec examples are calls, Minitest cases are methods.
       :node-types ("call" "method_call" "method")
       :name-fn projectile-test-at-point-ruby-name
       :command-fn projectile-test-at-point-ruby-command)
      (rust-ts-mode
       :node-types ("function_item")
       :name-fn projectile-test-at-point-rust-name
       :command-fn projectile-test-at-point-rust-command)
      (elixir-ts-mode
       :node-types ("call")
       :name-fn projectile-test-at-point-elixir-name
       :command-fn projectile-test-at-point-elixir-command)
      (java-ts-mode
       :node-types ("method_declaration")
       :name-fn projectile-test-at-point-java-name
       :command-fn projectile-test-at-point-java-command)
      (erlang-ts-mode
       :node-types ("fun_decl")
       :name-fn projectile-test-at-point-erlang-name
       :command-fn projectile-test-at-point-erlang-command)
      (fsharp-ts-mode
       :node-types ("function_or_value_defn")
       :name-fn projectile-test-at-point-fsharp-name
       :command-fn projectile-test-at-point-fsharp-command)))
  "Rules telling `projectile-run-test-at-point' how to run a single test.

An alist keyed by major mode symbol.  The current buffer's mode is
matched against the keys with `derived-mode-p', so a rule keyed on a
mode also applies to modes derived from it.  Each value is a plist
with the following keys:

`:node-types' - a list of tree-sitter node type strings; walking up
the parse tree from point, only nodes of these types are considered.

`:name-fn' - a function called with a matching tree-sitter node that
returns the test name string, or nil if the node isn't a test (in
which case the walk continues upward).

`:command-fn' - a function called with the test name and the file
name (relative to the directory the command runs in, normally the
project root) that returns the shell command to run."
  :group 'projectile
  :type '(alist :key-type (symbol :tag "Major mode")
                :value-type (plist :tag "Rule"))
  :package-version '(projectile . "3.1.0"))

(defun projectile--test-at-point-rule ()
  "Return the `projectile-test-at-point-rules' rule for the current buffer.
The buffer's major mode is matched against the rule keys with
`derived-mode-p'.  Return nil when no rule matches."
  (cdr (seq-find (lambda (rule) (derived-mode-p (car rule)))
                 projectile-test-at-point-rules)))

(defun projectile--test-at-point-name (rule)
  "Return the name of the test around point according to RULE, or nil.
Walk up the tree-sitter parse tree from the node at point; for every
enclosing node whose type is in RULE's `:node-types', call the rule's
`:name-fn' with the node and return its first non-nil result."
  (let ((node-types (plist-get rule :node-types))
        (name-fn (plist-get rule :name-fn))
        (node (treesit-node-at (point)))
        name)
    (while (and node (null name))
      (when (member (treesit-node-type node) node-types)
        (setq name (funcall name-fn node)))
      (setq node (treesit-node-parent node)))
    name))

(defun projectile--test-at-point-file-name (file dir)
  "Return FILE spelled relative to DIR for a test-at-point command.

Prefer the name as spelled.  A file under a symlinked subdirectory of
the project resolves to somewhere outside it, so running it through
`file-truename' would produce a `../..' path for a file that is really
sitting right there.

The spelled name is the wrong one in the mirror-image case: the project
itself reached through a symlink that `projectile-compilation-dir' has
already resolved.  Then the two spellings disagree about the root, the
relative name climbs out of the project, and the test runner is handed a
path it rejects - which is what every project under /tmp looks like on
macOS.  Fall back to resolving both, and keep that only if it does stay
inside DIR."
  (let ((spelled (file-relative-name file dir)))
    (if (not (string-prefix-p ".." spelled))
        spelled
      (let ((resolved (file-relative-name (file-truename file)
                                          (file-truename dir))))
        (if (string-prefix-p ".." resolved) spelled resolved)))))

;;;###autoload
(defun projectile-run-test-at-point (arg)
  "Run the test around point, if any.

The test is located by walking up the buffer's tree-sitter parse
tree according to the rule for the buffer's major mode in
`projectile-test-at-point-rules', which also determines the command
used to run it.  Requires Emacs 29+ built with tree-sitter support
and a tree-sitter major mode (e.g. `python-ts-mode').

The command runs like `projectile-test-project' does (same working
directory and buffer-saving behavior), but it is not recorded as the
project's test command and doesn't touch the command history.  With
a prefix ARG you can edit the command before it's run."
  (interactive "P")
  (unless (and (fboundp 'treesit-available-p) (treesit-available-p))
    (user-error "This command requires Emacs 29+ built with tree-sitter support"))
  (unless (treesit-parser-list)
    (user-error "No tree-sitter parser in this buffer; use a tree-sitter major mode (e.g. `python-ts-mode')"))
  (unless buffer-file-name
    (user-error "The current buffer is not visiting a file"))
  (let ((rule (projectile--test-at-point-rule)))
    (unless rule
      (user-error "No test-at-point rule for `%s'; see `projectile-test-at-point-rules'"
                  major-mode))
    (let ((test-name (projectile--test-at-point-name rule)))
      (unless test-name
        (user-error "No test found at point"))
      ;; The command runs in the compilation directory, so the file name
      ;; is made relative to it.
      (let ((command (funcall (plist-get rule :command-fn)
                              test-name
                              (projectile--test-at-point-file-name
                               buffer-file-name
                               (projectile-compilation-dir))))
            ;; The command was derived from the test at point, so the
            ;; usual `compilation-read-command' prompt doesn't apply;
            ;; prompt only when explicitly asked to with a prefix arg.
            (compilation-read-command nil))
        ;; A nil command-map keeps the project's cached test command and
        ;; command history untouched - the command type is still declared,
        ;; so this shares the test compilation buffer and the test history
        ;; at the prompt.
        (projectile--run-project-cmd command nil
                                     :command-type 'test
                                     :show-prompt arg
                                     :prompt-prefix "Test at point command: "
                                     :save-buffers t
                                     :use-comint-mode (projectile-use-comint-mode-p 'test))))))

;;; Tasks, and repeating what you ran last
;;
;; Tasks are the commands a project's own tooling defines - npm scripts,
;; rake tasks, a Makefile's targets - discovered rather than configured.
;; `projectile-repeat-last-command' sits here too: it re-runs the last
;; command of any kind, lifecycle phase or task alike.


;;;###autoload
(defun projectile-repeat-last-command (show-prompt)
  "Run last projectile external command.

External commands are: `projectile-configure-project',
`projectile-compile-project', `projectile-test-project',
`projectile-install-project', `projectile-package-project',
`projectile-run-project' and the named tasks run via
`projectile-run-task' (which also feed the combined history this
command reads).

If the prefix argument SHOW-PROMPT is non nil, the command can be edited."
  (interactive "P")
  (let* ((project-root (projectile-acquire-root))
         (command-history (projectile--get-command-history project-root))
         (command (car-safe (ring-elements command-history)))
         (compilation-read-command show-prompt)
         executed-command)
    (unless command
      (user-error "No command has been run yet for this project"))
    (setq executed-command
          (projectile--run-project-cmd command
                                       nil
                                       :save-buffers t
                                       :prompt-prefix "Execute command: "))
    ;; `command-map' is nil above, so `projectile--run-project-cmd' doesn't
    ;; record anything; we record here instead.  This command is
    ;; type-agnostic (it repeats the last command of any type), so it only
    ;; updates the combined history, not the per-type ones.
    (unless (string= command executed-command)
      (ring-insert command-history executed-command))))

(defvar projectile-last-task-map (make-hash-table :test 'equal)
  "The last task run per project, indexed by project root.
Each value is a cons of the task name and the command that was run,
which is what `projectile-repeat-last-task' re-runs.")

(defun projectile--run-task (task-name command show-prompt &optional confirmed)
  "Run TASK-NAME's COMMAND for the current project.

COMMAND is a shell command string, or a function returning one, called
with `default-directory' set to the project root.  With SHOW-PROMPT
non-nil the command can always be edited before it's run; otherwise
the command is offered for confirmation when `compilation-read-command'
is non-nil (the default), like the other lifecycle commands, unless
CONFIRMED says the user already confirmed this exact command (the
repeat case).

Task commands can come from a checked-out project's `.dir-locals.el',
whose `projectile-tasks' entries are accepted without the
risky-local-variable prompt - that is only acceptable because this
run-time confirmation is guaranteed, the same trade-off Emacs's
`compile-command' makes.

The command is executed like the other lifecycle commands (see
`projectile--run-project-cmd'), except that the output goes to a
per-task compilation buffer.  Return the command that was run, with
the `%p' placeholder still intact."
  (let* ((project-root (projectile-acquire-root))
         (command (if (functionp command)
                      (let ((default-directory project-root))
                        (funcall command))
                    command))
         ;; keyed like the per-type lifecycle histories, but per task
         (history-key (cons 'task task-name)))
    (unless (stringp command)
      (user-error "The command of task `%s' must be a string or a function returning one"
                  task-name))
    (when (or show-prompt
              (and compilation-read-command (not confirmed)))
      (setq command (projectile-read-command
                     (format "Task [%s] command: " task-name)
                     command
                     history-key)))
    ;; Any prompting already happened above, so bind
    ;; `compilation-read-command' to nil to stop
    ;; `projectile--run-project-cmd' from prompting a second time.
    (let ((compilation-read-command nil)
          (buffer-name (concat "*projectile-task: " task-name "*"
                               (when (memq 'project (projectile-compilation-buffer-scope))
                                 (concat "<" (projectile-project-name project-root) ">")))))
      (projectile--run-project-cmd command nil
                                   :save-buffers t
                                   :use-comint-mode (projectile-use-comint-mode-p 'task)
                                   :buffer-name-function (lambda (_mode) buffer-name)))
    ;; `command-map' is nil above, so `projectile--run-project-cmd' records
    ;; nothing; record the command - before `%p' expansion, like the other
    ;; lifecycle commands - into the combined per-project history (which
    ;; `projectile-repeat-last-command' reads) and the per-task one here.
    (projectile--command-history-insert
     (projectile--get-command-history project-root) command)
    (projectile--command-history-insert
     (projectile--get-command-history project-root history-key) command)
    (puthash project-root (cons task-name command) projectile-last-task-map)
    command))

;;;###autoload
(defun projectile-run-task (arg)
  "Run one of the current project's named tasks.

The task is picked with completion among the tasks of the project's
type, those in `projectile-tasks' (which win for same-named tasks) and
the ones discovered in the project's own tooling - npm scripts, Makefile
targets and the like, named after the tool that defines them (see
`projectile-project-tasks' and `projectile-task-providers').  With a
prefix ARG the task's command can be edited before it's run, e.g. to
pass it ad-hoc arguments.

The command runs through the same machinery as
`projectile-compile-project' - in `projectile-compilation-dir', with
`%p' expanded to the project name - but its output goes to a per-task
compilation buffer named after the task."
  (interactive "P")
  ;; Establish we're in a project before prompting, so the task menu
  ;; doesn't pop up (with globally-defined tasks) outside one.
  (let* ((project-root (projectile-acquire-root))
         (tasks (projectile-project-tasks nil project-root)))
    (unless tasks
      (user-error "No tasks defined for the current project"))
    (let* ((last-task (car (gethash project-root projectile-last-task-map)))
           (task-name (projectile-completing-read
                       "Run task: " (mapcar #'car tasks)
                       :category nil
                       ;; a task that has since been removed is no default
                       :default (car (assoc last-task tasks))))
           (task (assoc task-name tasks)))
      (unless task
        (user-error "No task named `%s' in the current project" task-name))
      (projectile--run-task task-name (cdr task) arg))))

;;;###autoload
(defun projectile-repeat-last-task (arg)
  "Re-run the last task executed in the current project.

This re-runs the exact command the task ran last time, including any
ad-hoc edits made then.  With a prefix ARG the command can be edited
again before it's run."
  (interactive "P")
  (let* ((project-root (projectile-acquire-root))
         (last-task (gethash project-root projectile-last-task-map)))
    (unless last-task
      (user-error "No task has been run yet for this project"))
    ;; The stored command was confirmed when it first ran, so re-running
    ;; doesn't prompt again (like `projectile-repeat-last-command').
    (projectile--run-task (car last-task) (cdr last-task) arg 'confirmed)))

(defun compilation-find-file-projectile-find-compilation-buffer (orig-fun marker filename directory &rest formats)
  "Advice around compilation-find-file.
We enhance its functionality by appending the current project's directories
to its search path.  This way when filenames in compilation buffers can't be
found by compilation's normal logic they are searched for in project
directories."
  ;; If the file already exists, don't bother running the extra logic as the
  ;; project directories might be massive (i.e. Unreal-sized).
  (if (file-exists-p filename)
      (apply orig-fun `(,marker ,filename ,directory ,@formats))

    (let* ((root (projectile-project-root))
           (compilation-search-path
            (if (projectile-project-p)
                (let ((dirs (append compilation-search-path (list root)
                                    (mapcar (lambda (f) (expand-file-name f root))
                                            (projectile-current-project-dirs)))))
                  ;; If the file can be found relative to the project root,
                  ;; add its parent directory to the search path.  This
                  ;; handles directories that contain only subdirectories
                  ;; and no files directly.
                  (let ((candidate (expand-file-name filename root)))
                    (when (file-exists-p candidate)
                      (push (file-name-directory candidate) dirs)))
                  dirs)
              compilation-search-path)))
      (apply orig-fun `(,marker ,filename ,directory ,@formats)))))

(provide 'projectile-tasks)

;;; projectile-tasks.el ends here
