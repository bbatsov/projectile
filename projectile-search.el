;;; projectile-search.el --- Search and replace for Projectile -*- lexical-binding: t -*-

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
;; Searching a project's files and replacing in them: `projectile-search'
;; and its grep, ag and ripgrep backends, the query-replace driven
;; `projectile-replace', the reviewable search and replace buffers, and
;; the TODO annotations listing.
;;
;; `projectile' loads this file itself, so there is nothing to require.
;;
;;; Code:

(require 'projectile)

;; Functions and variables of the libraries the search backends drive, which
;; are only loaded when a backend needs them.
(defvar ag-ignore-list)
(defvar grep-files-aliases)
(defvar grep-find-ignored-directories)
(defvar grep-find-ignored-files)
(declare-function helm-grep-get-file-extensions "helm-grep")
(declare-function ripgrep-regexp "ext:ripgrep")
(declare-function rg-run "ext:rg")
(declare-function xref-show-xrefs "xref")
(declare-function xref-matches-in-directory "xref")
(declare-function vc-git-grep "vc-git")

;;; Search prompt and file-spec helpers
;;
;; Odds and ends the search and grep commands need: the default file
;; specification `projectile-grep' offers, the ignored-suffix globs, and the
;; faces and reader behind the search prompt.

(defun projectile-grep-default-files ()
  "Try to find a default pattern for `projectile-grep'.
This is a subset of `grep-read-files', where either a matching entry from
`grep-files-aliases' or file name extension pattern is returned."
  (when buffer-file-name
    (let* ((fn (file-name-nondirectory buffer-file-name))
           (default-alias
             (let ((aliases (remove (assoc "all" grep-files-aliases)
                                    grep-files-aliases))
                   alias)
               (while aliases
                 (setq alias (car aliases)
                       aliases (cdr aliases))
                 (if (string-match (mapconcat
                                    #'wildcard-to-regexp
                                    (split-string (cdr alias) nil t)
                                    "\\|")
                                   fn)
                     (setq aliases nil)
                   (setq alias nil)))
               (cdr alias)))
           (default-extension
             (let ((ext (file-name-extension fn)))
               (and ext (concat "*." ext)))))
      (or default-alias default-extension))))

(defun projectile--file-extensions (files)
  "Return the file name extensions that occur in FILES, commonest first."
  (let ((counts (make-hash-table :test 'equal))
        extensions)
    (dolist (file files)
      (when-let* ((extension (file-name-extension file))
                  ((not (string-empty-p extension))))
        (cl-incf (gethash extension counts 0))))
    (maphash (lambda (extension count) (push (cons extension count) extensions))
             counts)
    (mapcar #'car (sort extensions
                        (lambda (a b)
                          (or (> (cdr a) (cdr b))
                              (and (= (cdr a) (cdr b))
                                   (string< (car a) (car b)))))))))

(defun projectile--directory-extensions (directory)
  "Return the extensions among the project files under DIRECTORY, or nil.
Commonest first.  Nil for a remote DIRECTORY: listing its files to dress
up a prompt is not worth a wait over TRAMP."
  (unless (file-remote-p directory)
    (projectile--file-extensions (projectile-dir-files directory))))

(defun projectile--lazily-in-given-order (candidates-function)
  "Return a completion table over what CANDIDATES-FUNCTION returns.
The function is called once, the first time the candidates are asked
for, so a prompt answered without completing never pays for them.  The
candidates are offered in the order returned."
  (let ((candidates 'unknown))
    (lambda (string predicate action)
      (when (eq candidates 'unknown)
        (setq candidates (funcall candidates-function)))
      (funcall (projectile--in-given-order candidates)
               string predicate action))))

(defun projectile--completing-read-free-text (prompt table &optional history default)
  "Read free text with PROMPT, completing over TABLE where that helps.
The completion maps make \\`SPC' and \\`?' complete, which is no good in a
prompt that takes several patterns separated by spaces, or a glob.
HISTORY and DEFAULT are as for `completing-read'."
  (minibuffer-with-setup-hook
      (lambda ()
        (local-set-key (kbd "SPC") #'self-insert-command)
        (local-set-key (kbd "?") #'self-insert-command))
    (completing-read prompt table nil nil nil history default)))

(defun projectile--read-grep-files (directory)
  "Read the file name patterns to grep in, completing over DIRECTORY's own.
The candidates are a glob for each extension that occurs among the
project files under DIRECTORY, commonest first, and the default is
`projectile-grep-default-files'.  Anything else can be typed too, several
patterns separated by spaces included."
  (let ((default (projectile-grep-default-files)))
    (projectile--completing-read-free-text
     (projectile-prepend-project-name (format-prompt "Grep in" default))
     (projectile--lazily-in-given-order
      (lambda ()
        (mapcar (lambda (extension) (concat "*." extension))
                (projectile--directory-extensions directory))))
     'grep-files-history default)))

(defun projectile--read-file-extension-glob (directory)
  "Read a file extension to narrow a replacement in DIRECTORY, as a glob.
The candidates are the extensions that occur among the project files
under DIRECTORY, commonest first.  Returns nil for empty input, which
stands for every file.

The search tools match the result against whole file names, so an
extension has to become a glob: \".el\" becomes \"*.el\", and so does
\"el\" when it is one of the project's extensions.  Anything else - a
glob, a file name such as \"Makefile\" - is returned as typed."
  (let* ((extensions 'unknown)
         (known (lambda ()
                  (when (eq extensions 'unknown)
                    (setq extensions (projectile--directory-extensions directory)))
                  extensions))
         (input (string-trim
                 (projectile--completing-read-free-text
                  (projectile-prepend-project-name
                   "With file extension (empty means all files): ")
                  (projectile--lazily-in-given-order known)))))
    (cond ((string-empty-p input) nil)
          ((string-match-p "[*?[]" input) input)
          ((string-prefix-p "." input) (concat "*" input))
          ((member input (funcall known)) (concat "*." input))
          (t input))))

(defface projectile-search-prompt-tool
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for the tool/backend highlighted in Projectile's search prompts."
  :group 'projectile
  :package-version '(projectile . "3.2.0"))

(defface projectile-search-prompt-default
  '((t :inherit font-lock-constant-face))
  "Face for the default value highlighted in Projectile's search prompts."
  :group 'projectile
  :package-version '(projectile . "3.2.0"))

(defun projectile--search-tool-tag (tool)
  "Return a faced `[TOOL]' tag for a search prompt.
TOOL is the backend, given as a symbol or a string: `projectile-search'
passes the backend name symbol while the reviewable search passes a
\"ripgrep\"/\"elisp\" string.  Used where the backend varies so the
prompt makes clear which tool will run."
  (format "[%s]" (propertize (format "%s" tool)
                             'face 'projectile-search-prompt-tool)))

(defvar projectile-search-history nil
  "History of the terms read by Projectile's search prompts.")

(defcustom projectile-search-complete-identifiers t
  "Whether \\`TAB' in a search prompt completes the project's identifiers.

When non-nil, the prompts that read something to search for complete the
word before point against the identifiers that occur in the project,
most frequent first.  The candidates come from a `rg' (or, failing that,
a `git grep') run for that prefix, so nothing is indexed up front and
there is a short pause on a large project.

The prompt stays free text either way: completion only happens when you
ask for it, and whatever you type is what gets searched for."
  :group 'projectile
  :type 'boolean
  :package-version '(projectile . "3.5.0"))

(defconst projectile--identifier-min-prefix 2
  "How many characters an identifier prefix needs before it is looked up.
Shorter prefixes match a large part of any project.")

(defvar projectile--search-term-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map minibuffer-local-map)
    (define-key map (kbd "TAB") #'completion-at-point)
    map)
  "Keymap of the prompts that read a search term and complete identifiers.
`minibuffer-local-map' with \\`TAB' completing, as the prompt is free text
and has no completion of its own.")

(defun projectile--identifier-command (prefix roots hyphens)
  "Return the command listing the identifiers under ROOTS that start with PREFIX.

The command prints one occurrence per line, each possibly preceded by the
character in front of it: the pattern has to say where an identifier
starts itself, as a word boundary would also match after the `-' inside
one.  HYPHENS non-nil lets an identifier contain `-'.

Returns nil when PREFIX is not made of identifier characters alone, when
neither `rg' nor a usable `git' is around, or when ROOTS are remote:
spawning a process per completion over TRAMP is not worth the wait."
  (when (and (string-match-p "\\`[[:alnum:]_-]+\\'" prefix)
             (not (seq-some #'file-remote-p roots)))
    (cond
     ((executable-find "rg")
      (append (list "rg"
                    ;; the output is parsed, so the user's configuration
                    ;; must not get to reshape it
                    "--no-config"
                    "--only-matching" "--no-line-number" "--no-filename"
                    "--no-messages" "--color" "never" "--case-sensitive"
                    ;; dotfiles are project files like any other
                    "--hidden" "--glob" "!.git/"
                    "--regexp"
                    (if hyphens
                        (concat "(^|[^\\w-])" prefix "[\\w-]*")
                      (concat "(^|\\W)" prefix "\\w*"))
                    "--")
              roots))
     ((and (executable-find "git")
           (not (cdr roots))
           (eq (projectile-project-vcs (car roots)) 'git))
      (list "git" "--no-pager" "grep" "--only-matching" "-h" "-I"
            "--no-color" "--extended-regexp" "-e"
            (if hyphens
                (concat "(^|[^[:alnum:]_-])" prefix "[[:alnum:]_-]*")
              (concat "(^|[^[:alnum:]_])" prefix "[[:alnum:]_]*")))))))

(defun projectile--identifiers (prefix roots hyphens)
  "Return the identifiers under ROOTS that start with PREFIX, commonest first.
ROOTS is a list of project roots and HYPHENS is as for
`projectile--identifier-command'.  PREFIX is matched case-sensitively, the
way identifiers are."
  (when-let* (((>= (length prefix) projectile--identifier-min-prefix))
              (command (projectile--identifier-command prefix roots hyphens)))
    (let ((default-directory (car roots))
          (counts (make-hash-table :test 'equal)))
      (with-temp-buffer
        ;; the exit status is of no interest: 1 is "nothing matched", and
        ;; anything worse leaves nothing to complete, which is fine too
        (ignore-errors
          (apply #'call-process (car command) nil '(t nil) nil (cdr command)))
        (goto-char (point-min))
        (while (not (eobp))
          (let ((match (buffer-substring-no-properties
                        (point) (line-end-position))))
            ;; drop the character in front of the identifier, and the `-'
            ;; of an operator that happened to follow it
            (unless (string-prefix-p prefix match)
              (setq match (substring match (min 1 (length match)))))
            (setq match (string-trim-right match "-+"))
            (when (string-prefix-p prefix match)
              (cl-incf (gethash match counts 0))))
          (forward-line 1)))
      (let (identifiers)
        (maphash (lambda (identifier count) (push (cons identifier count) identifiers))
                 counts)
        (mapcar #'car (sort identifiers
                            (lambda (a b)
                              (or (> (cdr a) (cdr b))
                                  (and (= (cdr a) (cdr b))
                                       (string< (car a) (car b)))))))))))

(defun projectile--identifier-capf (roots hyphens)
  "Return a `completion-at-point' function for identifiers under ROOTS.

It completes the word before point against the identifiers that start
with it, offered commonest first.  The lookup is for that word, whatever
string a completion style then asks the table about, so the styles filter
one list instead of each starting a search of their own; the lists are
remembered for as long as the function is in use.

HYPHENS non-nil lets identifiers contain `-'.  A word typed with one in it
is looked up that way regardless."
  (let ((cache (make-hash-table :test 'equal)))
    (lambda ()
      (let* ((end (point))
             (beg (save-excursion
                    (skip-chars-backward "[:alnum:]_-" (minibuffer-prompt-end))
                    (point)))
             (hyphens (or hyphens
                          (and (save-excursion
                                 (goto-char beg)
                                 (search-forward "-" end t))
                               t)))
             (word (buffer-substring-no-properties beg end))
             (key (cons word hyphens)))
        (when (>= (length word) projectile--identifier-min-prefix)
          (list beg end
                (let ((table (completion-table-dynamic
                              (lambda (_string)
                                (let ((known (gethash key cache 'unknown)))
                                  (if (eq known 'unknown)
                                      (puthash key
                                               (projectile--identifiers
                                                word roots hyphens)
                                               cache)
                                    known))))))
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (category . projectile-identifier)
                                   (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action table string predicate))))))))))

(defun projectile--search-term-default ()
  "Return the region or the symbol at point, or nil when there is neither.
This is what a search prompt searches for when nothing is typed."
  (let ((default (projectile-symbol-or-selection-at-point)))
    (unless (or (null default) (string-blank-p default))
      default)))

(defun projectile--search-term-suggestions ()
  "Return what the current buffer suggests searching for, likeliest first.
That is the region or the symbol at point, the name of the function
around point, the base name of the visited file and the last thing
searched for with Isearch.  These are what \\`M-n' offers in a search
prompt."
  (delete-dups
   (seq-remove
    (lambda (suggestion) (or (null suggestion) (string-blank-p suggestion)))
    (list (projectile-symbol-or-selection-at-point)
          (ignore-errors (add-log-current-defun))
          (and buffer-file-name (file-name-base buffer-file-name))
          (and (car search-ring)
               (substring-no-properties (car search-ring)))))))

(defun projectile--read-search-term (prompt &optional roots initial)
  "Read something to search for with PROMPT and return it.

The prompt is free text.  \\`M-n' goes through what the current buffer
suggests (see `projectile--search-term-suggestions') and \\`M-p' through
`projectile-search-history'.  Empty input stands for the region or the
symbol at point.  With
`projectile-search-complete-identifiers', \\`TAB' completes the word
before point against the identifiers of the projects at ROOTS, which
defaults to the current project.

INITIAL, when non-nil, is text the prompt starts out with.  The prompt is
then taken at its word: clearing it and pressing \\`RET' returns the empty
string and not the symbol that was just cleared away."
  (let* ((suggestions (remove initial (projectile--search-term-suggestions)))
         (roots (mapcar #'expand-file-name
                        (or roots (ensure-list (projectile-project-root)))))
         (complete (and projectile-search-complete-identifiers roots))
         ;; `-' is an operator only where a programming mode says so.  A
         ;; README or a Dired buffer says nothing about the language of the
         ;; project, and leaving hyphens out there would cut every Lisp or
         ;; CSS identifier short.
         (hyphens (not (and (derived-mode-p 'prog-mode)
                            (not (memq (char-syntax ?-) '(?w ?_))))))
         (term (minibuffer-with-setup-hook
                   (lambda ()
                     (when complete
                       (add-hook 'completion-at-point-functions
                                 (projectile--identifier-capf roots hyphens)
                                 nil t)))
                 (read-from-minibuffer
                  prompt initial
                  ;; without completion `TAB' keeps inserting a tab
                  (if complete projectile--search-term-map minibuffer-local-map)
                  nil 'projectile-search-history suggestions))))
    (if (and (string-empty-p term) (not initial))
        (or (projectile--search-term-default) "")
      term)))

(defun projectile--read-search-string-with-default (prompt-label &optional roots)
  "Read a search string, defaulting to the symbol or region at point.
PROMPT-LABEL is the action shown in the prompt (already carrying any
faced tool tag its caller wants).  The default value, when there is one,
is appended and faced as `(default VALUE)'.  ROOTS is the projects being
searched, when that is not just the current one.  See
`projectile--read-search-term' for what the prompt offers."
  (let* ((prompt-label (projectile-prepend-project-name prompt-label))
         (default-value (projectile--search-term-default))
         (default-label (if default-value
                            (format " (default: %s)"
                                    (propertize default-value
                                                'face 'projectile-search-prompt-default))
                          "")))
    (projectile--read-search-term
     (format "%s%s: " prompt-label default-label) roots)))

;;; Grep command construction
;;
;; Turning Projectile's ignore rules into the arguments `rgrep' and friends
;; expect, which is fiddly enough to be worth keeping in one place.


(defvar projectile-grep-find-ignored-paths)
(defvar projectile-grep-find-unignored-paths)
(defvar projectile-grep-find-ignored-patterns)
(defvar projectile-grep-find-unignored-patterns)

(defun projectile--grep-find-specs (patterns)
  "Split gitignore-style PATTERNS into specs for the `find'-based grep.
Return a cons of the root-anchored patterns, spelled relative to the
project root, and the floating ones, which match at any depth.  Trailing
slashes are dropped: `find' sees directory entries without one, and
pruning a directory takes its whole subtree with it anyway."
  (let (anchored floating)
    (dolist (pattern patterns)
      (let ((body (string-remove-suffix "/" pattern)))
        (cond ((string-empty-p body))
              ((string-prefix-p "**/" body) (push (substring body 3) floating))
              ((string-prefix-p "/" body) (push (substring body 1) anchored))
              ((string-search "/" body) (push body anchored))
              (t (push body floating)))))
    (cons (nreverse anchored) (nreverse floating))))

(defun projectile--grep-rebase-paths (paths project-root root-dir)
  "Respell root-anchored PATHS relative to ROOT-DIR.
PATHS are relative to PROJECT-ROOT, while `find' is started in ROOT-DIR -
either the project root itself or one of the dirconfig `+' keep
subdirectories.  A path that doesn't live under ROOT-DIR can't match
anything the search will see, so it is dropped."
  (let ((prefix (file-relative-name
                 (file-name-as-directory (expand-file-name root-dir))
                 (file-name-as-directory (expand-file-name project-root)))))
    (if (member prefix '("./" "" "."))
        paths
      (delq nil (mapcar (lambda (path)
                          (and (string-prefix-p prefix path)
                               (substring path (length prefix))))
                        paths)))))

(defun projectile--grep-find-path-tests (anchored floating)
  "Return `find' -path tests matching the ANCHORED and FLOATING patterns.
An anchored pattern is spelled `./PATH', so it only matches from the
directory `find' was started in; a floating one gets a `*/' prefix, so it
matches at any depth.  Return nil when both lists are empty.

The one place this can't be exact is that `*' in a `find' -path glob
crosses `/', where a gitignore `*' stays within a path segment, so an
anchored pattern like `/*.txt' also prunes deeper matches here."
  (when-let* ((globs (append
                      (mapcar (lambda (pattern) (concat "./" pattern)) anchored)
                      (mapcar (lambda (pattern)
                                (if (string-prefix-p "*" pattern)
                                    pattern
                                  (concat "*/" pattern)))
                              floating))))
    (concat " -path " (mapconcat #'shell-quote-argument globs " -o -path "))))

(defun projectile--grep-find-prune-clause ()
  "Return the `find' prune expression for Projectile's ignore configuration.
Built from the four `projectile-grep-find-*' variables `projectile--grep'
binds around the `rgrep' call.  The `!' ensure entries are subtracted
from the whole ignore expression, so they rescue an anchored path just
like they rescue a floating pattern - and just like they do when
indexing."
  (when-let* ((ignore-tests (projectile--grep-find-path-tests
                             projectile-grep-find-ignored-paths
                             projectile-grep-find-ignored-patterns)))
    (let ((unignore-tests (projectile--grep-find-path-tests
                           projectile-grep-find-unignored-paths
                           projectile-grep-find-unignored-patterns)))
      (concat (shell-quote-argument "(")
              (if unignore-tests
                  (concat " " (shell-quote-argument "(")
                          ignore-tests
                          " " (shell-quote-argument ")")
                          " -a " (shell-quote-argument "!")
                          " " (shell-quote-argument "(")
                          unignore-tests
                          " " (shell-quote-argument ")"))
                ignore-tests)
              " " (shell-quote-argument ")")
              " -prune -o "))))

(defun projectile-rgrep-default-command (regexp files dir)
  "Compute the command for \\[rgrep] to use by default.

Extension of the Emacs 25.1 implementation of `rgrep-default-command', with
which it shares its arglist."
  (require 'find-dired)      ; for `find-name-arg'
  (grep-expand-template
   grep-find-template
   regexp
   (concat (shell-quote-argument "(")
           " " find-name-arg " "
           (mapconcat
            #'shell-quote-argument
            (split-string files)
            (concat " -o " find-name-arg " "))
           " "
           (shell-quote-argument ")"))
   dir
   (concat
    (and grep-find-ignored-directories
         (concat "-type d "
                 (shell-quote-argument "(")
                 " -path "
                 (mapconcat
                  #'identity
                  ;; TODO: Replace delq+mapcar with seq-keep when Emacs 29.1 is the minimum version
                  (delq nil (mapcar (lambda (ignore)
                                      (cond ((stringp ignore)
                                             (shell-quote-argument
                                              (concat "*/" ignore)))
                                            ((consp ignore)
                                             (and (funcall (car ignore) dir)
                                                  (shell-quote-argument
                                                   (concat "*/"
                                                           (cdr ignore)))))))
                                    grep-find-ignored-directories))
                  " -o -path ")
                 " "
                 (shell-quote-argument ")")
                 " -prune -o "))
    (and grep-find-ignored-files
         (concat (shell-quote-argument "!") " -type d "
                 (shell-quote-argument "(")
                 " -name "
                 (mapconcat
                  #'(lambda (ignore)
                      (cond ((stringp ignore)
                             (shell-quote-argument ignore))
                            ((consp ignore)
                             (and (funcall (car ignore) dir)
                                  (shell-quote-argument
                                   (cdr ignore))))))
                  grep-find-ignored-files
                  " -o -name ")
                 " "
                 (shell-quote-argument ")")
                 " -prune -o "))
    (projectile--grep-find-prune-clause))))

;;; Project search
;;
;; `projectile-search' runs a text search over the project using a pluggable
;; backend.  Backends live in `projectile-search-backends' and are selected via
;; `projectile-search-backend'; register your own (deadgrep, consult-ripgrep,
;; ...) with `projectile-register-search-backend'.  The registry helpers below
;; are deliberately family-agnostic so the same mechanism can drive other
;; command families later on.

;;;; Search engines

(defun projectile--grep (search-regexp &optional files)
  "Run rgrep (or `vc-git-grep') for SEARCH-REGEXP across the project.
FILES, when non-nil, is an rgrep files specification restricting the
search.  Honours Projectile's ignore configuration and runs
`projectile-grep-finished-hook' when done."
  (require 'grep) ;; for `rgrep'
  (let* ((project-root (projectile-acquire-root))
         (roots (projectile-get-project-directories project-root))
         ;; The ignore and ensure rules are the project's, so they're read
         ;; once and respelled per root below.
         (ignore-specs (projectile--grep-find-specs
                        (projectile--ignore-patterns project-root)))
         (ensure-specs (projectile--grep-find-specs
                        (projectile--ensure-patterns project-root))))
    (dolist (root-dir roots)
      (require 'vc-git) ;; for `vc-git-grep'
      ;; in git projects users have the option to use `vc-git-grep' instead of `rgrep'
      (if (and (eq (projectile-project-vcs) 'git)
               projectile-use-git-grep)
          (vc-git-grep search-regexp (or files "") root-dir)
        (let ((projectile-grep-find-ignored-paths
               (projectile--grep-rebase-paths (car ignore-specs)
                                              project-root root-dir))
              (projectile-grep-find-ignored-patterns (cdr ignore-specs))
              (projectile-grep-find-unignored-paths
               (projectile--grep-rebase-paths (car ensure-specs)
                                              project-root root-dir))
              (projectile-grep-find-unignored-patterns (cdr ensure-specs)))
          (grep-compute-defaults)
          (cl-letf (((symbol-function 'rgrep-default-command) #'projectile-rgrep-default-command))
            (rgrep search-regexp (or files "* .*") root-dir)
            (when (get-buffer "*grep*")
              ;; When grep is using a global *grep* buffer rename it to be
              ;; scoped to the current root to allow multiple concurrent grep
              ;; operations, one per root
              (with-current-buffer "*grep*"
                (rename-buffer (concat "*grep <" root-dir ">*") t)))))))
    (run-hooks 'projectile-grep-finished-hook)))

(defun projectile--ag-ignore-patterns ()
  "Return `ag-ignore-list' entries for the project's ignore patterns.

They come from `projectile--ignore-patterns'.  `ag' takes plain globs
with no notion of anchoring, so the gitignore markers it wouldn't make
sense of - a leading `/' or `**/', a trailing `/' - are stripped; what's
left matches at any depth, which is as close as `ag' gets."
  (seq-remove
   #'string-empty-p
   (mapcar (lambda (pattern)
             (let ((body (string-remove-suffix "/" pattern)))
               (cond ((string-prefix-p "**/" body) (substring body 3))
                     ((string-prefix-p "/" body) (substring body 1))
                     (t body))))
           (projectile--ignore-patterns))))

(defvar projectile--deprecations-warned nil
  "The deprecated features this session has already been warned about.")

(defun projectile--warn-deprecated (feature message)
  "Warn that FEATURE is deprecated, with MESSAGE, once per session."
  (unless (memq feature projectile--deprecations-warned)
    (push feature projectile--deprecations-warned)
    (display-warning 'projectile message :warning)))

(defun projectile--ag (search-term &optional regexp)
  "Run an `ag' search for SEARCH-TERM in the project.
When REGEXP is non-nil, SEARCH-TERM is treated as a regular expression.
Requires the `ag' Emacs package.

Deprecated: neither The Silver Searcher nor the `ag' package is
maintained any longer, and this backend goes away in Projectile 4.0."
  (unless (require 'ag nil 'noerror)
    (user-error "Package `ag' is not available"))
  (projectile--warn-deprecated
   'ag
   "The ag search backend is deprecated and will be removed in Projectile 4.0: The Silver Searcher and the `ag' package are no longer maintained.  Use `projectile-ripgrep' or `projectile-search-review' instead.")
  (let ((ag-command (if regexp 'ag-regexp 'ag))
        (ag-ignore-list (delq nil
                              (seq-uniq
                               (append
                                ag-ignore-list
                                (projectile--ag-ignore-patterns)
                                ;; ag supports git ignore files directly
                                (unless (eq (projectile-project-vcs) 'git)
                                  (append grep-find-ignored-files
                                          grep-find-ignored-directories
                                          '()))))))
        ;; reset the prefix arg, otherwise it will affect the ag-command
        (current-prefix-arg nil))
    (funcall ag-command search-term (projectile-acquire-root))))

(defun projectile--ripgrep-ignore-globs (&optional quote)
  "Return ripgrep `--glob' exclusions for the project's ignore patterns.

The patterns come from `projectile--ignore-patterns' and are passed to
ripgrep as they are - ripgrep's globs follow gitignore rules too.

Uses the `--glob=!PATTERN' form rather than `--glob \\='!PATTERN\\='', whose
surrounding single quotes are only stripped by POSIX shells - on Windows
`cmd' they become part of the pattern and the exclusion silently fails
\(see #1946).

With QUOTE, quote each argument for the shell.  The `ripgrep' package
joins these into a command line and hands it to `shell-file-name', so a
pattern carrying a glob character arrives unprotected: zsh treats an
unmatched glob as an error rather than passing it through, and aborts
the whole search on `--glob=!*.egg-info/' (see #2176).  The `rg' package
quotes the flags it is given itself, so its caller has to leave them
alone."
  (mapcar (lambda (val)
            (let ((arg (concat "--glob=!" val)))
              (if quote (shell-quote-argument arg) arg)))
          (projectile--ignore-patterns)))

(defun projectile--ripgrep (search-term &optional regexp)
  "Run a ripgrep (rg) search for SEARCH-TERM in the project.
When REGEXP is non-nil, SEARCH-TERM is treated as a regular expression.
Requires the `rg' Emacs package, or failing that the `ripgrep' one.
`rg' comes first when both are installed: it is the maintained one of
the two, `ripgrep' having been archived by its author.  Support for
`ripgrep' is deprecated and goes away in Projectile 4.0."
  ;; we rely on the external packages rg and ripgrep for the actual search
  (cond ((require 'rg nil 'noerror)
         (rg-run search-term
                 "*"                       ;; all files
                 (projectile-acquire-root)
                 (not regexp)              ;; literal search?
                 nil                       ;; no need to confirm
                 ;; `rg' quotes these itself
                 (projectile--ripgrep-ignore-globs)))
        ((require 'ripgrep nil 'noerror)
         (projectile--warn-deprecated
          'ripgrep
          "Support for the `ripgrep' package is deprecated and will be removed in Projectile 4.0: the package has been archived.  Install the `rg' package and `projectile-ripgrep' will use that instead.")
         ;; `ripgrep' runs its command line through the shell, so quote
         (let ((args (projectile--ripgrep-ignore-globs t)))
           (ripgrep-regexp search-term
                           (projectile-acquire-root)
                           ;; hidden files are searched either way, as
                           ;; the `rg' package and grep do (see #1708)
                           (cons (if regexp
                                     "--hidden"
                                   "--fixed-strings --hidden")
                                 args))))
        (t (user-error "Packages `rg' and `ripgrep' are not available"))))

;;;; Search backends registry

(defvar projectile-search-backends nil
  "Alist of registered `projectile-search' backends.
Each entry is (NAME . PLIST); see `projectile-register-search-backend'.")

(defun projectile-register-search-backend (name &rest plist)
  "Register NAME as a `projectile-search' backend with PLIST properties.
Recognised PLIST keys:
  :description  a human-readable string shown in prompts;
  :available    a zero-argument predicate returning non-nil when the
                backend can be used (omit for an always-available one);
  :search       a function called as (SEARCH-TERM REGEXP) to run the
                search, REGEXP being non-nil when the term is a regular
                expression.
Use this to plug in your own search tool, e.g.:

  (projectile-register-search-backend \\='deadgrep
    :description \"deadgrep\"
    :available (lambda () (require \\='deadgrep nil t))
    :search (lambda (term _regexp) (deadgrep term (projectile-acquire-root))))"
  (apply #'projectile-register-backend 'projectile-search-backends name plist))

;; Built-ins.  Registered so the `auto' preference favours ripgrep, then grep
;; (which is always available); ag is only used when explicitly selected,
;; and is deprecated.
(projectile-register-search-backend 'ag
  :description "the Silver Searcher (ag, deprecated)"
  :available (lambda () (require 'ag nil 'noerror))
  :search #'projectile--ag)
(projectile-register-search-backend 'grep
  :description "grep (rgrep / git-grep)"
  :search (lambda (term _regexp) (projectile--grep term)))
(projectile-register-search-backend 'ripgrep
  :description "ripgrep (rg)"
  :available (lambda () (or (require 'rg nil 'noerror)
                            (require 'ripgrep nil 'noerror)))
  :search #'projectile--ripgrep)

;;;###autoload
(defun projectile-search (&optional search-term regexp)
  "Search the project for SEARCH-TERM using `projectile-search-backend'.

With a prefix argument treat SEARCH-TERM as a regular expression (for the
backends that distinguish literal from regexp searches).

The backend is chosen from `projectile-search-backends' according to
`projectile-search-backend'; register new ones with
`projectile-register-search-backend'."
  (interactive (list nil current-prefix-arg))
  ;; Fail fast (with a friendly error) before prompting when not in a project.
  (projectile-acquire-root)
  (let* ((backend (projectile--resolve-backend projectile-search-backends
                                                projectile-search-backend
                                                "search"))
         (term (or search-term
                   (projectile--read-search-string-with-default
                    (format "Search %s%s for"
                            (projectile--search-tool-tag (car backend))
                            (if regexp " regexp" ""))))))
    (funcall (plist-get (cdr backend) :search) term regexp)))

;;;###autoload
(defun projectile-grep (&optional regexp arg)
  "Perform rgrep in the project (the grep `projectile-search' backend).

With a prefix ARG asks for files (globbing-aware) which to grep in.
With prefix ARG of `-' (such as `M--'), default the files (without prompt),
to `projectile-grep-default-files'.

With REGEXP given, don't query the user for a regexp."
  (interactive "i\nP")
  ;; Fail fast (with a friendly error) before prompting when not in a project.
  (projectile-acquire-root)
  (let ((search-regexp (or regexp
                           (projectile--read-search-string-with-default
                            (format "Search %s for"
                                    (projectile--search-tool-tag "grep")))))
        (files (and arg (or (and (equal current-prefix-arg '-)
                                 (projectile-grep-default-files))
                            (projectile--read-grep-files
                             (projectile-acquire-root))))))
    (projectile--grep search-regexp files)))

;;;###autoload
(defun projectile-ag (search-term &optional arg)
  "Run an ag search with SEARCH-TERM in the project.
This is `projectile-search' with the ag backend.

With an optional prefix argument ARG SEARCH-TERM is interpreted as a
regular expression.

This command is obsolete: The Silver Searcher is no longer maintained.
Use `projectile-ripgrep' or `projectile-search-review' instead."
  (interactive
   (list (projectile--read-search-string-with-default
          (format "Search %s%s for"
                  (projectile--search-tool-tag "ag")
                  (if current-prefix-arg " regexp" "")))
         current-prefix-arg))
  (let ((projectile-search-backend 'ag))
    (projectile-search search-term arg)))

(make-obsolete 'projectile-ag 'projectile-ripgrep "3.5.0")

;;;###autoload
(defun projectile-ripgrep (search-term &optional arg)
  "Run a ripgrep (rg) search with SEARCH-TERM in the project.
This is `projectile-search' with the ripgrep backend.

With an optional prefix argument ARG SEARCH-TERM is interpreted as a
regular expression.

This command depends on the Emacs package rg being installed to work.
The ripgrep package is still accepted in its place, but support for it
is deprecated."
  (interactive
   (list (projectile--read-search-string-with-default
          (format "Search %s%s for"
                  (projectile--search-tool-tag "ripgrep")
                  (if current-prefix-arg " regexp" "")))
         current-prefix-arg))
  (let ((projectile-search-backend 'ripgrep))
    (projectile-search search-term arg)))

(defun projectile-find-references (&optional symbol)
  "Find textual references to SYMBOL across the current project.

SYMBOL defaults to the active region or the symbol at point.  The search
is scoped to the project root and honours Projectile's ignore
configuration (`.projectile' and the globally-ignored files and
directories), like Projectile's other search commands.

This is a backend-agnostic textual search (it greps the project for
SYMBOL).  For semantic references from a language server or tags table,
use the built-in `xref-find-references', which is scoped to the
Projectile project too when `projectile-mode' is enabled."
  (interactive)
  (require 'xref)
  (let* ((project-root (projectile-acquire-root))
         (symbol (or symbol
                     (projectile--read-search-string-with-default
                      "Find references to")))
         ;; `xref-matches-in-directory' reads its IGNORES in project.el's
         ;; format, not gitignore's.
         (ignores (mapcar #'projectile--project-el-ignore-glob
                          (projectile--project-ignore-globs project-root)))
         ;; `xref-matches-in-directory' greps for the pattern (honouring
         ;; IGNORES) and re-matches it in-buffer to pin down columns, so a
         ;; plain quoted symbol is the portable choice: symbol/word-boundary
         ;; constructs (`\\_<', `\\b') don't survive the translation to the
         ;; platform grep.
         (regexp (regexp-quote symbol))
         (fetcher (lambda ()
                    (xref-matches-in-directory regexp "*" project-root ignores))))
    (xref-show-xrefs fetcher nil)))

(defun projectile-files-from-cmd (cmd directory)
  "Use a grep-like CMD to search for files within DIRECTORY.

CMD should include the necessary search params and should output
equivalently to grep -HlI (only unique matching filenames).
Returns a list of expanded filenames."
  (let ((default-directory directory))
    (mapcar (lambda (str)
              ;; `expand-file-name' (rather than `concat') so the results
              ;; are in canonical form even when DIRECTORY is abbreviated
              ;; (e.g. "~/project/"), and thus comparable with other
              ;; expanded file names (#1115).
              (expand-file-name str directory))
            (split-string
             (string-trim (shell-command-to-string cmd))
             "\n+"
             t))))

;; The listing is case-insensitive on purpose: it's only used to narrow
;; down the files to visit, and the actual (case-sensitive or smart-case)
;; matching happens in Emacs afterwards.  A case-sensitive listing would
;; silently drop files that a case-insensitive replacement should have
;; touched (#1115).
;;
;; This alist is the customizable source of each tool's *base* command.
;; How the optional file-extension filter is layered on top lives in
;; `projectile--search-tool-descriptors', and both are combined by
;; `projectile--construct-files-with-string-command'.
(defvar projectile-files-with-string-commands
  '((rg . "rg -liF --no-heading --color never ")
    (git . "git grep -HlIiF ")
    ;; -r: recursive
    ;; -H: show filename for each match
    ;; -l: show only file names with matches
    ;; -I: no binary files
    ;; -i: ignore case
    ;; -F: interpret pattern as fixed string, not regexp
    (grep . "grep -rHlIiF %s .")))

;; One descriptor per search tool, capturing how the (optional) file
;; extension filter is expressed.  Combined with the tool's base command
;; from `projectile-files-with-string-commands', this drives
;; `projectile--construct-files-with-string-command' so the three
;; per-tool constructors need not repeat the same skeleton.  Keys:
;;
;;   :kind        how the filter attaches to the base command --
;;                `prefix' inserts it between the base and the search term
;;                (rg); `suffix' appends it after the whole command
;;                (git, grep).
;;   :ext-open    text emitted just before the extension.
;;   :ext-close   text emitted just after the extension.
;;   :term-format when non-nil, the base command is a format string whose
;;                %s is the search term (grep) rather than a prefix the
;;                term is concatenated onto.
;;   :term-guard  text emitted just before the search term so that one
;;                starting with a dash is read as the pattern and not as
;;                an option: `--verbose' is a perfectly good thing to
;;                search for.
(defvar projectile--search-tool-descriptors
  '((rg   . (:kind prefix :term-guard "-e " :ext-open "-g " :ext-close " "))
    (git  . (:kind suffix :term-guard "-e " :ext-open "  -- "))
    (grep . (:kind suffix :term-guard "-e " :term-format t :ext-open " --include "))))

(defun projectile--search-ext-argument (file-ext)
  "Return the extension glob FILE-EXT as one shell-quoted argument.
The search commands are handed to a shell, so an extension holding a
glob character, a quote or a space has to arrive as a single argument."
  (shell-quote-argument file-ext))

(defun projectile--construct-files-with-string-command (tool search-term &optional file-ext)
  "Build TOOL's files-with-string command for SEARCH-TERM.
The base command comes from `projectile-files-with-string-commands'
and, when FILE-EXT is a string, the extension filter described by
`projectile--search-tool-descriptors' is layered on top."
  (let* ((base (alist-get tool projectile-files-with-string-commands))
         (desc (alist-get tool projectile--search-tool-descriptors))
         (term-format (plist-get desc :term-format))
         (guard (plist-get desc :term-guard))
         ;; a base command someone has already given the guard keeps its one
         (search-term (if (and guard (string-suffix-p guard base))
                          search-term
                        (concat guard search-term)))
         ;; the plain, no-extension command, shared by every :kind
         (core (if term-format (format base search-term)
                 (concat base search-term))))
    (if (not (stringp file-ext))
        core
      (let ((ext (projectile--search-ext-argument file-ext))
            (open (plist-get desc :ext-open))
            (close (plist-get desc :ext-close)))
        (pcase (plist-get desc :kind)
          ('prefix (concat base open ext close search-term))
          ('suffix (concat core open ext close)))))))

(defun projectile--rg-construct-command (search-term &optional file-ext)
  "Construct Rg option to search files by the extension FILE-EXT."
  (projectile--construct-files-with-string-command 'rg search-term file-ext))

(defun projectile--git-grep-construct-command (search-term &optional file-ext)
  "Construct Grep option to search files by the extension FILE-EXT."
  (projectile--construct-files-with-string-command 'git search-term file-ext))

(defun projectile--grep-construct-command (search-term &optional file-ext)
  "Construct Grep option to search files by the extension FILE-EXT."
  (projectile--construct-files-with-string-command 'grep search-term file-ext))

(defun projectile-files-with-string (string directory &optional file-ext)
  "Return a list of all files containing STRING in DIRECTORY.

Tries to use rg, git-grep, and grep in that order.  If those
are impossible (for instance on Windows), returns a list of all
files in the project."
  (if (projectile-unixy-system-p)
      (let* ((search-term (shell-quote-argument string))
             (cmd (cond ((executable-find "rg")
                         (projectile--rg-construct-command search-term file-ext))
                        ((and (executable-find "git")
                              ;; DIRECTORY's VCS, not the current project's -
                              ;; a group search asks about each member in turn
                              (eq (projectile-project-vcs directory) 'git))
                         (projectile--git-grep-construct-command search-term file-ext))
                        (t
                         (projectile--grep-construct-command search-term file-ext)))))
        (projectile-files-from-cmd cmd directory))
    ;; we have to reject directories as a workaround to work with git submodules
    (seq-remove
     #'file-directory-p
     (mapcar #'(lambda (file) (expand-file-name file directory))
             (projectile-dir-files directory)))))

(defun projectile--replace-in-files (from to files)
  "Query-replace matches of the regexp FROM with TO in FILES.

Buffers that are already visiting one of FILES are scanned from the
beginning of the buffer; older Emacsen (< 28.1) would otherwise resume
the scan from point in such buffers and silently skip any matches
before it (#1677)."
  (dolist (file files)
    (when-let* ((buffer (get-file-buffer file)))
      (with-current-buffer buffer
        (goto-char (point-min)))))
  (fileloop-initialize-replace from to files 'default)
  (fileloop-continue))

(defun projectile--files-also-in (files others)
  "Return the members of FILES that are in OTHERS too, in the order of FILES.
OTHERS is typically a whole project, so it is turned into a hash set
first instead of being walked once per member of FILES."
  (let ((set (make-hash-table :test 'equal :size (length others))))
    (dolist (file others)
      (puthash file t set))
    (seq-filter (lambda (file) (gethash file set)) files)))

(defvar projectile-replace-history nil
  "History of the replacement texts read by Projectile's replace commands.")

(defun projectile--read-replacement (term &optional prompt initial)
  "Read what to replace TERM with and return it.

Most replacements are an edit of what they replace, so \\`M-n' brings up
TERM itself to be changed.  Empty input is an empty replacement, which
deletes the matches.  The replacements have a history of their own,
`projectile-replace-history'.

PROMPT defaults to \"Replace TERM with: \" under the project's name, and
INITIAL is text the prompt starts out with."
  (read-from-minibuffer
   (or prompt
       (projectile-prepend-project-name (format "Replace %s with: " term)))
   initial nil nil 'projectile-replace-history term))

;;;###autoload
(defun projectile-replace (&optional arg)
  "Replace a literal string in the project's files.

With a prefix argument ARG prompts you for a directory and file name patterns
on which to run the replacement."
  (interactive "P")
  (let* ((directory (if arg
                        (file-name-as-directory
                         (read-directory-name "Replace in directory: "))
                      (projectile-acquire-root)))
         (file-ext (if arg
                       (if (fboundp #'helm-grep-get-file-extensions)
                           (car (helm-grep-get-file-extensions (list directory)))
                         (projectile--read-file-extension-glob directory))
                     nil))
         (old-text (projectile--read-search-term
                    (projectile-prepend-project-name "Replace: ")
                    (list directory)
                    (projectile-symbol-or-selection-at-point)))
         (new-text (projectile--read-replacement old-text))
         (files (projectile-files-with-string old-text directory file-ext))
         ;; Filter results through the project's file list so that files
         ;; ignored via .projectile or other ignore rules are excluded.
         (project-files (mapcar (lambda (file) (expand-file-name file directory))
                                (projectile-dir-files directory)))
         (filtered-files (projectile--files-also-in files project-files)))
    (projectile--replace-in-files (regexp-quote old-text) new-text filtered-files)))

;;;###autoload
(defun projectile-replace-regexp (&optional arg)
  "Replace a regexp in the project's files.

With a prefix argument ARG prompts you for a directory on which
to run the replacement."
  (interactive "P")
  (let* ((directory (if arg
                        (file-name-as-directory
                         (read-directory-name "Replace regexp in directory: "))
                      (projectile-acquire-root)))
         (old-text (projectile--read-search-term
                    (projectile-prepend-project-name "Replace regexp: ")
                    (list directory)
                    (projectile-symbol-or-selection-at-point)))
         (new-text (projectile--read-replacement
                    old-text
                    (projectile-prepend-project-name
                     (format "Replace regexp %s with: " old-text))))
         (files
          ;; We have to reject directories as a workaround to work with git submodules.
          ;; We also reject nonexistent files to avoid errors during replacement.
          ;;
          ;; We can't narrow the list of files with
          ;; `projectile-files-with-string' because those regexp tools
          ;; don't support Emacs regular expressions.
          (seq-remove
           (lambda (f) (or (file-directory-p f) (not (file-exists-p f))))
           (mapcar #'(lambda (file) (expand-file-name file directory))
                   (projectile-dir-files directory)))))
    (projectile--replace-in-files old-text new-text files)))

;;; Reviewable project-wide find-and-replace
;;
;; `projectile-replace' and `projectile-replace-regexp' above drive a
;; blocking, sequential query-replace walk with no preview.  The commands
;; below add a results-buffer flow instead: gather every match up front,
;; render them in a read-only buffer where each match can be toggled on or
;; off, and apply only the enabled ones (in any order).  Answers #1924.
;;
;; Matches are gathered in pure Emacs Lisp (not via grep) so that Emacs
;; regexp semantics are preserved for the regexp command and so the preview
;; reflects the exact text that will be edited, including unsaved changes in
;; already-open buffers.
;;
;; The write-back and buffer-refresh structure borrows from the GPL-3
;; packages wgrep (`wgrep-commit-file') and color-rg (`color-rg-apply-changed'):
;; edits are applied from the highest buffer position downwards so earlier
;; edits don't invalidate later match offsets, live buffers are edited in
;; place under a single `atomic-change-group', and buffers modified since the
;; scan are skipped rather than corrupted.

(define-obsolete-variable-alias 'projectile-replace-max-matches
  'projectile-search-max-matches "3.4.0")

(defcustom projectile-search-max-matches 5000
  "Upper bound on how many matches a review buffer collects.
Applies to `projectile-search-review' and `projectile-replace-review'
alike.  When a search would exceed this, only the first that many
matches are shown and a note is displayed."
  :group 'projectile
  :type 'natnum
  :package-version '(projectile . "3.2.0"))

(defcustom projectile-search-whole-word nil
  "Whether the reviewable search/replace start in whole-word mode.
Seeds `projectile-replace--word' for a fresh `projectile-search-review'
or `projectile-replace-review'; you can still toggle it per search with
`w' in the results buffer, and the `projectile-dispatch' `--word' switch
binds it for a single invocation."
  :group 'projectile
  :type 'boolean
  :package-version '(projectile . "3.2.0"))

(define-obsolete-variable-alias 'projectile-replace-async
  'projectile-search-async "3.4.0")

(defcustom projectile-search-async t
  "Whether the reviewable search/replace commands scan asynchronously.
When non-nil (the default) `projectile-replace-review',
`projectile-search-review' and their in-buffer re-scan commands (`g',
`c', `x') scan candidate files in timer-yielded chunks: the results
buffer is shown right away, matches stream in as they are found, Emacs
stays responsive, and the scan can be canceled (`q', \\`C-g', or by
killing the buffer).  While a scan is still running, applying (`!') and
exporting (`e') refuse until it finishes so the write-back never runs
against a partial match set.  When nil the scan runs synchronously in one
blocking pass instead.

Regardless of this setting, in batch mode (`noninteractive') the scan is
always synchronous so scripted runs stay deterministic.  The final match
set is identical whether scanning runs asynchronously or synchronously;
async only changes when and how matches are delivered."
  :group 'projectile
  :type 'boolean
  :package-version '(projectile . "3.2.0"))

(defcustom projectile-search-use-ripgrep t
  "Whether `projectile-search-review' accelerates literal search with ripgrep.
When non-nil (the default) a literal `projectile-search-review' scan
uses ripgrep (`rg') to find matches when the `rg' executable is
available, which returns near-instantly even on a large project;
otherwise, and always for the regexp search command and for every part
of the replace reviewer, the portable pure-Emacs-Lisp scan is used.

The ripgrep fast-path's result set follows ripgrep's own ignore rules
\(`.gitignore', `.ignore', hidden-file handling, and so on) plus
Projectile's ignore globs (`.projectile' and the globally-ignored files
and directories, passed to `rg' via `--glob'), and skips matches in files
that aren't valid UTF-8, so it can differ slightly from the pure-elisp
path's `projectile-dir-files' set (for example in how
hidden files or symlinks are treated).  This is an accepted trade-off for
speed; set this to nil to force the elisp scan, whose result set matches
Projectile's ignore configuration exactly.

The regexp search command always uses the elisp scan (ripgrep's regex
syntax is not Emacs regexp syntax), and the whole replace reviewer always
uses the elisp scan (its write-back needs the exact buffer positions the
elisp scan records).  A command that knows a ripgrep-syntax equivalent of
its Emacs regexp can opt into the fast-path anyway, which is what
`projectile-todos' does.  In batch mode (`noninteractive') the elisp scan
is used so scripted runs stay deterministic."
  :group 'projectile
  :type 'boolean
  :package-version '(projectile . "3.2.0"))

(defcustom projectile-todo-keywords
  '("TODO" "FIXME" "HACK" "XXX" "BUG" "NOTE")
  "Annotation keywords `projectile-todos' collects across the project.
Each keyword is matched as a whole word, case-sensitively, and must be
followed by a colon, by whitespace or by the end of the line - so `TODO:'
and `FIXME ' are hits while `TODOS' and `MASTODON' are not.  Add your own
project's conventions here (`REVIEW', `OPTIMIZE', `DEPRECATED', ...);
`projectile-todos' with a prefix argument prompts for which of these to
search for.

The keywords are not required to sit in a comment: neither the pure-elisp
scan nor the ripgrep fast-path parses the language, so an annotation in a
string or in prose is reported too."
  :group 'projectile
  :type '(repeat string)
  :package-version '(projectile . "3.3.0"))

(define-obsolete-variable-alias 'projectile-replace-scan-chunk-size
  'projectile-search-scan-chunk-size "3.4.0")

(defcustom projectile-search-scan-chunk-size 24
  "Number of candidate files scanned per async chunk before yielding.
Each chunk scans this many files, delivers the matches into the results
buffer and re-renders, then yields to redisplay via a zero-delay timer
before the next chunk.  Larger values scan faster but redisplay less
often; smaller values keep Emacs more responsive."
  :group 'projectile
  :type 'natnum
  :package-version '(projectile . "3.2.0"))

(defface projectile-replace-file
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for the per-file header lines in the replace results buffer."
  :group 'projectile
  :package-version '(projectile . "3.2.0"))

(defface projectile-replace-match
  '((t :inherit match))
  "Face for a matched span shown without a pending replacement."
  :group 'projectile
  :package-version '(projectile . "3.2.0"))

(defface projectile-replace-old
  '((t :inherit diff-removed :strike-through t))
  "Face for the old text of a match with a pending replacement."
  :group 'projectile
  :package-version '(projectile . "3.2.0"))

(defface projectile-replace-new
  '((t :inherit diff-added))
  "Face for the new text of a match with a pending replacement."
  :group 'projectile
  :package-version '(projectile . "3.2.0"))

(defface projectile-replace-line-number
  '((t :inherit shadow))
  "Face for the LINE:COL locator of each match."
  :group 'projectile
  :package-version '(projectile . "3.2.0"))

(defface projectile-replace-header
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the status header line of the replace results buffer."
  :group 'projectile
  :package-version '(projectile . "3.2.0"))

(defvar projectile-replace-buffer-name "*projectile-replace*"
  "Name of the buffer used by `projectile-replace-review'.")

(cl-defstruct (projectile-replace--match
               (:constructor projectile-replace--match-create)
               (:copier nil))
  "A single match collected for the reviewable replace UI."
  file        ; absolute file name
  buffer      ; live buffer visiting FILE, or nil when scanned from disk
  tick        ; `buffer-chars-modified-tick' of BUFFER at scan time (or nil)
  line        ; 1-based line number of the match
  column      ; 0-based character offset of the match within its line
  beg         ; buffer position of the match start (in BUFFER or a disk re-read)
  end         ; buffer position of the match end
  string      ; the matched text
  match-data  ; copy of `(match-data t)' for the match (positions only)
  groups      ; list of matched-group strings, index 0 = whole match
  context     ; the whole line the match sits on
  enabled)    ; non-nil when the match will be applied

;; Buffer-local state of a `*projectile-replace*' buffer.
(defcustom projectile-search-render-interval 0.1
  "Seconds to leave between redraws while search results stream in.

The results buffer is redrawn from scratch, so a redraw costs time
proportional to the matches found so far - about 1 ms at a hundred
matches and 70 ms at five thousand.  Redrawing on every chunk therefore
costs roughly the number of chunks times the number of matches, which on
a large search is most of the run rather than a detail of it.

The redraw at the end of a scan is unconditional, so this only delays
intermediate states.  Set it to nil to redraw on every chunk."
  :group 'projectile
  :type '(choice (const :tag "Redraw on every chunk" nil)
                 (number :tag "Seconds between redraws"))
  :package-version '(projectile . "3.5.0"))

(defvar-local projectile-replace--last-render 0.0
  "When this results buffer was last redrawn, as a `float-time'.
Zero in a freshly seeded buffer, so the first chunk always draws.")

(defvar-local projectile-replace--root nil
  "Directory the current results buffer's file names are shown relative to.
For an ordinary search that is the project root; for a search over a
group of projects it is the innermost directory containing all of them,
so each match is labelled with the project it came from.")
(defvar-local projectile-replace--projects nil
  "Project roots the current results buffer was gathered from.
Always a list - a one-element one for an ordinary single-project search.
This, not `projectile-replace--root', is what a re-scan re-reads, so
re-searching a group of projects covers the same group again.")
(defvar-local projectile-replace--term nil
  "Raw search term the current results buffer was gathered with.")
(defvar-local projectile-replace--search nil
  "Emacs regexp actually searched for (the term, `regexp-quote'd if literal).")
(defvar-local projectile-replace--replacement nil
  "Pending replacement string for the current results buffer.")
(defvar-local projectile-replace--literal nil
  "Non-nil when the current results buffer is a literal (not regexp) replace.")
(defvar-local projectile-replace--case-fold nil
  "Non-nil when the current search ignores case.
Initialized from `case-fold-search' at the first search and bound
around every (re-)gather so it drives which matches are collected.")
(defvar-local projectile-replace--word nil
  "Non-nil when the current search only matches whole words.
Initialized from `projectile-search-whole-word' at the first search; the
scan regexp is fenced with word boundaries (and ripgrep gets
`--word-regexp') while it holds.")
(defvar-local projectile-replace--rg-pattern nil
  "A ripgrep-syntax equivalent of this buffer's search, or nil.
Set by commands that build a non-literal search from a pattern they can
also express in ripgrep's regex syntax (`projectile-todos'), so the
read-only search reviewer's ripgrep fast-path can run for them too.  Nil
means the fast-path is only available to a literal search.  Cleared when
the search changes shape (the literal/regexp toggle), since the new
search has no known ripgrep equivalent.")
(defvar-local projectile-replace--matches nil
  "List of `projectile-replace--match' structs shown in the results buffer.")
(defvar-local projectile-replace--truncated nil
  "Non-nil when the match list was capped at `projectile-search-max-matches'.")
(defvar-local projectile-replace--scan-error nil
  "What the search tool wrote to stderr when the last scan failed, or nil.
Set by the ripgrep fast-path when `rg' exits with an error, so a broken
search (a pattern ripgrep rejects, an unreadable directory) is told apart
from one that found nothing.")
(defvar-local projectile-replace--filtered nil
  "Non-nil when the shown match list was pruned by a filter command.
Re-searching (\\<projectile-replace-mode-map>\\[projectile-replace--refresh]) gathers from scratch and clears this.")
(defvar-local projectile-replace--scanning nil
  "Non-nil while an asynchronous scan is still filling this results buffer.
While set, matches are streaming in, the header shows a progress note,
and applying and exporting refuse (the write-back must never run against
a partial match set).  Cleared when the scan finishes or is canceled.")
(defvar-local projectile-replace--scan-timer nil
  "The in-flight async scan timer for this results buffer, or nil.
Held so a re-scan, a quit, or killing the buffer can cancel a scan that
is still running.")
(defvar-local projectile-replace--scan-process nil
  "The in-flight ripgrep subprocess filling this results buffer, or nil.
Only the read-only search reviewer's ripgrep fast-path uses this; the
pure-elisp async scan uses `projectile-replace--scan-timer' instead.
Held so a re-scan, a quit, or killing the buffer can kill a scan that is
still running, leaving no orphaned process.")
(defvar-local projectile-replace--scan-generation 0
  "Monotonic token identifying the current async scan of this buffer.
Every (re-)scan and every cancel bumps it; a chunk timer carries the
generation it was scheduled under and no-ops when it no longer matches.
This way a timer that already fired and is waiting to run can't append
to a newer scan's match list if it is superseded in the meantime.")
(defvar-local projectile-replace--render-function #'projectile-replace--render
  "Function that redraws the current results buffer from its state.
The scanning, navigation, filter and toggle machinery is shared
between the replace reviewer and the read-only search reviewer
(`projectile-search-mode'); this buffer-local seam lets those shared
commands redraw with the current mode's renderer.  It defaults to the
replace renderer and search mode rebinds it to its own.")

(defun projectile-replace--expand (replacement groups literal)
  "Expand REPLACEMENT for a match whose group strings are GROUPS.
GROUPS is a list of matched substrings, index 0 being the whole match.
When LITERAL is non-nil REPLACEMENT is returned verbatim; otherwise
\\N and \\& references are expanded from GROUPS (\\\\ yields a
backslash).  The same expansion drives both the preview and the actual
write-back so the two can never diverge."
  (if literal
      replacement
    (let ((result "")
          (i 0)
          (len (length replacement)))
      (while (< i len)
        (let ((ch (aref replacement i)))
          (if (and (eq ch ?\\) (< (1+ i) len))
              (let ((next (aref replacement (1+ i))))
                (cond
                 ((eq next ?&)
                  (setq result (concat result (or (nth 0 groups) ""))))
                 ((and (>= next ?0) (<= next ?9))
                  (setq result (concat result (or (nth (- next ?0) groups) ""))))
                 ((eq next ?\\)
                  (setq result (concat result "\\")))
                 (t (setq result (concat result (char-to-string next)))))
                (setq i (+ i 2)))
            (setq result (concat result (char-to-string ch)))
            (setq i (1+ i)))))
      result)))

(defun projectile-replace--capture-groups ()
  "Return the matched-group strings for the last search in this buffer.
Index 0 is the whole match; unmatched optional groups are nil."
  (let ((n (/ (length (match-data)) 2))
        (groups nil))
    (dotimes (i n)
      (push (match-string i) groups))
    (nreverse groups)))

(defun projectile-replace--binary-p ()
  "Return non-nil when the current buffer looks like binary content.
Only the leading portion is inspected, which is enough to skip files
whose NUL bytes would make an in-buffer replacement meaningless."
  (save-excursion
    (goto-char (point-min))
    (search-forward "\0" (min (point-max) (+ (point-min) 8000)) t)))

(defun projectile-replace--scan-region (file buffer regexp budget)
  "Collect up to BUDGET matches of REGEXP in the current buffer.
Each match is recorded as a `projectile-replace--match' tagged with
FILE and BUFFER (nil when scanning a disk re-read).

The whole buffer is scanned, whatever it is narrowed to: the search is
over the file, and a line number counted from the start of a restriction
would name the wrong line everywhere it is shown or exported."
  (let ((matches nil)
        (count 0)
        (done nil)
        (tick (and buffer (buffer-chars-modified-tick buffer)))
        ;; Matches come in buffer order, so each line number is the previous
        ;; one plus the lines in between.  `line-number-at-pos' would count
        ;; from the top of the buffer for every match.
        (line 1)
        (counted-to nil))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (setq counted-to (point))
        (while (and (not done)
                    (< count budget)
                    (re-search-forward regexp nil t))
          (if (= (match-beginning 0) (match-end 0))
              ;; A regexp that can match the empty string (e.g. `^', `a*')
              ;; leaves point put; advance past it, but at end-of-buffer there
              ;; is nowhere to advance, so stop rather than spin forever.
              (if (eobp)
                  (setq done t)
                (forward-char 1))
            (let ((beg (match-beginning 0))
                  (end (match-end 0))
                  (md (match-data t))
                  (groups (projectile-replace--capture-groups))
                  lstart col context)
              (save-excursion
                (goto-char beg)
                (setq lstart (line-beginning-position)
                      line (+ line (count-lines counted-to lstart))
                      counted-to lstart
                      col (- beg lstart)
                      context (buffer-substring-no-properties
                               lstart (line-end-position))))
              (push (projectile-replace--match-create
                     :file file :buffer buffer :tick tick
                     :line line :column col :beg beg :end end
                     :string (buffer-substring-no-properties beg end)
                     :match-data md :groups groups
                     :context context :enabled t)
                    matches)
              (cl-incf count))))))
    (nreverse matches)))

(defun projectile-replace--scan-file (file regexp budget)
  "Return up to BUDGET matches of REGEXP in FILE.
A file visited in a live buffer is scanned from that buffer's current
text (so the preview matches what will be edited, even when the buffer
has unsaved changes); otherwise it is read from disk into a temp buffer.
Binary-looking and unreadable files are skipped."
  ;; Capture the intended `case-fold-search' (bound dynamically around the
  ;; gather) before entering a live buffer, then re-establish it there: some
  ;; major modes make `case-fold-search' buffer-local, which would otherwise
  ;; shadow the dynamic binding and make the case toggle a no-op for that file.
  (let ((buffer (get-file-buffer file))
        (fold case-fold-search))
    (if buffer
        (with-current-buffer buffer
          (let ((case-fold-search fold))
            (projectile-replace--scan-region file buffer regexp budget)))
      (condition-case nil
          (with-temp-buffer
            ;; Read what is on disk.  `insert-file-contents' dispatches
            ;; through `file-name-handler-alist', so jka-compr decompresses
            ;; every archive in the candidate set and EPA decrypts every
            ;; `.gpg' - work thrown away a line later when the result is
            ;; classified as binary, and which on an encrypted file can stop
            ;; the whole search on a passphrase prompt.  Only those two
            ;; handlers are inhibited, so a remote project still reads
            ;; through TRAMP.
            (let ((inhibit-file-name-handlers
                   (append '(jka-compr-handler epa-file-handler)
                           inhibit-file-name-handlers))
                  (inhibit-file-name-operation 'insert-file-contents))
              (insert-file-contents file))
            (unless (projectile-replace--binary-p)
              (let ((case-fold-search fold))
                (projectile-replace--scan-region file nil regexp budget))))
        (error nil)))))

(defun projectile-replace--gather (candidates regexp)
  "Scan CANDIDATES for REGEXP, capped at `projectile-search-max-matches'.
Return a plist with `:matches' (the collected structs, in file order)
and `:truncated' (non-nil when the cap was hit)."
  (let ((all nil)
        (budget projectile-search-max-matches)
        (truncated nil))
    (dolist (file candidates)
      (if (> budget 0)
          (let ((ms (projectile-replace--scan-file file regexp budget)))
            (setq all (append all ms)
                  budget (- budget (length ms))))
        ;; a candidate was left unscanned because the cap was already hit
        (setq truncated t)))
    (list :matches all :truncated truncated)))

;;; Asynchronous, cancelable scanning
;;
;; The synchronous `projectile-replace--gather' above stays the primitive that
;; batch runs and the tests drive.  The async driver below reuses the very same
;; per-file `projectile-replace--scan-file', so the structs it produces are
;; identical to what `--gather' would produce over the same candidate list and
;; regexp - only the DELIVERY changes: files are scanned in timer-yielded
;; chunks, matches stream into the results buffer as they are found, and the
;; scan can be canceled.  The `case-fold-search' that `--scan-file' reads is
;; re-established from the buffer's `projectile-replace--case-fold' inside each
;; chunk (the dynamic binding used by the sync path is gone once we run from a
;; timer).

(defun projectile-replace--async-p ()
  "Return non-nil when scanning should run asynchronously.
True when `projectile-search-async' is set and we are interactive;
batch (`noninteractive') always scans synchronously so scripted runs stay
deterministic."
  (and projectile-search-async (not noninteractive)))

(defun projectile-replace--cancel-scan ()
  "Cancel any in-flight async scan in the current results buffer.
Kills the pending chunk timer (if any) and clears the scanning flag, so
no timer is left dangling.  Safe to call when nothing is scanning; used
on re-scan, on quit, and from `kill-buffer-hook'."
  (when projectile-replace--scan-timer
    (cancel-timer projectile-replace--scan-timer))
  (when (process-live-p projectile-replace--scan-process)
    ;; drops our sentinel first, so killing it doesn't run the finish handler
    (projectile-search--rg-delete-process projectile-replace--scan-process))
  ;; Bump the generation so a chunk timer that already fired and is queued
  ;; behind us no-ops rather than resurrecting this scan.
  (cl-incf projectile-replace--scan-generation)
  (setq projectile-replace--scan-timer nil
        projectile-replace--scan-process nil
        projectile-replace--scanning nil))

(defun projectile-replace--gather-async (candidates regexp buffer on-done)
  "Scan CANDIDATES for REGEXP into BUFFER incrementally, then call ON-DONE.
Resets BUFFER's match list and scanning state, then processes CANDIDATES
in `projectile-search-scan-chunk-size' batches, each batch delivering
its matches and re-rendering before yielding to redisplay via a
zero-delay timer.  Matches accumulate in file order, so the final list is
identical to `projectile-replace--gather' over the same CANDIDATES and
REGEXP; `projectile-search-max-matches' and the `:truncated' note are
honored the same way.  ON-DONE (or nil) is called in BUFFER once the scan
finishes.  A scan already running in BUFFER should be canceled first (see
`projectile-replace--cancel-scan')."
  (let ((generation
         (with-current-buffer buffer
           (setq projectile-replace--matches nil
                 projectile-replace--truncated nil
                 projectile-replace--filtered nil
                 projectile-replace--scanning t
                 projectile-replace--scan-timer nil)
           (cl-incf projectile-replace--scan-generation))))
    (projectile-replace--scan-step
     buffer candidates regexp projectile-search-max-matches on-done generation)))

(defun projectile-replace--scan-step (buffer remaining regexp budget on-done generation)
  "Scan one chunk of REMAINING candidates for REGEXP into BUFFER.
BUDGET is the remaining match allowance.  GENERATION is the scan token
this chunk belongs to; the step no-ops when it no longer matches BUFFER's
current `projectile-replace--scan-generation' (i.e. the scan was
superseded or canceled).  Delivers this chunk's matches into BUFFER and
re-renders; while candidates and budget remain it schedules itself for
the next chunk via a zero-delay timer, otherwise it finishes: clears the
scanning state, does a final render and calls ON-DONE.  Guarded against a
killed BUFFER (leaving no work behind) and against \\`C-g' during a chunk
\(which cancels the scan cleanly)."
  (when (and (buffer-live-p buffer)
             (= generation
                (buffer-local-value 'projectile-replace--scan-generation buffer)))
    (condition-case nil
        (let ((fold (buffer-local-value 'projectile-replace--case-fold buffer))
              (count 0)
              (new nil)
              (truncated nil)
              (stop nil))
          ;; scan up to a chunk of files, mirroring the sync `--gather' loop:
          ;; a file is scanned while budget remains; the first file reached
          ;; with the budget exhausted marks the list truncated and stops.
          (while (and remaining (not stop)
                      (< count projectile-search-scan-chunk-size))
            (if (> budget 0)
                (let ((ms (let ((case-fold-search fold))
                            (projectile-replace--scan-file
                             (car remaining) regexp budget))))
                  (setq new (append new ms)
                        budget (- budget (length ms))
                        remaining (cdr remaining)))
              (setq truncated t stop t))
            (cl-incf count))
          (with-current-buffer buffer
            (when new
              (setq projectile-replace--matches
                    (append projectile-replace--matches new)))
            (when truncated
              (setq projectile-replace--truncated t)))
          (if (and remaining (not stop))
              ;; more to do: show progress and yield to redisplay
              (with-current-buffer buffer
                ;; schedule the next chunk BEFORE rendering, so a render error
                ;; can't strand the scan with the flag set and no pending timer
                (setq projectile-replace--scan-timer
                      (run-with-timer 0 nil
                                      #'projectile-replace--scan-step
                                      buffer remaining regexp budget on-done generation))
                (projectile-replace--render-progress))
            ;; finished (or budget-truncated): settle and hand off
            (with-current-buffer buffer
              (setq projectile-replace--scanning nil
                    projectile-replace--scan-timer nil)
              (projectile-replace--render-preserve)
              (when on-done (funcall on-done buffer)))))
      (quit
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (projectile-replace--cancel-scan)
           (funcall projectile-replace--render-function)))))))

(defun projectile-replace--ensure-not-scanning ()
  "Refuse with a `user-error' when the results buffer is still scanning.
The write-back and export must never run against a partial match set."
  (when projectile-replace--scanning
    (user-error "Still searching; wait for the scan to finish")))

(defun projectile-replace--candidates (term literal case-fold directories)
  "Return the files under DIRECTORIES worth scanning for TERM.
DIRECTORIES is a project root, or a list of them for a search spanning a
group of projects, in which case each contributes its own file list and
the result is de-duplicated - two members of a group can nest (a
monorepo and a project inside it), and a file scanned twice would be
replaced twice, corrupting it.

For a case-sensitive LITERAL search this narrows to files that contain
TERM, via `projectile-files-with-string' - which matches
case-insensitively, so the narrowed set is a safe superset that the scan
then filters exactly - intersected with the project's ignore-aware file
list.  For a regexp search, or a case-insensitive literal search, it
returns the whole ignore-aware file list, since those can't be narrowed
by an external grep this way."
  (delete-dups
   (mapcan
    (lambda (directory)
      (let ((project-files (mapcar (lambda (f) (expand-file-name f directory))
                                   (projectile-dir-files directory))))
        (if (and literal (not case-fold))
            (projectile--files-also-in
             (projectile-files-with-string term directory) project-files)
          (seq-remove (lambda (f) (or (file-directory-p f) (not (file-exists-p f))))
                      project-files))))
    ;; a recorded group can name a directory that has since been moved away
    (seq-filter #'projectile--directory-p (ensure-list directories)))))

;;; Results buffer rendering

(defun projectile-replace--file-header (file root count)
  "Return a propertized header line for FILE relative to ROOT with COUNT matches."
  (propertize
   (concat (propertize (file-relative-name file root)
                       'face 'projectile-replace-file)
           (format " (%d)\n" count))
   'projectile-replace-file file))

(defun projectile-replace--render-line (m replacement literal)
  "Return the propertized results line for match M.
When REPLACEMENT is non-empty and M is enabled the matched text is
shown struck out followed by the expanded replacement; LITERAL selects
verbatim vs. capture-group expansion.  The whole line carries the match
struct under the `projectile-replace-match' text property."
  (let* ((enabled (projectile-replace--match-enabled m))
         (col (projectile-replace--match-column m))
         (ctx (projectile-replace--match-context m))
         (mstr (projectile-replace--match-string m))
         (before (substring ctx 0 (min col (length ctx))))
         (after (if (<= (+ col (length mstr)) (length ctx))
                    (substring ctx (+ col (length mstr)))
                  ""))
         (has-repl (and replacement (not (string-empty-p replacement))))
         (highlight
          (if (and enabled has-repl)
              (concat (propertize mstr 'face 'projectile-replace-old)
                      (propertize (projectile-replace--expand
                                   replacement
                                   (projectile-replace--match-groups m)
                                   literal)
                                  'face 'projectile-replace-new))
            (propertize mstr 'face 'projectile-replace-match)))
         (indicator (if enabled "  [X] " "  [ ] "))
         (locator (propertize (format "%d:%d: "
                                      (projectile-replace--match-line m)
                                      (1+ col))
                              'face 'projectile-replace-line-number))
         (line (concat indicator locator before highlight after "\n")))
    (propertize line 'projectile-replace-match m)))

(defun projectile-replace--header-string ()
  "Return the propertized status header for the results buffer.
Shows the term, the replacement (or \"(none)\"), the match and file
counts, the mode flags (regexp/literal and case), and a note when the
list has been filtered.  The header carries no `projectile-replace-match'
property, so match navigation skips it."
  (projectile-replace--status-header
   (format "Replace %S with %s"
           projectile-replace--term
           (if (and projectile-replace--replacement
                    (not (string-empty-p projectile-replace--replacement)))
               (format "%S" projectile-replace--replacement)
             "(none)"))))

(defun projectile-replace--status-header (title)
  "Return TITLE and the status line of the current results buffer.
The status line has the match and file counts, the mode flags
\(regexp/literal, case, whole-word) and notes for a filtered list and for
a scan still running.  Shared by the replace and the search reviewer,
which differ in TITLE alone."
  (let* ((matches projectile-replace--matches)
         (nmatches (length matches))
         (seen (make-hash-table :test 'equal))
         nfiles)
    (dolist (m matches)
      (puthash (projectile-replace--match-file m) t seen))
    (setq nfiles (hash-table-count seen))
    (propertize
     (format "%s\n%d match%s in %d file%s  %s\n"
             title
             nmatches (if (= nmatches 1) "" "es")
             nfiles (if (= nfiles 1) "" "s")
             (concat
              (if projectile-replace--literal "[literal]" "[regexp]")
              " "
              (if projectile-replace--case-fold
                  "[ignore-case]" "[case-sensitive]")
              (if projectile-replace--word " [word]" "")
              (if projectile-replace--filtered "  filtered" "")
              (projectile-replace--scanning-note nmatches)))
     'face 'projectile-replace-header)))

(defun projectile-replace--scanning-note (nmatches)
  "Return a progress note for a results buffer still scanning, else \"\".
NMATCHES is the count found so far.  Shown in the status header while an
async scan streams matches in."
  (if projectile-replace--scanning
      (format "  Searching... %d match%s so far"
              nmatches (if (= nmatches 1) "" "es"))
    ""))

(defun projectile-replace--render ()
  "Redraw the current results buffer from its buffer-local state."
  (let ((replacement projectile-replace--replacement)
        (literal projectile-replace--literal))
    (projectile-replace--render-results
     (projectile-replace--header-string)
     (concat "\\<projectile-replace-mode-map>"
             "\\[projectile-replace--toggle] toggle  "
             "\\[projectile-replace--toggle-file] toggle file  "
             "\\[projectile-replace--set-replacement] set replacement  "
             "\\[projectile-replace--apply] apply  "
             "\\[projectile-replace--export] export  "
             "\\[projectile-replace--refresh] re-search  "
             "\\[projectile-replace--visit] visit  "
             "\\[projectile-replace--quit] quit\n")
     (lambda (m) (projectile-replace--render-line m replacement literal)))))

(defun projectile-replace--render-results (header keys render-line)
  "Redraw the current results buffer: HEADER, a key summary, the matches.
KEYS is the first line of the key summary, the commands particular to
the mode, in `substitute-command-keys' syntax; the second line, the
commands that reshape the search, is the same in every results buffer.
RENDER-LINE is called with a match and returns its propertized line.
The matches are grouped under a header per file."
  (let ((inhibit-read-only t)
        (root projectile-replace--root)
        (matches projectile-replace--matches)
        (counts (make-hash-table :test 'equal))
        (prev-file nil))
    (dolist (m matches)
      (cl-incf (gethash (projectile-replace--match-file m) counts 0)))
    (erase-buffer)
    (insert header)
    (insert (substitute-command-keys
             (concat keys
                     "\\[projectile-replace--toggle-case] case  "
                     "\\[projectile-replace--toggle-regexp] regexp/literal  "
                     "\\[projectile-replace--toggle-word] word  "
                     "\\[projectile-replace--keep-matches]/\\[projectile-replace--flush-matches] keep/flush line  "
                     "\\[projectile-replace--keep-files]/\\[projectile-replace--flush-files] keep/flush file\n\n")))
    (projectile-replace--insert-scan-error)
    (if (null matches)
        (insert "No matches.\n")
      (dolist (m matches)
        (let ((file (projectile-replace--match-file m)))
          (unless (equal prev-file file)
            (when prev-file (insert "\n"))
            (setq prev-file file)
            (insert (projectile-replace--file-header
                     file root (gethash file counts))))
          (insert (funcall render-line m)))))
    (when projectile-replace--truncated
      (insert (format "\n(showing the first %d matches)\n"
                      projectile-search-max-matches)))
    (goto-char (point-min))))

(defun projectile-replace--insert-scan-error ()
  "Insert the scan's error output, if any, at point.
A scan that produced matches all the same did not fail outright, and is
not announced as if it had."
  (when projectile-replace--scan-error
    (insert (propertize (concat (if projectile-replace--matches
                                    "The search reported errors:\n"
                                  "The search failed:\n")
                                projectile-replace--scan-error "\n\n")
                        'face 'error))))

(defun projectile-replace--render-preserve ()
  "Redraw the results buffer, keeping point on the same line.

Restoring by line rather than by position is what makes this safe while a
scan is streaming: matches are appended and a file header keeps its line
count when its tally grows, so the lines already on screen do not move."
  (let ((line (line-number-at-pos)))
    (funcall projectile-replace--render-function)
    (goto-char (point-min))
    (forward-line (1- line))))

;;; Results buffer commands

(defun projectile-replace--match-at-point ()
  "Return the match struct on the current line, or nil."
  (get-text-property (line-beginning-position) 'projectile-replace-match))

(defun projectile-replace--goto-next-match ()
  "Move point to the next match line."
  (interactive)
  (let ((start (point)))
    (forward-line 1)
    (while (and (not (eobp)) (not (projectile-replace--match-at-point)))
      (forward-line 1))
    (if (projectile-replace--match-at-point)
        (beginning-of-line)
      (goto-char start)
      (message "No more matches"))))

(defun projectile-replace--goto-prev-match ()
  "Move point to the previous match line."
  (interactive)
  (let ((start (point)))
    (forward-line -1)
    (while (and (not (bobp)) (not (projectile-replace--match-at-point)))
      (forward-line -1))
    (if (projectile-replace--match-at-point)
        (beginning-of-line)
      (goto-char start)
      (message "No previous matches"))))

(defun projectile-replace--goto-next-file ()
  "Move point to the next file header."
  (interactive)
  (let ((start (point)))
    (forward-line 1)
    (while (and (not (eobp))
                (not (get-text-property (line-beginning-position)
                                        'projectile-replace-file)))
      (forward-line 1))
    (if (get-text-property (line-beginning-position) 'projectile-replace-file)
        (beginning-of-line)
      (goto-char start)
      (message "No more files"))))

(defun projectile-replace--goto-prev-file ()
  "Move point to the previous file header."
  (interactive)
  (let ((start (point)))
    (forward-line -1)
    (while (and (not (bobp))
                (not (get-text-property (line-beginning-position)
                                        'projectile-replace-file)))
      (forward-line -1))
    (if (get-text-property (line-beginning-position) 'projectile-replace-file)
        (beginning-of-line)
      (goto-char start)
      (message "No previous files"))))

(defun projectile-replace--visit ()
  "Visit the match on the current line in another window."
  (interactive)
  (let ((m (projectile-replace--match-at-point)))
    (unless m (user-error "No match on this line"))
    (let* ((scanned (projectile-replace--match-buffer m))
           ;; the buffer the scan read may well have been killed since
           (buf (if (buffer-live-p scanned)
                    scanned
                  (find-file-noselect (projectile-replace--match-file m))))
           (line (projectile-replace--match-line m))
           (col (projectile-replace--match-column m)))
      (switch-to-buffer-other-window buf)
      ;; LINE counts from the top of the file, so find it there, and only
      ;; give up the buffer's narrowing when the match lies outside it.
      (let ((pos (save-excursion
                   (save-restriction
                     (widen)
                     (goto-char (point-min))
                     (forward-line (1- line))
                     (forward-char (min col (- (line-end-position) (point))))
                     (point)))))
        (unless (<= (point-min) pos (point-max))
          (widen))
        (goto-char pos)))))

(defun projectile-replace--toggle ()
  "Toggle whether the match on the current line will be applied."
  (interactive)
  (let ((m (projectile-replace--match-at-point)))
    (unless m (user-error "No match on this line"))
    (setf (projectile-replace--match-enabled m)
          (not (projectile-replace--match-enabled m)))
    (projectile-replace--render-preserve)))

(defun projectile-replace--toggle-file ()
  "Toggle all matches in the file of the match on the current line.
If any of the file's matches are enabled they are all disabled;
otherwise they are all enabled."
  (interactive)
  (let ((m (projectile-replace--match-at-point)))
    (unless m (user-error "No match on this line"))
    (let* ((file (projectile-replace--match-file m))
           (fmatches (cl-remove-if-not
                      (lambda (x) (equal (projectile-replace--match-file x) file))
                      projectile-replace--matches))
           (target (not (cl-every #'projectile-replace--match-enabled fmatches))))
      (dolist (x fmatches)
        (setf (projectile-replace--match-enabled x) target)))
    (projectile-replace--render-preserve)))

(defun projectile-replace--set-replacement ()
  "Re-read the replacement string and re-render the previews."
  (interactive)
  (setq projectile-replace--replacement
        (projectile--read-replacement
         projectile-replace--term
         (format "Replace %s with: " projectile-replace--term)
         projectile-replace--replacement))
  (projectile-replace--render-preserve))

(defun projectile-replace--regather ()
  "Re-run the search from scratch into the buffer-local match list.
Cancels any in-flight scan first, then re-scans (asynchronously when
`projectile-replace--async-p' holds, else synchronously) with
`case-fold-search' honoring `projectile-replace--case-fold', clearing any
active filter because the list is rebuilt from every match in the
project.  Because the match list is rebuilt, every match comes back
enabled: re-scanning (via `g', the case toggle, or the regexp toggle)
resets any per-match include or exclude toggles you had set.  Use the
filter commands instead to prune the list while preserving the survivors'
state.  The re-render happens from the (streaming) scan, so callers need
not render again."
  (let* ((term projectile-replace--term)
         (literal projectile-replace--literal)
         (case-fold projectile-replace--case-fold)
         (projects projectile-replace--projects)
         (candidates (lambda ()
                       (projectile-replace--candidates
                        term literal case-fold projects))))
    (setq projectile-replace--filtered nil)
    (projectile-replace--start (current-buffer) candidates
                               projectile-replace--search nil)))

(defun projectile-replace--refresh ()
  "Re-run the search and redraw the results buffer.
This gathers from scratch, so any filtering is undone and matches
removed by a filter command reappear."
  (interactive)
  (projectile-replace--regather))

(defun projectile-replace--toggle-case ()
  "Toggle case sensitivity of the search, re-scan, and re-render."
  (interactive)
  (setq projectile-replace--case-fold (not projectile-replace--case-fold))
  (projectile-replace--regather)
  (message "%s"
           (projectile-prepend-project-name
            (if projectile-replace--case-fold
                "search now ignores case" "search now case-sensitive"))))

(defun projectile-replace--valid-regexp-p (regexp)
  "Return non-nil when REGEXP is a valid Emacs regexp."
  (condition-case nil
      (progn (string-match-p regexp "") t)
    (error nil)))

(defun projectile-replace--toggle-regexp ()
  "Toggle between literal and regexp search, re-scan, and re-render.
Switching to regexp mode with a term that is not a valid regexp is
refused with a message so the buffer stays usable rather than erroring."
  (interactive)
  (let ((new-literal (not projectile-replace--literal)))
    (if (and (not new-literal)
             (not (projectile-replace--valid-regexp-p projectile-replace--term)))
        (message "%s"
                 (projectile-prepend-project-name
                  (format "%S is not a valid regexp; staying literal"
                          projectile-replace--term)))
      (setq projectile-replace--literal new-literal
            projectile-replace--search (if new-literal
                                           (regexp-quote projectile-replace--term)
                                         projectile-replace--term)
            ;; the ripgrep equivalent (if any) described the old search
            projectile-replace--rg-pattern nil)
      (projectile-replace--regather)
      (message "%s"
               (projectile-prepend-project-name
                (if new-literal "literal search" "regexp search"))))))

(defun projectile-replace--toggle-word ()
  "Toggle whole-word matching of the search, re-scan, and re-render."
  (interactive)
  (setq projectile-replace--word (not projectile-replace--word))
  (projectile-replace--regather)
  (message "%s"
           (projectile-prepend-project-name
            (if projectile-replace--word
                "search now matches whole words only"
              "search now matches anywhere"))))

(defun projectile-replace--filter-by (predicate)
  "Keep only matches satisfying PREDICATE, mark the list filtered, re-render.
The removed matches are recoverable by re-searching (\\<projectile-replace-mode-map>\\[projectile-replace--refresh]), which
gathers from scratch.  Refused while a scan is still streaming in, since a
later chunk would append past the filter and leave an incoherent list."
  (projectile-replace--ensure-not-scanning)
  (setq projectile-replace--matches
        (cl-remove-if-not predicate projectile-replace--matches)
        projectile-replace--filtered t)
  (funcall projectile-replace--render-function))

(defun projectile-replace--line-matches-p (m regexp)
  "Return non-nil when match M's context line matches REGEXP.
Honors the buffer's case setting."
  (let ((case-fold-search projectile-replace--case-fold))
    (string-match-p regexp (projectile-replace--match-context m))))

(defun projectile-replace--file-matches-p (m regexp)
  "Return non-nil when match M's project-relative file matches REGEXP.
Honors the buffer's case setting."
  (let ((case-fold-search projectile-replace--case-fold))
    (string-match-p regexp
                    (file-relative-name (projectile-replace--match-file m)
                                        projectile-replace--root))))

(defun projectile-replace--keep-matches (regexp)
  "Keep only matches whose context line matches REGEXP."
  (interactive (list (read-regexp "Keep matches whose line matches regexp")))
  (projectile-replace--filter-by
   (lambda (m) (projectile-replace--line-matches-p m regexp))))

(defun projectile-replace--flush-matches (regexp)
  "Remove matches whose context line matches REGEXP."
  (interactive (list (read-regexp "Flush matches whose line matches regexp")))
  (projectile-replace--filter-by
   (lambda (m) (not (projectile-replace--line-matches-p m regexp)))))

(defun projectile-replace--file-filter-suggestions ()
  "Return regexps worth offering when filtering the results by file.
The ones made from the file of the match at point come first - its
directory, its extension and the file itself - followed by the top-level
directories with matches in them, the one with the most matches first."
  (let* ((root projectile-replace--root)
         (names (make-hash-table :test 'equal))
         (relative (lambda (m)
                     (let ((file (projectile-replace--match-file m)))
                       (or (gethash file names)
                           (puthash file (file-relative-name file root)
                                    names)))))
         (counts (make-hash-table :test 'equal))
         (here (when-let* ((m (projectile-replace--match-at-point)))
                 (funcall relative m)))
         directories)
    (dolist (m projectile-replace--matches)
      (let ((name (funcall relative m)))
        (when (string-match "\\`[^/]+/" name)
          (let ((top (match-string 0 name)))
            (puthash top (1+ (gethash top counts 0)) counts)))))
    (maphash (lambda (directory count) (push (cons directory count) directories))
             counts)
    (delete-dups
     (append
      (when here
        (delq nil
              (list (when-let* ((directory (file-name-directory here)))
                      (concat "^" (regexp-quote directory)))
                    (when-let* ((extension (file-name-extension here)))
                      (concat (regexp-quote (concat "." extension)) "$"))
                    (concat "^" (regexp-quote here) "$"))))
      (mapcar (lambda (entry) (concat "^" (regexp-quote (car entry))))
              (sort directories
                    (lambda (a b)
                      (if (= (cdr a) (cdr b))
                          (string< (car a) (car b))
                        (> (cdr a) (cdr b))))))))))

(defun projectile-replace--keep-files (regexp)
  "Keep only matches whose project-relative file matches REGEXP."
  (interactive (list (read-regexp "Keep matches whose file matches regexp"
                                  (projectile-replace--file-filter-suggestions))))
  (projectile-replace--filter-by
   (lambda (m) (projectile-replace--file-matches-p m regexp))))

(defun projectile-replace--flush-files (regexp)
  "Remove matches whose project-relative file matches REGEXP."
  (interactive (list (read-regexp "Flush matches whose file matches regexp"
                                  (projectile-replace--file-filter-suggestions))))
  (projectile-replace--filter-by
   (lambda (m) (not (projectile-replace--file-matches-p m regexp)))))

;;; Applying the enabled matches

(defun projectile-replace--do-one (m replacement literal)
  "Replace match M in the current buffer with the expansion of REPLACEMENT.
LITERAL selects verbatim vs. capture-group expansion.  M's stored
`match-data' must still be valid for the current buffer."
  (set-match-data (projectile-replace--match-match-data m))
  (replace-match (projectile-replace--expand
                  replacement (projectile-replace--match-groups m) literal)
                 t t))

(defun projectile-replace--positions-valid-p (matches)
  "Return non-nil when every match in MATCHES still spans its recorded text.
Checked against the current buffer.  This is the authoritative guard
against stale positions: if the file changed on disk, or the live buffer
was edited, since the scan, the recorded spans no longer hold the matched
text and applying them would corrupt unrelated bytes.

The positions count from the start of the file, so they are checked
against the whole buffer, not against whatever it is narrowed to."
  (save-restriction
    (widen)
    (cl-every (lambda (m)
                (let ((beg (projectile-replace--match-beg m))
                      (end (projectile-replace--match-end m)))
                  (and (integerp beg) (integerp end)
                       (<= (point-min) beg end (point-max))
                       (string= (buffer-substring-no-properties beg end)
                                (projectile-replace--match-string m)))))
              matches)))

(defun projectile-replace--skip (name reason)
  "Warn that NAME is skipped for REASON and return the symbol `skipped'."
  (message "%s"
           (projectile-prepend-project-name
            (format "skipping %s (%s)" name reason)))
  'skipped)

(cl-defstruct (projectile-replace--undo-edit
               (:constructor projectile-replace--undo-edit-create)
               (:copier nil))
  "One replacement that was actually written, recorded so it can be reverted."
  beg   ; position of the written text, with every earlier edit in the file in
  old   ; the text that was there before
  new)  ; the text the replace wrote

(cl-defstruct (projectile-replace--undo-record
               (:constructor projectile-replace--undo-record-create)
               (:copier nil))
  "Everything needed to revert one applied project-wide replace."
  root         ; project root the replace ran in
  term         ; the search term it ran with
  replacement  ; the replacement it wrote
  files)       ; alist of (FILE . list of `projectile-replace--undo-edit')

(defvar projectile-replace--last-apply nil
  "Record of the most recent applied replace, or nil when there is none.
Holds a `projectile-replace--undo-record' describing exactly what
`projectile-replace--apply' wrote - files it skipped contribute nothing -
which is what `projectile-replace-undo' reverts.

Deliberately one global record rather than a per-project stack: this is
insurance against the last replace going wrong, not a history.  Every
apply that writes something supersedes it, a fully successful undo clears
it, and it lives only for the current Emacs session.")

(defun projectile-replace--undo-edits (matches replacement literal)
  "Return the undo edits produced by applying MATCHES with REPLACEMENT.
MATCHES all belong to one file or buffer.  Each edit records where its
written text ends up once every edit before it in the same file has been
made, so reverting them from the bottom up needs no rescan.  LITERAL
selects verbatim vs. capture-group expansion, so the recorded text is
exactly what `projectile-replace--do-one' writes."
  (let ((ascending (sort (copy-sequence matches)
                         (lambda (a b)
                           (< (projectile-replace--match-beg a)
                              (projectile-replace--match-beg b)))))
        (offset 0)
        (edits nil))
    (dolist (m ascending)
      (let ((old (projectile-replace--match-string m))
            (new (projectile-replace--expand
                  replacement (projectile-replace--match-groups m) literal)))
        (push (projectile-replace--undo-edit-create
               :beg (+ (projectile-replace--match-beg m) offset)
               :old old
               :new new)
              edits)
        (setq offset (+ offset (- (length new) (length old))))))
    (nreverse edits)))

(defun projectile-replace--apply-file (file matches replacement literal)
  "Apply MATCHES in FILE and return its undo edits, or the symbol `skipped'.
Edits run from the highest buffer position downwards so earlier edits
don't shift later matches.  The live buffer visiting FILE (if any) is
re-resolved now rather than trusted from scan time, so a file opened
since the scan is edited in its buffer instead of being clobbered on
disk, and a scan-time buffer that has since been killed is handled.  In
either case the recorded positions are verified to still span the matched
text; if not (the file or buffer changed since the scan) the file is
skipped rather than corrupted.  A clean buffer is saved; a buffer with
unsaved changes is edited but left for the user to save.  The returned
edits describe what was really written, and feed `projectile-replace-undo'."
  (let* ((descending (sort (copy-sequence matches)
                           (lambda (a b)
                             (> (projectile-replace--match-beg a)
                                (projectile-replace--match-beg b)))))
         (buffer (get-file-buffer file)))
    (if (buffer-live-p buffer)
        (with-current-buffer buffer
          (if (not (projectile-replace--positions-valid-p descending))
              (projectile-replace--skip (buffer-name buffer) "changed since scan")
            (let ((was-modified (buffer-modified-p)))
              (save-excursion
                (save-restriction
                  (widen)
                  (atomic-change-group
                    (dolist (m descending)
                      (projectile-replace--do-one m replacement literal)))))
              ;; don't silently save a buffer that already had unsaved edits
              (unless was-modified
                (let ((require-final-newline nil))
                  (save-buffer)))
              (projectile-replace--undo-edits matches replacement literal))))
      (with-temp-buffer
        (insert-file-contents file)
        (let ((coding last-coding-system-used))
          (if (not (projectile-replace--positions-valid-p descending))
              (projectile-replace--skip (file-name-nondirectory file)
                                        "changed on disk since scan")
            (dolist (m descending)
              (projectile-replace--do-one m replacement literal))
            (let ((coding-system-for-write coding))
              (write-region (point-min) (point-max) file nil 'no-message))
            (projectile-replace--undo-edits matches replacement literal)))))))

(defun projectile-replace--apply ()
  "Apply every enabled match, grouped by file, then re-run the search.
What actually got written is recorded in `projectile-replace--last-apply'
so `projectile-replace-undo' can revert it."
  (interactive)
  (projectile-replace--ensure-not-scanning)
  (let ((enabled (cl-remove-if-not #'projectile-replace--match-enabled
                                   projectile-replace--matches))
        (replacement projectile-replace--replacement)
        (literal projectile-replace--literal)
        (root projectile-replace--root)
        (term projectile-replace--term)
        (groups (make-hash-table :test 'equal))
        (order nil)
        (applied nil)
        (nfiles 0)
        (nrepl 0)
        (skipped 0))
    (when (null enabled)
      (user-error "No matches are enabled"))
    ;; group the enabled matches by file, preserving first-seen order
    (dolist (m enabled)
      (let ((file (projectile-replace--match-file m)))
        (unless (gethash file groups)
          (push file order))
        (push m (gethash file groups))))
    (dolist (file (nreverse order))
      ;; isolate each file: a read-only file or a write error must not abort
      ;; the batch (leaving earlier files edited and no summary shown)
      (let ((result (condition-case err
                        (projectile-replace--apply-file
                         file (gethash file groups) replacement literal)
                      (error
                       (projectile-replace--skip
                        (file-name-nondirectory file)
                        (error-message-string err))))))
        (if (eq result 'skipped)
            (cl-incf skipped)
          (push (cons file result) applied)
          (cl-incf nfiles)
          (cl-incf nrepl (length result)))))
    ;; an apply that wrote nothing leaves the previous record alone - there's
    ;; nothing new to undo, and dropping it would lose a still-valid undo
    (when applied
      (setq projectile-replace--last-apply
            (projectile-replace--undo-record-create
             :root root :term term :replacement replacement
             :files (nreverse applied))))
    (message "%s"
             (projectile-prepend-project-name
              (format "Replaced %d occurrence%s in %d file%s%s"
                      nrepl (if (= nrepl 1) "" "s")
                      nfiles (if (= nfiles 1) "" "s")
                      (if (> skipped 0)
                          (format " (skipped %d file%s)"
                                  skipped (if (= skipped 1) "" "s"))
                        ""))))
    (projectile-replace--refresh)))

;;; Undoing the last applied replace

(defun projectile-replace--undo-valid-p (edits)
  "Return non-nil when EDITS still span exactly the text the replace wrote.
Checked against the current buffer.  This is the guard that keeps an undo
from corrupting a file that moved on since the replace: unless every
recorded span still holds the written text, verbatim, the file is left
alone.  As with `projectile-replace--positions-valid-p', the whole
buffer is what the spans are checked against."
  (save-restriction
    (widen)
    (cl-every (lambda (e)
                (let* ((beg (projectile-replace--undo-edit-beg e))
                       (new (projectile-replace--undo-edit-new e))
                       (end (+ beg (length new))))
                  (and (<= (point-min) beg end (point-max))
                       (string= (buffer-substring-no-properties beg end) new))))
              edits)))

(defun projectile-replace--undo-one (e)
  "Put back the text edit E replaced, in the current buffer."
  (let ((beg (projectile-replace--undo-edit-beg e)))
    (goto-char beg)
    (delete-region beg (+ beg (length (projectile-replace--undo-edit-new e))))
    (insert (projectile-replace--undo-edit-old e))))

(defun projectile-replace--undo-file (file edits)
  "Revert EDITS in FILE and return the count, or the symbol `skipped'.
Mirrors `projectile-replace--apply-file' in every respect: edits are
reverted from the highest position downwards, the live buffer visiting
FILE is re-resolved now (so an undo never writes a file behind the back
of a buffer visiting it), a clean buffer is saved and a modified one is
left for the user, and closed files are rewritten with their own coding
system.  A file is reverted only if all of its edits still verify, so it
comes back whole or not at all."
  (let ((descending (sort (copy-sequence edits)
                          (lambda (a b)
                            (> (projectile-replace--undo-edit-beg a)
                               (projectile-replace--undo-edit-beg b)))))
        (buffer (get-file-buffer file)))
    (if (buffer-live-p buffer)
        (with-current-buffer buffer
          (if (not (projectile-replace--undo-valid-p descending))
              (projectile-replace--skip (buffer-name buffer)
                                        "changed since the replace")
            (let ((was-modified (buffer-modified-p)))
              (save-excursion
                (save-restriction
                  (widen)
                  (atomic-change-group
                    (mapc #'projectile-replace--undo-one descending))))
              ;; same rule as applying: a buffer that had unsaved changes of
              ;; its own is edited but not saved on the user's behalf
              (unless was-modified
                (let ((require-final-newline nil))
                  (save-buffer)))
              (length edits))))
      (with-temp-buffer
        (insert-file-contents file)
        (let ((coding last-coding-system-used))
          (if (not (projectile-replace--undo-valid-p descending))
              (projectile-replace--skip (file-name-nondirectory file)
                                        "changed on disk since the replace")
            (mapc #'projectile-replace--undo-one descending)
            (let ((coding-system-for-write coding))
              (write-region (point-min) (point-max) file nil 'no-message))
            (length edits)))))))

;;;###autoload
(defun projectile-replace-undo ()
  "Revert the last project-wide replace applied from the replace reviewer.

Only replaces applied with \\<projectile-replace-mode-map>\\[projectile-replace--apply] in a
`*projectile-replace*' buffer are recorded, and only the most recent one:
this is a safety net for the single most destructive thing Projectile
does, not an edit history.  The record lives in memory, so it is gone
after restarting Emacs.

Each file is reverted only when the text the replace wrote is still
exactly there; a file edited, reverted, deleted or rewritten by a branch
switch in the meantime is reported and left alone rather than corrupted.
Files that were reverted are dropped from the record, so undoing twice
can never apply anything twice, while files that were skipped stay
undoable once you have sorted them out."
  (interactive)
  (let ((record projectile-replace--last-apply))
    (unless record
      (user-error "No applied project-wide replace to undo"))
    (let ((nedits 0)
          (nfiles 0)
          (remaining nil))
      (dolist (entry (projectile-replace--undo-record-files record))
        (let* ((file (car entry))
               (result (condition-case err
                           (projectile-replace--undo-file file (cdr entry))
                         (error
                          (projectile-replace--skip
                           (file-name-nondirectory file)
                           (error-message-string err))))))
          (if (eq result 'skipped)
              (push entry remaining)
            (cl-incf nfiles)
            (cl-incf nedits result))))
      (setq remaining (nreverse remaining))
      (setf (projectile-replace--undo-record-files record) remaining)
      (unless remaining
        (setq projectile-replace--last-apply nil))
      (message "%s"
               (format "[%s] Reverted %d replacement%s of %s in %d file%s%s"
                       (projectile-project-name
                        (projectile-replace--undo-record-root record))
                       nedits (if (= nedits 1) "" "s")
                       (projectile-replace--undo-record-term record)
                       nfiles (if (= nfiles 1) "" "s")
                       (if remaining
                           (format " (skipped %d changed file%s)"
                                   (length remaining)
                                   (if (= (length remaining) 1) "" "s"))
                         ""))))))

;;; Exporting to a grep-mode buffer for wgrep / grep-edit-mode

(defvar projectile--grep-export-buffer-name "*projectile-grep*"
  "Name of the `grep-mode' buffer produced by `projectile-replace--export'.
Shared by the replace and search reviewers, hence the neutral name.")

(defun projectile-replace--grep-line (m root)
  "Format match M as a RELPATH:LINE:CONTEXT grep hit relative to ROOT."
  (format "%s:%d:%s"
          (file-relative-name (projectile-replace--match-file m) root)
          (projectile-replace--match-line m)
          (projectile-replace--match-context m)))

(defun projectile-replace--export-guidance ()
  "Message how to make the exported grep buffer editable.
The wording adapts to what's installed: wgrep, Emacs 31's
`grep-edit-mode', or neither.  Returns the message string."
  (let ((msg (projectile-prepend-project-name
              (cond
               ((fboundp 'wgrep-change-to-wgrep-mode)
                "exported to grep buffer; press C-c C-p to edit with wgrep, then C-c C-c to write back")
               ((fboundp 'grep-edit-mode)
                "exported to grep buffer; run M-x grep-edit-mode to edit, then C-c C-c to write back")
               (t
                "exported to a read-only grep buffer for navigation; install wgrep from MELPA to edit and write back")))))
    (message "%s" msg)
    msg))

(defun projectile-replace--export ()
  "Export the enabled matches to a `grep-mode' buffer for editing with wgrep.
Renders the matches Projectile's own apply command would act on (the
enabled matches from the reviewed and filtered list; ones toggled off are
excluded, just as they are by apply) as standard RELPATH:LINE:CONTEXT grep
hits in a `*projectile-grep*' buffer whose `default-directory' is
the project root, so the relative paths resolve.  The buffer is a real
`grep-mode' buffer navigable with `next-error' and RET, so wgrep
(`wgrep-change-to-wgrep-mode', bound to \\`C-c C-p') or Emacs 31's
`grep-edit-mode' can turn it editable and write your edits back to the
files.  This is the bridge for people who prefer the grep/wgrep workflow;
Projectile's own apply command
(\\<projectile-replace-mode-map>\\[projectile-replace--apply]) is the no-dependency path and needs no external package."
  (interactive)
  (projectile-replace--ensure-not-scanning)
  (require 'grep)
  (let ((matches (cl-remove-if-not #'projectile-replace--match-enabled
                                   projectile-replace--matches))
        (root projectile-replace--root)
        ;; label the export by which reviewer it came from (read here, before
        ;; switching to the grep buffer, so `major-mode' is the source buffer's)
        (kind (if (derived-mode-p 'projectile-search-mode) "search" "replace"))
        (buf (get-buffer-create projectile--grep-export-buffer-name)))
    (when (null matches)
      (user-error "No enabled matches to export"))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq default-directory root)
        (insert (format "-*- mode: grep; default-directory: %S -*-\n\n" root))
        ;; No colon before a value here: the search term could be `10:30' and
        ;; would otherwise parse as a phantom `file:line:' grep hit.
        (insert (format "Projectile %s  (%d match%s)\n\n"
                        kind (length matches)
                        (if (= (length matches) 1) "" "es")))
        (dolist (m matches)
          (insert (projectile-replace--grep-line m root) "\n"))
        (insert (format "\nProjectile %s export finished\n" kind)))
      (grep-mode)
      ;; keep the root as default-directory so the relative hits resolve
      (setq default-directory root)
      ;; let wgrep hook up its keys if the user has it; strictly optional
      (when (fboundp 'wgrep-setup) (wgrep-setup))
      (goto-char (point-min)))
    (pop-to-buffer buf)
    (projectile-replace--export-guidance)
    buf))

(defvar projectile-replace--results-map
  (let ((map (make-sparse-keymap)))
    ;; `define-derived-mode' only gives a mode map this parent when it has
    ;; none, and the mode maps have this one
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "RET") #'projectile-replace--visit)
    (define-key map (kbd "n") #'projectile-replace--goto-next-match)
    (define-key map (kbd "p") #'projectile-replace--goto-prev-match)
    (define-key map (kbd "M-n") #'projectile-replace--goto-next-file)
    (define-key map (kbd "M-p") #'projectile-replace--goto-prev-file)
    (define-key map (kbd "c") #'projectile-replace--toggle-case)
    (define-key map (kbd "x") #'projectile-replace--toggle-regexp)
    (define-key map (kbd "w") #'projectile-replace--toggle-word)
    (define-key map (kbd "k") #'projectile-replace--keep-matches)
    (define-key map (kbd "d") #'projectile-replace--flush-matches)
    (define-key map (kbd "K") #'projectile-replace--keep-files)
    (define-key map (kbd "D") #'projectile-replace--flush-files)
    (define-key map (kbd "e") #'projectile-replace--export)
    (define-key map (kbd "g") #'projectile-replace--refresh)
    (define-key map (kbd "q") #'projectile-replace--quit)
    map)
  "The keys every results buffer has: moving around and reshaping the search.
The parent of `projectile-replace-mode-map' and
`projectile-search-mode-map', which add what is particular to each.")

(defvar projectile-replace-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map projectile-replace--results-map)
    (define-key map (kbd "t") #'projectile-replace--toggle)
    (define-key map (kbd "SPC") #'projectile-replace--toggle)
    (define-key map (kbd "f") #'projectile-replace--toggle-file)
    (define-key map (kbd "r") #'projectile-replace--set-replacement)
    (define-key map (kbd "!") #'projectile-replace--apply)
    (define-key map (kbd "C-c C-c") #'projectile-replace--apply)
    map)
  "Keymap for `projectile-replace-mode'.")

(define-derived-mode projectile-replace-mode special-mode "Projectile-Replace"
  "Major mode for reviewing and applying a project-wide replacement.

Each match starts enabled and can be toggled on or off; only the
enabled matches are applied.  Besides toggling and applying, the search
itself can be reshaped without leaving the buffer: toggle case
sensitivity (\\<projectile-replace-mode-map>\\[projectile-replace--toggle-case]),
literal/regexp matching (\\[projectile-replace--toggle-regexp]) or whole-word
matching (\\[projectile-replace--toggle-word]) to re-scan, and
narrow the shown matches by keeping or flushing them against a regexp
matched on the context line (\\[projectile-replace--keep-matches] / \\[projectile-replace--flush-matches]) or the file name
(\\[projectile-replace--keep-files] / \\[projectile-replace--flush-files]).  Re-searching (\\[projectile-replace--refresh]) rebuilds the list from scratch,
undoing any filtering.

Applying with \\[projectile-replace--apply] needs no external package.  If you prefer the
grep/wgrep workflow, \\[projectile-replace--export] exports the shown matches to a `grep-mode'
buffer that wgrep or Emacs 31's `grep-edit-mode' can turn editable and
write back to the files.

\\{projectile-replace-mode-map}"
  (setq-local truncate-lines t)
  ;; killing the buffer mid-scan must not leave a dangling chunk timer
  (add-hook 'kill-buffer-hook #'projectile-replace--cancel-scan nil t)
  (buffer-disable-undo))

(defun projectile-replace--seed (buf mode root term regexp replacement
                                     literal case-fold &optional word
                                     rg-pattern projects)
  "Put BUF in MODE and seed its results-buffer state, with no matches yet.
ROOT, TERM, REGEXP, REPLACEMENT, LITERAL, CASE-FOLD, WORD and RG-PATTERN
seed the search parameters; the match list starts empty, ready for a
\(sync or async) scan to fill it.  PROJECTS is the list of project roots
searched, defaulting to just ROOT."
  (with-current-buffer buf
    (funcall mode)
    (setq projectile-replace--projects (or projects (list root))
          projectile-replace--root root
          projectile-replace--term term
          projectile-replace--search regexp
          projectile-replace--replacement replacement
          projectile-replace--literal literal
          projectile-replace--case-fold case-fold
          projectile-replace--word word
          projectile-replace--rg-pattern rg-pattern
          projectile-replace--matches nil
          projectile-replace--truncated nil
          projectile-replace--filtered nil
          projectile-replace--scanning nil
          projectile-replace--scan-timer nil
          projectile-replace--scan-process nil)))

;;; Ripgrep fast-path for the read-only literal search reviewer
;;
;; An optional accelerator for `projectile-search-review': when the search is
;; literal, `rg' is installed and `projectile-search-use-ripgrep' is on, the
;; candidate scan runs `rg --json' as a subprocess and parses its NDJSON match
;; stream into the very same `projectile-replace--match' structs the elisp scan
;; produces, streaming them into the results buffer.  Only the fields the
;; search reviewer renders are filled (file, line, character column, matched
;; string, context line); the write-back-only fields (`beg'/`end'/`match-data'/
;; `groups') stay nil because the search->replace bridge re-gathers via elisp.
;; This path is deliberately narrow: the interactive regexp search command
;; keeps the elisp scan (rg's Rust regex is not Emacs regexp) and the whole
;; replace reviewer keeps the elisp scan (its apply needs exact buffer
;; positions).  A command that builds its own pattern and can also spell it in
;; rg's syntax may pass that spelling as `projectile-replace--rg-pattern' and
;; get the fast-path for a non-literal search too - `projectile-todos' does.
;; The elisp scan stays the default and the fallback; rg is purely additive.

(defun projectile-search--rg-executable ()
  "Return the ripgrep executable name if available, else nil."
  (and (executable-find "rg") "rg"))

(defun projectile-search--rg-fastpath-p (literal &optional rg-pattern roots)
  "Return non-nil when the search reviewer should use the ripgrep fast-path.
True for a LITERAL search, or for a non-literal one that supplied
RG-PATTERN (a ripgrep-syntax equivalent of its Emacs regexp), when
`projectile-search-use-ripgrep' is set, `rg' is available, this Emacs can
parse the JSON it reports in, and we are interactive; batch
\(`noninteractive') keeps the deterministic elisp scan.

ROOTS are the directories the search covers, defaulting to
`default-directory'.  A remote one rules the fast-path out: `rg' is
started as a local process, which for a remote directory would search
some local directory instead and report its hits under remote names."
  (and projectile-search-use-ripgrep
       (or literal rg-pattern)
       (not noninteractive)
       (not (seq-some #'file-remote-p (or roots (list default-directory))))
       (json-available-p)
       (projectile-search--rg-executable)
       t))

(defun projectile-search--rg-command (term case-fold word globs &optional pattern)
  "Build the `rg --json' command line searching for literal TERM.
When PATTERN is non-nil it is searched for as a ripgrep-syntax regexp
instead, and TERM is ignored.  CASE-FOLD selects case-insensitive
matching; WORD restricts matches to whole words (`--word-regexp'); GLOBS
is a list of ignore patterns (from `projectile--project-ignore-globs')
passed as `--glob' exclusions so Projectile's ignores narrow ripgrep's
own ignore rules.  They are gitignore patterns, which is what ripgrep's
globs are, so they need no translation - but a root-anchored one only
resolves against the project root when the searched path is relative,
which is why the search path below is `./' and the caller must run the
process with `default-directory' bound to the project root."
  (append
   (list (projectile-search--rg-executable)
         "--json" "--line-number" "--column"
         "--color" "never"
         (if case-fold "--ignore-case" "--case-sensitive"))
   (unless pattern (list "--fixed-strings"))
   (when word (list "--word-regexp"))
   (mapcan (lambda (g) (list "--glob" (concat "!" g))) globs)
   ;; `--' terminates options so a TERM starting with `-' is not misread.
   (list "--" (or pattern term) "./")))

(defun projectile-search--rg-json-get (obj &rest keys)
  "Walk KEYS through nested hash-table OBJ, returning the leaf or nil.
OBJ is a `json-parse-string' object (a hash-table with string keys)."
  (dolist (k keys obj)
    (setq obj (and (hash-table-p obj) (gethash k obj)))))

(defun projectile-search--rg-byte->char-column (line byte)
  "Return the 0-based character column for BYTE offset into LINE.
BYTE is a UTF-8 byte offset into the line text (as ripgrep reports
submatch offsets); LINE is the already-decoded line string.  The prefix
is re-encoded to UTF-8 and its BYTE-long head decoded back, so multibyte
characters before the match count as one column each, not one per byte."
  (if (or (null byte) (<= byte 0))
      0
    (let* ((bytes (encode-coding-string line 'utf-8))
           (n (min byte (length bytes))))
      (length (decode-coding-string (substring bytes 0 n) 'utf-8)))))

(defun projectile-search--rg-parse-line (line root)
  "Parse one ripgrep NDJSON LINE into a list of match structs under ROOT.
Returns nil for non-\"match\" records (begin/end/summary/context) and for
records without decodable path or line text.  A line with several
submatches yields one struct per submatch, in order."
  (condition-case nil
      (let ((obj (json-parse-string line)))
        (when (equal (gethash "type" obj) "match")
          (let* ((data (gethash "data" obj))
                 (path (projectile-search--rg-json-get data "path" "text"))
                 (line-no (projectile-search--rg-json-get data "line_number"))
                 (text (projectile-search--rg-json-get data "lines" "text"))
                 (subs (gethash "submatches" data))
                 (context (and (stringp text)
                               (replace-regexp-in-string "\r?\n\\'" "" text)))
                 (result nil))
            (when (and (stringp path) (integerp line-no) (stringp text) subs)
              (let ((file (expand-file-name path root)))
                (dotimes (i (length subs))
                  (let* ((sub (aref subs i))
                         (start (gethash "start" sub))
                         (mstr (projectile-search--rg-json-get
                                sub "match" "text")))
                    (when (stringp mstr)
                      (push (projectile-replace--match-create
                             :file file :buffer nil :tick nil
                             :line line-no
                             :column (projectile-search--rg-byte->char-column
                                      text start)
                             :beg nil :end nil
                             :string mstr :match-data nil :groups nil
                             :context context :enabled t)
                            result))))))
            (nreverse result))))
    (error nil)))

(defun projectile-search--rg-ingest (buffer lines root)
  "Parse rg NDJSON LINES into BUFFER's match list, render, honor the cap.
Appends up to `projectile-search-max-matches' matches in arrival order;
when the cap is reached the surplus is dropped and the truncated flag is
set.  Returns non-nil when the cap has been reached, so the caller can
finish the scan."
  (with-current-buffer buffer
    (if projectile-replace--truncated
        t
      (let ((new nil))
        (dolist (l lines)
          (unless (string-empty-p l)
            (setq new (nconc new (projectile-search--rg-parse-line l root)))))
        (let ((room (- projectile-search-max-matches
                       (length projectile-replace--matches))))
          (when (> (length new) room)
            (setq new (take (max 0 room) new)
                  projectile-replace--truncated t))
          (when new
            (setq projectile-replace--matches
                  (append projectile-replace--matches new)))
          (projectile-replace--render-progress)
          projectile-replace--truncated)))))

(defun projectile-search--rg-finish (buffer on-done)
  "Settle BUFFER after its ripgrep scan ends and call ON-DONE.
Kills the scan process if still live (dropping its sentinel first),
clears the scanning state, does a final render and calls ON-DONE.  Safe
against a killed BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (process-live-p projectile-replace--scan-process)
        (projectile-search--rg-delete-process projectile-replace--scan-process))
      (setq projectile-replace--scanning nil
            projectile-replace--scan-process nil
            projectile-replace--scan-timer nil)
      (projectile-replace--render-preserve)
      (when on-done (funcall on-done buffer)))))

(defun projectile-search--rg-stderr-process ()
  "Return a pipe process that collects what one `rg' run writes to stderr.
The text accumulates in the process's `text' property.  A pipe of its
own keeps a diagnostic line (an unreadable directory, say) out of the
JSON stream, where it could split a match across filter chunks, and a
pipe per run keeps the output of one project's `rg' from being taken for
another's.  Emacs does not delete it along with the `rg' it serves; see
`projectile-search--rg-delete-process'."
  (make-pipe-process
   :name "projectile-search-rg-stderr"
   :buffer nil
   :noquery t
   :coding 'utf-8-unix
   :sentinel #'ignore
   :filter (lambda (proc output)
             (process-put proc 'text
                          (concat (process-get proc 'text) output)))))

(defun projectile-search--rg-delete-process (proc)
  "Delete the `rg' process PROC and its stderr pipe, running no sentinel."
  (set-process-sentinel proc #'ignore)
  (when-let* ((stderr (process-get proc 'projectile-stderr)))
    (delete-process stderr))
  (delete-process proc))

(defun projectile-search--rg-failure (proc)
  "Return what the finished `rg' PROC wrote to stderr if it failed, else nil.
ripgrep exits with 0 when it matched and 1 when it did not; anything
else, or dying from a signal, is a failure.  It can fail and still have
printed matches (one unreadable directory is enough), so the caller
keeps whatever arrived."
  (let ((stderr (process-get proc 'projectile-stderr)))
    (prog1
        (when (or (eq (process-status proc) 'signal)
                  (> (process-exit-status proc) 1))
          ;; The pipe can still be holding output when the sentinel of the
          ;; main process runs.  Waiting on that one process alone keeps
          ;; timers and other processes from running in the middle of the
          ;; sentinel.
          (while (accept-process-output stderr 0.05 nil 1))
          (let ((output (string-trim (or (process-get stderr 'text) ""))))
            (if (string-empty-p output)
                (format "ripgrep exited abnormally (%s)"
                        (process-exit-status proc))
              output)))
      (delete-process stderr))))

(defun projectile-search--gather-rg (buffer term on-done)
  "Scan for literal TERM into BUFFER via `rg --json', then call ON-DONE.
When BUFFER carries a `projectile-replace--rg-pattern', that
ripgrep-syntax regexp is searched for instead of the literal TERM.
Resets BUFFER's match list and scanning state, then walks
`projectile-replace--projects' one project at a time, streaming parsed
matches into the buffer as ripgrep emits them and re-rendering per output
chunk.

One `rg' per project rather than one `rg' over the group, because the
ignore globs are root-anchored: they only mean what they say when ripgrep
runs inside the project that wrote them.  The runs are sequential, so a
single process is live at a time and cancellation stays as simple as it
was for one project.

`projectile-search-max-matches' is honored across the whole group (the
run stops when the cap is hit) and the scan is cancelable and kill-safe
exactly like the elisp async engine: the live process is registered in
`projectile-replace--scan-process' so `projectile-replace--cancel-scan'
\(re-search, quit, kill-buffer) can kill it, leaving no orphan.  ON-DONE
\(or nil) is called in BUFFER when the last project has been scanned."
  (with-current-buffer buffer
    (setq projectile-replace--matches nil
          projectile-replace--truncated nil
          projectile-replace--filtered nil
          projectile-replace--scanning t
          projectile-replace--scan-timer nil
          projectile-replace--scan-process nil))
  (projectile-search--rg-scan-roots
   buffer term
   (buffer-local-value 'projectile-replace--projects buffer)
   (buffer-local-value 'projectile-replace--scan-generation buffer)
   on-done))

(defun projectile-search--rg-scan-roots (buffer term roots generation on-done)
  "Run `rg' for TERM over the first of ROOTS, chaining to the rest on exit.
Matches accumulate in BUFFER across the whole of ROOTS.  GENERATION is
`projectile-replace--scan-generation' as it stood when the scan began, so
a process outliving a cancelled scan cannot resume the chain.  Calls
`projectile-search--rg-finish' with ON-DONE once ROOTS is exhausted or
the match cap is hit."
  (if (or (null roots) (not (buffer-live-p buffer)))
      (projectile-search--rg-finish buffer on-done)
    (let* (;; a group may be spelled with `~'; ripgrep needs a real working
           ;; directory, and the parsed paths have to carry the absolute
           ;; spelling the results buffer relativises against
           (root (file-name-as-directory (expand-file-name (car roots))))
           (case-fold (buffer-local-value 'projectile-replace--case-fold buffer))
           (word (buffer-local-value 'projectile-replace--word buffer))
           (pattern (buffer-local-value 'projectile-replace--rg-pattern buffer))
           (globs (projectile--project-ignore-globs root))
           (command (projectile-search--rg-command term case-fold word globs
                                                   pattern))
           (pending "")
           (continue
            (lambda ()
              (projectile-search--rg-scan-roots buffer term (cdr roots)
                                                generation on-done))))
      (let* (;; run rg IN the project root so the relative `./' search path and
             ;; the `/'-anchored ignore globs resolve against it
             (default-directory root)
             (stderr (projectile-search--rg-stderr-process))
             (proc
              (make-process
               :name "projectile-search-rg"
               :buffer nil
               :command command
               :connection-type 'pipe
               :noquery t
               :stderr stderr
               :coding 'utf-8-unix
               :filter
               (lambda (_proc output)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (unless projectile-replace--truncated
                       (setq pending (concat pending output))
                       (let ((parts (split-string pending "\n")))
                         ;; the last element is the (possibly empty) partial line
                         (setq pending (car (last parts)))
                         (when (projectile-search--rg-ingest
                                buffer (butlast parts) root)
                           (projectile-search--rg-finish buffer on-done)))))))
               :sentinel
               (lambda (proc _event)
                 (when (memq (process-status proc) '(exit signal))
                   ;; asked for first and unconditionally: it is also what
                   ;; disposes of the stderr pipe
                   (let ((failure (projectile-search--rg-failure proc)))
                     (when (buffer-live-p buffer)
                       (with-current-buffer buffer
                         (when (and (eq proc projectile-replace--scan-process)
                                    (= generation
                                       projectile-replace--scan-generation))
                           ;; in a group the first failure is the one reported
                           (unless projectile-replace--scan-error
                             (setq projectile-replace--scan-error failure))
                           (if (or projectile-replace--truncated
                                   (projectile-search--rg-ingest
                                    buffer (list pending) root))
                               (projectile-search--rg-finish buffer on-done)
                             (funcall continue)))))))))))
        (process-put proc 'projectile-stderr stderr)
        (with-current-buffer buffer
          (setq projectile-replace--scan-process proc))
        proc))))

(defun projectile-replace--word-boundary-regexp (regexp)
  "Fence REGEXP with word boundaries so it only matches whole words.
The pattern is shy-grouped and wrapped in `\\<'/`\\>', mirroring what
ripgrep's `--word-regexp' does, so the elisp scan and the ripgrep
fast-path agree on what counts as a whole-word match."
  (concat "\\<\\(?:" regexp "\\)\\>"))

(defun projectile-replace--effective-regexp (regexp)
  "Return REGEXP as the current results buffer will actually match it.
Fences it with word boundaries when `projectile-replace--word' is set,
otherwise returns REGEXP unchanged."
  (if projectile-replace--word
      (projectile-replace--word-boundary-regexp regexp)
    regexp))

(defun projectile-replace--resolve-candidates (candidates)
  "Return CANDIDATES as a list, calling it first when it is a function.
Only the elisp scanner reads the candidate list; the ripgrep fast-path
asks ripgrep to walk the tree itself and never looks at it.  Callers that
might take either path therefore pass a function, so the walk - which
shells out per project - is paid for only when something is going to scan
its result."
  (if (functionp candidates) (funcall candidates) candidates))

(defun projectile-replace--render-progress ()
  "Redraw the current results buffer, subject to throttling.
Redraws no more often than `projectile-search-render-interval'.  For use
while a scan is streaming; the redraw that settles a finished scan is
unconditional, so a skipped intermediate draw is never the last word."
  (let ((now (float-time)))
    (when (or (null projectile-search-render-interval)
              (>= (- now projectile-replace--last-render)
                  projectile-search-render-interval))
      (setq projectile-replace--last-render now)
      (projectile-replace--render-preserve))))

(defun projectile-replace--start (buffer candidates regexp on-done)
  "Fill BUFFER's match list by scanning CANDIDATES for REGEXP.
Cancels any in-flight scan in BUFFER first, then scans with the async
chunked driver when `projectile-replace--async-p' holds and otherwise
synchronously (always in batch), so the final match list is identical
either way - only delivery differs.  BUFFER is re-rendered when done and
ON-DONE (or nil) is called in it.

As an optional accelerator, a read-only search-reviewer BUFFER doing a
literal search (or one carrying a `projectile-replace--rg-pattern') takes
the ripgrep fast-path (`projectile-search--gather-rg') when
`projectile-search--rg-fastpath-p' holds; the replace reviewer and the
plain regexp search always take the elisp path below.  A search spanning
several projects takes it too - `projectile-search--gather-rg' runs one
`rg' per project in turn."
  (with-current-buffer buffer
    (projectile-replace--cancel-scan)
    (setq projectile-replace--scan-error nil))
  (cond
   ((with-current-buffer buffer
      (and (derived-mode-p 'projectile-search-mode)
           (projectile-search--rg-fastpath-p projectile-replace--literal
                                             projectile-replace--rg-pattern
                                             projectile-replace--projects)))
    (projectile-search--gather-rg
     buffer (buffer-local-value 'projectile-replace--term buffer) on-done))
   ((projectile-replace--async-p)
    (projectile-replace--gather-async
     (projectile-replace--resolve-candidates candidates)
     (with-current-buffer buffer (projectile-replace--effective-regexp regexp))
     buffer on-done))
   (t
    (with-current-buffer buffer
      (let* ((case-fold-search projectile-replace--case-fold)
             (result (projectile-replace--gather
                      (projectile-replace--resolve-candidates candidates)
                      (projectile-replace--effective-regexp regexp))))
        (setq projectile-replace--matches (plist-get result :matches)
              projectile-replace--truncated (plist-get result :truncated)
              projectile-replace--scanning nil
              projectile-replace--scan-timer nil))
      (funcall projectile-replace--render-function)
      (when on-done (funcall on-done buffer))))))

(defun projectile-replace--open-finish (buffer)
  "Announce a failure or truncation once the scan filling BUFFER has finished."
  (with-current-buffer buffer
    (let ((notes
           (delq nil
                 (list
                  (when projectile-replace--scan-error
                    (concat (if projectile-replace--matches
                                "search reported errors: "
                              "search failed: ")
                            (car (split-string projectile-replace--scan-error
                                               "\n"))))
                  (when projectile-replace--truncated
                    (format "showing the first %d matches"
                            projectile-search-max-matches))))))
      (when notes
        (message "%s" (projectile-prepend-project-name
                       (string-join notes "; ")))))))

(defun projectile-replace--open (mode buf-name root term regexp replacement
                                      literal case-fold candidates no-match-msg
                                      &optional word rg-pattern projects)
  "Open BUF-NAME in MODE and scan CANDIDATES for REGEXP into it.
When scanning is asynchronous the buffer is shown immediately and matches
stream in; when synchronous (always in batch) the scan completes first
and, to preserve the pre-async behavior, no buffer is shown when nothing
matched - NO-MATCH-MSG is issued instead.  Returns the results buffer,
or nil on the synchronous no-match path.  ROOT, TERM, REGEXP,
REPLACEMENT, LITERAL, CASE-FOLD, WORD, RG-PATTERN and PROJECTS seed the
buffer state."
  ;; re-running the command must not orphan a scan still filling an earlier
  ;; instance of the buffer (re-seeding resets its buffer-locals)
  (when-let* ((existing (get-buffer buf-name)))
    (with-current-buffer existing (projectile-replace--cancel-scan)))
  (if (or (projectile-replace--async-p)
          ;; the read-only search reviewer's ripgrep fast-path is inherently
          ;; async, so it opens the streaming buffer even when the elisp async
          ;; engine is off (`projectile-search-async' nil); `--start' then
          ;; dispatches it to ripgrep
          (and (eq mode #'projectile-search-mode)
               (projectile-search--rg-fastpath-p literal rg-pattern
                                                 (or projects (list root)))))
      (let ((buf (get-buffer-create buf-name)))
        (projectile-replace--seed buf mode root term regexp replacement
                                  literal case-fold word rg-pattern projects)
        (with-current-buffer buf
          (setq projectile-replace--scanning t)
          (funcall projectile-replace--render-function))
        (pop-to-buffer buf)
        (projectile-replace--start buf candidates regexp
                                   #'projectile-replace--open-finish)
        buf)
    (let* ((case-fold-search case-fold)
           (scan-regexp (if word
                            (projectile-replace--word-boundary-regexp regexp)
                          regexp))
           (result (projectile-replace--gather
                    (projectile-replace--resolve-candidates candidates) scan-regexp))
           (matches (plist-get result :matches))
           (truncated (plist-get result :truncated)))
      (if (null matches)
          (progn (when no-match-msg (message "%s" no-match-msg)) nil)
        (let ((buf (get-buffer-create buf-name)))
          (projectile-replace--seed buf mode root term regexp replacement
                                    literal case-fold word rg-pattern projects)
          (with-current-buffer buf
            (setq projectile-replace--matches matches
                  projectile-replace--truncated truncated)
            (funcall projectile-replace--render-function))
          (when truncated
            (message "%s"
                     (projectile-prepend-project-name
                      (format "showing the first %d matches"
                              projectile-search-max-matches))))
          (pop-to-buffer buf)
          buf)))))

(defun projectile-replace--quit ()
  "Cancel any in-flight scan and quit the results window."
  (interactive)
  (projectile-replace--cancel-scan)
  (quit-window))

(defun projectile-replace--review (literal)
  "Gather matches for a project-wide replacement and pop the results buffer.
LITERAL non-nil runs a literal replace; otherwise the search term is an
Emacs regexp and the replacement may reference capture groups."
  (let* ((root (projectile-acquire-root))
         (term (projectile--read-search-term
                (projectile-prepend-project-name
                 (if literal "Replace: " "Replace regexp: "))
                (list root)
                (projectile-symbol-or-selection-at-point)))
         (replacement (projectile--read-replacement term))
         (regexp (if literal (regexp-quote term) term))
         (case-fold case-fold-search)
         (word projectile-search-whole-word)
         (candidates (projectile-replace--candidates term literal case-fold root)))
    (projectile-replace--open
     #'projectile-replace-mode projectile-replace-buffer-name
     root term regexp replacement literal case-fold candidates
     (projectile-prepend-project-name (format "No matches for %s" term))
     word)))

;;;###autoload
(defun projectile-replace-review ()
  "Review and apply a literal project-wide replacement.

Prompts for a literal search string and a replacement, gathers every
match across the project into a `*projectile-replace*' buffer, and lets
you toggle which matches to apply before committing them.  This is a
non-blocking, previewable alternative to `projectile-replace'."
  (interactive)
  (projectile-replace--review t))

;;;###autoload
(defun projectile-replace-regexp-review ()
  "Review and apply a project-wide regexp replacement.

Like `projectile-replace-review', but the search term is an Emacs
regexp and the replacement may reference capture groups (\\1, \\&).
This is a non-blocking, previewable alternative to
`projectile-replace-regexp'."
  (interactive)
  (projectile-replace--review nil))

;;; Reviewable read-only project-content search
;;
;; A search-only sibling of the reviewable replace UI above.  It reuses the
;; same pure "find matches" machinery (`projectile-replace--candidates',
;; `--gather', `--scan-file', the match struct and its accessors) and the
;; same navigation, filter, case/regexp-toggle, visit and grep-export
;; commands, but renders the matches into a read-only `*projectile-search*'
;; buffer with no before->after preview, no per-match enable/disable toggle,
;; and no apply.  It is a distinct major mode (`projectile-search-mode', a
;; sibling of `projectile-replace-mode', not a shared base) so its keymap can
;; simply omit every write-back key rather than disable it; the shared code
;; lives under the `projectile-replace--' prefix (where it already was) and
;; the two modes share the results-buffer buffer-locals.  A `replace these'
;; bridge hands the current search off to the replace reviewer.

(defvar projectile-search-buffer-name "*projectile-search*"
  "Name of the buffer used by `projectile-search-review'.")

(defun projectile-search--header-string ()
  "Return the propertized status header for the search results buffer.
Shows the term, the match and file counts, the mode flags
\(regexp/literal and case), and a note when the list has been filtered.
Carries no `projectile-replace-match' property, so match navigation
skips it."
  (projectile-replace--status-header
   (format "Search %S" projectile-replace--term)))

(defun projectile-search--render-line (m)
  "Return the propertized results line for match M.
The line is `LINE:COL: CONTEXT' with the matched span highlighted; there
is no replacement preview and no enable/disable indicator.  The whole
line carries the match struct under the `projectile-replace-match' text
property so the shared navigation, visit and filter commands find it."
  (let* ((col (projectile-replace--match-column m))
         (ctx (projectile-replace--match-context m))
         (mstr (projectile-replace--match-string m))
         (before (substring ctx 0 (min col (length ctx))))
         (after (if (<= (+ col (length mstr)) (length ctx))
                    (substring ctx (+ col (length mstr)))
                  ""))
         (highlight (propertize mstr 'face 'projectile-replace-match))
         (locator (propertize (format "%d:%d: "
                                      (projectile-replace--match-line m)
                                      (1+ col))
                              'face 'projectile-replace-line-number))
         (line (concat locator before highlight after "\n")))
    (propertize line 'projectile-replace-match m)))

(defun projectile-search--render ()
  "Redraw the current search results buffer from its buffer-local state."
  (projectile-replace--render-results
   (projectile-search--header-string)
   (concat "\\<projectile-search-mode-map>"
           "\\[projectile-replace--visit] visit  "
           "\\[projectile-replace--refresh] re-search  "
           "\\[projectile-search--to-replace] replace these  "
           "\\[projectile-replace--export] export  "
           "\\[projectile-replace--quit] quit\n")
   #'projectile-search--render-line))

(defun projectile-search--to-replace ()
  "Hand the current search to the reviewable replace UI.
Carries over the same term, literal-ness and case setting and prompts
only for the replacement.  The project is re-scanned from scratch (so
any filtering is undone and every match comes back enabled), mirroring
`projectile-replace-review'."
  (interactive)
  (let* ((root projectile-replace--root)
         (projects projectile-replace--projects)
         (term projectile-replace--term)
         (literal projectile-replace--literal)
         (case-fold projectile-replace--case-fold)
         (word projectile-replace--word)
         (regexp projectile-replace--search)
         (replacement (projectile--read-replacement term))
         (candidates (projectile-replace--candidates term literal case-fold projects)))
    (projectile-replace--open
     #'projectile-replace-mode projectile-replace-buffer-name
     root term regexp replacement literal case-fold candidates
     (projectile-prepend-project-name (format "No matches for %s" term))
     word nil projects)))

(defvar projectile-search-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map projectile-replace--results-map)
    (define-key map (kbd "r") #'projectile-search--to-replace)
    map)
  "Keymap for `projectile-search-mode'.")

(define-derived-mode projectile-search-mode special-mode "Projectile-Search"
  "Major mode for reviewing project-wide search matches, read-only.

A search-only sibling of `projectile-replace-mode': the buffer is a
read-only listing of every match, grouped by file, with no replacement
preview and no way to edit the files from here.  Navigate with
\\<projectile-search-mode-map>\\[projectile-replace--goto-next-match] / \\[projectile-replace--goto-prev-match] (match) and \\[projectile-replace--goto-next-file] / \\[projectile-replace--goto-prev-file] (file), and \\[projectile-replace--visit]
visits the match under point.  The search can be reshaped in place:
\\[projectile-replace--toggle-case] toggles case sensitivity,
\\[projectile-replace--toggle-regexp] toggles literal/regexp matching and
\\[projectile-replace--toggle-word] toggles whole-word matching,
each re-scanning; \\[projectile-replace--keep-matches] / \\[projectile-replace--flush-matches] keep or flush matches by line and
\\[projectile-replace--keep-files] / \\[projectile-replace--flush-files] by file; \\[projectile-replace--refresh] re-runs the search, undoing any filtering.

\\[projectile-search--to-replace] hands the current search off to the reviewable replace UI
\(prompting only for the replacement), and \\[projectile-replace--export] exports the shown
matches to a `grep-mode' buffer for wgrep or Emacs 31's `grep-edit-mode'.

\\{projectile-search-mode-map}"
  (setq-local truncate-lines t)
  (setq-local projectile-replace--render-function #'projectile-search--render)
  ;; killing the buffer mid-scan must not leave a dangling chunk timer
  (add-hook 'kill-buffer-hook #'projectile-replace--cancel-scan nil t)
  (buffer-disable-undo))

(defun projectile-search--review (literal)
  "Gather matches for a project-wide search and pop the read-only results buffer.
LITERAL non-nil searches for a literal string; otherwise the term is an
Emacs regexp.  There is no replacement prompt.

This is `projectile-search-in-projects' over the one project you are in;
the prompt is built here because only the single-project case can name
the tool that will do the scanning."
  (let ((roots (list (projectile-acquire-root))))
    (projectile-search-in-projects
     roots literal
     (format "Search %s%s for"
             (projectile--search-tool-tag
              (if (and literal (projectile-search--rg-fastpath-p t nil roots))
                  "ripgrep" "elisp"))
             (if literal "" " regexp")))))

;;;###autoload
(defun projectile-search-review ()
  "Search the project for a literal string and review the matches read-only.

Prompts for a literal search string (defaulting to the symbol or region
at point), gathers every match across the project into a read-only
`*projectile-search*' buffer grouped by file, and lets you navigate,
filter and reshape the search.  Use \\<projectile-search-mode-map>\\[projectile-search--to-replace] to turn it into a
reviewable replacement.  This is the read-only sibling of
`projectile-replace-review'."
  (interactive)
  (projectile-search--review t))

;;;###autoload
(defun projectile-search-regexp-review ()
  "Search the project for an Emacs regexp and review the matches read-only.

Like `projectile-search-review', but the search term is an Emacs regexp,
so full Emacs regexp syntax (e.g. symbol boundaries like `\\_<foo\\_>')
is honored."
  (interactive)
  (projectile-search--review nil))

;;; Project-wide TODO/FIXME annotations
;;
;; `projectile-todos' is a thin command on top of the read-only search
;; reviewer above: it builds one regexp out of `projectile-todo-keywords' and
;; opens the very same `*projectile-search*' buffer, so grouping by file,
;; navigation, the keep/flush filters, re-search, the grep-mode export and the
;; hand-off to the replace reviewer all come for free.
;;
;; The keyword regexp is fenced the way hl-todo and magit-todos fence theirs:
;; the keyword must start at a word boundary and be followed by a colon,
;; whitespace or the end of the line, so `TODO:' and `FIXME ' are hits while
;; `TODOS' and `MASTODON' are not.  Requiring a comment character in front is
;; deliberately NOT done: neither scan parses the language, and the comment
;; syntax would have to be guessed per file type, so an annotation in a string
;; or in prose is reported too (cheap to filter out with `d' in the buffer).
;;
;; Because a big repo is exactly where a pure-elisp scan hurts, the command
;; also hands the reviewer a ripgrep-syntax spelling of the same pattern
;; (`projectile-replace--rg-pattern'), which lets the otherwise literal-only
;; ripgrep fast-path run for this non-literal search.  The two spellings agree
;; except at underscores (rg's `\b' counts `_' as a word character, Emacs'
;; word boundaries do not), which only shows up for identifiers like
;; `TODO_LIST'.

(defun projectile-todos--rg-quote (keyword)
  "Quote KEYWORD for ripgrep's regex syntax.
Every character that is not alphanumeric or an underscore is escaped, so
a keyword carrying punctuation (`@TODO', `TODO?') stays literal in Rust
regex syntax, where more characters are special than in Emacs'."
  (replace-regexp-in-string "[^[:alnum:]_]" "\\\\\\&" keyword t))

(defun projectile-todos--regexp (keywords)
  "Return the Emacs regexp matching any annotation keyword in KEYWORDS.
The keyword must begin at a word boundary and be followed by a colon, by
whitespace or by the end of the line."
  (concat "\\<" (regexp-opt keywords) "\\>\\(?::\\|[[:blank:]]\\|$\\)"))

(defun projectile-todos--rg-pattern (keywords)
  "Return the ripgrep-syntax equivalent of `projectile-todos--regexp'.
KEYWORDS is the list of annotation keywords to match."
  (concat "\\b(?:"
          (mapconcat #'projectile-todos--rg-quote keywords "|")
          ")\\b(?::|[[:blank:]]|$)"))

(defun projectile-todos--read-keywords ()
  "Read which of `projectile-todo-keywords' to search for.
Several keywords can be given, comma separated, and a keyword that is not
in the list can be typed in for a one-off search."
  (let ((keywords (delete "" (completing-read-multiple
                              (projectile-prepend-project-name
                               "TODO keywords: ")
                              projectile-todo-keywords))))
    (or keywords (user-error "No annotation keywords given"))))

;;;###autoload
(defun projectile-todos (&optional arg)
  "Collect the project's TODO-style annotations and review them read-only.

Searches every project file for the annotation keywords in
`projectile-todo-keywords' (`TODO', `FIXME', `HACK', ... - customize the
list to match your own conventions) and gathers the hits into the same
read-only `*projectile-search*' buffer `projectile-search-review' uses,
grouped by file, so all of its navigation, filtering, re-search, export
and hand-off commands apply.

A keyword only counts when it stands as a whole word followed by a colon,
by whitespace or by the end of the line, so `TODO:' and `FIXME ' are
found while `TODOS' and `MASTODON' are not.  Matching is case-sensitive
\(annotation keywords are uppercase by convention); toggle that with `c'
in the results buffer.  The keyword does not have to sit in a comment.

With a prefix argument ARG, prompt for which keywords to search for
instead of using all of them."
  (interactive "P")
  (projectile-todos-in-projects (list (projectile-acquire-root)) arg))

;;;###autoload
(defun projectile-todos-in-projects (projects &optional arg)
  "Collect the TODO-style annotations of PROJECTS into the search reviewer.
With ARG non-nil, prompt for which keywords to search for.  PROJECTS is a
list of project roots, so one project and a whole group take the same
path; see `projectile-search-in-projects' for what changes when there is
more than one."
  (let* ((projects (projectile--project-group projects "projects"))
         (keywords (or (if arg
                           (projectile-todos--read-keywords)
                         projectile-todo-keywords)
                       (user-error "`projectile-todo-keywords' is empty")))
         (regexp (projectile-todos--regexp keywords))
         (rg-pattern (projectile-todos--rg-pattern keywords))
         ;; the term IS the regexp, so the in-buffer toggles keep working
         (case-fold nil)
         (candidates (lambda ()
                       (projectile-replace--candidates regexp nil case-fold projects))))
    (projectile-replace--open
     #'projectile-search-mode projectile-search-buffer-name
     (or (projectile--common-parent projects) "/")
     regexp regexp nil nil case-fold candidates
     (projectile-prepend-project-name
      (format "No %s annotations found" (string-join keywords "/")))
     ;; The pattern is already word-fenced and ends in a delimiter, so the
     ;; whole-word fence could never match; whole-word mode is not seeded here.
     nil rg-pattern projects)))

;;;###autoload
(defun projectile-search-in-projects (projects &optional literal prompt)
  "Search PROJECTS for a term and review the matches read-only.
LITERAL non-nil searches for a literal string, otherwise the term is an
Emacs regexp.  PROMPT overrides the label the term is read with.

This is `projectile-search-review' widened to a group, and that command
is the single-project case of it: matches from every project land in one
`*projectile-search*' buffer, grouped by file and named relative to the
innermost directory containing the group, so each one is labelled with
the project it came from.  Everything that buffer does - filtering,
re-search, the hand-off to the replace reviewer - then covers the whole
group.

Each member of the group is filtered by its own ignore rules, wherever
you happen to be sitting, and a literal search runs `rg' over each of
them in turn when ripgrep is available."
  (let* ((projects (projectile--project-group projects "projects"))
         (term (projectile--read-search-string-with-default
                (or prompt (format "Search %d project%s%s for"
                                   (length projects)
                                   (if (cdr projects) "s" "")
                                   (if literal "" " regexp")))
                projects))
         (regexp (if literal (regexp-quote term) term))
         (case-fold case-fold-search)
         (candidates (lambda ()
                       (projectile-replace--candidates
                        term literal case-fold projects))))
    (projectile-replace--open
     #'projectile-search-mode projectile-search-buffer-name
     (or (projectile--common-parent projects) "/")
     term regexp nil literal case-fold candidates
     (projectile-prepend-project-name (format "No matches for %s" term))
     projectile-search-whole-word nil projects)))

(provide 'projectile-search)

;;; projectile-search.el ends here
