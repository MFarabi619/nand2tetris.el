;;; nand2tetris.el --- Nand2Tetris HDL editing, checking and grading  -*- lexical-binding: t -*-

;; Copyright © 2015 Diego Berrocal
;; Copyright © 2026 Mumtahin Farabi <mfarabi619@gmail.com>

;; Author: Diego Berrocal <cestdiego@gmail.com>
;; Maintainer: Mumtahin Farabi <mfarabi619@gmail.com>
;; URL: https://github.com/MFarabi619/nand2tetris.el
;; Keywords: languages, tools
;; Version: 2.0.0
;; Package-Requires: ((emacs "30.1"))
;; SPDX-License-Identifier: GPL-2.0-or-later

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License
;; as published by the Free Software Foundation; either version 2
;; of the License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:
;;
;; A major mode for the HDL files of the Nand2Tetris course, checked and
;; graded by the course's own simulator.
;;
;; `nand2tetris-mode' gives HDL files syntax highlighting, indentation,
;; and eldoc and completion driven by the chip table in
;; nand2tetris-chips.el: chip names where a part goes, that part's pins
;; inside its parentheses, and the chip's own pins and wires after `='.
;; Its Flymake backend reports the simulator's compile error as you type.
;;
;; `nand2tetris-grade' tests every chip in a directory against the
;; course's test scripts in a compilation buffer, so `next-error' visits
;; each failure.
;;
;; The simulator is the one in the course's web-ide monorepo, which is not
;; published as a package.  `nand2tetris-install' builds it, from a
;; throwaway clone, into the simulator bundle: a single JavaScript file
;; whose entry point is this package's nand2tetris.mjs.
;;
;;; Code:

(require 'compile)
(require 'rx)
(require 'seq)
(require 'xref)
(require 'nand2tetris-chips)

;;; Customization

(defgroup nand2tetris ()
  "Nand2Tetris HDL editing, checking and grading."
  :prefix "nand2tetris-"
  :group 'languages
  :group 'tools
  :link '(url-link :tag "GitHub" "https://github.com/MFarabi619/nand2tetris.el")
  :link '(emacs-commentary-link :tag "Commentary" "nand2tetris"))

(defcustom nand2tetris-bundle (locate-user-emacs-file "nand2tetris/nand2tetris.js")
  "Path of the simulator bundle that `nand2tetris-install' builds."
  :type 'file)

(defcustom nand2tetris-node-executable "node"
  "Name or path of the Node.js executable that runs the simulator bundle."
  :type 'string)

(defcustom nand2tetris-repository-commit "72ef8b12181ec5f2c5b35baf9425480fb664def1"
  "Commit of the web-ide monorepo that `nand2tetris-install' builds.
A commit and not a tag, because a tag can be moved.  The default is
release 2026.46.1.  After changing it, run `nand2tetris-install' again."
  :type 'string)

(defcustom nand2tetris-indent-offset 4
  "Columns a chip body is indented by, as in the course's HDL stubs."
  :type 'natnum
  :safe #'natnump)

(defconst nand2tetris--repository-url "https://github.com/nand2tetris/web-ide"
  "URL of the web-ide monorepo.")

;;; Chips

(rx-define nand2tetris-name (seq alpha (* alnum)))

(defun nand2tetris--chip (name)
  "Return the fields of built-in chip NAME, or nil."
  (cdr (assoc name nand2tetris-chips)))

(defun nand2tetris-chip-description (name)
  "Return the course's description of built-in chip NAME, or nil."
  (plist-get (nand2tetris--chip name) :description))

(defun nand2tetris-chip-inputs (name)
  "Return the input pins of built-in chip NAME as (PIN . WIDTH) pairs."
  (plist-get (nand2tetris--chip name) :inputs))

(defun nand2tetris-chip-outputs (name)
  "Return the output pins of built-in chip NAME as (PIN . WIDTH) pairs."
  (plist-get (nand2tetris--chip name) :outputs))

(defun nand2tetris-chip-pins (name)
  "Return every pin of built-in chip NAME, inputs first, as (PIN . WIDTH) pairs."
  (append (nand2tetris-chip-inputs name) (nand2tetris-chip-outputs name)))

(defun nand2tetris--pin-list (pins)
  "Format PINS, (PIN . WIDTH) pairs, as an HDL declaration lists them."
  (mapconcat (pcase-lambda (`(,pin . ,width))
               (if (= width 1) pin (format "%s[%d]" pin width)))
             pins ", "))

(defun nand2tetris--pins-signature (name)
  "Return the pins of built-in chip NAME as `inputs → outputs'."
  (string-join (seq-remove #'string-empty-p
                           (list (nand2tetris--pin-list (nand2tetris-chip-inputs name))
                                 (nand2tetris--pin-list (nand2tetris-chip-outputs name))))
               " → "))

(defun nand2tetris-chip-signature (name)
  "Return `NAME: inputs → outputs' for built-in chip NAME, or nil."
  (when (nand2tetris--chip name)
    (format "%s: %s" name (nand2tetris--pins-signature name))))

(defun nand2tetris-chip-stub (name)
  "Return a part line for built-in chip NAME with every pin unwired, or nil.
For example `Mux(a=, b=, sel=, out=);'."
  (when (nand2tetris--chip name)
    (format "%s(%s);" name
            (mapconcat (lambda (pin) (concat (car pin) "=")) (nand2tetris-chip-pins name) ", "))))

(defun nand2tetris--parse-pins (declaration)
  "Return the (PIN . WIDTH) pairs in DECLARATION.
DECLARATION is the text between IN or OUT and the closing `;'."
  (let ((items (split-string (replace-regexp-in-string (rx "//" (* nonl)) "" declaration)
                             "," t (rx (+ (in " \t\n")))))
        pins)
    (dolist (item items)
      (when (string-match (rx bos (group nand2tetris-name) (? "[" (group (+ digit)) "]") eos) item)
        (push (cons (match-string 1 item)
                    (if (match-string 2 item) (string-to-number (match-string 2 item)) 1))
              pins)))
    (nreverse pins)))

;;; Syntax

(defvar nand2tetris-mode-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?= "." table)
    table)
  "Syntax table for `nand2tetris-mode'.")

(defconst nand2tetris--chip-regexp
  (rx bol (* space) "CHIP" (+ space) (group nand2tetris-name))
  "Match the line that declares a chip, capturing its name.")

(defconst nand2tetris--part-regexp
  (rx bol (* space) (group nand2tetris-name) (* space) "(")
  "Match a line that uses a chip part, capturing the chip name.")

(defun nand2tetris--declaration-end ()
  "Return the end of the IN or OUT declaration at point, for font-lock."
  (save-excursion (search-forward ";" nil t)))

(defconst nand2tetris--font-lock-keywords
  `((,(rx symbol-start (or "CHIP" "IN" "OUT" "PARTS" "BUILTIN" "CLOCKED") symbol-end)
     . 'font-lock-keyword-face)
    (,(rx symbol-start (or "true" "false") symbol-end)
     . 'font-lock-constant-face)
    (,(rx symbol-start (or "CHIP" "BUILTIN") (+ space) (group nand2tetris-name))
     1 'font-lock-type-face)
    (,(rx symbol-start (or "IN" "OUT") symbol-end)
     (,(rx symbol-start (group nand2tetris-name))
      (nand2tetris--declaration-end) nil (1 'font-lock-variable-name-face)))
    (,nand2tetris--part-regexp
     1 'font-lock-function-call-face)
    (,(rx (group nand2tetris-name) (? "[" (+ (or digit ".")) "]") (* space) "=")
     1 'font-lock-property-use-face)
    (,(rx "=" (* space) (group nand2tetris-name))
     1 'font-lock-variable-use-face)
    (,(rx "[" (group (+ digit) (? ".." (+ digit))) "]")
     1 'font-lock-number-face))
  "Font-lock keywords for `nand2tetris-mode'.")

;;; Indentation

(defun nand2tetris--continuation-p ()
  "Return non-nil when the current line continues the previous statement."
  (save-excursion
    (beginning-of-line)
    (forward-comment (- (point)))
    (not (or (bobp) (memq (char-before) '(?\; ?{ ?} ?:))))))

(defun nand2tetris--indentation ()
  "Return the column the current line belongs at, or nil inside a comment.

Lines inside parentheses align with the column after the opening one.
Other lines sit at the brace depth times `nand2tetris-indent-offset',
plus one more offset when they continue the previous statement."
  (save-excursion
    (back-to-indentation)
    (let* ((state (syntax-ppss))
           (innermost (ppss-innermost-start state)))
      (cond
       ((ppss-comment-depth state) nil)
       ((and innermost (eq (char-after innermost) ?\())
        (save-excursion
          (goto-char innermost)
          (1+ (current-column))))
       (t
        (let ((closing-brace (eq (char-after) ?})))
          (+ (* (max 0 (if closing-brace (1- (ppss-depth state)) (ppss-depth state)))
                nand2tetris-indent-offset)
             (if (and (not closing-brace) (nand2tetris--continuation-p))
                 nand2tetris-indent-offset
               0))))))))

(defun nand2tetris-indent-line ()
  "Indent the current line of HDL."
  (interactive)
  (let ((column (nand2tetris--indentation)))
    (cond
     ((null column) 'noindent)
     ((<= (current-column) (current-indentation)) (indent-line-to column))
     (t (save-excursion (indent-line-to column))))))

;;; Eldoc

(defun nand2tetris--part-at-line ()
  "Return the chip part used on the current line, or nil."
  (save-excursion
    (beginning-of-line)
    (and (looking-at nand2tetris--part-regexp)
         (match-string-no-properties 1))))

(defun nand2tetris--part-at-point ()
  "Return the chip part whose parentheses enclose point, else the one on this line."
  (let ((open (ppss-innermost-start (syntax-ppss))))
    (if (and open (eq (char-after open) ?\())
        (save-excursion
          (goto-char open)
          (skip-chars-backward " \t")
          (let ((end (point)))
            (skip-syntax-backward "w_")
            (and (< (point) end) (buffer-substring-no-properties (point) end))))
      (nand2tetris--part-at-line))))

(defun nand2tetris--pin-at-point ()
  "Return the pin being wired at point: the name after the nearest `(' or `,'."
  (let ((open (ppss-innermost-start (syntax-ppss))))
    (when (and open (eq (char-after open) ?\())
      (save-excursion
        (when (re-search-backward (rx (or "(" ",") (* (in " \t\n")) (group nand2tetris-name)) open t)
          (match-string-no-properties 1))))))

(defun nand2tetris--highlight-pin (signature pin)
  "Return a copy of SIGNATURE with PIN in `eldoc-highlight-function-argument'."
  (let ((signature (copy-sequence signature)))
    (when (and pin
               (string-match (rx-to-string `(seq (or ": " ", " "→ ") (group ,pin) (or "[" "," " " eos)))
                             signature))
      (add-face-text-property (match-beginning 1) (match-end 1)
                              'eldoc-highlight-function-argument nil signature))
    signature))

(defun nand2tetris-eldoc-function (callback &rest _ignored)
  "Describe the chip part at point for `eldoc-documentation-functions'.
CALLBACK receives `NAME: inputs → outputs' with the pin being wired highlighted."
  (when-let* ((name (nand2tetris--part-at-point))
              (signature (nand2tetris-chip-signature name)))
    (funcall callback (nand2tetris--highlight-pin signature (nand2tetris--pin-at-point))
             :thing name :face 'font-lock-function-call-face)))

;;; Completion

(defun nand2tetris--declared-pins ()
  "Return the (PIN . WIDTH) pairs the chip in this buffer declares with IN and OUT."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil)
          pins)
      (while (re-search-forward (rx symbol-start (or "IN" "OUT") symbol-end (group (*? anything)) ";")
                                nil t)
        (setq pins (append pins (nand2tetris--parse-pins (match-string-no-properties 1)))))
      pins)))

(defun nand2tetris--wires ()
  "Return every name wired on the right of `=' in this buffer, once each."
  (save-excursion
    (goto-char (point-min))
    (let (wires)
      (while (re-search-forward (rx "=" (* space) (group nand2tetris-name)) nil t)
        (push (match-string-no-properties 1) wires))
      (seq-uniq (nreverse wires)))))

(defun nand2tetris--completion-context ()
  "Return what the symbol at point names: `chip', `pin', `wire', or nil."
  (let* ((state (syntax-ppss))
         (open (ppss-innermost-start state)))
    (cond
     ((ppss-comment-depth state) nil)
     ((and open (eq (char-after open) ?\())
      (if (save-excursion
            (skip-syntax-backward "w_")
            (skip-chars-backward " \t")
            (eq (char-before) ?=))
          'wire
        'pin))
     ((save-excursion
        (skip-syntax-backward "w_")
        (looking-back (rx bol (* space)) (line-beginning-position)))
      'chip))))

(defun nand2tetris--chip-annotation (name)
  "Return the pins of chip NAME as a completion annotation."
  (concat " " (nand2tetris--pins-signature name)))

(defun nand2tetris--chip-doc-buffer (name)
  "Return a buffer describing chip NAME, for `:company-doc-buffer'."
  (with-current-buffer (get-buffer-create "*nand2tetris-doc*")
    (erase-buffer)
    (insert (nand2tetris-chip-description name) "\n\n" (nand2tetris-chip-signature name))
    (goto-char (point-min))
    (current-buffer)))

(defun nand2tetris--insert-stub (name status)
  "Replace the completed chip NAME with its stub once STATUS says it is done.
Point ends after the first `=', ready for the first wire."
  (when (memq status '(finished exact))
    (let ((start (- (point) (length name))))
      (delete-region start (point))
      (insert (nand2tetris-chip-stub name))
      (goto-char start)
      (search-forward "="))))

(defun nand2tetris--width-annotation (width)
  "Return WIDTH as a completion annotation, empty for a single bit."
  (if (= width 1) "" (format " [%d]" width)))

(defun nand2tetris--chip-completions (start end)
  "Complete the chip name between START and END."
  (list start end nand2tetris-chips
        :annotation-function #'nand2tetris--chip-annotation
        :company-doc-buffer #'nand2tetris--chip-doc-buffer
        :company-kind (lambda (_) 'module)
        :exit-function #'nand2tetris--insert-stub
        :exclusive 'no))

(defun nand2tetris--pin-completions (start end)
  "Complete the pin between START and END against the enclosing part's pins."
  (when-let* ((part (nand2tetris--part-at-point))
              (pins (nand2tetris-chip-pins part)))
    (list start end pins
          :annotation-function (lambda (pin) (nand2tetris--width-annotation (cdr (assoc pin pins))))
          :company-kind (lambda (_) 'property)
          :exclusive 'no)))

(defun nand2tetris--wire-completions (start end)
  "Complete the wire between START and END.
Candidates are the chip's declared pins, the wires already in use, and
true and false."
  (let ((typed (buffer-substring-no-properties start end)))
    (list start end
          (append (seq-remove (lambda (wire) (equal wire typed))
                              (seq-uniq (append (mapcar #'car (nand2tetris--declared-pins))
                                                (nand2tetris--wires))))
                  '("true" "false"))
          :company-kind (lambda (wire) (if (member wire '("true" "false")) 'constant 'variable))
          :exclusive 'no)))

(defun nand2tetris-completion-at-point ()
  "Complete chip names, pins or wires at point, by position.
For `completion-at-point-functions'."
  (pcase-let ((`(,start . ,end) (bounds-of-thing-at-point 'symbol)))
    (when start
      (pcase (nand2tetris--completion-context)
        ('chip (nand2tetris--chip-completions start end))
        ('pin (nand2tetris--pin-completions start end))
        ('wire (nand2tetris--wire-completions start end))))))

;;; Navigation

(defun nand2tetris--chip-line (file)
  "Return the number of the line in FILE that declares its chip, or 1."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((case-fold-search nil))
      (if (re-search-forward nand2tetris--chip-regexp nil t)
          (line-number-at-pos)
        1))))

(defun nand2tetris--xref-backend ()
  "Return the xref backend of `nand2tetris-mode', for `xref-backend-functions'."
  'nand2tetris)

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql 'nand2tetris)))
  "Return the chip name at point."
  (thing-at-point 'symbol t))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql 'nand2tetris)))
  "Return the names of the chips that have an HDL file in the current directory."
  (mapcar #'file-name-base (directory-files default-directory nil (rx ".hdl" eos))))

(cl-defmethod xref-backend-definitions ((_backend (eql 'nand2tetris)) identifier)
  "Return where the chip IDENTIFIER is declared, in the current directory.
A built-in chip without an HDL file there has no definition to visit."
  (let ((file (expand-file-name (concat identifier ".hdl"))))
    (when (file-exists-p file)
      (list (xref-make identifier
                       (xref-make-file-location file (nand2tetris--chip-line file) 0))))))

;;; Simulator bundle

(defconst nand2tetris--entry-point
  (expand-file-name "nand2tetris.mjs" (file-name-directory (or load-file-name buffer-file-name)))
  "This package's JavaScript entry point, where the simulator bundle starts.")

(defun nand2tetris--node-executable ()
  "Return the path of the Node.js executable, or signal a `user-error'."
  (or (executable-find nand2tetris-node-executable)
      (user-error "Cannot find %s in `exec-path'" nand2tetris-node-executable)))

(defun nand2tetris--bundle-banner ()
  "Return the first line of the bundle that `nand2tetris-install' builds now.
It names the web-ide commit and a hash of this package's entry point, so
a bundle built from anything else can be told apart."
  (format "// nand2tetris.el %s %s"
          nand2tetris-repository-commit
          (with-temp-buffer
            (insert-file-contents-literally nand2tetris--entry-point)
            (secure-hash 'sha256 (current-buffer)))))

(defun nand2tetris--bundle ()
  "Return the absolute path of the simulator bundle, or signal a `user-error'.
The bundle must exist and carry the banner of what would be built now."
  (let ((bundle (expand-file-name nand2tetris-bundle)))
    (unless (file-exists-p bundle)
      (user-error "No simulator bundle at %s; run `nand2tetris-install'" nand2tetris-bundle))
    (unless (equal (nand2tetris--bundle-banner)
                   (with-temp-buffer
                     (insert-file-contents bundle nil 0 256)
                     (buffer-substring (point-min) (line-end-position))))
      (user-error "The simulator bundle at %s is out of date; run `nand2tetris-install'"
                  nand2tetris-bundle))
    bundle))

(defun nand2tetris--bundle-command (&rest arguments)
  "Return the command that runs the simulator bundle with ARGUMENTS.
The command is a list of the program and its arguments."
  (append (list (nand2tetris--node-executable) (nand2tetris--bundle)) arguments))

(defun nand2tetris--local-directory (directory)
  "Return DIRECTORY as an absolute directory name, or signal a `user-error'.
The simulator bundle runs on this machine, so it cannot read a remote
DIRECTORY."
  (let ((directory (file-name-as-directory (expand-file-name directory))))
    (when (file-remote-p directory)
      (user-error "The simulator bundle cannot read the remote directory %s" directory))
    directory))

;;; Flymake

(defvar-local nand2tetris--flymake-process nil
  "The simulator bundle process running the latest Flymake check of this buffer.")

(defun nand2tetris--check-command ()
  "Return the command that checks the HDL it reads on stdin.
A buffer that visits a file has its chip name checked against the file's."
  (apply #'nand2tetris--bundle-command "check" (nand2tetris--local-directory default-directory)
         (and buffer-file-name (list (file-name-base buffer-file-name)))))

(defun nand2tetris--position (offset)
  "Return the position in the current buffer of OFFSET, as JavaScript counts it.
That is from 0 and in UTF-16 code units, so a character outside the
Basic Multilingual Plane counts as two."
  (filepos-to-bufferpos (* 2 offset) 'exact 'utf-16le-unix))

(defun nand2tetris--flymake-diagnostics (source output)
  "Return Flymake diagnostics for SOURCE from OUTPUT, the JSON `check' printed.
SOURCE is the buffer that was checked.  The simulator reports a syntax
error as a single position, where Flymake needs a region, so that case
marks the text at the position."
  (with-current-buffer source
    (save-restriction
      (widen)
      (seq-keep
       (lambda (diagnostic)
         (let-alist diagnostic
           (pcase (if (< .start .end)
                      (cons (nand2tetris--position .start) (nand2tetris--position .end))
                    (flymake-diag-region source .line .column))
             (`(,beg . ,end)
              (flymake-make-diagnostic source beg end :error .message)))))
       (json-parse-string output :object-type 'alist :array-type 'list)))))

;; Checking never runs the HDL: the simulator parses it, and reads the
;; other .hdl files of its directory for parts that are not built-in chips.
(put 'nand2tetris-flymake 'flymake-always-safe t)

(defun nand2tetris-flymake (report-fn &rest _args)
  "Check the buffer's HDL with the simulator, for `flymake-diagnostic-functions'.
REPORT-FN receives at most one diagnostic, since the simulator stops at
the first error."
  (when (process-live-p nand2tetris--flymake-process)
    (kill-process nand2tetris--flymake-process))
  (let ((source (current-buffer))
        (command (nand2tetris--check-command)))
    (setq nand2tetris--flymake-process
          (make-process
           :name "nand2tetris-check"
           :buffer (generate-new-buffer " *nand2tetris-check*")
           :stderr " *nand2tetris-check stderr*"
           :command command
           :connection-type 'pipe
           :noquery t
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (let ((output (with-current-buffer (process-buffer process) (buffer-string))))
                 (kill-buffer (process-buffer process))
                 (cond
                  ((not (and (buffer-live-p source)
                             (eq process (buffer-local-value 'nand2tetris--flymake-process source))))
                   (flymake-log :debug "Dropping the result of obsolete check %s" process))
                  ((zerop (process-exit-status process))
                   (funcall report-fn (nand2tetris--flymake-diagnostics source output)))
                  (t (funcall report-fn :panic :explanation
                              (format "%s exited with status %d"
                                      process (process-exit-status process))))))))))
    (save-restriction
      (widen)
      (process-send-region nand2tetris--flymake-process (point-min) (point-max)))
    (process-send-eof nand2tetris--flymake-process)))

;;; Grading

(defvar nand2tetris-grade-error-regexp-alist '(gnu)
  "The simulator bundle reports in GNU error format, which compile.el reads.")

(defvar nand2tetris-grade-error "failure"
  "What `next-error' calls a failed chip in `nand2tetris-grade-mode'.")

(defun nand2tetris--report-grade (buffer _status)
  "Report the summary line that the simulator bundle printed last in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      (when (re-search-backward (rx bol (+ digit) "/" (+ digit) " passed" (* nonl)) nil t)
        (message "%s" (match-string-no-properties 0))))))

(define-compilation-mode nand2tetris-grade-mode "Nand2Tetris grade"
  "Compilation mode for `nand2tetris-grade' output."
  (add-hook 'compilation-finish-functions #'nand2tetris--report-grade nil t))

;;;###autoload
(defun nand2tetris-grade (directory)
  "Test every chip in DIRECTORY against the course's test scripts.
Interactively DIRECTORY is the current one; with a prefix argument, ask.
You are offered to save modified buffers first, as with `compile'."
  (interactive (list (if current-prefix-arg
                         (read-directory-name "Grade directory: " nil nil t)
                       default-directory)))
  (let* ((default-directory (nand2tetris--local-directory directory))
         (command (nand2tetris--bundle-command "grade" default-directory)))
    (unless (directory-files default-directory nil (rx ".hdl" eos))
      (user-error "No .hdl files in %s; use C-u to choose a directory" default-directory))
    (save-some-buffers (not compilation-ask-about-save) compilation-save-buffers-predicate)
    (compilation-start (mapconcat #'shell-quote-argument command " ") #'nand2tetris-grade-mode)))

;;; Installation

(defconst nand2tetris--workspaces '("projects" "runner" "simulator")
  "Web-ide npm workspaces the simulator bundle is built from, in build order.")

(defun nand2tetris--missing-executables ()
  "Return what `nand2tetris-install' runs that the variable `exec-path' lacks."
  (seq-remove #'executable-find (list "git" "npm" nand2tetris-node-executable "mktemp")))

(defun nand2tetris--install-command ()
  "Return the POSIX shell command that builds the simulator bundle.
It works in a throwaway clone whose directory comes from mktemp inside
the command, so re-running the command from its compilation buffer
always starts clean.  esbuild reads the entry point on stdin so that its
imports resolve from the clone, where the workspaces are."
  (string-join
   (append
    (list "clone=$(mktemp -d)"
          "cd \"$clone\""
          "git init --quiet"
          (format "git fetch --quiet --depth 1 %s %s"
                  (shell-quote-argument nand2tetris--repository-url)
                  (shell-quote-argument nand2tetris-repository-commit))
          "git checkout --quiet FETCH_HEAD"
          "npm ci")
    (mapcar (lambda (workspace) (concat "npm run build -w " workspace)) nand2tetris--workspaces)
    (list (format "node_modules/.bin/esbuild --bundle --platform=node --format=esm %s --outfile=%s < %s"
                  (shell-quote-argument (concat "--banner:js=" (nand2tetris--bundle-banner)))
                  (shell-quote-argument (expand-file-name nand2tetris-bundle))
                  (shell-quote-argument nand2tetris--entry-point))
          "rm -rf \"$clone\""))
   " && "))

(defun nand2tetris--report-install (_buffer status)
  "Report where the simulator bundle was installed.
Only when STATUS says the build finished."
  (when (string-prefix-p "finished" status)
    (message "Installed the simulator bundle at %s" nand2tetris-bundle)))

(define-compilation-mode nand2tetris-install-mode "Nand2Tetris install"
  "Compilation mode for the `nand2tetris-install' build log."
  (add-hook 'compilation-finish-functions #'nand2tetris--report-install nil t))

;;;###autoload
(defun nand2tetris-install ()
  "Install the simulator bundle at `nand2tetris-bundle'.

The course does not publish its simulator as a package, so the bundle is
built from a throwaway clone of the web-ide monorepo at
`nand2tetris-repository-commit', with this package's entry point.  The
build is a POSIX shell command.

npm and esbuild find Node.js through PATH, so the build runs with the
directory of `nand2tetris-node-executable' first on it."
  (interactive)
  (when-let* ((missing (nand2tetris--missing-executables)))
    (user-error "Cannot find %s in `exec-path'" (string-join missing ", ")))
  (let ((default-directory temporary-file-directory)
        (compilation-environment
         (cons (concat "PATH=" (file-name-directory (nand2tetris--node-executable))
                       path-separator (getenv "PATH"))
               compilation-environment)))
    (compilation-start (nand2tetris--install-command) #'nand2tetris-install-mode)))

;;; Mode

(defvar-keymap nand2tetris-mode-map
  :doc "Keymap for `nand2tetris-mode'."
  "C-c C-c" #'nand2tetris-grade)

;;;###autoload
(define-derived-mode nand2tetris-mode prog-mode "HDL"
  "Major mode for the HDL files of the Nand2Tetris course.

\\{nand2tetris-mode-map}"
  (setq-local comment-start "// "
              comment-start-skip (rx (or (seq "//" (* "/")) (seq "/" (+ "*"))) (* space))
              comment-end ""
              comment-multi-line t
              indent-tabs-mode nil
              indent-line-function #'nand2tetris-indent-line
              electric-indent-chars (cons ?} electric-indent-chars)
              imenu-generic-expression `((nil ,nand2tetris--chip-regexp 1))
              imenu-case-fold-search nil
              font-lock-defaults '(nand2tetris--font-lock-keywords))
  (add-hook 'eldoc-documentation-functions #'nand2tetris-eldoc-function nil t)
  (add-hook 'completion-at-point-functions #'nand2tetris-completion-at-point nil t)
  (add-hook 'flymake-diagnostic-functions #'nand2tetris-flymake nil t)
  (add-hook 'xref-backend-functions #'nand2tetris--xref-backend nil t))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.hdl\\'" . nand2tetris-mode))

(provide 'nand2tetris)
;;; nand2tetris.el ends here
