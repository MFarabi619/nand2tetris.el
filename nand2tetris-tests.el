;;; nand2tetris-tests.el --- Buttercup tests for nand2tetris.el  -*- lexical-binding: t; -*-

;;; Code:

(require 'buttercup)
(require 'ert-x)
(require 'imenu)
(require 'xref)

;; Coverage is instrumented before the package loads, and only where
;; undercover is installed, which is CI.
(when (require 'undercover nil t)
  (undercover "nand2tetris.el" (:report-format 'text) (:send-report nil)))

(require 'nand2tetris)
(require 'nand2tetris-chips-generate)

(buttercup-error-on-stale-elc)
(setq buttercup-stack-frame-style 'pretty)

(defconst nand2tetris-tests--promised-bundle (getenv "NAND2TETRIS_BUNDLE")
  "Path of a simulator bundle the environment says is installed, or nil.
CI sets it, so that a missing or stale bundle fails the specs that run
the bundle, where on a developer's machine it only skips them.")

(when nand2tetris-tests--promised-bundle
  (setq nand2tetris-bundle nand2tetris-tests--promised-bundle))

(defun nand2tetris-tests--assume-bundle ()
  "Skip the current spec unless a current simulator bundle can run."
  (unless nand2tetris-tests--promised-bundle
    (assume (ignore-errors (nand2tetris--bundle)) "No current simulator bundle installed"))
  (assume (executable-find nand2tetris-node-executable) "No Node.js"))

(defconst nand2tetris-tests--fixtures
  (expand-file-name "fixtures" (file-name-directory (or load-file-name buffer-file-name)))
  "Output captured from the simulator bundle, with the HDL that produced it.")

(defun nand2tetris-tests--file-string (file)
  "Return the contents of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun nand2tetris-tests--fixture (name)
  "Return the contents of the fixture file NAME."
  (nand2tetris-tests--file-string (expand-file-name name nand2tetris-tests--fixtures)))

(defconst nand2tetris-tests--mux-hdl
  "/**
 * Selects between a and b.
 */
CHIP Mux {
    IN a, b,
        sel;
    OUT out;

    PARTS:
    Not(in=sel, out=notsel);
    And(a=a, b=notsel,
        out=w1);
    Or(a=w1, b=false, out=out); // merge
}
"
  "HDL of the Mux chip, indented as `nand2tetris-mode' indents it.")

(defconst nand2tetris-tests--alu-header-hdl
  "CHIP ALU {
    IN
        x[16], y[16],  // 16-bit inputs
        zx, // zero the x input?
        no; // negate the out output?

    OUT
        out[16]; // 16-bit output

    PARTS:
}
"
  "The ALU's declarations as the course writes them, IN and OUT on their own lines.")

(defmacro nand2tetris-tests--with-hdl-buffer (hdl &rest body)
  "Run BODY in a `nand2tetris-mode' buffer holding HDL, point at its start."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,hdl)
     (nand2tetris-mode)
     (goto-char (point-min))
     ,@body))

(defmacro nand2tetris-tests--with-bundle (&rest body)
  "Run BODY with `nand2tetris-bundle' naming a file that carries the current stamp."
  (declare (indent 0))
  `(ert-with-temp-file nand2tetris-bundle
     :suffix ".js" :text (concat (nand2tetris--bundle-banner) "\n")
     ,@body))

(defmacro nand2tetris-tests--with-node-script (script &rest body)
  "Run BODY with the shell SCRIPT standing in for Node.js and for the bundle."
  (declare (indent 1))
  `(ert-with-temp-file nand2tetris-node-executable :text (concat "#!/bin/sh\n" ,script)
     (set-file-modes nand2tetris-node-executable #o755)
     (nand2tetris-tests--with-bundle
       ,@body)))

(defun nand2tetris-tests--installed-bundle-output (input &rest arguments)
  "Return what the installed simulator bundle prints for ARGUMENTS, fed INPUT."
  (nand2tetris-tests--assume-bundle)
  (pcase-let ((`(,program . ,program-arguments) (apply #'nand2tetris--bundle-command arguments)))
    (with-temp-buffer
      (insert (or input ""))
      (apply #'call-process-region (point-min) (point-max) program t '(t nil) nil program-arguments)
      (buffer-string))))

(defmacro nand2tetris-tests--until (condition)
  "Wait for subprocess output until CONDITION holds, failing the spec after 10 s."
  `(with-timeout (10 (buttercup-fail "Timed out waiting for the simulator bundle"))
     (while (not ,condition)
       (accept-process-output nil 0.05))))

(defun nand2tetris-tests--face-at (text)
  "Return the face of the first occurrence of TEXT in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (get-text-property (match-beginning 0) 'face)))

(defun nand2tetris-tests--unindented (hdl)
  "Return HDL with the indentation stripped from every line but comment bodies."
  (replace-regexp-in-string "^ +\\([^*]\\)" "\\1" hdl))

(defun nand2tetris-tests--diagnostic-region-text (diagnostic)
  "Return the buffer text that the Flymake DIAGNOSTIC marks."
  (save-restriction
    (widen)
    (buffer-substring (flymake-diagnostic-beg diagnostic) (flymake-diagnostic-end diagnostic))))

;;; Chips

(describe "nand2tetris-chip-inputs and nand2tetris-chip-outputs"

  (it "give each pin with its width"
    (expect (nand2tetris-chip-inputs "Mux16") :to-equal '(("a" . 16) ("b" . 16) ("sel" . 1)))
    (expect (nand2tetris-chip-outputs "Mux16") :to-equal '(("out" . 16))))

  (it "are nil for an unknown chip"
    (expect (nand2tetris-chip-inputs "Nope") :to-be nil)))

(describe "nand2tetris-chip-signature"

  (it "lists inputs then outputs with widths"
    (expect (nand2tetris-chip-signature "Mux16") :to-equal "Mux16: a[16], b[16], sel → out[16]")
    (expect (nand2tetris-chip-signature "Not") :to-equal "Not: in → out"))

  (it "leaves out the arrow's input side for a chip with no inputs"
    (expect (nand2tetris-chip-signature "Keyboard") :to-equal "Keyboard: out[16]"))

  (it "is nil for an unknown chip"
    (expect (nand2tetris-chip-signature "Nope") :to-be nil)))

(describe "nand2tetris-chip-stub"

  (it "wires every pin to nothing"
    (expect (nand2tetris-chip-stub "Mux") :to-equal "Mux(a=, b=, sel=, out=);")))

(describe "nand2tetris-chips"

  (it "has a description and pins for every chip, each named once"
    (let ((names (mapcar #'car nand2tetris-chips)))
      (expect (seq-uniq names) :to-equal names)
      (dolist (name names)
        (expect (nand2tetris-chip-description name) :not :to-equal nil)
        (expect (nand2tetris-chip-pins name) :not :to-equal nil)))))

(describe "nand2tetris--parse-pins"

  (it "reads names and widths across lines and ignores trailing comments"
    (expect (nand2tetris--parse-pins "\n        x[16], y[16],  // 16-bit inputs\n        zx, // zero?\n        no")
            :to-equal '(("x" . 16) ("y" . 16) ("zx" . 1) ("no" . 1))))

  (it "rejects a name with an underscore, as the course's HDL grammar does"
    (expect (nand2tetris--parse-pins "a, my_in, b") :to-equal '(("a" . 1) ("b" . 1)))))

(describe "nand2tetris-chips-generate--source"

  (it "reproduces nand2tetris-chips.el from the simulator bundle's chip listing"
    (expect (nand2tetris-chips-generate--source
             (json-parse-string (nand2tetris-tests--fixture "chips.json")
                                :object-type 'alist :array-type 'list)
             nand2tetris-repository-commit)
            :to-equal (nand2tetris-tests--file-string nand2tetris-chips-generate--table-file))))

;;; Simulator bundle

(describe "nand2tetris--bundle"

  (it "signals a user-error naming the install command when there is no bundle"
    (let ((nand2tetris-bundle "/nonexistent/nand2tetris.js"))
      (expect (condition-case failure (nand2tetris--bundle) (user-error (cadr failure)))
              :to-match "^No simulator bundle at /nonexistent/nand2tetris\\.js; run")))

  (it "signals a user-error when the bundle was built from another commit or entry point"
    (ert-with-temp-file nand2tetris-bundle :text "// nand2tetris.el 0000000 0000000\nrest\n"
      (expect (condition-case failure (nand2tetris--bundle) (user-error (cadr failure)))
              :to-match "is out of date; run")))

  (it "returns the absolute path of a bundle that carries the current stamp"
    (nand2tetris-tests--with-bundle
      (let ((default-directory (file-name-directory nand2tetris-bundle))
            (absolute-bundle nand2tetris-bundle))
        (let ((nand2tetris-bundle (file-name-nondirectory absolute-bundle)))
          (expect (nand2tetris--bundle) :to-equal absolute-bundle))))))

(describe "nand2tetris--bundle-banner"

  (it "names the web-ide commit and changes with the entry point"
    (let ((banner (nand2tetris--bundle-banner)))
      (expect banner :to-match (concat "^// nand2tetris\\.el " nand2tetris-repository-commit " [0-9a-f]\\{64\\}$"))
      (ert-with-temp-file nand2tetris--entry-point :text "// another entry point\n"
        (expect (nand2tetris--bundle-banner) :not :to-equal banner)))))

(describe "the installed simulator bundle"

  (it "prints the check fixtures for the HDL beside them"
    (dolist (case '("undefined-pin" "syntax-error" "astral-comment" "clean"))
      (expect (nand2tetris-tests--installed-bundle-output
               (nand2tetris-tests--fixture (format "check/%s.hdl" case))
               "check" (expand-file-name "check" nand2tetris-tests--fixtures) "Not")
              :to-equal (nand2tetris-tests--fixture (format "check/%s.json" case)))))

  (it "prints the grade fixture for the chips beside it"
    (expect (nand2tetris-tests--installed-bundle-output
             nil "grade" (expand-file-name "grade" nand2tetris-tests--fixtures))
            :to-equal (nand2tetris-tests--fixture "grade.txt")))

  (it "prints the chips fixture, from which nand2tetris-chips.el is generated"
    (expect (nand2tetris-tests--installed-bundle-output nil "chips")
            :to-equal (nand2tetris-tests--fixture "chips.json"))))

;;; Editing

(describe "nand2tetris-mode"

  (it "derives from prog-mode, binds the grade command, and offers its Flymake backend"
    (nand2tetris-tests--with-hdl-buffer ""
      (expect (derived-mode-p 'prog-mode) :to-be-truthy)
      (expect (keymap-lookup nand2tetris-mode-map "C-c C-c") :to-be #'nand2tetris-grade)
      (expect flymake-diagnostic-functions :to-contain #'nand2tetris-flymake)))

  (it "opens .hdl files"
    (expect (cdr (assoc "\\.hdl\\'" auto-mode-alist)) :to-be #'nand2tetris-mode))

  (it "treats // and /* */ as comments and can uncomment both"
    (nand2tetris-tests--with-hdl-buffer "// line\n/* block */\nx"
      (search-forward "line")
      (expect (ppss-comment-depth (syntax-ppss)) :to-be-truthy)
      (search-forward "block")
      (expect (ppss-comment-depth (syntax-ppss)) :to-be-truthy)
      (search-forward "x")
      (expect (ppss-comment-depth (syntax-ppss)) :to-be nil)
      (uncomment-region (point-min) (point-max))
      (expect (buffer-string) :to-equal "line\nblock\nx"))))

(describe "nand2tetris-mode font-lock"

  (it "faces keywords, the chip name, declared pins, parts, part pins, wires, constants and widths"
    (nand2tetris-tests--with-hdl-buffer
        (concat nand2tetris-tests--mux-hdl "CHIP Bus { IN in[16]; OUT out[16]; }\n")
      (font-lock-ensure)
      (expect (nand2tetris-tests--face-at "CHIP") :to-be 'font-lock-keyword-face)
      (expect (nand2tetris-tests--face-at "PARTS") :to-be 'font-lock-keyword-face)
      (expect (nand2tetris-tests--face-at "Mux") :to-be 'font-lock-type-face)
      (expect (nand2tetris-tests--face-at "a, b,") :to-be 'font-lock-variable-name-face)
      (expect (nand2tetris-tests--face-at "sel;") :to-be 'font-lock-variable-name-face)
      (expect (nand2tetris-tests--face-at "Not(") :to-be 'font-lock-function-call-face)
      (expect (nand2tetris-tests--face-at "in=") :to-be 'font-lock-property-use-face)
      (expect (nand2tetris-tests--face-at "notsel);") :to-be 'font-lock-variable-use-face)
      (expect (nand2tetris-tests--face-at "false") :to-be 'font-lock-constant-face)
      (expect (nand2tetris-tests--face-at "16") :to-be 'font-lock-number-face)
      (expect (nand2tetris-tests--face-at "// merge") :to-be 'font-lock-comment-delimiter-face))))

(describe "nand2tetris-mode indentation"

  (it "indents a whole chip: body by the offset, continuations under the opening parenthesis or one more offset"
    (nand2tetris-tests--with-hdl-buffer (nand2tetris-tests--unindented nand2tetris-tests--mux-hdl)
      (indent-region (point-min) (point-max))
      (expect (buffer-string) :to-equal nand2tetris-tests--mux-hdl)))

  (it "indents declarations that start on the line after IN or OUT"
    (nand2tetris-tests--with-hdl-buffer (nand2tetris-tests--unindented nand2tetris-tests--alu-header-hdl)
      (indent-region (point-min) (point-max))
      (expect (buffer-string) :to-equal nand2tetris-tests--alu-header-hdl)))

  (it "moves point to the indentation when it was inside the leading whitespace"
    (nand2tetris-tests--with-hdl-buffer "CHIP X {\nIN a;\n}\n"
      (forward-line 1)
      (indent-according-to-mode)
      (expect (current-column) :to-equal 4)
      (expect (buffer-substring (line-beginning-position) (line-end-position))
              :to-equal "    IN a;"))))

(describe "nand2tetris-eldoc-function"

  (it "reports the part's signature with the pin being wired highlighted, even on a continuation line"
    (nand2tetris-tests--with-hdl-buffer nand2tetris-tests--mux-hdl
      (search-forward "out=w1")
      (let (report)
        (nand2tetris-eldoc-function (lambda (doc &rest properties) (setq report (cons doc properties))))
        (expect (car report) :to-equal "And: a, b → out")
        (expect (plist-get (cdr report) :thing) :to-equal "And")
        (expect (plist-get (cdr report) :face) :to-be 'font-lock-function-call-face)
        (expect (get-text-property (string-match "out" (car report)) 'face (car report))
                :to-be 'eldoc-highlight-function-argument))))

  (it "reports the part of the line when point is before its parentheses"
    (nand2tetris-tests--with-hdl-buffer nand2tetris-tests--mux-hdl
      (search-forward "    Not")
      (let (report)
        (nand2tetris-eldoc-function (lambda (doc &rest _) (setq report doc)))
        (expect report :to-equal "Not: in → out"))))

  (it "stays quiet on a line whose part is not a built-in chip"
    (nand2tetris-tests--with-hdl-buffer nand2tetris-tests--mux-hdl
      (search-forward "PARTS")
      (expect (nand2tetris-eldoc-function #'ignore) :to-be nil))))

(describe "nand2tetris-completion-at-point"

  (it "offers chips where a part goes, annotated with their pins, and expands the choice to a stub"
    (nand2tetris-tests--with-hdl-buffer "    Mu"
      (goto-char (point-max))
      (pcase-let ((`(,start ,end ,table . ,properties) (nand2tetris-completion-at-point)))
        (expect (cons start end) :to-equal '(5 . 7))
        (expect (all-completions "Mu" table) :to-contain "Mux16")
        (expect (funcall (plist-get properties :annotation-function) "Mux")
                :to-equal " a, b, sel → out")
        (expect (funcall (plist-get properties :company-kind) "Mux") :to-be 'module)
        (delete-char -2)
        (insert "Mux")
        (funcall (plist-get properties :exit-function) "Mux" 'finished)
        (expect (buffer-string) :to-equal "    Mux(a=, b=, sel=, out=);")
        (expect (point) :to-equal 11))))

  (it "documents a chip candidate with the course's description and its signature"
    (nand2tetris-tests--with-hdl-buffer "    Xo"
      (goto-char (point-max))
      (pcase-let ((`(,_ ,_ ,_ . ,properties) (nand2tetris-completion-at-point)))
        (with-current-buffer (funcall (plist-get properties :company-doc-buffer) "Xor")
          (expect (buffer-string) :to-match "\\`Exclusive-or gate")
          (expect (buffer-string) :to-match "Xor: a, b → out\\'")
          (kill-buffer)))))

  (it "offers the enclosing part's pins before = and shows bus widths"
    (nand2tetris-tests--with-hdl-buffer "    Mux16(a=x, s"
      (goto-char (point-max))
      (pcase-let ((`(,_ ,_ ,table . ,properties) (nand2tetris-completion-at-point)))
        (expect (all-completions "" table) :to-equal '("a" "b" "sel" "out"))
        (expect (funcall (plist-get properties :annotation-function) "a") :to-equal " [16]")
        (expect (funcall (plist-get properties :company-kind) "a") :to-be 'property))))

  (it "offers the chip's own pins, wires in use, true and false after ="
    (nand2tetris-tests--with-hdl-buffer "CHIP X {\n    IN a, sel;\n    OUT out;\n    PARTS:\n    Not(in=sel, out=notsel);\n    And(a=a, b=n"
      (goto-char (point-max))
      (pcase-let ((`(,_ ,_ ,table . ,properties) (nand2tetris-completion-at-point)))
        (expect (all-completions "" table) :to-equal '("a" "sel" "out" "notsel" "true" "false"))
        (expect (funcall (plist-get properties :company-kind) "true") :to-be 'constant)
        (expect (funcall (plist-get properties :company-kind) "notsel") :to-be 'variable))))

  (it "offers nothing inside comments, on declaration lines, or off a symbol"
    (nand2tetris-tests--with-hdl-buffer "// Mu"
      (goto-char (point-max))
      (expect (nand2tetris-completion-at-point) :to-be nil))
    (nand2tetris-tests--with-hdl-buffer "    IN a, Mu"
      (goto-char (point-max))
      (expect (nand2tetris-completion-at-point) :to-be nil))
    (nand2tetris-tests--with-hdl-buffer "    "
      (goto-char (point-max))
      (expect (nand2tetris-completion-at-point) :to-be nil))))

(describe "nand2tetris-mode navigation"

  (it "lists the chip in Imenu"
    (nand2tetris-tests--with-hdl-buffer nand2tetris-tests--mux-hdl
      (expect (mapcar #'car (funcall imenu-create-index-function)) :to-equal '("Mux"))))

  (it "reindents a closing brace as it is typed"
    (nand2tetris-tests--with-hdl-buffer "CHIP X {\n    PARTS:\n    "
      (goto-char (point-max))
      (electric-indent-local-mode 1)
      (let ((last-command-event ?}))
        (self-insert-command 1))
      (expect (buffer-substring (line-beginning-position) (point)) :to-equal "}")))

  (it "finds a part's chip in the HDL file of the same directory, at its CHIP line"
    (ert-with-temp-directory directory
      (with-temp-file (expand-file-name "Helper.hdl" directory)
        (insert "// a helper\nCHIP Helper {\n}\n"))
      (nand2tetris-tests--with-hdl-buffer "CHIP Mux {\n    PARTS:\n    Helper(a=a, out=out);\n}\n"
        (setq default-directory directory)
        (search-forward "Help")
        (expect (run-hook-with-args-until-success 'xref-backend-functions) :to-be 'nand2tetris)
        (expect (xref-backend-identifier-at-point 'nand2tetris) :to-equal "Helper")
        (expect (xref-backend-identifier-completion-table 'nand2tetris) :to-equal '("Helper"))
        (pcase-let* ((`(,definition) (xref-backend-definitions 'nand2tetris "Helper"))
                     (location (xref-item-location definition)))
          (expect (xref-file-location-file location)
                  :to-equal (expand-file-name "Helper.hdl" directory))
          (expect (xref-file-location-line location) :to-equal 2)))))

  (it "has no definition for a part without a file beside it, such as a built-in chip"
    (ert-with-temp-directory directory
      (nand2tetris-tests--with-hdl-buffer ""
        (setq default-directory directory)
        (expect (xref-backend-definitions 'nand2tetris "Nand") :to-be nil)))))

;;; Flymake

(describe "nand2tetris--check-command"

  (before-each
    (spy-on 'nand2tetris--bundle :and-return-value "/bundle/nand2tetris.js")
    (spy-on 'executable-find :and-call-fake
            (lambda (program &optional _remote) (concat "/bin/" program))))

  (it "checks the HDL on stdin against the buffer's directory and file name"
    (with-temp-buffer
      (setq buffer-file-name "/chips/Mux.hdl"
            default-directory "/chips/")
      (expect (nand2tetris--check-command)
              :to-equal '("/bin/node" "/bundle/nand2tetris.js" "check" "/chips/" "Mux"))
      (set-buffer-modified-p nil)))

  (it "leaves the name out for a buffer that visits no file"
    (with-temp-buffer
      (setq default-directory "/chips/")
      (expect (nand2tetris--check-command)
              :to-equal '("/bin/node" "/bundle/nand2tetris.js" "check" "/chips/"))))

  (it "refuses a remote directory, which the simulator bundle on this machine cannot read"
    (spy-on 'file-remote-p :and-return-value "/ssh:host:")
    (with-temp-buffer
      (setq default-directory "/chips/")
      (expect (nand2tetris--check-command) :to-throw 'user-error))))

(describe "nand2tetris--flymake-diagnostics"

  (it "marks the text the simulator points at"
    (with-temp-buffer
      (insert (nand2tetris-tests--fixture "check/undefined-pin.hdl"))
      (pcase-let ((`(,diagnostic)
                   (nand2tetris--flymake-diagnostics
                    (current-buffer) (nand2tetris-tests--fixture "check/undefined-pin.json"))))
        (expect (nand2tetris-tests--diagnostic-region-text diagnostic) :to-equal "nope")
        (expect (flymake-diagnostic-type diagnostic) :to-be :error)
        (expect (flymake-diagnostic-text diagnostic) :to-match "Undefined pin name: nope\\'"))))

  (it "marks the same text after a character that JavaScript counts as two"
    (with-temp-buffer
      (insert (nand2tetris-tests--fixture "check/astral-comment.hdl"))
      (pcase-let ((`(,diagnostic)
                   (nand2tetris--flymake-diagnostics
                    (current-buffer) (nand2tetris-tests--fixture "check/astral-comment.json"))))
        (expect (nand2tetris-tests--diagnostic-region-text diagnostic) :to-equal "nope"))))

  (it "widens a syntax error, which the simulator reports as a single position, to the text there"
    (with-temp-buffer
      (insert (nand2tetris-tests--fixture "check/syntax-error.hdl"))
      (pcase-let ((`(,diagnostic)
                   (nand2tetris--flymake-diagnostics
                    (current-buffer) (nand2tetris-tests--fixture "check/syntax-error.json"))))
        (expect (nand2tetris-tests--diagnostic-region-text diagnostic) :to-equal "OUT"))))

  (it "finds a syntax error outside the buffer's narrowing"
    (with-temp-buffer
      (insert (nand2tetris-tests--fixture "check/syntax-error.hdl"))
      (goto-char (point-min))
      (narrow-to-region (point) (line-end-position))
      (pcase-let ((`(,diagnostic)
                   (nand2tetris--flymake-diagnostics
                    (current-buffer) (nand2tetris-tests--fixture "check/syntax-error.json"))))
        (expect (nand2tetris-tests--diagnostic-region-text diagnostic) :to-equal "OUT"))))

  (it "is empty for a chip that compiles"
    (with-temp-buffer
      (expect (nand2tetris--flymake-diagnostics
               (current-buffer) (nand2tetris-tests--fixture "check/clean.json"))
              :to-be nil))))

(describe "nand2tetris-flymake"

  (it "reports under Flymake what the simulator finds in a buffer that visits no file"
    (nand2tetris-tests--assume-bundle)
    (nand2tetris-tests--with-hdl-buffer (nand2tetris-tests--fixture "check/undefined-pin.hdl")
      (let ((flymake-start-on-flymake-mode nil))
        (flymake-mode 1)
        (flymake-start)
        (nand2tetris-tests--until (or (flymake-reporting-backends) (flymake-disabled-backends)))
        (expect (flymake-disabled-backends) :to-be nil)
        (expect (flymake-diagnostic-text (car (flymake-diagnostics)))
                :to-match "Undefined pin name: nope\\'"))))

  (it "reads only stdout, so a warning on stderr does not hide the result"
    (nand2tetris-tests--with-node-script "cat >/dev/null\necho 'warning: noise' >&2\necho '[]'\n"
      (with-temp-buffer
        (let (report)
          (nand2tetris-flymake (lambda (&rest arguments) (setq report arguments)))
          (nand2tetris-tests--until report)
          (expect report :to-equal '(nil))))))

  (it "panics, naming the exit status, when the simulator bundle fails"
    (nand2tetris-tests--with-node-script "cat >/dev/null\nexit 3\n"
      (with-temp-buffer
        (let (report)
          (nand2tetris-flymake (lambda (&rest arguments) (setq report arguments)))
          (nand2tetris-tests--until report)
          (expect (car report) :to-be :panic)
          (expect (plist-get (cdr report) :explanation) :to-match "status 3")))))

  (it "kills a check that a newer one supersedes, and drops its result"
    (nand2tetris-tests--with-node-script "cat >/dev/null\nsleep 0.3\necho '[]'\n"
      (with-temp-buffer
        (let (superseded-report report)
          (nand2tetris-flymake (lambda (&rest arguments) (setq superseded-report arguments)))
          (let ((superseded-process nand2tetris--flymake-process))
            (nand2tetris-flymake (lambda (&rest arguments) (setq report arguments)))
            (nand2tetris-tests--until report)
            (expect (process-live-p superseded-process) :to-be nil)
            (expect superseded-report :to-be nil)
            (expect report :to-equal '(nil)))))))

  (it "leaves no process buffer behind when there is no simulator bundle to run"
    (let ((nand2tetris-bundle "/nonexistent/nand2tetris.js")
          (buffers (buffer-list)))
      (with-temp-buffer
        (expect (nand2tetris-flymake #'ignore) :to-throw 'user-error))
      (expect (seq-difference (buffer-list) buffers) :to-be nil))))

;;; Grading

(describe "nand2tetris-grade-mode"

  (it "visits the offending text of a failed chip and skips the chips that passed"
    (with-temp-buffer
      (insert (nand2tetris-tests--fixture "grade.txt"))
      (nand2tetris-grade-mode)
      (setq default-directory (file-name-as-directory (expand-file-name "grade" nand2tetris-tests--fixtures)))
      (goto-char (point-min))
      (save-window-excursion
        (compile-goto-error)
        (expect (file-name-nondirectory buffer-file-name) :to-equal "Mux.hdl")
        (expect (looking-at "Bogus") :to-be-truthy))
      (compilation-next-error 1)
      (expect (buffer-substring (line-beginning-position) (line-end-position))
              :to-match "^Xor\\.hdl:1: error: 3 of 4 rows differ")))

  (it "reports its summary without taking over the user's finish hooks"
    (with-temp-buffer
      (nand2tetris-grade-mode)
      (expect compilation-finish-functions :to-contain #'nand2tetris--report-grade)
      (expect compilation-finish-functions :to-contain t))))

(describe "nand2tetris--report-grade"

  (it "reports the summary the simulator bundle printed last"
    (spy-on 'message)
    (with-temp-buffer
      (insert (nand2tetris-tests--fixture "grade.txt")
              "\nNand2Tetris grade exited abnormally with code 1\n")
      (nand2tetris--report-grade (current-buffer) "exited abnormally with code 1\n"))
    (expect 'message :to-have-been-called-with "%s" "1/3 passed; failed: Mux, Xor")))

(describe "nand2tetris-grade"

  (it "signals a user-error when the simulator bundle is absent"
    (let ((nand2tetris-bundle "/nonexistent/nand2tetris.js"))
      (expect (nand2tetris-grade "/tmp") :to-throw 'user-error)))

  (it "signals a user-error when the directory has no .hdl files"
    (spy-on 'executable-find :and-call-fake
            (lambda (program &optional _remote) (concat "/bin/" program)))
    (nand2tetris-tests--with-bundle
      (ert-with-temp-directory empty-directory
        (expect (condition-case failure (nand2tetris-grade empty-directory) (user-error (cadr failure)))
                :to-match "\\`No \\.hdl files in "))))

  (it "signals a user-error when node is not in exec-path"
    (nand2tetris-tests--with-bundle
      (ert-with-temp-directory directory
        (make-empty-file (expand-file-name "Not.hdl" directory))
        (let ((exec-path nil))
          (expect (condition-case failure (nand2tetris-grade directory) (user-error (cadr failure)))
                  :to-match "\\`Cannot find node in ")))))

  (it "refuses a remote directory, which the simulator bundle on this machine cannot read"
    (spy-on 'compilation-start)
    (spy-on 'file-remote-p :and-return-value "/ssh:host:")
    (nand2tetris-tests--with-bundle
      (expect (nand2tetris-grade "/chips/") :to-throw 'user-error))
    (expect 'compilation-start :not :to-have-been-called))

  (it "offers to save buffers, then runs the bundle's grade command in grade mode inside the directory"
    (ert-with-temp-directory directory
      (make-empty-file (expand-file-name "Not.hdl" directory))
      (spy-on 'compilation-start)
      (spy-on 'save-some-buffers)
      (spy-on 'nand2tetris--bundle :and-return-value "/bundle/nand2tetris.js")
      (spy-on 'executable-find :and-call-fake
              (lambda (program &optional _remote) (concat "/bin/" program)))
      (nand2tetris-grade directory)
      (expect 'save-some-buffers :to-have-been-called)
      (expect 'compilation-start :to-have-been-called-with
              (format "/bin/node /bundle/nand2tetris.js grade %s" (file-name-as-directory directory))
              #'nand2tetris-grade-mode)))

  (it "grades the current directory interactively, and asks for one with a prefix argument"
    (ert-with-temp-directory directory
      (ert-with-temp-directory other-directory
        (make-empty-file (expand-file-name "Not.hdl" directory))
        (make-empty-file (expand-file-name "Not.hdl" other-directory))
        (spy-on 'compilation-start)
        (spy-on 'save-some-buffers)
        (spy-on 'nand2tetris--bundle :and-return-value "/bundle/nand2tetris.js")
        (spy-on 'executable-find :and-call-fake
                (lambda (program &optional _remote) (concat "/bin/" program)))
        (spy-on 'read-directory-name :and-return-value other-directory)
        (let ((default-directory (file-name-as-directory directory)))
          (call-interactively #'nand2tetris-grade)
          (let ((current-prefix-arg '(4)))
            (call-interactively #'nand2tetris-grade)))
        (expect (car (spy-calls-args-for 'compilation-start 0))
                :to-equal (format "/bin/node /bundle/nand2tetris.js grade %s"
                                  (file-name-as-directory directory)))
        (expect (car (spy-calls-args-for 'compilation-start 1))
                :to-equal (format "/bin/node /bundle/nand2tetris.js grade %s"
                                  (file-name-as-directory other-directory)))))))

;;; Installation

(describe "nand2tetris-install"

  (it "signals a user-error naming every missing executable"
    (let ((exec-path nil)
          (text-quoting-style 'grave))
      (expect (nand2tetris-install)
              :to-throw 'user-error '("Cannot find git, npm, node, mktemp in `exec-path'"))))

  (it "builds the pinned commit with this package's entry point, in a clone the command creates and removes"
    (let (captured-command captured-environment)
      (spy-on 'compilation-start :and-call-fake
              (lambda (command &rest _)
                (setq captured-command command
                      captured-environment compilation-environment)))
      (spy-on 'executable-find :and-call-fake
              (lambda (program &optional _remote) (concat "/opt/tools/" program)))
      (let ((nand2tetris-bundle "~/bundle/nand2tetris.js"))
        (nand2tetris-install))
      (expect (car captured-environment) :to-match "^PATH=/opt/tools/:")
      (expect captured-command :to-match
              (concat "^clone=\\$(mktemp -d) && cd \"\\$clone\" && git init --quiet"
                      " && git fetch --quiet --depth 1 https\\\\://github.com/nand2tetris/web-ide "
                      nand2tetris-repository-commit
                      " && git checkout --quiet FETCH_HEAD && npm ci && "))
      (expect nand2tetris-repository-commit :to-match "\\`[0-9a-f]\\{40\\}\\'")
      (expect captured-command :to-match
              " && npm run build -w projects && npm run build -w runner && npm run build -w simulator && node_modules/")
      (expect captured-command :to-match
              (concat " && node_modules/.bin/esbuild --bundle --platform=node --format=esm "
                      (regexp-quote (shell-quote-argument (concat "--banner:js=" (nand2tetris--bundle-banner))))
                      " --outfile=" (regexp-quote (expand-file-name "~/bundle/nand2tetris.js"))
                      " < " (regexp-quote nand2tetris--entry-point)
                      " && rm -rf \"\\$clone\"$"))
      (expect (file-name-nondirectory nand2tetris--entry-point) :to-equal "nand2tetris.mjs")
      (expect (file-exists-p nand2tetris--entry-point) :to-be-truthy)
      (expect (spy-calls-args-for 'compilation-start 0) :to-contain #'nand2tetris-install-mode)))

  (it "reports where the simulator bundle was installed, and only after a successful build"
    (spy-on 'message)
    (let ((nand2tetris-bundle "~/bundle/nand2tetris.js"))
      (nand2tetris--report-install nil "finished\n")
      (nand2tetris--report-install nil "exited abnormally with code 1\n"))
    (expect 'message :to-have-been-called-times 1)
    (expect 'message :to-have-been-called-with
            "Installed the simulator bundle at %s" "~/bundle/nand2tetris.js")))

;;; nand2tetris-tests.el ends here
