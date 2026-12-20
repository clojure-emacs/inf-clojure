;;; inf-clojure-tests.el --- Tests for Inf-Clojure -*- lexical-binding: t; -*-
;;
;; Copyright © 2014-2026 Bozhidar Batsov

;; Authors: Bozhidar Batsov <bozhidar@batsov.dev>
;;          Andrea Richiardi <a.richiardi.work@gmail.com>

;; This file is not part of GNU Emacs.

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Tests for inf-clojure.

;;; Code:

(message "Running tests on Emacs %s" emacs-version)

(require 'buttercup)
(require 'assess) ;; requires Emacs 26, due to a dependency on seq.el
(require 'inf-clojure)

(cl-defmacro ict-with-assess-buffers ((&rest varlist) &body body)
  `(assess-with-temp-buffers (,@varlist)
                             (clojure-mode)
                             (inf-clojure-minor-mode)
                             ,@body))

(defun ict-bounds-string (bounds)
  (buffer-substring (car bounds) (cdr bounds)))

(describe "inf-clojure--kw-to-symbol"
  (it "returns symbol form of the given keyword"
    (expect (inf-clojure--kw-to-symbol "symbol") :to-equal "symbol")
    (expect (inf-clojure--kw-to-symbol ":clj.core/str") :to-equal "clj.core/str")
    (expect (inf-clojure--kw-to-symbol "::keyword") :to-equal "keyword")
    (expect (inf-clojure--kw-to-symbol nil) :to-equal nil)))

(describe "completion bounds at point"
  (it "computes bounds for plain-text"
    (ict-with-assess-buffers
     ((a (insert "plain-text")))
     (with-current-buffer a
       (expect (ict-bounds-string (inf-clojure-completion-bounds-of-expr-at-point))
               :to-equal "plain-text"))))

  (it "computes bounds for @deref"
    (ict-with-assess-buffers
     ((a (insert "@deref")))
     (with-current-buffer a
       (expect (ict-bounds-string (inf-clojure-completion-bounds-of-expr-at-point))
               :to-equal "deref"))))

  (it "computes bounds for ^:keyword"
    (ict-with-assess-buffers
     ((a (insert "^:keyword")))
     (with-current-buffer a
       (expect (ict-bounds-string (inf-clojure-completion-bounds-of-expr-at-point))
               :to-equal ":keyword"))))

  (it "computes bounds for ::keyword"
    (ict-with-assess-buffers
     ((a (insert "::keyword")))
     (with-current-buffer a
       (expect (ict-bounds-string (inf-clojure-completion-bounds-of-expr-at-point))
               :to-equal "::keyword"))))

  (it "computes bounds for [^:keyword (combined break chars and keyword)"
    (ict-with-assess-buffers
     ((a (insert "[^:keyword")))
     (with-current-buffer a
       (expect (ict-bounds-string (inf-clojure-completion-bounds-of-expr-at-point))
               :to-equal ":keyword"))))

  (it "computes no bounds for point directly after a break expression"
    (ict-with-assess-buffers
     ((a (insert "@")))
     (with-current-buffer a
       (expect (inf-clojure-completion-bounds-of-expr-at-point)
               :to-be nil))))

  (it "computes bounds for [symbol"
    (ict-with-assess-buffers
     ((a (insert "[symbol")))
     (with-current-buffer a
       (expect (ict-bounds-string (inf-clojure-completion-bounds-of-expr-at-point))
               :to-equal "symbol"))))

  (it "computes bounds for (@deref (multiple break chars)"
    (ict-with-assess-buffers
     ((a (insert "(@deref")))
     (with-current-buffer a
       (expect (ict-bounds-string (inf-clojure-completion-bounds-of-expr-at-point))
               :to-equal "deref")))))

(describe "inf-clojure--sanitize-command"
  (it "sanitizes the command correctly"
    (expect (inf-clojure--sanitize-command "(doc println)") :to-equal "(doc println)\n"))

  (it "trims newline at the right of a command"
    (expect (inf-clojure--sanitize-command "(doc println)\n\n\n\n") :to-equal "(doc println)\n"))

  (it "removes the last trailing newline if requested"
    (expect (inf-clojure--sanitize-command "(doc println)\n\n\n\n" t) :to-equal "(doc println)"))

  (it "returns empty string when the command is empty"
    (expect (inf-clojure--sanitize-command "   ") :to-equal ""))

  (it "only removes whitespace at the end of the command - fix 152"
    (expect (inf-clojure--sanitize-command "1   5") :to-equal "1   5\n")))

(describe "inf-clojure--send-string"
  (before-each
    (spy-on 'comint-send-string)
    (spy-on 'process-mark :and-call-fake (lambda (_) (point-max-marker))))
  (it "sends the code with a single trailing newline"
    (with-temp-buffer
      (spy-on 'process-buffer :and-return-value (current-buffer))
      (inf-clojure--send-string 'proc "(+ 1 2)\n\n")
      (expect 'comint-send-string :to-have-been-called-with 'proc "(+ 1 2)\n")))
  (it "doesn't count blank code as an evaluation"
    (with-temp-buffer
      (spy-on 'process-buffer :and-return-value (current-buffer))
      (inf-clojure--send-string 'proc "  ")
      (expect 'comint-send-string :to-have-been-called-with 'proc "")
      (expect inf-clojure--last-send-marker :to-be nil))))

(describe "inf-clojure--input-sender"
  (before-each
    (spy-on 'comint-send-string)
    (spy-on 'inf-clojure--send-string))
  (it "sends an empty line for blank input, so the REPL prints a prompt"
    (inf-clojure--input-sender 'proc "")
    (expect 'comint-send-string :to-have-been-called-with 'proc "\n")
    (expect 'inf-clojure--send-string :not :to-have-been-called))
  (it "leaves the empty line out when comint is about to send EOF"
    (let ((comint-input-sender-no-newline t))
      (inf-clojure--input-sender 'proc ""))
    (expect 'comint-send-string :not :to-have-been-called))
  (it "sends everything else like code from a source buffer"
    (inf-clojure--input-sender 'proc "(+ 1 2)")
    (expect 'inf-clojure--send-string :to-have-been-called-with 'proc "(+ 1 2)")))

(describe "inf-clojure-socket-filter"
  (it "runs the connect callback for the first prompt only"
    (with-temp-buffer
      (let ((calls 0))
        (spy-on 'process-buffer :and-return-value (current-buffer))
        (setq-local inf-clojure-socket-callback (lambda () (setq calls (1+ calls))))
        (inf-clojure-socket-filter 'proc "Starting...\n")
        (expect calls :to-equal 0)
        (inf-clojure-socket-filter 'proc "user=> ")
        (inf-clojure-socket-filter 'proc "user=> ")
        (expect calls :to-equal 1)
        (expect (buffer-string) :to-equal "Starting...\nuser=> user=> "))))
  (it "copes with the server buffer being gone"
    (let ((buffer (generate-new-buffer "gone")))
      (kill-buffer buffer)
      (spy-on 'process-buffer :and-return-value buffer)
      (expect (inf-clojure-socket-filter 'proc "user=> ") :not :to-throw))))

(describe "inf-clojure-process-connection-type"
  :var (repl)
  (before-each
    (setq repl nil)
    (spy-on 'pop-to-buffer))
  (after-each
    (when (buffer-live-p repl)
      (let ((kill-buffer-query-functions nil))
        (kill-buffer repl))))
  (it "starts the REPL on a pipe when asked to"
    (let ((inf-clojure-buffer nil)
          (inf-clojure-custom-repl-type 'clojure)
          (inf-clojure-custom-repl-name "pipe-repl")
          (process-connection-type t)
          (inf-clojure-process-connection-type 'pipe))
      (setq repl (get-buffer (inf-clojure "cat")))
      (expect (process-tty-name (get-buffer-process repl)) :to-be nil)))
  (it "starts the REPL on a pty when asked to"
    (assume (not (eq system-type 'windows-nt)) "No ptys on Windows")
    (let ((inf-clojure-buffer nil)
          (inf-clojure-custom-repl-type 'clojure)
          (inf-clojure-custom-repl-name "pty-repl")
          (process-connection-type nil)
          (inf-clojure-process-connection-type 'pty))
      (setq repl (get-buffer (inf-clojure "cat")))
      (expect (process-tty-name (get-buffer-process repl)) :to-be-truthy)))
  (it "starts the REPL on a pipe by default"
    (let ((inf-clojure-buffer nil)
          (inf-clojure-custom-repl-type 'clojure)
          (inf-clojure-custom-repl-name "default-repl")
          (process-connection-type t))
      (setq repl (get-buffer (inf-clojure "cat")))
      (expect (process-tty-name (get-buffer-process repl)) :to-be nil)))
  (it "goes with `process-connection-type' when set to nil"
    (assume (not (eq system-type 'windows-nt)) "No ptys on Windows")
    (let ((inf-clojure-buffer nil)
          (inf-clojure-custom-repl-type 'clojure)
          (inf-clojure-custom-repl-name "emacs-default-repl")
          (process-connection-type t)
          (inf-clojure-process-connection-type nil))
      (setq repl (get-buffer (inf-clojure "cat")))
      (expect (process-tty-name (get-buffer-process repl)) :to-be-truthy))))

(describe "inf-clojure--forms-without-newlines"
  (it "removes newlines between toplevel forms"
    (expect (inf-clojure--forms-without-newlines
             "(def foo 3)\n\n\n(def bar 4)")
            :to-equal "(def foo 3)\n(def bar 4)"))
  (it "doesn't remove newlines inside forms or strings"
    (expect (inf-clojure--forms-without-newlines
             "

(defn foo []

  :foo)


(def thing \"this

is a string\")

(defn bar [])")
            ;; note no leading newline, newlines inside defn remain,
            ;; newlines inside string remain
            :to-equal "(defn foo []

  :foo)
(def thing \"this

is a string\")
(defn bar [])")))


(describe "inf-clojure-eval-buffer"
  (it "sends the whole buffer and keeps the narrowing"
    (ict-with-assess-buffers
     ((a (insert "(def a 1)\n(def b 2)\n")))
     (with-current-buffer a
       (spy-on 'inf-clojure-eval-region)
       (narrow-to-region 1 10)
       (inf-clojure-eval-buffer)
       (expect 'inf-clojure-eval-region :to-have-been-called-with 1 21 nil)
       (expect (buffer-narrowed-p) :to-be-truthy)))))

(describe "inf-clojure--forms-without-newlines whitespace handling"
  (it "leaves whitespace inside string literals alone"
    (expect (inf-clojure--forms-without-newlines "(def s \"a  \n\tb\")")
            :to-equal "(def s \"a  \n\tb\")"))
  (it "leaves a string that directly follows another form alone"
    (expect (inf-clojure--forms-without-newlines "(foo)\"  x\"\n")
            :to-equal "(foo)\"  x\""))
  (it "keeps adjacent forms intact"
    (expect (inf-clojure--forms-without-newlines "(def x 1)(def y 2)")
            :to-equal "(def x 1)(def y 2)"))
  (it "removes blank lines that contain only whitespace"
    (expect (inf-clojure--forms-without-newlines "(def a 1)\n  \n\t\n(def b 2)")
            :to-equal "(def a 1)\n(def b 2)")))

(describe "inf-clojure-minor-mode"
  (it "adds its completion and eldoc functions buffer-locally"
    (with-temp-buffer
      (inf-clojure-minor-mode 1)
      (expect (memq #'inf-clojure-completion-at-point completion-at-point-functions)
              :to-be-truthy)
      (expect (memq #'inf-clojure-eldoc eldoc-documentation-functions)
              :to-be-truthy)
      ;; functions added to the global hook later must still run
      (expect (memq t completion-at-point-functions) :to-be-truthy)
      (expect (memq #'inf-clojure-completion-at-point
                    (default-value 'completion-at-point-functions))
              :to-be nil)))
  (it "removes them again when turned off"
    (with-temp-buffer
      (inf-clojure-minor-mode 1)
      (inf-clojure-minor-mode -1)
      (expect (memq #'inf-clojure-completion-at-point completion-at-point-functions)
              :to-be nil)
      (expect (memq #'inf-clojure-eldoc eldoc-documentation-functions)
              :to-be nil)))
  (it "leaves the REPL buffer's own functions in place when turned off there"
    (with-temp-buffer
      (let ((inf-clojure-auto-mode nil))
        (inf-clojure-mode))
      (inf-clojure-minor-mode 1)
      (inf-clojure-minor-mode -1)
      (expect (memq #'inf-clojure-completion-at-point completion-at-point-functions)
              :to-be-truthy)
      (expect (memq #'inf-clojure-eldoc eldoc-documentation-functions)
              :to-be-truthy))))

(describe "inf-clojure--update-feature"
  (it "updates new forms correctly"
    (let ((inf-clojure-repl-features (inf-clojure--update-feature 'cljs 'doc "new doc")))
      (expect (inf-clojure--get-feature 'cljs 'doc nil)
              :to-equal "new doc")))
  (describe "if the repl type is unknown"
    (it "signals an error"
      (expect (inf-clojure--update-feature 'not-found 'doc "new doc")
              :to-throw))))

(describe "inf-clojure--merge-repl-features"
  (it "merges overrides onto a base alist"
    (let ((base '((a . "base-a") (b . "base-b") (c . "base-c")))
          (overrides '((b . "override-b"))))
      (expect (inf-clojure--merge-repl-features base overrides)
              :to-equal '((b . "override-b") (a . "base-a") (c . "base-c")))))
  (it "preserves the base when overrides are empty"
    (let ((base '((a . "base-a") (b . "base-b"))))
      (expect (inf-clojure--merge-repl-features base nil)
              :to-equal base))))

(describe "inf-clojure-repl-features"
  (it "provides all base features for clojure-family REPL types"
    (let ((base-features '(load doc source apropos ns-vars set-ns
                                macroexpand macroexpand-1 arglists
                                reload reload-all var-meta)))
      (dolist (repl-type '(clojure clojure-clr babashka node-babashka))
        (dolist (feature base-features)
          (expect (inf-clojure--get-feature repl-type feature nil)
                  :not :to-be nil)))))
  (it "gives node-babashka the same features as babashka"
    (let ((bb-features (alist-get 'babashka inf-clojure-repl-features))
          (nbb-features (alist-get 'node-babashka inf-clojure-repl-features)))
      (expect bb-features :to-equal nbb-features)))
  (it "has features for every REPL type a startup form can select"
    (dolist (type (mapcar #'car (append inf-clojure-startup-forms
                                        inf-clojure-socket-repl-startup-forms)))
      (expect (alist-get type inf-clojure-repl-features) :not :to-be nil)))
  (it "passes the symbol to the JVM arglists forms as a string"
    ;; A quoted symbol would let a half-typed one like str/ break the reader
    ;; before the try form gets a chance to catch anything.
    (dolist (repl-type '(clojure clojure-clr babashka))
      (expect (format (inf-clojure--get-feature repl-type 'arglists nil) "str/")
              :to-match "\"str/\" clojure.core/read-string")))
  (it "shares arglists across JVM REPL types"
    (let ((clj-arglists (inf-clojure--get-feature 'clojure 'arglists nil))
          (bb-arglists (inf-clojure--get-feature 'babashka 'arglists nil)))
      (expect clj-arglists :to-equal bb-arglists)))
  (it "provides reload, reload-all and var-meta for all REPL types"
    (dolist (repl-type '(clojure clojure-clr babashka node-babashka cljs planck joker))
      (expect (inf-clojure--get-feature repl-type 'reload nil)
              :not :to-be nil)
      (expect (inf-clojure--get-feature repl-type 'reload-all nil)
              :not :to-be nil)
      (expect (inf-clojure--get-feature repl-type 'var-meta nil)
              :not :to-be nil)))
  (it "uses a different arglists catch clause for CLR REPL types"
    (let ((clj-arglists (inf-clojure--get-feature 'clojure 'arglists nil))
          (clr-arglists (inf-clojure--get-feature 'clojure-clr 'arglists nil)))
      (expect clj-arglists :not :to-equal clr-arglists)
      (expect clr-arglists :to-match "Exception"))))

(describe "inf-clojure--get-feature"
  (it "returns the feature form for a known repl type and feature"
    (expect (inf-clojure--get-feature 'clojure 'doc nil)
            :to-equal "(clojure.repl/doc %s)"))
  (it "returns nil for a missing feature when no-error is truthy"
    (expect (inf-clojure--get-feature 'joker 'source t)
            :to-be nil))
  (it "signals an error for a missing feature when no-error is nil"
    (expect (inf-clojure--get-feature 'joker 'source nil)
            :to-throw)))

;; The spies stand in for the process handling.
(describe "inf-clojure-restart"
  :var (started-with-type started-in)
  (before-each
    (setq started-with-type nil started-in nil)
    (spy-on 'inf-clojure-quit)
    ;; Like `inf-clojure', the stand-ins return the name of a buffer.
    (spy-on 'call-interactively :and-call-fake (lambda (&rest _) (buffer-name)))
    (spy-on 'inf-clojure :and-call-fake
            (lambda (&rest _)
              (setq started-with-type inf-clojure-custom-repl-type
                    started-in default-directory)
              (buffer-name))))
  (it "starts the REPL again with the same command, type and directory"
    ;; The old buffer isn't really killed here, so its name stays taken.
    (spy-on 'rename-buffer)
    (with-temp-buffer
      (setq-local inf-clojure--startup-command "clojure -M:dev"
                  inf-clojure-repl-type 'cljs
                  default-directory "/some/project/")
      (let ((repl (current-buffer)))
        (with-temp-buffer
          (inf-clojure-restart repl)))
      (expect 'inf-clojure-quit :to-have-been-called)
      (expect 'inf-clojure :to-have-been-called-with "clojure -M:dev")
      (expect started-with-type :to-be 'cljs)
      (expect started-in :to-equal "/some/project/")
      (expect 'call-interactively :not :to-have-been-called)))
  (it "asks for the command with a prefix argument"
    (with-temp-buffer
      (setq-local inf-clojure--startup-command "clojure")
      (let ((current-prefix-arg '(4)))
        (inf-clojure-restart (current-buffer)))
      (expect 'inf-clojure :not :to-have-been-called)
      (expect 'call-interactively :to-have-been-called-with #'inf-clojure)))
  (it "asks for the command when it isn't known"
    (with-temp-buffer
      (inf-clojure-restart (current-buffer))
      (expect 'call-interactively :to-have-been-called-with #'inf-clojure)))
  (it "asks for the command when the REPL owns its socket server"
    (with-temp-buffer
      (setq-local inf-clojure--startup-command '("localhost" . 5555)
                  inf-clojure-socket-buffer (current-buffer))
      (inf-clojure-restart (current-buffer))
      (expect 'inf-clojure :not :to-have-been-called)
      (expect 'call-interactively :to-have-been-called-with #'inf-clojure))))

(describe "restarting a live REPL"
  :var (repl other)
  (before-each
    (spy-on 'pop-to-buffer)
    (spy-on 'pop-to-buffer-same-window)
    (let ((inf-clojure-custom-repl-type 'cljs)
          (inf-clojure-custom-repl-name nil))
      (setq repl (get-buffer (inf-clojure "cat")))
      (with-current-buffer repl (rename-buffer "*my-repl*"))
      (setq other (get-buffer (inf-clojure "cat")))))
  (after-each
    (let ((kill-buffer-query-functions nil))
      (dolist (buffer (list other "*my-repl*"))
        (when (get-buffer buffer)
          (kill-buffer buffer)))))
  (it "records the command the REPL was started with"
    (expect (buffer-local-value 'inf-clojure--startup-command repl)
            :to-equal "cat"))
  (it "brings a renamed REPL back under its name and leaves others alone"
    (let ((other-name (buffer-name other))
          (inf-clojure-custom-repl-type nil)
          (kill-buffer-query-functions nil))
      (with-current-buffer repl
        (inf-clojure-restart repl))
      (expect (buffer-live-p repl) :to-be nil)
      (expect (buffer-name other) :to-equal other-name)
      (with-current-buffer "*my-repl*"
        (expect (process-live-p (get-buffer-process (current-buffer)))
                :to-be-truthy)
        (expect inf-clojure--startup-command :to-equal "cat")
        (expect inf-clojure-repl-type :to-be 'cljs)))))

(describe "inf-clojure--project-name"
  (it "extracts the final path segment"
    (expect (inf-clojure--project-name "/home/user/projects/my-app")
            :to-equal "my-app"))
  (it "handles trailing slashes"
    (expect (inf-clojure--project-name "/home/user/projects/my-app/")
            :to-equal "my-app")))

(describe "inf-clojure-preoutput-filter"
  (it "passes through output when not filtering"
    (let ((inf-clojure--filtering-output nil)
          (last-command 'self-insert-command))
      (expect (inf-clojure-preoutput-filter "hello") :to-equal "hello")))
  (it "prepends a newline only to the first chunk of inf-clojure command output"
    (let ((inf-clojure--filtering-output nil)
          (inf-clojure--output-pending-newline nil)
          (this-command 'inf-clojure-eval-last-sexp)
          (inf-clojure-prompt "^[^=> \n]+=> *"))
      ;; First chunk: should get newline prefix
      (expect (inf-clojure-preoutput-filter "result")
              :to-equal "\nresult")
      ;; Second chunk: no newline prefix
      (expect (inf-clojure-preoutput-filter " more")
              :to-equal " more")))
  (it "stops filtering when a prompt is detected"
    (let ((inf-clojure--filtering-output t)
          (inf-clojure--output-pending-newline nil)
          (inf-clojure-prompt "^[^=> \n]+=> *"))
      (inf-clojure-preoutput-filter "\nuser=> ")
      (expect inf-clojure--filtering-output :to-be nil)))
  (it "removes subprompts from filtered output"
    (let ((inf-clojure--filtering-output t)
          (inf-clojure--output-pending-newline nil)
          (inf-clojure-subprompt " *#_=> *"))
      (expect (inf-clojure-preoutput-filter "foo #_=> bar")
              :to-equal "foobar"))))

(describe "inf-clojure-remove-subprompts"
  (it "removes subprompts from a string"
    (expect (inf-clojure-remove-subprompts "foo #_=> bar")
            :to-equal "foobar"))
  (it "returns unchanged string when no subprompts"
    (expect (inf-clojure-remove-subprompts "hello world")
            :to-equal "hello world")))

(describe "inf-clojure--escape-string"
  (it "leaves ordinary symbols alone"
    (expect (inf-clojure--escape-string "clojure.string/join")
            :to-equal "clojure.string/join"))
  (it "escapes backslashes and double quotes"
    (expect (inf-clojure--escape-string "\\a\"b")
            :to-equal "\\\\a\\\"b")))

(describe "inf-clojure--process-response"
  (it "strips ANSI escape sequences from the response"
    (with-temp-buffer
      (let ((repl-buffer (current-buffer)))
        (spy-on 'process-buffer :and-return-value repl-buffer)
        (spy-on 'inf-clojure--busy-p :and-return-value nil)
        (spy-on 'comint-redirect-send-command-to-process
                :and-call-fake
                (lambda (&rest _)
                  (with-current-buffer repl-buffer
                    (setq-local comint-redirect-completed t))
                  (with-current-buffer inf-clojure--redirect-buffer-name
                    (insert "\e[32m([x] [x y])\e[0m\n\e["))))
        (expect (inf-clojure--process-response "(arglists)" 'proc "(" ")")
                :to-equal "([x] [x y])")
        ;; A cut off escape sequence mustn't eat into the next response.
        (expect (inf-clojure--process-response "(arglists)" 'proc "(" ")")
                :to-equal "([x] [x y])"))))
  (it "gives the output back to the REPL when the process doesn't answer"
    (with-temp-buffer
      (let ((repl-buffer (current-buffer)))
        (spy-on 'process-buffer :and-return-value repl-buffer)
        (spy-on 'comint-redirect-send-command-to-process
                :and-call-fake
                (lambda (&rest _)
                  (with-current-buffer repl-buffer
                    (setq-local comint-redirect-completed nil))
                  (with-current-buffer inf-clojure--redirect-buffer-name
                    (insert "output of a running eval\n"))))
        (spy-on 'accept-process-output :and-return-value nil)
        (spy-on 'process-live-p :and-return-value t)
        (spy-on 'inf-clojure--busy-p :and-return-value nil)
        (spy-on 'comint-redirect-cleanup
                :and-call-fake
                (lambda () (setq-local comint-redirect-completed t)))
        (spy-on 'comint-output-filter)
        (expect (inf-clojure--process-response "(+ 1 2)" 'fake-proc) :to-be nil)
        (expect 'comint-redirect-cleanup :to-have-been-called)
        (expect 'comint-output-filter
                :to-have-been-called-with 'fake-proc "output of a running eval\n"))))
  (it "doesn't send anything while the REPL is busy"
    (spy-on 'inf-clojure--busy-p :and-return-value t)
    (spy-on 'comint-redirect-send-command-to-process)
    (expect (inf-clojure--process-response "(+ 1 2)" 'fake-proc) :to-be nil)
    (expect 'comint-redirect-send-command-to-process :not :to-have-been-called)))

(describe "inf-clojure--busy-p"
  :var (pmark)
  (before-each
    (spy-on 'process-buffer :and-call-fake (lambda (_) (current-buffer)))
    (spy-on 'process-mark :and-call-fake (lambda (_) pmark)))
  (it "is nil when nothing has been sent yet"
    (with-temp-buffer
      (insert "user=> ")
      (setq pmark (point-marker))
      (expect (inf-clojure--busy-p 'fake-proc) :to-be nil)))
  (it "is non-nil until a prompt follows the code that was sent"
    (with-temp-buffer
      (insert "user=> ")
      (setq pmark (point-marker))
      (setq inf-clojure--last-send-marker (copy-marker pmark))
      (expect (inf-clojure--busy-p 'fake-proc) :to-be-truthy)
      (insert "still printing")
      (set-marker pmark (point))
      (expect (inf-clojure--busy-p 'fake-proc) :to-be-truthy)
      (insert "\n:done\nuser=> ")
      (set-marker pmark (point))
      (expect (inf-clojure--busy-p 'fake-proc) :to-be nil))))

(describe "inf-clojure--nil-string-match-p"
  (it "matches the string nil"
    (expect (inf-clojure--nil-string-match-p "nil") :to-be-truthy))
  (it "matches nil with surrounding whitespace"
    (expect (inf-clojure--nil-string-match-p "  nil  ") :to-be-truthy)
    (expect (inf-clojure--nil-string-match-p "nil\n") :to-be-truthy))
  (it "does not match nil as part of a larger word"
    (expect (inf-clojure--nil-string-match-p "not-nil") :not :to-be-truthy)
    (expect (inf-clojure--nil-string-match-p "nilable") :not :to-be-truthy)))

(describe "inf-clojure--some"
  (it "returns nil for nil"
    (expect (inf-clojure--some nil) :to-be nil))
  (it "returns nil for the string nil"
    (expect (inf-clojure--some "nil") :to-be nil)
    (expect (inf-clojure--some " nil ") :to-be nil))
  (it "returns data for non-nil values"
    (expect (inf-clojure--some "([x] [x y])") :to-equal "([x] [x y])")
    (expect (inf-clojure--some 42) :to-equal 42)
    (expect (inf-clojure--some "") :to-equal "")))

(describe "inf-clojure--list-or-nil"
  (it "returns a list unchanged"
    (expect (inf-clojure--list-or-nil '("a" "b")) :to-equal '("a" "b")))
  (it "returns nil for the empty list"
    ;; Note: nil IS a list in elisp, so (listp nil) => t
    (expect (inf-clojure--list-or-nil nil) :to-be nil))
  (it "returns nil for non-list data"
    (expect (inf-clojure--list-or-nil "string") :to-be nil)
    (expect (inf-clojure--list-or-nil 42) :to-be nil)))

(describe "inf-clojure--read-or-nil"
  (it "reads a lisp form from a string"
    (expect (inf-clojure--read-or-nil "([x] [x y])") :to-equal '([x] [x y])))
  (it "returns nil for the string nil"
    (expect (inf-clojure--read-or-nil "nil") :to-be nil))
  (it "returns nil for nil input"
    (expect (inf-clojure--read-or-nil nil) :to-be nil))
  (it "returns nil for unparseable input"
    (expect (inf-clojure--read-or-nil ")") :to-be nil))
  (it "reads only the first sexp"
    (expect (inf-clojure--read-or-nil "(a b) (c d)") :to-equal '(a b))))

(describe "inf-clojure-list-completions"
  (it "parses a list of completion strings"
    (expect (inf-clojure-list-completions "(\"defn\" \"def\" \"defmacro\")")
            :to-equal '("defn" "def" "defmacro")))
  (it "returns nil for nil response"
    (expect (inf-clojure-list-completions "nil") :to-be nil))
  (it "returns nil for non-list response"
    (expect (inf-clojure-list-completions "42") :to-be nil)))

(describe "completion without a REPL"
  (it "makes inf-clojure-completion-at-point return nil"
    (ict-with-assess-buffers
     ((a (insert "(ma")))
     (with-current-buffer a
       (let ((inf-clojure-buffer nil))
         (expect (inf-clojure-completion-at-point) :to-be nil)))))
  (it "makes inf-clojure-completions return nil"
    (let ((inf-clojure-buffer nil))
      (expect (inf-clojure-completions "ma") :to-be nil))))

(describe "inf-clojure--wrap-for-ns"
  (it "returns code unchanged when inf-clojure-eval-ns-aware is nil"
    (let ((inf-clojure-eval-ns-aware nil))
      (ict-with-assess-buffers
       ((a (insert "(ns my.app)\n(+ 1 2)")))
       (with-current-buffer a
         (expect (inf-clojure--wrap-for-ns "(+ 1 2)") :to-equal "(+ 1 2)")))))
  (it "wraps code with binding when inf-clojure-eval-ns-aware is non-nil"
    (let ((inf-clojure-eval-ns-aware t))
      (ict-with-assess-buffers
       ((a (insert "(ns myapp)\n(+ 1 2)")))
       (with-current-buffer a
         (expect (inf-clojure--wrap-for-ns "(+ 1 2)")
                 :to-equal "(binding [*ns* (find-ns 'myapp)] (eval '(do (+ 1 2)\n)))")))))
  (it "keeps a trailing comment from swallowing the closing parens"
    (let ((inf-clojure-eval-ns-aware t))
      (ict-with-assess-buffers
       ((a (insert "(ns myapp)\n(+ 1 2) ; add")))
       (with-current-buffer a
         (expect (inf-clojure--wrap-for-ns
                  (inf-clojure--forms-without-newlines "(+ 1 2) ; add"))
                 :to-equal "(binding [*ns* (find-ns 'myapp)] (eval '(do (+ 1 2) ; add\n)))")))))
  (it "returns code unchanged when no namespace is detected"
    (let ((inf-clojure-eval-ns-aware t))
      (ict-with-assess-buffers
       ((a (insert "(+ 1 2)")))
       (with-current-buffer a
         (expect (inf-clojure--wrap-for-ns "(+ 1 2)") :to-equal "(+ 1 2)"))))))

(describe "inf-clojure--string-boundaries"
  (it "returns full string bounds when no regexps given"
    (expect (inf-clojure--string-boundaries "hello" "=>")
            :to-equal '(0 5 5)))
  (it "finds prompt position"
    (expect (inf-clojure--string-boundaries "result\nuser=>" "=>")
            :to-equal '(0 13 11)))
  (it "respects beg-regexp and end-regexp"
    (expect (inf-clojure--string-boundaries "foo(bar)baz" "=>" "(" ")")
            :to-equal '(3 8 11))))

(describe "inf-clojure-symbol-at-point"
  (it "returns the symbol under point"
    (ict-with-assess-buffers
     ((a (insert "map")))
     (with-current-buffer a
       (goto-char 2)
       (expect (inf-clojure-symbol-at-point) :to-equal "map"))))
  (it "returns empty string when no symbol at point"
    (ict-with-assess-buffers
     ((a (insert " ")))
     (with-current-buffer a
       (expect (inf-clojure-symbol-at-point) :to-equal ""))))
  (it "returns a hyphenated symbol"
    (ict-with-assess-buffers
     ((a (insert "my-function")))
     (with-current-buffer a
       (goto-char 5)
       (expect (inf-clojure-symbol-at-point) :to-equal "my-function")))))

(describe "inf-clojure-fn-called-at-pt"
  (it "returns the function name inside a call"
    (ict-with-assess-buffers
     ((a (insert "(map inc [1 2 3])")))
     (with-current-buffer a
       (goto-char 10)
       (expect (inf-clojure-fn-called-at-pt) :to-equal 'map))))
  (it "returns nil when not in a list"
    (ict-with-assess-buffers
     ((a (insert "foo")))
     (with-current-buffer a
       (expect (inf-clojure-fn-called-at-pt) :to-be nil))))
  (it "returns nil when car is not a symbol"
    (ict-with-assess-buffers
     ((a (insert "(42 foo)")))
     (with-current-buffer a
       (goto-char 5)
       (expect (inf-clojure-fn-called-at-pt) :to-be nil)))))

(describe "inf-clojure-input-filter"
  (it "rejects blank input"
    (expect (inf-clojure-input-filter "   ") :to-be nil))
  (it "rejects single-letter keywords"
    (expect (inf-clojure-input-filter ":a") :to-be nil))
  (it "accepts normal expressions"
    (expect (inf-clojure-input-filter "(+ 1 2)") :to-be-truthy))
  (it "accepts multi-letter keywords"
    (expect (inf-clojure-input-filter ":foo") :to-be-truthy)))

(describe "inf-clojure--modeline-info"
  (it "returns 'no process' when inf-clojure-buffer is nil"
    (let ((inf-clojure-buffer nil))
      (expect (inf-clojure--modeline-info) :to-equal "no process")))
  (it "returns 'no process' when inf-clojure-buffer is a dead buffer"
    (let ((inf-clojure-buffer (generate-new-buffer " *dead*")))
      (kill-buffer inf-clojure-buffer)
      (expect (inf-clojure--modeline-info) :to-equal "no process"))))

(describe "inf-clojure-connected-p"
  (it "returns nil when inf-clojure-buffer is nil"
    (let ((inf-clojure-buffer nil))
      (expect (inf-clojure-connected-p) :to-be nil))))

(describe "inf-clojure--defun-at-point"
  (it "returns the text of the defun at point"
    (ict-with-assess-buffers
     ((a (insert "(defn foo [] :bar)")))
     (with-current-buffer a
       (goto-char 5)
       (expect (inf-clojure--defun-at-point) :to-equal "(defn foo [] :bar)"))))
  (it "returns bounds when requested"
    (ict-with-assess-buffers
     ((a (insert "(defn foo [] :bar)")))
     (with-current-buffer a
       (goto-char 5)
       (let ((bounds (inf-clojure--defun-at-point t)))
         (expect (car bounds) :to-equal 1)
         (expect (cdr bounds) :to-equal 19))))))

(describe "inf-clojure-eldoc-beginning-of-sexp"
  (it "returns 0 at the function name"
    (ict-with-assess-buffers
     ((a (insert "(map)")))
     (with-current-buffer a
       (goto-char 2)
       (expect (inf-clojure-eldoc-beginning-of-sexp) :to-equal 0))))
  (it "counts arguments correctly"
    (ict-with-assess-buffers
     ((a (insert "(map inc coll)")))
     (with-current-buffer a
       (goto-char 10)
       (expect (inf-clojure-eldoc-beginning-of-sexp) :to-equal 3)))))

(describe "inf-clojure-eldoc-info-in-current-sexp"
  (it "returns function name and argument index"
    (ict-with-assess-buffers
     ((a (insert "(map inc coll)")))
     (with-current-buffer a
       (goto-char 10)
       (expect (inf-clojure-eldoc-info-in-current-sexp)
               :to-equal '("map" 2)))))
  (it "returns nil inside a string"
    (ict-with-assess-buffers
     ((a (insert "(println \"hello\")")))
     (with-current-buffer a
       (goto-char 14)
       (expect (inf-clojure-eldoc-info-in-current-sexp) :to-be nil))))
  (it "returns nil inside a vector"
    (ict-with-assess-buffers
     ((a (insert "[foo bar]")))
     (with-current-buffer a
       (goto-char 5)
       (expect (inf-clojure-eldoc-info-in-current-sexp) :to-be nil)))))

(describe "inf-clojure-eldoc-format-thing"
  (it "propertizes with function-name face"
    (let ((result (inf-clojure-eldoc-format-thing "map")))
      (expect (get-text-property 0 'face result)
              :to-equal 'font-lock-function-name-face))))

;;; inf-clojure-tests.el ends here
