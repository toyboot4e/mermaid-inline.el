;;; mermaid-inline-test.el --- Tests of mermaid-inline -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'mermaid-inline)

(defconst mermaid-inline-test--text
  "intro\n\n```mermaid\ngraph LR\n  A --> B\n```\n\nbetween\n\n```mermaid\ngraph LR\n  C --> D\n```\n\nend\n")

(defmacro mermaid-inline-test--with (&rest body)
  "Run BODY in a buffer of two blocks with `mermaid-inline-mode', whose images render at once as overlays."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'mermaid-inline-render) (lambda (_code callback) (funcall callback "/image.png"))))
     (let ((mermaid-inline-show-function
            (lambda (beg end _png)
              (let ((ov (make-overlay beg end)))
                (overlay-put ov 'display "[image]")
                (list ov)))))
       (with-temp-buffer
         (insert mermaid-inline-test--text)
         (goto-char (point-max))
         (mermaid-inline-mode 1)
         ,@body))))

(defun mermaid-inline-test--images ()
  (length (mermaid-inline--overlays (point-min) (point-max))))

(defun mermaid-inline-test--command (fn)
  "Call FN as a command would, then run the commands' hook."
  (funcall fn)
  (run-hooks 'post-command-hook))

(defun mermaid-inline-test--to-fence (n)
  "Go to the start of the opening fence of the Nth block."
  (goto-char (point-min))
  (search-forward "```mermaid" nil nil n)
  (beginning-of-line))

(ert-deftest mermaid-inline-test-shows-each-block ()
  (mermaid-inline-test--with
    (should (= (mermaid-inline-test--images) 2))))

(ert-deftest mermaid-inline-test-reveals-only-the-block-at-point ()
  (mermaid-inline-test--with
    (mermaid-inline-test--command (lambda () (mermaid-inline-test--to-fence 1)))
    (should (= (mermaid-inline-test--images) 1))
    (mermaid-inline-test--command (lambda () (goto-char (point-max))))
    (should (= (mermaid-inline-test--images) 2))))

(ert-deftest mermaid-inline-test-enter-on-fence ()
  "Enter at the start of a block's first line once stopped the previews for good."
  (mermaid-inline-test--with
    (mermaid-inline-test--command (lambda () (mermaid-inline-test--to-fence 1)))
    (mermaid-inline-test--command #'newline)
    (should (memq #'mermaid-inline--post-command post-command-hook))
    (mermaid-inline-test--command (lambda () (goto-char (point-max))))
    (should (= (mermaid-inline-test--images) 2))))

(ert-deftest mermaid-inline-test-off-removes-images ()
  (mermaid-inline-test--with
    (mermaid-inline-mode -1)
    (should (= (mermaid-inline-test--images) 0))))

(defmacro mermaid-inline-test--faces (colors mode &rest body)
  "Run BODY with the faces of COLORS, an alist of face to (BACKGROUND . FOREGROUND), in background MODE."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'face-background) (lambda (face &rest _) (car (alist-get face ,colors))))
             ((symbol-function 'face-foreground) (lambda (face &rest _) (cdr (alist-get face ,colors))))
             ((symbol-function 'frame-parameter) (lambda (_frame parameter) (and (eq parameter 'background-mode) ,mode))))
     ,@body))

(ert-deftest mermaid-inline-test-theme-without-a-theme ()
  "Without a theme, a terminal frame draws as a graphical frame does, whatever it takes its background for."
  (let ((mermaid-inline-font-family nil))
    (mermaid-inline-test--faces '((default . ("unspecified-bg" . "unspecified-fg"))
                                  (shadow . (nil . "grey70"))
                                  (link . (nil . "cyan1")))
        'dark
      (let ((vars (mermaid-inline-theme-variables)))
        (should (eq (alist-get 'darkMode vars) :false))
        (should (equal (alist-get 'background vars) "#ffffff"))
        (should (equal (alist-get 'primaryColor vars) "#e7ebf9"))
        (should (equal (alist-get 'lineColor vars) "#7f7f7f"))
        (should-not (alist-get 'fontFamily vars))))))

(ert-deftest mermaid-inline-test-theme-follows-the-theme ()
  (let ((mermaid-inline-font-family "Some Mono"))
    (mermaid-inline-test--faces '((default . ("#fafafa" . "#000000"))
                                  (shadow . (nil . "#848ea9"))
                                  (link . (nil . "#0072b2")))
        'light
      (let ((vars (mermaid-inline-theme-variables)))
        (should (equal (alist-get 'background vars) "#fafafa"))
        (should (equal (alist-get 'primaryColor vars) "#dbe9f1"))
        (should (equal (alist-get 'lineColor vars) "#848ea9"))
        (should (equal (alist-get 'fontFamily vars) "Some Mono"))))))

(ert-deftest mermaid-inline-test-no-cli ()
  "Without a Mermaid CLI, rendering tells once instead of failing."
  (let ((mermaid-inline-command nil)
        (mermaid-inline--warned nil)
        (exec-path nil)
        (mermaid-inline-cache-directory (make-temp-file "mermaid-inline" t))
        (called nil))
    (mermaid-inline-render "graph LR\n  A --> B\n" (lambda (_png) (setq called t)))
    (should mermaid-inline--warned)
    (should-not called)))

(defun mermaid-inline-test--fake-cli ()
  "A Mermaid CLI that logs its runs and writes an image after a moment, and its log."
  (let* ((dir (file-name-as-directory (make-temp-file "mermaid-inline-cli" t)))
         (cli (expand-file-name "mmdc" dir))
         (log (expand-file-name "runs" dir)))
    (with-temp-file cli
      (insert "#!/bin/sh\n"
              "echo run >> " (shell-quote-argument log) "\n"
              "while [ $# -gt 0 ]; do [ \"$1\" = -o ] && out=$2; shift; done\n"
              "sleep 0.3\n"
              "printf image > \"$out\"\n"))
    (set-file-modes cli #o755)
    (cons cli log)))

(defun mermaid-inline-test--wait (predicate)
  "Wait up to 10 seconds for PREDICATE."
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))))

(ert-deftest mermaid-inline-test-same-code-renders-once ()
  "Blocks of the same code render once, and both get the image."
  (pcase-let* ((`(,cli . ,log) (mermaid-inline-test--fake-cli))
               (mermaid-inline-command (list cli))
               (mermaid-inline-cache-directory (make-temp-file "mermaid-inline-cache" t))
               (mermaid-inline-theme-function nil)
               (got nil))
    (dotimes (_ 2)
      (mermaid-inline-render "graph LR\n  A --> B\n" (lambda (png) (push png got))))
    (mermaid-inline-test--wait (lambda () (= (length got) 2)))
    (should (= (length got) 2))
    (should (file-exists-p (car got)))
    (should (equal (with-temp-buffer (insert-file-contents log) (buffer-string)) "run\n"))))

(ert-deftest mermaid-inline-test-indented-block ()
  "A block in a list item, indented, shows as an image too."
  (cl-letf (((symbol-function 'mermaid-inline-render) (lambda (_code callback) (funcall callback "/image.png"))))
    (let ((mermaid-inline-show-function
           (lambda (beg end _png)
             (let ((ov (make-overlay beg end))) (overlay-put ov 'display "[image]") (list ov)))))
      (with-temp-buffer
        (insert "- item\n\n  ```mermaid\n  graph LR\n    A --> B\n  ```\n\nend\n")
        (goto-char (point-max))
        (mermaid-inline-mode 1)
        (should (= (mermaid-inline-test--images) 1))))))

(ert-deftest mermaid-inline-test-theme-change ()
  "A theme enabled afterwards draws the shown diagrams again in its colors."
  (let ((codes nil))
    (cl-letf (((symbol-function 'mermaid-inline-render)
               (lambda (code callback) (push code codes) (funcall callback "/image.png"))))
      (let ((mermaid-inline-show-function
             (lambda (beg end _png)
               (let ((ov (make-overlay beg end))) (overlay-put ov 'display "[image]") (list ov)))))
        (with-temp-buffer
          (insert "```mermaid\ngraph LR\n  A --> B\n```\n\nend\n")
          (goto-char (point-max))
          (mermaid-inline-mode 1)
          (setq codes nil)
          (run-hook-with-args 'enable-theme-functions 'some-theme)
          (should (= (length codes) 1))
          (should (= (mermaid-inline-test--images) 1)))))))

(defmacro mermaid-inline-test--rendering (var &rest body)
  "Run BODY, pushing the code of each render onto VAR."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'mermaid-inline-render)
              (lambda (code callback) (push code ,var) (funcall callback "/image.png"))))
     ,@body))

(ert-deftest mermaid-inline-test-edit-away-from-point ()
  "A block edited while the cursor is elsewhere, as by a revert or a replace, renders its new code."
  (mermaid-inline-test--with
    (let (rendered)
      (mermaid-inline-test--rendering rendered
        (mermaid-inline-test--command
         (lambda ()
           (save-excursion
             (goto-char (point-min))
             (search-forward "A --> B")
             (replace-match "A --> X"))))
        (should (equal rendered '("graph LR\n  A --> X\n")))
        (should (= (mermaid-inline-test--images) 2))))))

(ert-deftest mermaid-inline-test-word-in-code ()
  "A block completed with the word mermaid in its code renders once the cursor leaves it."
  (mermaid-inline-test--with
    (let (rendered)
      (mermaid-inline-test--rendering rendered
        (mermaid-inline-test--command (lambda () (insert "```mermaid\ngraph LR\n  A[Mermaid CLI] --> B\n``")))
        (mermaid-inline-test--command (lambda () (insert "`")))
        (mermaid-inline-test--command (lambda () (insert "\n\nafter\n")))
        (should (equal rendered '("graph LR\n  A[Mermaid CLI] --> B\n")))
        (should (= (mermaid-inline-test--images) 3))))))

(ert-deftest mermaid-inline-test-major-mode-change ()
  "A change of major mode, which turns the mode off, removes the images too."
  (mermaid-inline-test--with
    (fundamental-mode)
    (should (= (mermaid-inline-test--images) 0))))

(ert-deftest mermaid-inline-test-narrowed ()
  "The mode works on the whole buffer when it is narrowed."
  (mermaid-inline-test--with
    (mermaid-inline-test--to-fence 2)
    (narrow-to-region (point) (point-max))
    (mermaid-inline-mode -1)
    (widen)
    (should (= (mermaid-inline-test--images) 0))
    (narrow-to-region (point) (point-max))
    (goto-char (point-max))
    (mermaid-inline-mode 1)
    (widen)
    (should (= (mermaid-inline-test--images) 2))))

;;; mermaid-inline-test.el ends here
