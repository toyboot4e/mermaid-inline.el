;;; mermaid-inline.el --- Show Mermaid blocks as images in Markdown and Org -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: multimedia, wp
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `mermaid-inline-mode' shows the mermaid blocks of a Markdown or Org buffer as the images that a Mermaid CLI renders,
;; and the code of the block that the cursor enters, as `org-fragtog' does for LaTeX.  A new or edited block renders
;; once the cursor is off it.  An Org block with :file is left to `ob-mermaid', whose result shows as an image.
;;
;; Images are cached by their code, theme and scale in `mermaid-inline-cache-directory'.  `mermaid-inline-show-function'
;; and `mermaid-inline-hide-function' show them in other ways than an overlay with an image, such as with a terminal's
;; graphics protocol.

;;; Code:

(require 'cl-lib)
(require 'color)

(defgroup mermaid-inline nil
  "Show Mermaid blocks as images."
  :group 'multimedia)

(defcustom mermaid-inline-command nil
  "The Mermaid CLI and its first arguments, which take those of mmdc after them.
Nil finds mmdc, or else the mmdc subcommand of merman-cli, on the variable `exec-path'."
  :type '(choice (const :tag "Find mmdc or merman-cli" nil)
                 (repeat string)))

(defcustom mermaid-inline-cache-directory (locate-user-emacs-file "mermaid-inline/")
  "Where the rendered images are cached."
  :type 'directory)

(defcustom mermaid-inline-scale-function #'mermaid-inline-scale
  "A function that returns the scale to render at."
  :type 'function)

(defcustom mermaid-inline-font-family nil
  "The font of the diagrams, or nil for Mermaid's own.
A terminal frame has no font of its own, so naming one draws the diagrams of graphical and terminal frames alike."
  :type '(choice (const :tag "Mermaid's own" nil) string))

(defcustom mermaid-inline-theme-function #'mermaid-inline-theme-variables
  "A function that returns the theme variables of Mermaid's base theme, as an alist.
Nil draws with Mermaid's default theme instead."
  :type '(choice function (const :tag "Mermaid's default theme" nil)))

(defcustom mermaid-inline-show-function #'mermaid-inline-show-image
  "A function that shows the PNG file over the text from BEG to END.
It is called with BEG, END and the file, and returns the overlays it shows the image with."
  :type 'function)

(defcustom mermaid-inline-hide-function #'delete-overlay
  "A function that removes an overlay that `mermaid-inline-show-function' returned."
  :type 'function)

(defcustom mermaid-inline-reveal-predicate #'always
  "A function that says whether the block that the cursor is on shows its code.
It is called after each command."
  :type 'function)

(defconst mermaid-inline-markdown-regexp
  "^[ \t]*\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*mermaid\\(?:[ \t][^\n]*\\)?\n\\(?2:\\(?:.*\n\\)*?\\)[ \t]*\\1[`~]*[ \t]*$"
  "A Mermaid block of Markdown, indented or not, as in a list item.")

(defconst mermaid-inline-org-regexp
  "^[ \t]*#\\+begin_src[ \t]+mermaid\\(?3:[ \t].*\\)?\n\\(?2:\\(?:.*\n\\)*?\\)[ \t]*#\\+end_src[ \t]*$")

(defvar mermaid-inline-mode)

(defvar-local mermaid-inline--revealed nil
  "The start of the block whose code is shown while the cursor is in it.")

(defvar-local mermaid-inline--generation 0
  "How many times the diagrams were drawn again, so that a render begun before does not show its image.")

(defvar-local mermaid-inline--changed nil
  "The text changed since the last command, as a pair of markers, or nil.")

(defun mermaid-inline-scale ()
  "The scale that gives Mermaid's 16px font the size of the text, in pixels of the screen.
A monospace cell is 0.6 em wide."
  (if (display-graphic-p)
      (/ (round (* 100 (/ (* (frame-char-width) (frame-scale-factor)) 9.6))) 100.0)
    2))

(defun mermaid-inline-show-image (beg end png)
  "Show PNG over the text from BEG to END with an overlay, and return it in a list.
The PNG has the pixels of the screen, which a HiDPI frame has more of than its own."
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'display (create-image png nil nil
                                           :scale (/ 1.0 (frame-scale-factor))
                                           :max-width (window-body-width nil t)))
    (list ov)))

(defun mermaid-inline--rgb (color)
  "COLOR as a list of red, green and blue from 0 to 1, or nil.
A #rrggbb color is read as is, since `color-name-to-rgb' would round it to the colors of a terminal."
  (cond ((not (stringp color)) nil)
        ((string-match "\\`#\\([[:xdigit:]]\\{2\\}\\)\\([[:xdigit:]]\\{2\\}\\)\\([[:xdigit:]]\\{2\\}\\)\\'" color)
         (mapcar (lambda (i) (/ (string-to-number (match-string i color) 16) 255.0)) '(1 2 3)))
        ((color-name-to-rgb color))))

(defun mermaid-inline--hex (color fallback)
  "COLOR as #rrggbb, or FALLBACK when it is unspecified."
  (let ((rgb (mermaid-inline--rgb color)))
    (if rgb (apply #'color-rgb-to-hex (append rgb '(2))) fallback)))

(defun mermaid-inline--mix (from to ratio)
  "The color RATIO of the way from FROM to TO, both #rrggbb."
  (apply #'color-rgb-to-hex
         (append (cl-mapcar (lambda (a b) (+ (* (- 1 ratio) a) (* ratio b)))
                            (mermaid-inline--rgb from) (mermaid-inline--rgb to))
                 '(2))))

(defun mermaid-inline-theme-variables ()
  "Theme variables that draw diagrams in the colors of the theme, and the font of `mermaid-inline-font-family'.
Without a theme, the colors are those that Emacs gives a graphical frame, which a terminal frame resolves otherwise,
so that both draw alike."
  (let* ((themed (and (mermaid-inline--rgb (face-background 'default nil t))
                      (mermaid-inline--rgb (face-foreground 'default nil t))))
         (dark (and themed (eq (frame-parameter nil 'background-mode) 'dark)))
         (bg (if themed (mermaid-inline--hex (face-background 'default nil t) nil) "#ffffff"))
         (fg (if themed (mermaid-inline--hex (face-foreground 'default nil t) nil) "#000000"))
         (line (or (and themed (mermaid-inline--hex (face-foreground 'shadow nil t) nil)) "#7f7f7f"))
         (accent (or (and themed (mermaid-inline--hex (face-foreground 'link nil t) nil)) "#3a5fcd"))
         (family mermaid-inline-font-family))
    `((darkMode . ,(if dark t :false))
      (background . ,bg)
      (primaryColor . ,(mermaid-inline--mix bg accent 0.12))
      (primaryTextColor . ,fg)
      (primaryBorderColor . ,(mermaid-inline--mix bg accent 0.6))
      (lineColor . ,line)
      (textColor . ,fg)
      (edgeLabelBackground . ,bg)
      (clusterBkg . ,(mermaid-inline--mix bg accent 0.05))
      ,@(and family `((fontFamily . ,family))))))

(defun mermaid-inline--config ()
  "The Mermaid configuration to render with, as JSON, or nil for the default theme."
  (when mermaid-inline-theme-function
    (json-serialize `((theme . "base") (themeVariables . ,(funcall mermaid-inline-theme-function))))))

(defvar mermaid-inline--warned nil
  "Whether the lack of a Mermaid CLI was told.")

(defun mermaid-inline--command ()
  "The Mermaid CLI to run, from `mermaid-inline-command' or the variable `exec-path', or nil, told once."
  (or mermaid-inline-command
      (and (executable-find "mmdc") '("mmdc"))
      (and (executable-find "merman-cli") '("merman-cli" "mmdc"))
      (progn
        (unless mermaid-inline--warned
          (setq mermaid-inline--warned t)
          (message "mermaid-inline found no Mermaid CLI.  Install mmdc (@mermaid-js/mermaid-cli) or merman-cli"))
        nil)))

(defvar mermaid-inline--rendering (make-hash-table :test #'equal)
  "The images that render, by the file they render to, with the callbacks that wait for them.")

(defun mermaid-inline-render (code callback)
  "Call CALLBACK with the PNG that CODE renders to, cached by CODE, the theme and the scale."
  (let* ((config (mermaid-inline--config))
         (theme (or config (if (eq (frame-parameter nil 'background-mode) 'dark) "dark" "default")))
         (scale (number-to-string (funcall mermaid-inline-scale-function)))
         (base (expand-file-name (secure-hash 'sha1 (concat theme " " scale "\n" code))
                                 mermaid-inline-cache-directory))
         (png (concat base ".png")))
    (cond
     ((file-exists-p png)
      (funcall callback png))
     ;; Blocks of the same code wait for the same image, which a second run would race the first to write
     ((gethash png mermaid-inline--rendering)
      (push callback (gethash png mermaid-inline--rendering)))
     ((mermaid-inline--command)
      (let ((errors (generate-new-buffer " *mermaid-inline*")))
        ;; A CLI that cannot start leaves no entry, which would keep the code from rendering again
        (condition-case err
            (progn
              (make-directory mermaid-inline-cache-directory t)
              (with-temp-file (concat base ".mmd") (insert code))
              (when config
                (with-temp-file (concat base ".json") (insert config)))
              (make-process
               :name "mermaid-inline" :buffer errors :noquery t :connection-type 'pipe
               :command (append (mermaid-inline--command)
                                (list "--quiet" "-i" (concat base ".mmd") "-o" (concat base ".tmp.png")
                                      "-b" "transparent" "-s" scale)
                                (if config (list "-c" (concat base ".json")) (list "-t" theme)))
               :sentinel
               (lambda (proc _event)
                 (unless (process-live-p proc)
                   (let ((callbacks (reverse (gethash png mermaid-inline--rendering))))
                     (remhash png mermaid-inline--rendering)
                     (if (and (zerop (process-exit-status proc)) (file-exists-p (concat base ".tmp.png")))
                         (progn (rename-file (concat base ".tmp.png") png t)
                                (dolist (callback callbacks)
                                  (funcall callback png)))
                       (message "The Mermaid CLI failed with %s"
                                (with-current-buffer errors
                                  (car (string-lines (string-trim (buffer-string)) t))))))
                   (kill-buffer errors))))
              (puthash png (list callback) mermaid-inline--rendering))
          (error
           (kill-buffer errors)
           (message "The Mermaid CLI could not start: %s" (error-message-string err)))))))))

(defun mermaid-inline--overlays (beg end)
  (seq-filter (lambda (ov) (overlay-get ov 'mermaid-inline)) (overlays-in beg end)))

(defun mermaid-inline--remove (ov)
  (funcall mermaid-inline-hide-function ov))

(defun mermaid-inline--show (beg end png code)
  (dolist (ov (funcall mermaid-inline-show-function beg end png))
    (overlay-put ov 'mermaid-inline code)))

(defun mermaid-inline--regexp ()
  (if (derived-mode-p 'org-mode) mermaid-inline-org-regexp mermaid-inline-markdown-regexp))

(defun mermaid-inline--matched ()
  "The end and the code of the block that the last search matched, unless babel renders it."
  (unless (and (match-beginning 3) (string-match-p ":file\\_>" (match-string 3)))
    (cons (match-end 0) (match-string-no-properties 2))))

(defun mermaid-inline--block-at (beg)
  "The end and the code of the block that starts at BEG."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char beg)
      (let ((case-fold-search t))
        (and (looking-at (mermaid-inline--regexp)) (mermaid-inline--matched))))))

(defun mermaid-inline-preview (&optional from to)
  "Show the blocks that start between FROM and TO as images, but the one at point."
  (let ((buffer (current-buffer))
        (regexp (mermaid-inline--regexp))
        (case-fold-search t)
        (generation mermaid-inline--generation)
        blocks)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (or from (point-min)))
        (while (and (re-search-forward regexp nil t)
                    (or (null to) (< (match-beginning 0) to)))
          (when-let* ((block (mermaid-inline--matched)))
            (push (list (copy-marker (match-beginning 0)) (car block) (cdr block)) blocks)))))
    (pcase-dolist (`(,beg ,end ,code) blocks)
      (unless (let ((ovs (mermaid-inline--overlays beg end)))
                (or (seq-some (lambda (ov) (equal (overlay-get ov 'mermaid-inline) code)) ovs)
                    (ignore (mapc #'mermaid-inline--remove ovs))))
        (mermaid-inline-render
         code
         (lambda (png)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (pcase (mermaid-inline--block-at beg)
                 ((and `(,end . ,(pred (equal code)))
                       (guard (and mermaid-inline-mode (eq generation mermaid-inline--generation)
                                   (null (mermaid-inline--overlays beg end)))))
                  (if (<= beg (point) end)
                      (setq mermaid-inline--revealed beg)
                    (mermaid-inline--show beg end png code))))))))))))

(defun mermaid-inline--after-change (beg end _length)
  ;; The preview of a deleted block stays as an empty overlay, and would pass for the preview of a block inserted there
  (dolist (ov (mermaid-inline--overlays beg end))
    (when (= (overlay-start ov) (overlay-end ov))
      (mermaid-inline--remove ov)))
  (if mermaid-inline--changed
      (progn
        (set-marker (car mermaid-inline--changed) (min beg (car mermaid-inline--changed)))
        (set-marker (cdr mermaid-inline--changed) (max end (cdr mermaid-inline--changed))))
    (setq mermaid-inline--changed (cons (copy-marker beg) (copy-marker end)))))

(defun mermaid-inline--preview-changed (beg end)
  "Preview the blocks that the text between BEG and END is part of, but the one at point.
That one waits until the cursor leaves it, so that the CLI does not run for each key."
  (let ((here (point))
        (case-fold-search t)
        starts)
    (save-excursion
      (goto-char beg)
      (end-of-line)
      ;; The block may start above, and a word finds its first line faster than the regexp
      (let ((above (save-excursion
                     (and (re-search-backward "^[ \t]*\\(?:[`~]\\{3,\\}[ \t]*\\|#\\+begin_src[ \t]+\\)mermaid" nil t)
                          (line-beginning-position)))))
        (goto-char (if (and above (>= (or (car (mermaid-inline--block-at above)) 0) beg))
                       above
                     (line-beginning-position))))
      (while (let ((bound (save-excursion (goto-char end) (line-end-position))))
               ;; A block that the search passed may end after the change
               (and (< (point) bound) (search-forward "mermaid" bound t)))
        (let* ((start (line-beginning-position))
               (stop (car (mermaid-inline--block-at start))))
          (cond
           ((null stop))
           ((<= start here stop) (setq mermaid-inline--revealed (copy-marker start)))
           (t (push start starts)))
          (goto-char (max (point) (or stop 0))))))
    (dolist (start starts)
      (mermaid-inline-preview start (1+ start)))))

(defun mermaid-inline--post-command ()
  (when-let* ((beg mermaid-inline--revealed)
              ((not (when-let* ((end (car (mermaid-inline--block-at beg))))
                      (<= beg (point) end)))))
    (setq mermaid-inline--revealed nil)
    (mermaid-inline-preview beg (1+ beg)))
  (when mermaid-inline--changed
    (pcase-let ((`(,beg . ,end) mermaid-inline--changed))
      (setq mermaid-inline--changed nil)
      (save-match-data (mermaid-inline--preview-changed beg end))))
  (when (funcall mermaid-inline-reveal-predicate)
    (dolist (ov (mermaid-inline--overlays (line-beginning-position) (1+ (line-end-position))))
      (when (<= (overlay-start ov) (point) (overlay-end ov))
        (setq mermaid-inline--revealed (copy-marker (overlay-start ov)))
        (mermaid-inline--remove ov)))))

(defun mermaid-inline-refresh ()
  "Draw the diagrams of the buffer again, as after a change of theme."
  (interactive)
  (when mermaid-inline-mode
    (cl-incf mermaid-inline--generation)
    (save-restriction
      (widen)
      (mapc #'mermaid-inline--remove (mermaid-inline--overlays (point-min) (point-max))))
    (mermaid-inline-preview)))

(defun mermaid-inline--refresh-all (&rest _)
  "Draw the diagrams of every buffer again, in the colors of a theme just enabled."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (mermaid-inline-refresh))))

;;;###autoload
(define-minor-mode mermaid-inline-mode
  "Show the Mermaid blocks of the buffer as images, but the one at point."
  :lighter nil
  (if mermaid-inline-mode
      (progn
        (add-hook 'post-command-hook #'mermaid-inline--post-command nil t)
        (add-hook 'after-change-functions #'mermaid-inline--after-change nil t)
        (add-hook 'after-save-hook #'mermaid-inline-preview nil t)
        (add-hook 'enable-theme-functions #'mermaid-inline--refresh-all)
        (add-hook 'disable-theme-functions #'mermaid-inline--refresh-all)
        (add-hook 'change-major-mode-hook #'mermaid-inline--off nil t)
        (mermaid-inline-preview))
    (remove-hook 'post-command-hook #'mermaid-inline--post-command t)
    (remove-hook 'after-change-functions #'mermaid-inline--after-change t)
    (remove-hook 'after-save-hook #'mermaid-inline-preview t)
    (remove-hook 'change-major-mode-hook #'mermaid-inline--off t)
    (setq mermaid-inline--revealed nil)
    (save-restriction
      (widen)
      (mapc #'mermaid-inline--remove (mermaid-inline--overlays (point-min) (point-max))))))

(defun mermaid-inline--off ()
  (mermaid-inline-mode -1))

(provide 'mermaid-inline)

;;; mermaid-inline.el ends here
