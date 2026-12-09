;; 2026-12-04 cperl: The following was written by Claude Opus 5.5. It
;; imitates org-indent-mode for beancount-mode.

;; Indents each line visually by the level of the outline heading it lives
;; under, the way `org-indent-mode' does for org buffers.  Nothing in the
;; buffer actually changes.
;;
;; Headings are whatever `outline-regexp' / `outline-level' say they are, which
;; beancount-mode sets up for "* Heading" lines.
;;
;; The prefixes are set eagerly, like `org-indent-mode' when the mode
;; is turned on, then from each change down to the next heading in
;; `after-change-functions'.

(require 'outline)

(defgroup beancount-indent nil
  "Virtual indentation of beancount outline sections."
  :group 'beancount)

(defcustom beancount-indent-indentation-per-level 2
  "Columns of virtual indentation per outline level."
  :type 'natural)

(defcustom beancount-indent-hide-leading-stars t
  "Non-nil means draw all but the last star of a heading in the background color."
  :type 'boolean)

(defface beancount-indent-hidden-stars
  '((t))
  "Face for hidden leading stars; its foreground is set to the background color
when `beancount-indent-mode' is turned on.")

(defconst beancount-indent--star-keywords
  '(("^\\(\\*+\\)\\* " 1 'beancount-indent-hidden-stars prepend))
  "Font-lock keywords that hide all but the last star of a heading.")

(defun beancount-indent--heading-level ()
  "Outline level of the heading on this line, or nil if it isn't one."
  (save-excursion
    (beginning-of-line)
    (save-match-data
      (and (looking-at outline-regexp)
           (funcall outline-level)))))

(defun beancount-indent--level-before (pos)
  "Outline level of the heading at or before POS, or 0 above the first heading."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (or (beancount-indent--heading-level)
        (if (re-search-backward (concat "^\\(?:" outline-regexp "\\)") nil t)
            (or (beancount-indent--heading-level) 0)
          0))))

(defun beancount-indent--prefix (level heading)
  "The `line-prefix' for a line at outline LEVEL; HEADING means a heading line.
As in `org-indent-mode', a heading's own stars count towards its indentation."
  (let ((n (if heading
               (* (max 0 (1- level)) (1- beancount-indent-indentation-per-level))
             (* level beancount-indent-indentation-per-level))))
    (if (> n 0) (make-string n ?\s) nil)))

(defun beancount-indent--apply (beg end)
  "Set the indentation prefixes of the lines from BEG's line up to END."
  (save-excursion
    (save-restriction
      (widen)
      (save-match-data
        (goto-char beg)
        (beginning-of-line)
        (let ((level (beancount-indent--level-before (point))))
          (with-silent-modifications
            (while (< (point) end)
              (let* ((heading-level (beancount-indent--heading-level))
                     (bol (point))
                     (eol (min (point-max) (1+ (line-end-position))))
                     prefix)
                (when heading-level
                  (setq level heading-level))
                (setq prefix (beancount-indent--prefix level heading-level))
                (if prefix
                    (put-text-property bol eol 'line-prefix prefix)
                  (remove-text-properties bol eol '(line-prefix nil)))
                (if prefix
                    (put-text-property bol eol 'wrap-prefix prefix)
                  (remove-text-properties bol eol '(wrap-prefix nil)))
                (forward-line 1)
                (when (= (point) bol)   ; last line without a newline
                  (goto-char (point-max))
                  (setq end (point))))))
          (beancount-indent--fix-overlay-prefixes beg end))))))

(defun beancount-indent--fix-overlay-prefixes (beg end)
  "Add our prefix to overlays between BEG and END that have a prefix of their own.
An overlay's `line-prefix' or `wrap-prefix' replaces the text's, even when it's
nil.  Flycheck puts its error indicator in an overlay's `line-prefix', which
would draw the line unindented, so such an overlay gets its own value followed
by ours.  Its own values are saved in `beancount-indent--orig', to redo this
when the level changes and to undo it when the mode is turned off."
  (save-restriction
    (widen)
    (dolist (ov (overlays-in beg end))
      (let ((orig (overlay-get ov 'beancount-indent--orig)))
        (unless orig
          (let ((props (overlay-properties ov)))
            (dolist (prop '(line-prefix wrap-prefix))
              (when (plist-member props prop)
                (push (cons prop (plist-get props prop)) orig)))
            (when orig
              (overlay-put ov 'beancount-indent--orig orig))))
        (when orig
          (let ((start (overlay-start ov)))
            (dolist (entry orig)
              (let ((value (cdr entry))
                    (ours (and beancount-indent-mode
                               (get-text-property start (car entry)))))
                (overlay-put ov (car entry)
                             (if (and ours (or (null value) (stringp value)))
                                 (concat value ours)
                               value)))))
          (unless beancount-indent-mode
            (overlay-put ov 'beancount-indent--orig nil)))))))

(defun beancount-indent--after-syntax-check ()
  "Fix the overlays flycheck just made; see `beancount-indent--fix-overlay-prefixes'."
  (beancount-indent--fix-overlay-prefixes (point-min) (point-max)))

(defun beancount-indent--after-change (beg end _len)
  "Redo the prefixes from BEG to the next heading after END.
Adding, removing or changing a heading changes the level of every line down
to the next heading.  This runs before the next redisplay, so the new
prefixes are drawn straight away."
  (save-excursion
    (save-restriction
      (widen)
      (save-match-data
        (goto-char end)
        (end-of-line)
        (let ((stop (if (re-search-forward (concat "^\\(?:" outline-regexp "\\)") nil t)
                        (match-beginning 0)
                      (point-max))))
          (beancount-indent--apply beg (max stop (min (point-max) (1+ end)))))))))

(defun beancount-indent--set-hidden-star-color ()
  "Make `beancount-indent-hidden-stars' match the background, if it's known."
  (let ((bg (face-background 'default nil t)))
    (when (and bg (not (string-prefix-p "unspecified" bg)))
      (set-face-foreground 'beancount-indent-hidden-stars bg))))

(define-minor-mode beancount-indent-mode
  "Indent beancount outline sections visually, like `org-indent-mode'."
  :lighter " Ind"
  (if beancount-indent-mode
      (progn
        (unless (and outline-regexp outline-level)
          (setq beancount-indent-mode nil)
          (user-error "No outline headings set up in this buffer"))
        (beancount-indent--apply (point-min) (point-max))
        (add-hook 'after-change-functions #'beancount-indent--after-change nil t)
        (add-hook 'flycheck-after-syntax-check-hook #'beancount-indent--after-syntax-check nil t)
        (when beancount-indent-hide-leading-stars
          (beancount-indent--set-hidden-star-color)
          ;; Append, so the heading's own keyword fontifies the line first:
          ;; keywords that don't override skip a match that already has a face.
          (font-lock-add-keywords nil beancount-indent--star-keywords 'append)
          (font-lock-flush)))
    (remove-hook 'after-change-functions #'beancount-indent--after-change t)
    (remove-hook 'flycheck-after-syntax-check-hook #'beancount-indent--after-syntax-check t)
    (font-lock-remove-keywords nil beancount-indent--star-keywords)
    (font-lock-flush)
    (save-restriction
      (widen)
      (with-silent-modifications
        (remove-text-properties (point-min) (point-max) '(line-prefix nil wrap-prefix nil)))
      ;; The mode is off by now, so this gives overlays back their own prefixes.
      (beancount-indent--fix-overlay-prefixes (point-min) (point-max)))))

(provide 'beancount-indent)
