;; MY CUSTOM EMACS CONFIG
(provide 'odl-config-format) ;; make importable using require

(setq odl-doc "Line-length threshold above which argument lists are broken onto separate lines.")

(defcustom odl-c-arglist-break-limit 80
  odl-doc
  :type 'integer
  :group 'c)

(defun odl-c-style-setup ()
  (c-set-style "gnu")
  (setq c-basic-offset    4
        indent-tabs-mode  nil)
  (c-set-offset 'substatement-open 0)
  (c-set-offset 'arglist-cont-nonempty 'c-lineup-arglist)
  (c-set-offset 'arglist-close 'c-lineup-arglist-close-under-paren))

(add-hook 'c-mode-hook   #'odl-c-style-setup)
(add-hook 'c++-mode-hook #'odl-c-style-setup)

(defun odl-split-top-level-args (str)
  (let ((depth 0) (start 0) (result '()) (i 0))
    (while (< i (length str))
      (pcase (aref str i)
        ((or ?\( ?\[ ?\{)  (cl-incf depth))
        ((or ?\) ?\] ?\})  (cl-decf depth))
        (?,
         (when (zerop depth)
           (push (string-trim (substring str start i)) result)
           (setq start (1+ i)))))
      (cl-incf i))
    (push (string-trim (substring str start)) result)
    (nreverse result)))

(defun odl-break-long-arglist-on-line ()
  (interactive)
  (save-excursion
    (end-of-line)
    (when (> (current-column) odl-c-arglist-break-limit)
      (let ((limit odl-c-arglist-break-limit))
        (while (and (> (current-column) limit)
                    (eq (char-before) ?\)))
          (backward-sexp)
          (when (eq (char-after) ?\()
            (let* ((open-pos  (point))
                   (align-col (1+ (current-column)))
                   (close-pos (save-excursion (forward-sexp) (point)))
                   (inner     (buffer-substring-no-properties
                               (1+ open-pos) (1- close-pos)))
                   (args      (odl-split-top-level-args inner)))
              (when (> (length args) 3)
                (let ((pad (make-string align-col ?\s)))
                  (delete-region (1+ open-pos) close-pos)
                  (insert (car args))
                  (dolist (arg (cdr args))
                    (insert ",\n" pad arg))
                  (insert "\n" pad ")"))
                (goto-char (point-max))))))))))

(defun odl-break-long-arglists-buffer ()
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (odl-break-long-arglist-on-line)
      (forward-line 1))))

(defun odl-maybe-break-arglists ()
  (when (derived-mode-p 'c-mode 'c++-mode)
    (odl-break-long-arglists-buffer)))

(defun odl-post-insert-check ()
  (when (and (derived-mode-p 'c-mode 'c++-mode)
             (eq (char-before) ?\)))
    (odl-break-long-arglist-on-line)))

(add-hook 'before-save-hook      #'odl-maybe-break-arglists)
(add-hook 'post-self-insert-hook #'odl-post-insert-check)

(advice-add 'indent-for-tab-command :after
            (lambda (&rest _)
              (when (derived-mode-p 'c-mode 'c++-mode)
                (odl-break-long-arglist-on-line))))
