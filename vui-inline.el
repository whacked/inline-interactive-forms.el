;;; vui-inline.el --- Inline rendering support for vui.el -*- lexical-binding: t; -*-
;;
;; Provides inline VUI rendering so components can live inside existing buffers
;; without erasing the whole buffer.
;;
;;; Code:

(require 'cl-lib)
(require 'widget)
(require 'vui)

(defgroup vui-inline nil
  "Inline rendering for vui.el."
  :group 'applications)

(defface vui-inline-form-region-face
  '((((class color) (min-colors 88) (background light)) :background "LightBlue1")
    (((class color) (min-colors 88) (background dark))  :background "DarkSlateGray")
    (t nil))
  "Face applied to inline VUI form region background."
  :group 'vui-inline)

(defface vui-inline-field-valid-face
  '((((class color) (min-colors 88) (background light))
     :background "black" :foreground "white")
    (((class color) (min-colors 88) (background dark))
     :background "black" :foreground "white")
    (t :inherit default))
  "Face for visually marking valid fields."
  :group 'vui-inline)

(defface vui-inline-field-invalid-face
  '((((class color) (min-colors 88) (background light)) :background "IndianRed1")
    (((class color) (min-colors 88) (background dark))  :background "firebrick")
    (t :inverse-video t))
  "Face for visually marking invalid fields."
  :group 'vui-inline)

;; Buffer-local registry of inline instances.
;; id -> plist with keys:
;;   :id       string
;;   :instance root instance
;;   :start    marker
;;   :end      marker
;;   :overlay  region overlay
;;   :heading  optional heading string
(defvar-local vui--inline-instances (make-hash-table :test 'equal)
  "Buffer-local map of inline VUI instance id -> plist metadata.")

(defvar-local vui--inline-counter 0
  "Monotonic counter used to generate per-buffer inline ids.")

(defvar-local vui--inline-resync-tick 0
  "Counter for throttling inline resync passes.")

(defvar vui--inline-advices-installed nil
  "Non-nil once inline advices have been installed.")

(defun vui--inline-next-id ()
  "Return a fresh inline id string for the current buffer."
  (setq vui--inline-counter (1+ vui--inline-counter))
  (format "vui-inline-%d" vui--inline-counter))

(defun vui--marker-live-in-current-buffer-p (m)
  "Non-nil if marker M is live and belongs to the current buffer."
  (and (markerp m)
       (marker-buffer m)
       (eq (marker-buffer m) (current-buffer))))

(defun vui--safe-marker-pos (m)
  "Return marker position if live; else nil."
  (when (vui--marker-live-in-current-buffer-p m)
    (marker-position m)))

(defun vui--inline-form-id-at-point ()
  "Return inline VUI form id at point, or nil."
  (get-text-property (point) 'vui-form-id))

(defun vui--inline-put (id plist)
  "Store PLIST for inline form ID."
  (puthash id plist vui--inline-instances))

(defun vui--inline-get (id)
  "Get plist for inline form ID."
  (gethash id vui--inline-instances))

(defun vui--inline-del (id)
  "Remove inline form ID from registry."
  (remhash id vui--inline-instances))

(defun vui--inline-form-region-valid-p (id plist)
  "Non-nil if PLIST's region still looks like it belongs to form ID."
  (let* ((sm (plist-get plist :start))
         (em (plist-get plist :end))
         (s (vui--safe-marker-pos sm))
         (e (vui--safe-marker-pos em)))
    (and s e (< s e)
         (text-property-any s e 'vui-form-id id))))

(defun vui--pos-in-inline-form-p (pos)
  "Return non-nil if POS is inside any inline VUI form region."
  (or
   (get-text-property pos 'vui-form-id)
   (and (hash-table-p vui--inline-instances)
        (catch 'found
          (maphash
           (lambda (_id plist)
             (let ((start (plist-get plist :start))
                   (end (plist-get plist :end)))
               (when (and (markerp start) (markerp end)
                          (marker-buffer start)
                          (eq (marker-buffer start) (current-buffer))
                          (>= pos (marker-position start))
                          (< pos (marker-position end)))
                 (throw 'found t))))
           vui--inline-instances)
          nil))))

(defun vui--restore-inline-properties-in-region (start end id)
  "Restore text properties in region START to END for form ID."
  (let ((inhibit-read-only t)
        (inhibit-modification-hooks t))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (let ((next-change (next-single-property-change (point) 'vui-form-id nil end)))
          (unless (get-text-property (point) 'vui-form-id)
            (add-text-properties (point) (or next-change end)
                                 (list 'vui-form-id id
                                       'keymap widget-keymap)))
          (goto-char (or next-change end)))))))

(defun vui--restore-all-inline-properties ()
  "Restore text properties for all inline VUI forms in current buffer."
  (when (and (hash-table-p vui--inline-instances)
             (> (hash-table-count vui--inline-instances) 0))
    (condition-case nil
        (maphash
         (lambda (id plist)
           (let ((start (plist-get plist :start))
                 (form-end (plist-get plist :end)))
             (when (and (markerp start) (markerp form-end)
                        (marker-buffer start)
                        (eq (marker-buffer start) (current-buffer)))
               (let ((s (marker-position start))
                     (e (marker-position form-end)))
                 (when (< s e)
                   (vui--restore-inline-properties-in-region s e id))))))
         vui--inline-instances)
      (error nil))))

(defun vui--remove-widget-overlays-in-region (start end)
  "Remove widget overlays in region START to END."
  (dolist (ov (overlays-in start end))
    (when (or (overlay-get ov 'button)
              (overlay-get ov 'widget)
              (overlay-get ov 'field))
      (delete-overlay ov))))

(defun vui--clear-widgets-in-region (start end)
  "Remove widgets from widget-field-list that live in region START to END."
  (setq widget-field-list
        (cl-remove-if
         (lambda (w)
           (when (widgetp w)
             (let ((from (widget-get w :from)))
               (and (markerp from)
                    (>= (marker-position from) start)
                    (< (marker-position from) end)))))
         widget-field-list))
  (when (boundp 'widget-field-new)
    (setq widget-field-new
          (cl-remove-if
           (lambda (w)
             (when (widgetp w)
               (let ((from (widget-get w :from)))
                 (and (markerp from)
                      (>= (marker-position from) start)
                      (< (marker-position from) end)))))
           widget-field-new))))

(defun vui-inline-resync ()
  "Drop registry entries whose inline region has been deleted or no longer matches."
  (when (hash-table-p vui--inline-instances)
    (let (dead)
      (maphash
       (lambda (id plist)
         (unless (vui--inline-form-region-valid-p id plist)
           (push id dead)))
       vui--inline-instances)
      (dolist (id dead)
        (let ((plist (vui--inline-get id)))
          (when plist
            (let ((ov (plist-get plist :overlay)))
              (when (overlayp ov) (delete-overlay ov)))
            (let ((root (plist-get plist :instance)))
              (when (and root (vui-instance-p root))
                (condition-case nil
                    (vui--call-unmount-recursive root)
                  (error nil))))))
        (vui--inline-del id)))))

(defun vui--after-change-inline-resync (_beg _end _len)
  "Throttled resync pass for inline forms."
  (condition-case err
      (progn
        (setq vui--inline-resync-tick (1+ vui--inline-resync-tick))
        (when (>= vui--inline-resync-tick 40)
          (setq vui--inline-resync-tick 0)
          (vui-inline-resync)))
    (error
     (message "VUI inline resync error (ignored): %s" (error-message-string err)))))

(defun vui--find-inline-plist-for-instance (instance)
  "Find inline registry entry containing INSTANCE."
  (let ((root (vui--find-root instance)))
    (catch 'found
      (maphash
       (lambda (_id plist)
         (when (eq (plist-get plist :instance) root)
           (throw 'found plist)))
       vui--inline-instances)
      nil)))

(defun vui--rerender-inline-instance (plist instance)
  "Re-render inline INSTANCE scoped to PLIST's region."
  (let* ((buffer (vui-instance-buffer instance))
         (start (plist-get plist :start))
         (end (plist-get plist :end))
         (heading (plist-get plist :heading)))
    (when (and buffer (buffer-live-p buffer))
      (with-current-buffer buffer
        (let* ((inhibit-read-only t)
               (inhibit-redisplay t)
               (inhibit-modification-hooks t)
               (cursor-info (vui--save-cursor-position))
               (window-info (vui--save-window-starts buffer))
               (vui--root-instance instance)
               (vui--render-path nil)
               (vui--pending-effects nil))
            (let ((s (vui--safe-marker-pos start))
                  (e (vui--safe-marker-pos end)))
              (when (and s e (< s e))
                (vui--clear-widgets-in-region s e)
                (vui--remove-widget-overlays-in-region s e)
                (let ((ov (plist-get plist :overlay)))
                  (when (overlayp ov) (delete-overlay ov)))
                (delete-region s e))
            (goto-char (or (vui--safe-marker-pos start) (point)))
            (setq vui--rendering-p t)
            (unwind-protect
                (progn
                  (when heading
                    (insert heading "\n"))
                  (vui--render-instance instance))
              (setq vui--rendering-p nil))
            (let ((new-end (point-marker)))
              (set-marker end (marker-position new-end))
              (set-marker new-end nil))
            (let* ((s (vui--safe-marker-pos start))
                   (e (vui--safe-marker-pos end)))
              (when (and s e (< s e))
                (let ((region-ov (make-overlay s e nil nil nil)))
                  (overlay-put region-ov 'face 'vui-inline-form-region-face)
                  (overlay-put region-ov 'priority -100)
                  (overlay-put region-ov 'vui-inline-region-overlay t)
                  (setq plist (plist-put plist :overlay region-ov)))
                (add-text-properties s e (list 'vui-form-id (plist-get plist :id)
                                               'keymap widget-keymap))))
            (vui--inline-put (plist-get plist :id) plist)
            (widget-setup)
            (vui--restore-cursor-position cursor-info)
            (vui--restore-window-starts window-info)
            (vui--run-pending-effects)))))))

(defun vui--rerender-instance-inline-advice (orig-fun instance)
  "Advice around `vui--rerender-instance' for inline instances."
  (let ((plist (and (hash-table-p vui--inline-instances)
                    (vui--find-inline-plist-for-instance instance))))
    (if plist
        (vui--rerender-inline-instance plist instance)
      (funcall orig-fun instance))))

(defun vui--widget-before-change-advice (orig-fun from to)
  "Advice for `widget-before-change' to allow edits outside inline forms."
  (let* ((jsf-check
          (and (fboundp 'jsf--pos-in-any-form-region-p)
               (or (jsf--pos-in-any-form-region-p from)
                   (jsf--pos-in-any-form-region-p (max (1- to) from)))))
         (vui-in-form-p
          (or (vui--pos-in-inline-form-p from)
              (vui--pos-in-inline-form-p (max (1- to) from)))))
    (cond
     ((or jsf-check vui-in-form-p) (funcall orig-fun from to))
     ((and (hash-table-p vui--inline-instances)
           (> (hash-table-count vui--inline-instances) 0))
      nil)
     (t (funcall orig-fun from to)))))

(defun vui--ensure-inline-advices ()
  "Install inline advices once."
  (unless vui--inline-advices-installed
    (advice-add 'vui--rerender-instance :around #'vui--rerender-instance-inline-advice)
    (advice-add 'widget-before-change :around #'vui--widget-before-change-advice)
    (setq vui--inline-advices-installed t)))

;;;###autoload
(defun vui-inline-mount (component-vnode &optional heading)
  "Mount COMPONENT-VNODE inline at point. Returns the inline id."
  (let* ((id (vui--inline-next-id))
         (start (point-marker))
         (end (point-marker))
         (instance (vui--create-instance component-vnode nil))
         (plist (list :id id
                      :instance instance
                      :start start
                      :end end
                      :overlay nil
                      :heading heading)))
    (setf (vui-instance-buffer instance) (current-buffer))
    (vui--inline-put id plist)
    (vui--ensure-inline-advices)
    (add-hook 'after-change-functions #'vui--after-change-inline-resync nil t)
    (add-hook 'post-command-hook #'vui--restore-all-inline-properties nil t)
    (vui--rerender-inline-instance plist instance)
    id))

;;;###autoload
(defun vui-inline-destroy (id)
  "Destroy (delete) the inline form with ID."
  (let ((plist (vui--inline-get id)))
    (unless plist
      (user-error "No inline VUI form with id %s" id))
    (let* ((sm (plist-get plist :start))
           (em (plist-get plist :end))
           (s (vui--safe-marker-pos sm))
           (e (vui--safe-marker-pos em)))
      (let ((ov (plist-get plist :overlay)))
        (when (overlayp ov) (delete-overlay ov)))
      (when (and s e (< s e))
        (condition-case _err
            (let ((inhibit-read-only t))
              (vui--remove-widget-overlays-in-region s e)
              (delete-region s e))
          (error nil)))
      (let ((root (plist-get plist :instance)))
        (when (and root (vui-instance-p root))
          (condition-case nil
              (vui--call-unmount-recursive root)
            (error nil))))
      (vui--inline-del id))))

;;;###autoload
(defun vui-inline-destroy-at-point ()
  "Destroy the inline VUI form at point."
  (interactive)
  (let ((id (vui--inline-form-id-at-point)))
    (unless id
      (user-error "No inline VUI form at point"))
    (vui-inline-destroy id)))

;;;###autoload
(defun vui-inline-destroy-all ()
  "Destroy all inline VUI forms in the current buffer."
  (interactive)
  (let (ids)
    (maphash (lambda (id _plist) (push id ids)) vui--inline-instances)
    (dolist (id ids)
      (ignore-errors (vui-inline-destroy id)))))

(defun vui--inline-resolve-id (id)
  "Resolve inline form id from ID or point context."
  (cond
   (id id)
   ((vui--inline-form-id-at-point))
   ((and (hash-table-p vui--inline-instances)
         (= (hash-table-count vui--inline-instances) 1))
    (catch 'only
      (maphash (lambda (k _v) (throw 'only k)) vui--inline-instances)))
   (t (user-error "No inline VUI form at point"))))

(defun vui-inline-goto-field (key &optional id)
  "Move point to the inline field identified by KEY."
  (interactive)
  (let* ((form-id (vui--inline-resolve-id id))
         (plist (vui--inline-get form-id)))
    (unless plist
      (user-error "No inline VUI form with id %s" form-id))
    (let* ((start (vui--safe-marker-pos (plist-get plist :start)))
           (end (vui--safe-marker-pos (plist-get plist :end)))
           (found nil))
      (when (and start end (< start end))
        (dolist (w widget-field-list)
          (when (and (widgetp w)
                     (equal (widget-get w :vui-key) key))
            (let ((from (widget-get w :from)))
              (when (and (markerp from)
                         (>= (marker-position from) start)
                         (< (marker-position from) end)
                         (not found))
                (setq found w))))))
      (if found
          (let* ((field-start (and (fboundp 'widget-field-start)
                                   (widget-field-start found)))
                 (from (widget-get found :from))
                 (pos (cond
                       ((numberp field-start) field-start)
                       ((and (markerp from) (marker-position from)) (marker-position from))
                       ((numberp from) from)
                       (t nil))))
            (when pos
              (goto-char pos)))
        (user-error "No inline field with key %S" key)))))

(defun vui-inline-goto-submit (&optional id)
  "Move point to the first Submit button within the inline form."
  (interactive)
  (let* ((form-id (vui--inline-resolve-id id))
         (plist (vui--inline-get form-id)))
    (unless plist
      (user-error "No inline VUI form with id %s" form-id))
    (let ((start (vui--safe-marker-pos (plist-get plist :start)))
          (end (vui--safe-marker-pos (plist-get plist :end))))
      (unless (and start end (< start end))
        (user-error "Inline form region not found"))
      (goto-char start)
      (if (search-forward "Submit" end t)
          (goto-char (match-beginning 0))
        (user-error "Submit button not found")))))

(provide 'vui-inline)
;;; vui-inline.el ends here
