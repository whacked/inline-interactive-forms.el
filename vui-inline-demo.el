;;; vui-inline-demo.el --- Complete inline demo for vui.el -*- lexical-binding: t; -*-

;; Load dependencies
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(load-file (expand-file-name "json-schema-utils.el" (file-name-directory (or load-file-name buffer-file-name))))
(load-file (expand-file-name "vui-integration-demo.el" (file-name-directory (or load-file-name buffer-file-name))))
(load-file (expand-file-name "vui-inline.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'cl-lib)

(defun vui-schema--list-update (lst idx val)
  "Return a copy of LST with IDX set to VAL."
  (let ((copy (copy-sequence lst)))
    (setf (nth idx copy) val)
    copy))

(defun vui-schema--list-remove (lst idx)
  "Return a copy of LST with element at IDX removed."
  (let ((i 0)
        (out nil))
    (dolist (item lst)
      (unless (= i idx)
        (push item out))
      (setq i (1+ i)))
    (nreverse out)))

(defun vui-schema--field-face (prop-name prop-schema value required-list)
  "Return face for PROP-NAME based on PROP-SCHEMA and VALUE."
  (let* ((err (vui-schema--validate-field prop-name prop-schema value required-list))
         (is-required (member prop-name required-list))
         (empty (or (null value)
                    (and (stringp value) (string-empty-p (string-trim value))))))
    (cond
     (err 'vui-inline-field-invalid-face)
     ((and is-required (not empty)) 'vui-inline-field-valid-face)
     ((and (not is-required) (not empty)) 'vui-inline-field-valid-face)
     (t nil))))

(defun vui-schema--array-item-face (prop-name item-schema value)
  "Return face for an array item VALUE under PROP-NAME."
  (let ((err (vui-schema--validate-field prop-name item-schema value nil)))
    (when err 'vui-inline-field-invalid-face)))

(defun vui-schema--array-field-inline (prop-name prop-schema current-value field-key on-change)
  "Render an inline array field for PROP-NAME."
  (let* ((items (jsu-alist-get :items prop-schema))
         (items-list (if (listp current-value) current-value '()))
         (indexed-items (cl-loop for item in items-list
                                 for idx from 0
                                 collect (list :idx idx :value item)))
         (item-title (or (jsu-alist-get :title items) "Item")))
    (let ((add-button
           (vui-button (format "Add %s" item-title)
             :on-click (lambda ()
                         (funcall on-change prop-name
                                  (append items-list (list "")))))))
      (vui-vstack
       :spacing 0
       (vui-list
        indexed-items
        (lambda (entry)
          (let* ((idx (plist-get entry :idx))
                 (item (plist-get entry :value))
                 (item-face (vui-schema--array-item-face
                             (format "%s[%d]" prop-name (1+ idx))
                             items item))
                 (remove-button
                  (vui-button "Remove"
                    :on-click (lambda ()
                                (funcall on-change prop-name
                                         (vui-schema--list-remove items-list idx)))))))
            (vui-hstack
             :spacing 1
             (vui-text (format "  %s %d:" item-title (1+ idx)))
             (vui-field
              :value (or item "")
              :size 24
              :face item-face
              :key (list field-key idx)
              :on-change
              (lambda (v)
                (funcall on-change prop-name
                         (vui-schema--list-update items-list idx v)))))
             remove-button)))
       add-button)))

(defun vui-schema--validate-all-inline (schema form-data)
  "Validate FORM-DATA against SCHEMA, including array items."
  (let* ((properties (jsu-alist-get :properties schema))
         (required-list (jsu-alist-get :required schema))
         (errors (mapcar
                  (lambda (err)
                    (cons (intern (concat ":" (car err))) (cdr err)))
                  (vui-schema--validate-all schema form-data)))
         (extra nil))
    (dolist (prop properties)
      (let* ((prop-name (jsu-prop-name-string (car prop)))
             (prop-schema (cdr prop))
             (type (jsu-alist-get :type prop-schema "string"))
             (key (intern (concat ":" prop-name)))
             (value (jsu-alist-get key form-data)))
        (when (string= type "array")
          (let* ((items (jsu-alist-get :items prop-schema))
                 (items-list (if (listp value) value nil)))
            (when (and (member prop-name required-list)
                       (or (null items-list) (null (car items-list))))
              (push (cons key (format "%s is required" prop-name)) extra))
            (when (and items (listp items-list))
              (cl-loop for item in items-list
                       for idx from 0
                       do (let ((err (vui-schema--validate-field
                                      (format "%s[%d]" prop-name (1+ idx))
                                      items item nil)))
                            (when err
                              (push (cons (list key idx) err) extra)))))))))
    (append errors (nreverse extra))))

(defun vui-schema--first-error-key (schema errors)
  "Return the first error key in display order from ERRORS."
  (let* ((properties (jsu-alist-get :properties schema))
         (by-key (make-hash-table :test 'equal)))
    (dolist (err errors)
      (let ((k (car err)))
        (push err (gethash k by-key))))
    (catch 'found
      (dolist (prop properties)
        (let* ((prop-name (jsu-prop-name-string (car prop)))
               (key (intern (concat ":" prop-name)))
               (errs (gethash key by-key)))
          (when errs
            (let* ((list-errs (cl-remove-if-not (lambda (e) (listp (car e))) errs))
                   (scalar-errs (cl-remove-if (lambda (e) (listp (car e))) errs)))
              (when scalar-errs
                (throw 'found key))
              (when list-errs
                (let* ((min-idx (apply #'min (mapcar (lambda (e) (cadr (car e))) list-errs))))
                  (throw 'found (list key min-idx))))))))
      nil)))

(defun vui-schema--field-component-inline (prop-name prop-schema required-list on-change value)
  "Create an inline field component for PROP-NAME with PROP-SCHEMA."
  (let* ((type (jsu-alist-get :type prop-schema "string"))
         (title (or (jsu-alist-get :title prop-schema) prop-name))
         (description (jsu-alist-get :description prop-schema))
         (enum-values (jsu-alist-get :enum prop-schema))
         (default-val (jsu-alist-get :default prop-schema))
         (is-required (member prop-name required-list))
         (label (if is-required (format "%s*" title) title))
         (current-value (or value default-val))
         (field-key (intern (concat ":" prop-name)))
         (field-face (vui-schema--field-face prop-name prop-schema current-value required-list))
         (field-vnode
          (cond
           ((string= type "array")
            (vui-schema--array-field-inline
             prop-name prop-schema current-value field-key on-change))
           ((and enum-values (listp enum-values))
            (vui-hstack
             (vui-text "  " :face field-face)
             (vui-select
              :value (or current-value (car enum-values))
              :options (mapcar (lambda (opt) (cons opt opt)) enum-values)
              :on-change (lambda (v) (funcall on-change prop-name v)))))
           ((string= type "boolean")
            (vui-hstack
             (vui-text "  " :face field-face)
             (vui-checkbox
              :checked (eq current-value t)
              :label ""
              :on-change (lambda (v) (funcall on-change prop-name v)))))
           (t
            (vui-hstack
             (vui-text "  ")
             (vui-field
              :value (cond
                      ((null current-value) "")
                      ((numberp current-value) (number-to-string current-value))
                      (t current-value))
              :size 30
              :face field-face
              :key field-key
              :on-change (lambda (v) (funcall on-change prop-name v))))))))
    (vui-vstack
     :spacing 0
     (vui-text label :face (or field-face (when is-required 'bold)))
     (when description
       (vui-text (format "  %s" description) :face 'shadow))
     field-vnode)))

(vui-defcomponent vui-schema-form-inline (schema on-submit on-cancel)
  "Inline form component that renders fields from SCHEMA."
  :state ((form-data '())
          (errors nil))
  :render
  (let* ((properties (jsu-alist-get :properties schema))
         (required-list (jsu-alist-get :required schema))
         (title (or (jsu-alist-get :title schema) "Form"))
         (on-field-change
          (lambda (prop-name value)
            (let* ((key (intern (concat ":" prop-name)))
                   (new-data (copy-sequence form-data)))
              (setq new-data (assq-delete-all key new-data))
              (push (cons key value) new-data)
              (vui-set-state :form-data new-data)))))
    (vui-vstack
     :spacing 1
     (vui-text title :face 'bold)
     (vui-text (make-string 40 ?-))
     (when errors
       (vui-vstack
        :spacing 0
        (vui-text "Validation errors:" :face 'error)
        (vui-list errors
                  (lambda (err)
                    (vui-text (format "  - %s" (cdr err)) :face 'error))
                  #'car)
        (vui-newline)))
     (vui-list properties
               (lambda (prop)
                 (let* ((prop-name (jsu-prop-name-string (car prop)))
                        (prop-schema (cdr prop))
                        (key (jsu-kw prop-name))
                        (value (jsu-alist-get key form-data)))
                   (vui-fragment
                    (vui-schema--field-component-inline
                     prop-name prop-schema required-list on-field-change value)
                    (vui-newline))))
               #'car)
     (vui-newline)
     (vui-hstack
      :spacing 2
      (vui-button "Cancel"
        :on-click (lambda ()
                    (when (functionp on-cancel)
                      (funcall on-cancel))
                    (vui-inline-destroy-at-point)))
      (vui-button "Submit"
        :on-click
        (lambda ()
          (let ((validation-errors (vui-schema--validate-all-inline schema form-data)))
            (if validation-errors
                (progn
                  (vui-set-state :errors validation-errors)
                  (let ((first-key (vui-schema--first-error-key schema validation-errors)))
                    (when first-key
                      (ignore-errors
                        (vui-inline-goto-field first-key)))))
              (let ((converted-data (vui-schema--convert-form-data schema form-data)))
                (vui-batch
                 (vui-set-state :errors nil)
                 (when (functionp on-submit)
                   (funcall on-submit converted-data))
                 (message "Submitted: %s" (jsu-serialize-data converted-data))))))))
      (vui-button "Submit and close"
        :on-click
        (lambda ()
          (let ((validation-errors (vui-schema--validate-all-inline schema form-data)))
            (if validation-errors
                (progn
                  (vui-set-state :errors validation-errors)
                  (let ((first-key (vui-schema--first-error-key schema validation-errors)))
                    (when first-key
                      (ignore-errors
                        (vui-inline-goto-field first-key)))))
              (let ((converted-data (vui-schema--convert-form-data schema form-data)))
                (when (functionp on-submit)
                  (funcall on-submit converted-data))
                (message "Submitted: %s" (jsu-serialize-data converted-data))
                (vui-inline-destroy-at-point))))))))))

;;;###autoload
(defun vui-schema-form-demo-inline ()
  "Insert a VUI schema form inline at point."
  (interactive)
  (let* ((schema-path (vui-schema-demo--schema-path))
         (schema (if (file-exists-p schema-path)
                     (jsu-load-schema-file schema-path)
                   (error "Schema file not found: %s" schema-path))))
    (vui-inline-mount
     (vui-component 'vui-schema-form-inline
       :schema schema
       :on-submit (lambda (data)
                    (message "VUI inline submitted: %s" (jsu-serialize-data data)))
       :on-cancel (lambda ()
                    (message "VUI inline cancelled")))
     "VUI Schema Form (inline)")))

;;;###autoload
(defun vui-inline-demo-complete ()
  "Open a full inline demo buffer using vui.el."
  (interactive)
  (switch-to-buffer (get-buffer-create "*VUI Inline Demo*"))
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert "VUI Inline Form - Complete Demonstration\n\n")
    (insert "This demonstrates a VUI-backed JSON Schema form rendered inline.\n")
    (insert "Highlights:\n")
    (insert "- Inline rendering without erasing surrounding text\n")
    (insert "- Required fields validated (Name and Age are required)\n")
    (insert "- Type validation (Age must be integer 0-130)\n")
    (insert "- Pattern validation (Email must match email format)\n")
    (insert "- Submit keeps the form visible; Submit and close removes it\n\n")
    (insert "Instructions:\n")
    (insert "1. Try submitting empty form (should fail)\n")
    (insert "2. Fill in Name: 'John Doe'\n")
    (insert "3. Fill in Age: 'abc' (should fail)\n")
    (insert "4. Fill in Age: '25'\n")
    (insert "5. Fill in Email: 'notanemail' (should fail)\n")
    (insert "6. Fill in Email: 'john@example.com'\n")
    (insert "7. Click [Submit] to log JSON in *Messages*\n")
    (insert "8. Click [Submit and close] to remove the form\n\n")
    (insert "----------------------------------------\n\n")
    (vui-schema-form-demo-inline)
    (insert "\n----------------------------------------\n\n")
    (goto-char (point-min))))

(message "VUI inline demo ready. Run M-x vui-inline-demo-complete or M-x vui-schema-form-demo-inline.")
