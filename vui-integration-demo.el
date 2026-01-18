;;; vui-integration-demo.el --- JSON Schema forms using vui.el -*- lexical-binding: t; -*-
;;
;; Demonstrates rendering the same JSON schema form using vui.el's
;; React-like component system instead of raw widget.el.
;;
;; Entry point: M-x vui-schema-form-demo
;;
;;; Code:

(require 'json-schema-utils)
(require 'vui)

;;;; Schema path helper

(defun vui-schema-demo--schema-path ()
  "Return the path to the demo schema JSON file."
  (let ((base-dir (if load-file-name
                      (file-name-directory load-file-name)
                    default-directory)))
    (expand-file-name "tests/basic-user-form.schema.json" base-dir)))

;;;; Schema to vui component bridge

(defun vui-schema--field-component (prop-name prop-schema required-list on-change value)
  "Create a vui field component for PROP-NAME with PROP-SCHEMA.
REQUIRED-LIST is the list of required property names.
ON-CHANGE is called with (prop-name new-value) when the field changes.
VALUE is the current value for this field."
  (let* ((type (jsu-alist-get :type prop-schema "string"))
         (title (or (jsu-alist-get :title prop-schema) prop-name))
         (description (jsu-alist-get :description prop-schema))
         (enum-values (jsu-alist-get :enum prop-schema))
         (default-val (jsu-alist-get :default prop-schema))
         (is-required (member prop-name required-list))
         (label (if is-required (format "%s*" title) title))
         (current-value (or value default-val)))
    (vui-vstack
     :spacing 0
     ;; Label
     (vui-text label :face (when is-required 'bold))
     ;; Description if present
     (when description
       (vui-text (format "  %s" description) :face 'shadow))
     ;; Field based on type
     (cond
      ;; Enum -> select dropdown
      (enum-values
       (vui-hstack
        (vui-text "  ")
        (vui-select
         :value (or current-value (car enum-values))
         :options (mapcar (lambda (opt) (cons opt opt)) enum-values)
         :on-change (lambda (v) (funcall on-change prop-name v)))))

      ;; Boolean -> checkbox
      ((string= type "boolean")
       (vui-hstack
        (vui-text "  ")
        (vui-checkbox
         :checked (eq current-value t)
         :label ""
         :on-change (lambda (v) (funcall on-change prop-name v)))))

      ;; Integer/number/string -> text field
      (t
       (vui-hstack
        (vui-text "  ")
        (vui-field
         :value (cond
                 ((null current-value) "")
                 ((numberp current-value) (number-to-string current-value))
                 (t current-value))
         :size 30
         :on-change (lambda (v) (funcall on-change prop-name v)))))))))

;;;; Validation

(defun vui-schema--validate-field (prop-name prop-schema value required-list)
  "Validate VALUE against PROP-SCHEMA for PROP-NAME.
REQUIRED-LIST is the list of required property names.
Returns nil if valid, or an error message string."
  (let* ((type (jsu-alist-get :type prop-schema "string"))
         (is-required (member prop-name required-list))
         (min-len (jsu-alist-get :minLength prop-schema))
         (max-len (jsu-alist-get :maxLength prop-schema))
         (minimum (jsu-alist-get :minimum prop-schema))
         (maximum (jsu-alist-get :maximum prop-schema))
         (pattern (jsu-alist-get :pattern prop-schema))
         (str-value (if (stringp value) value (format "%s" (or value "")))))
    (cond
     ;; Required check
     ((and is-required
           (or (null value)
               (and (stringp value) (string-empty-p (string-trim value)))))
      (format "%s is required" prop-name))

     ;; Empty non-required field is valid
     ((or (null value)
          (and (stringp value) (string-empty-p (string-trim value))))
      nil)

     ;; Integer validation
     ((string= type "integer")
      (let ((parsed (jsu-read-integer str-value)))
        (cond
         ((not (car parsed))
          (format "%s must be an integer" prop-name))
         ((and minimum (< (cdr parsed) minimum))
          (format "%s must be >= %s" prop-name minimum))
         ((and maximum (> (cdr parsed) maximum))
          (format "%s must be <= %s" prop-name maximum))
         (t nil))))

     ;; Number validation
     ((string= type "number")
      (let ((parsed (jsu-read-number str-value)))
        (cond
         ((not (car parsed))
          (format "%s must be a number" prop-name))
         ((and minimum (< (cdr parsed) minimum))
          (format "%s must be >= %s" prop-name minimum))
         ((and maximum (> (cdr parsed) maximum))
          (format "%s must be <= %s" prop-name maximum))
         (t nil))))

     ;; String validation
     ((string= type "string")
      (cond
       ((and min-len (< (length str-value) min-len))
        (format "%s must be at least %d characters" prop-name min-len))
       ((and max-len (> (length str-value) max-len))
        (format "%s must be at most %d characters" prop-name max-len))
       ((and pattern (not (string-match-p (jsu-pattern->elisp-regexp pattern) str-value)))
        (format "%s does not match required pattern" prop-name))
       (t nil)))

     (t nil))))

(defun vui-schema--validate-all (schema form-data)
  "Validate all fields in FORM-DATA against SCHEMA.
Returns a list of (prop-name . error-message) for invalid fields, or nil if all valid."
  (let* ((properties (jsu-alist-get :properties schema))
         (required-list (jsu-alist-get :required schema))
         (errors nil))
    (dolist (prop properties)
      (let* ((prop-name (if (keywordp (car prop))
                            (substring (symbol-name (car prop)) 1)
                          (car prop)))
             (prop-schema (cdr prop))
             (value (jsu-alist-get (intern (concat ":" prop-name)) form-data))
             (err (vui-schema--validate-field prop-name prop-schema value required-list)))
        (when err
          (push (cons prop-name err) errors))))
    (nreverse errors)))

(defun vui-schema--convert-form-data (schema form-data)
  "Convert FORM-DATA string values to proper types based on SCHEMA."
  (let* ((properties (jsu-alist-get :properties schema))
         (result nil))
    (dolist (prop properties)
      (let* ((prop-name (if (keywordp (car prop))
                            (substring (symbol-name (car prop)) 1)
                          (car prop)))
             (prop-schema (cdr prop))
             (type (jsu-alist-get :type prop-schema "string"))
             (key (intern (concat ":" prop-name)))
             (value (jsu-alist-get key form-data))
             (converted-value
              (cond
               ((null value) nil)
               ((and (stringp value) (string-empty-p (string-trim value))) nil)
               ((string= type "integer")
                (let ((parsed (jsu-read-integer value)))
                  (if (car parsed) (cdr parsed) nil)))
               ((string= type "number")
                (let ((parsed (jsu-read-number value)))
                  (if (car parsed) (cdr parsed) nil)))
               ((string= type "boolean") value)
               (t (if (stringp value) (string-trim value) value)))))
        (when converted-value
          (push (cons key converted-value) result))))
    (nreverse result)))

;;;; Main form component

(vui-defcomponent schema-form (schema on-submit on-cancel)
  "A form component that renders fields from a JSON SCHEMA.
ON-SUBMIT is called with the validated form data.
ON-CANCEL is called when the user cancels."
  :state ((form-data '())
          (errors nil)
          (submitted nil))

  :render
  (let* ((properties (jsu-alist-get :properties schema))
         (required-list (jsu-alist-get :required schema))
         (title (or (jsu-alist-get :title schema) "Form"))
         (on-field-change
          (lambda (prop-name value)
            (let* ((key (intern (concat ":" prop-name)))
                   (new-data (copy-sequence form-data)))
              ;; Update or add the value
              (setq new-data (assq-delete-all key new-data))
              (push (cons key value) new-data)
              (vui-set-state :form-data new-data)))))

    (if submitted
        ;; Success message
        (vui-vstack
         :spacing 1
         (vui-text "Form submitted successfully!" :face 'success)
         (vui-newline)
         (vui-button "Submit Another"
           :on-click (lambda ()
                       (vui-batch
                        (vui-set-state :form-data '())
                        (vui-set-state :errors nil)
                        (vui-set-state :submitted nil)))))

      ;; Form
      (vui-vstack
       :spacing 1
       ;; Title
       (vui-text title :face 'bold)
       (vui-text (make-string 40 ?-))

       ;; Error messages if any
       (when errors
         (vui-vstack
          :spacing 0
          (vui-text "Validation errors:" :face 'error)
          (vui-list errors
                    (lambda (err)
                      (vui-text (format "  - %s" (cdr err)) :face 'error))
                    #'car)
          (vui-newline)))

       ;; Render each property field (filter out arrays which aren't supported)
       (vui-list (seq-filter
                  (lambda (prop)
                    (let* ((prop-schema (cdr prop))
                           (type (jsu-alist-get :type prop-schema "string")))
                      (not (string= type "array"))))
                  properties)
                 (lambda (prop)
                   (let* ((prop-name (jsu-prop-name-string (car prop)))
                          (prop-schema (cdr prop))
                          (key (jsu-kw prop-name))
                          (value (jsu-alist-get key form-data)))
                     (vui-fragment
                      (vui-schema--field-component
                       prop-name prop-schema required-list on-field-change value)
                      (vui-newline))))
                 #'car)

       ;; Buttons
       (vui-newline)
       (vui-hstack
        :spacing 2
        ;; Cancel button
        (vui-button "Cancel"
          :on-click (lambda ()
                      (when (functionp on-cancel)
                        (funcall on-cancel))))
        ;; Submit button
        (vui-button "Submit"
          :on-click (lambda ()
                      (let ((validation-errors (vui-schema--validate-all schema form-data)))
                        (if validation-errors
                            (vui-set-state :errors validation-errors)
                          (let ((converted-data (vui-schema--convert-form-data schema form-data)))
                            (vui-batch
                             (vui-set-state :errors nil)
                             (when (functionp on-submit)
                               (funcall on-submit converted-data))
                             (vui-set-state :submitted t)))))))
        ;; Submit and close button
        (vui-button "Submit and close"
          :on-click (lambda ()
                      (let ((validation-errors (vui-schema--validate-all schema form-data)))
                        (if validation-errors
                            (vui-set-state :errors validation-errors)
                          (let ((converted-data (vui-schema--convert-form-data schema form-data)))
                            (when (functionp on-submit)
                              (funcall on-submit converted-data))
                            (kill-buffer)))))))))))

;;;; Public entry point

;;;###autoload
(defun vui-schema-form-demo ()
  "Open a demo JSON Schema form using vui.el.
This demonstrates the same form as json-schema-form-demo but rendered
using vui.el's React-like component system."
  (interactive)
  (let* ((schema-path (vui-schema-demo--schema-path))
         (schema (if (file-exists-p schema-path)
                     (jsu-load-schema-file schema-path)
                   (error "Schema file not found: %s" schema-path))))
    (vui-mount
     (vui-component 'schema-form
       :schema schema
       :on-submit (lambda (data)
                    (message "VUI form submitted: %s" (jsu-serialize-data data)))
       :on-cancel (lambda ()
                    (message "Form cancelled")
                    (kill-buffer)))
     "*vui-schema-form-demo*")))

(provide 'vui-integration-demo)
;;; vui-integration-demo.el ends here
