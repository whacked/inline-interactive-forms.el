;;; demo-complete.el --- Complete demonstration of json-schema-form -*- lexical-binding: t; -*-

;; Load the form code
;; Use relative path to include json-schema-utils.el and json-schema-form.el
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(load-file (expand-file-name "json-schema-utils.el" (file-name-directory (or load-file-name buffer-file-name))))
(load-file (expand-file-name "json-schema-form.el" (file-name-directory (or load-file-name buffer-file-name))))

;; Create demonstration buffer
(switch-to-buffer (get-buffer-create "*JSON Schema Form Demo*"))
(let ((inhibit-read-only t))
  (erase-buffer)

  (insert "╔══════════════════════════════════╗\n")
  (insert "║  JSON Schema Form Demonstration  ║\n")
  (insert "╚══════════════════════════════════╝\n\n")

  ;; Insert the actual form
  (json-schema-form-demo-inline)

  (insert "VALIDATION REFERENCE:\n")
  (insert "• Name: string, required, length 1-30\n")
  (insert "• Age: integer, required, range 0-130\n")
  (insert "• Email: string, optional, must match email pattern\n")
  (insert "• Role: enum (user/admin/operator), optional\n")
  (insert "• Enabled: boolean, optional\n")
  (insert "• Tags: array of strings, optional, each tag 1-16 chars\n\n")

  (goto-char (point-min)))

;; Show helpful message
(message "Demo ready! Form is rendered above. Try filling it out and submitting.")
(message "Watch the *Messages* buffer for submit results.")
