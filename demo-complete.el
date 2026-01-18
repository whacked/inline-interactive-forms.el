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

  (insert "╔══════════════════════════════════════════════════════════════╗\n")
  (insert "║          JSON Schema Form - Complete Demonstration          ║\n")
  (insert "╚══════════════════════════════════════════════════════════════╝\n\n")

  (insert "This demonstrates a working JSON Schema form generator that:\n")
  (insert "• Renders all field types (string, integer, enum, boolean, array)\n")
  (insert "• Shows proper labels and formatting\n")
  (insert "• Validates required fields (Name and Age are required)\n")
  (insert "• Validates data types (Age must be integer 0-130)\n")
  (insert "• Validates patterns (Email must match email format)\n")
  (insert "• Provides two submit buttons:\n")
  (insert "  - [Submit]: Validates and submits (keeps form visible)\n")
  (insert "  - [Submit and close]: Validates, submits, and destroys form\n\n")

  (insert "══════════════════════════════════════════════════════════════\n\n")

  (insert "INSTRUCTIONS FOR TESTING:\n\n")
  (insert "1. Try submitting empty form (should fail - Name and Age required)\n")
  (insert "2. Fill in Name: 'John Doe'\n")
  (insert "3. Try submitting (should fail - Age still required)\n")
  (insert "4. Fill in Age: 'abc' and try submitting (should fail - invalid integer)\n")
  (insert "5. Fill in Age: '25'\n")
  (insert "6. Fill in Email: 'notanemail' (should show pattern error)\n")
  (insert "7. Fill in Email: 'john@example.com'\n")
  (insert "8. Change Role using dropdown (TAB to change, RET to select)\n")
  (insert "9. Click [Submit] - should succeed and show data in *Messages*\n")
  (insert "10. Click [Submit and close] - should succeed and remove form\n\n")

  (insert "══════════════════════════════════════════════════════════════\n\n")

  ;; Insert the actual form
  (json-schema-form-demo-inline)

  (insert "\n══════════════════════════════════════════════════════════════\n\n")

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
