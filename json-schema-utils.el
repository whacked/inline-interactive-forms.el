;;; json-schema-utils.el --- JSON Schema parsing and validation utilities -*- lexical-binding: t; -*-
;;
;; JSON processing utilities for working with JSON Schema in Emacs.
;; Provides:
;; - Schema access helpers (alist navigation, type extraction)
;; - Value parsing (string -> number/integer conversion)
;; - Schema constraint validation (range, length, required, pattern)
;; - JSON file loading
;;
;; Expected schema format: keyword-keyed alists
;; (json-parse-string with :object-type 'alist :array-type 'list :null-object nil)
;;
;;; Code:

(require 'json)

;;;; Alist access utilities

(defun jsu-alist-get (key alist &optional default)
  "Get KEY from keyword-keyed ALIST, else DEFAULT."
  (let ((cell (assq key alist)))
    (if cell (cdr cell) default)))

(defun jsu-kw (s)
  "Convert property name S to keyword symbol.
S can be a string or a keyword symbol.  If already a keyword, return as-is."
  (cond
   ((keywordp s) s)
   ((symbolp s) (intern (concat ":" (symbol-name s))))
   ((stringp s) (intern (concat ":" s)))
   (t (error "jsu-kw: expected string or symbol, got %S" s))))

(defun jsu-prop-name-string (key)
  "Convert property KEY to a string name.
KEY can be a keyword like :name, a symbol, or a string."
  (cond
   ((keywordp key) (substring (symbol-name key) 1))
   ((symbolp key) (symbol-name key))
   ((stringp key) key)
   (t (format "%s" key))))

;;;; Schema access

(defun jsu-schema-type (schema)
  "Return schema :type, or infer for a couple of common shapes."
  (let ((tval (jsu-alist-get :type schema nil)))
    (cond
     ((stringp tval) tval)
     ;; If :enum exists and no :type, assume string.
     ((jsu-alist-get :enum schema nil) "string")
     (t nil))))

(defun jsu-property-order (properties)
  "Return stable property order from PROPERTIES alist as strings.
PROPERTIES is expected to be an alist of (key . subschema) pairs.
Keys can be strings or keywords; returns a list of strings."
  (mapcar #'jsu-prop-name-string (mapcar #'car properties)))

;;;; Regex conversion

(defun jsu-pattern->elisp-regexp (pattern)
  "Convert JSON Schema PATTERN to an Emacs regexp.
Currently a stub: returns PATTERN unchanged.

Hook point for PCRE/ECMA conversion, e.g. pcre2el."
  pattern)

;;;; Value parsing

(defun jsu-read-number (s)
  "Parse S into a number. Returns (ok . value)."
  (let ((str (string-trim (or s ""))))
    (if (string-empty-p str)
        (cons nil nil)
      (condition-case _
          (let* ((res (read-from-string str))
                 (val (car res))
                 (pos (cdr res)))
            (if (and (numberp val)
                     ;; Ensure full consumption aside from whitespace.
                     (string-empty-p (string-trim (substring str pos))))
                (cons t val)
              (cons nil nil)))
        (error (cons nil nil))))))

(defun jsu-read-integer (s)
  "Parse S into an integer. Returns (ok . value)."
  (let* ((p (jsu-read-number s)))
    (if (and (car p) (integerp (cdr p)))
        p
      (cons nil nil))))

;;;; Schema constraint validation

(defun jsu-range-check (n schema)
  "Return nil if N satisfies numeric constraints in SCHEMA, else a string error."
  (let ((min (jsu-alist-get :minimum schema nil))
        (max (jsu-alist-get :maximum schema nil))
        (emin (jsu-alist-get :exclusiveMinimum schema nil))
        (emax (jsu-alist-get :exclusiveMaximum schema nil)))
    (cond
     ((and (numberp min) (< n min)) (format "Must be >= %s" min))
     ((and (numberp max) (> n max)) (format "Must be <= %s" max))
     ((and (numberp emin) (<= n emin)) (format "Must be > %s" emin))
     ((and (numberp emax) (>= n emax)) (format "Must be < %s" emax))
     (t nil))))

(defun jsu-len-check (s schema)
  "Return nil if S satisfies length constraints in SCHEMA, else a string error."
  (let* ((minl (jsu-alist-get :minLength schema nil))
         (maxl (jsu-alist-get :maxLength schema nil))
         (len (length (or s ""))))
    (cond
     ((and (integerp minl) (< len minl)) (format "Length must be >= %d" minl))
     ((and (integerp maxl) (> len maxl)) (format "Length must be <= %d" maxl))
     (t nil))))

(defun jsu-required-p (prop required-list)
  "Return non-nil if PROP (string) is in REQUIRED-LIST (list of strings)."
  (and (listp required-list) (member prop required-list)))

;;;; JSON file loading

(defun jsu--json->keyword-alist (obj)
  "Recursively convert parsed JSON OBJ into a keyword-keyed alist.
Transforms symbol or string keys to keyword symbols for compatibility with schema functions."
  (cond
   ;; Alist with symbol or string keys - convert to keyword keys
   ;; Check: non-empty proper list, first element is cons, first element's car is symbol or string
   ((and (consp obj)
         (consp (car obj))
         (let ((first-key (caar obj)))
           (or (symbolp first-key) (stringp first-key)))
         ;; Ensure it's a proper list (not improper)
         (listp (cdr obj)))
    (mapcar (lambda (pair)
              (let* ((key (car pair))
                     (key-name (if (symbolp key) (symbol-name key) key)))
                (cons (intern (concat ":" key-name))
                      (jsu--json->keyword-alist (cdr pair)))))
            obj))
   ;; Proper list (array) - recurse into elements
   ;; Must be a list but NOT an alist (first element not a cons)
   ((and (listp obj)
         (or (null obj)
             (not (consp (car obj)))))
    (mapcar #'jsu--json->keyword-alist obj))
   ;; Scalar value (string, number, nil, etc) - return as-is
   (t obj)))

(defun jsu--keyword-alist->plist (alist)
  "Convert ALIST ((k . v) ...) into plist (k v ...)."
  (let (plist)
    (dolist (kv alist (nreverse plist))
      (setq plist (cons (cdr kv) (cons (car kv) plist))))))

(defun jsu-load-schema-file (file-path)
  "Load and parse a JSON Schema from FILE-PATH.
Returns a keyword-keyed alist suitable for json-schema-form."
  (with-temp-buffer
    (insert-file-contents file-path)
    (jsu--json->keyword-alist
     (json-parse-buffer :object-type 'alist :array-type 'list :null-object nil))))

(defun jsu-parse-schema-string (json-string)
  "Parse JSON-STRING as a JSON Schema.
Returns a keyword-keyed alist suitable for json-schema-form."
  (jsu--json->keyword-alist
   (json-parse-string json-string :object-type 'alist :array-type 'list :null-object nil)))

(defun jsu-serialize-data (data)
  "Serialize DATA (keyword alist) to a JSON string."
  (json-serialize data))


(provide 'json-schema-utils)
;;; json-schema-utils.el ends here
