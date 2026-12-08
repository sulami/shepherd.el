;;; shepherd-question.el --- Read ACP elicitation forms  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'crm)
(require 'seq)
(require 'subr-x)

(define-error 'shepherd-question-unsupported "Unsupported ACP question schema")

(cl-defstruct (shepherd-question--field
               (:constructor shepherd-question--field-create))
  key title prompt required kind choices valid expectation answer other)

(defun shepherd-question--unsupported (format-string &rest args)
  (signal 'shepherd-question-unsupported (list (apply #'format format-string args))))

(defun shepherd-question--object-p (value)
  (and (listp value)
       (cl-every (lambda (entry) (and (consp entry) (symbolp (car entry)))) value)))

(defun shepherd-question--check-keys (schema keys &optional null-only)
  (unless (shepherd-question--object-p schema)
    (shepherd-question--unsupported "Expected a schema object"))
  (dolist (entry schema)
    (unless (or (memq (car entry) keys) (memq (car entry) '(title description _meta))
                (and (eq (cdr entry) :null) (memq (car entry) null-only)))
      (shepherd-question--unsupported "Unsupported schema keyword: %s" (car entry)))))

(defun shepherd-question--keyword (key schema)
  (let ((value (alist-get key schema)))
    (unless (eq value :null) value)))

(defun shepherd-question--finite-number-p (value)
  (or (integerp value) (and (floatp value) (< (abs value) 1.0e+INF))))

(defconst shepherd-question--max-integer (1- (expt 2 53))
  "Largest integer that remains precise across JSON implementations.")

(defun shepherd-question--safe-integer-p (value)
  (and (integerp value) (<= (abs value) shepherd-question--max-integer)))

(defun shepherd-question--bounds (schema lower upper count)
  (let* ((min (shepherd-question--keyword lower schema))
         (max (shepherd-question--keyword upper schema))
         (valid (if count #'natnump #'shepherd-question--finite-number-p)))
    (unless (and (or (null min) (funcall valid min))
                 (or (null max) (funcall valid max))
                 (not (and min max (> min max))))
      (shepherd-question--unsupported "Invalid %s/%s bounds" lower upper))
    (cons min max)))

(defun shepherd-question--in-bounds-p (value bounds)
  (and (or (null (car bounds)) (<= (car bounds) value))
       (or (null (cdr bounds)) (<= value (cdr bounds)))))

(defun shepherd-question--describe-bounds (what bounds)
  (pcase bounds
    (`(nil . nil) what)
    (`(,min . nil) (format "%s (minimum %s)" what min))
    (`(nil . ,max) (format "%s (maximum %s)" what max))
    (`(,min . ,max) (format "%s (minimum %s, maximum %s)" what min max))))

(defun shepherd-question--display (text &optional quote)
  "Keep TEXT on one line, enclosing it in quotes when QUOTE is non-nil."
  (if (or quote (string-match-p "[[:cntrl:]]" text))
      (let ((print-escape-newlines t) (print-escape-control-characters t))
        (prin1-to-string text))
    text))

(defun shepherd-question--unique-label (label choices)
  (let ((candidate label) (n 2))
    (while (assoc candidate choices)
      (setq candidate (format "%s [%d]" label n)
            n (1+ n)))
    candidate))

(defun shepherd-question--choices (schema alternatives)
  "Build completion labels mapped to string values for SCHEMA.
ALTERNATIVES is the keyword used for titled choices."
  (let* ((enum (shepherd-question--keyword 'enum schema))
         (titled (shepherd-question--keyword alternatives schema))
         (seen (and titled (eq alternatives 'oneOf) (make-hash-table :test #'equal)))
         choices)
    (unless (and (or (vectorp enum) (vectorp titled)) (not (and enum titled)))
      (shepherd-question--unsupported "Expected enum or %s choices" alternatives))
    (seq-doseq (entry (or enum titled))
      (when titled
        (shepherd-question--check-keys entry '(const)))
      (let* ((value (if titled (alist-get 'const entry) entry))
             (title (and titled (shepherd-question--keyword 'title entry)))
             (description (and titled (shepherd-question--keyword 'description entry))))
        (unless (and (stringp value) (or (null title) (stringp title)))
          (shepherd-question--unsupported "Expected a string choice value and title"))
        ;; A scalar oneOf must match exactly one branch, even when two
        ;; different labels advertise the same wire value. Array anyOf can alias.
        (when seen (puthash value (if (gethash value seen) 'ambiguous t) seen))
        (let* ((name (or (and title (not (string-blank-p title)) title) value))
               (label (shepherd-question--display
                       name (or (string-empty-p name) (not (equal name (string-trim name)))))))
          (when (and (stringp description) (not (string-blank-p description)))
            (setq label (format "%s — %s" label (shepherd-question--display (string-trim description)))))
          (when (assoc label choices)
            (setq label (format "%s (%s)" label (shepherd-question--display value t))))
          (push (cons (shepherd-question--unique-label label choices) value) choices))))
    (when seen
      (setq choices (cl-delete-if (lambda (choice) (eq (gethash (cdr choice) seen) 'ambiguous)) choices)))
    (nreverse choices)))

(defun shepherd-question--prepare-field (key schema required)
  (unless (shepherd-question--object-p schema)
    (shepherd-question--unsupported "Expected a schema for %s" key))
  (let* ((type (alist-get 'type schema))
         (title (alist-get 'title schema))
         (description (alist-get 'description schema))
         (kind type)
         (default (shepherd-question--keyword 'default schema))
         choices valid expectation)
    (setq title (if (and (stringp title) (not (string-blank-p title)))
                    (shepherd-question--display title)
                  (shepherd-question--display (symbol-name key))))
    (pcase type
      ("string"
       (shepherd-question--check-keys schema '(type default enum oneOf minLength maxLength)
                                    '(pattern format))
       (let ((bounds (shepherd-question--bounds schema 'minLength 'maxLength t)))
         (when (or (shepherd-question--keyword 'enum schema)
                   (shepherd-question--keyword 'oneOf schema))
           (setq kind 'choice
                 choices (cl-remove-if-not
                          (lambda (choice)
                            (shepherd-question--in-bounds-p (length (cdr choice)) bounds))
                          (shepherd-question--choices schema 'oneOf)))
           (when (and required (null choices))
             (shepherd-question--unsupported "No valid choices for %s" key)))
         (setq valid (if (eq kind 'choice)
                         (lambda (value) (rassoc value choices))
                       (lambda (value)
                         (and (stringp value)
                              (shepherd-question--in-bounds-p (length value) bounds))))
               expectation (if (eq kind 'choice) "one of the listed choices"
                             (shepherd-question--describe-bounds "text length" bounds)))))
      ((or "integer" "number")
       (shepherd-question--check-keys schema '(type default minimum maximum))
       (let* ((integer (equal type "integer"))
              (bounds (shepherd-question--bounds schema 'minimum 'maximum nil)))
         (when (and integer required
                    (> (max (- shepherd-question--max-integer)
                            (ceiling (or (car bounds) (- shepherd-question--max-integer))))
                       (min shepherd-question--max-integer
                            (floor (or (cdr bounds) shepherd-question--max-integer)))))
           (shepherd-question--unsupported "No representable integer for %s" key))
         (setq valid (lambda (value)
                       (and (if (or integer (integerp value))
                                (shepherd-question--safe-integer-p value)
                              (shepherd-question--finite-number-p value))
                            (shepherd-question--in-bounds-p value bounds)))
               expectation (shepherd-question--describe-bounds
                            (if integer "a signed decimal integer (up to 53 bits)" "a finite number")
                            bounds))
         (when (and integer (floatp default) (<= (abs default) shepherd-question--max-integer)
                    (= default (truncate default)))
           (setq default (truncate default)))))
      ("boolean"
       (shepherd-question--check-keys schema '(type default))
       (setq kind 'choice
             choices '(("Yes" . t) ("No" . :false))
             valid (lambda (value) (memq value '(t :false)))
             expectation "Yes or No"))
      ("array"
       (shepherd-question--check-keys schema '(type default items minItems maxItems uniqueItems))
       (let ((items (alist-get 'items schema))
             (bounds (shepherd-question--bounds schema 'minItems 'maxItems t))
             (unique (shepherd-question--keyword 'uniqueItems schema)))
         (shepherd-question--check-keys items '(type enum anyOf))
         (unless (and (member (shepherd-question--keyword 'type items) '(nil "string"))
                      (memq unique '(nil t :false)))
           (shepherd-question--unsupported "Unsupported array schema for %s" key))
         (setq choices (shepherd-question--choices items 'anyOf))
         (when (and required (car bounds) (> (car bounds) 0)
                    (or (null choices)
                        (and (eq unique t)
                             (> (car bounds) (length (delete-dups (mapcar #'cdr choices)))))))
           (shepherd-question--unsupported "Not enough choices for %s" key))
         (setq valid
               (lambda (value)
                 (and (vectorp value)
                      (shepherd-question--in-bounds-p (length value) bounds)
                      (cl-every (lambda (item) (rassoc item choices)) value)
                      (or (not (eq unique t))
                          (= (length value) (length (delete-dups (append value nil)))))))
               expectation (concat (shepherd-question--describe-bounds "listed choices" bounds)
                                   (if (eq unique t) " without duplicates" "")))))
      (_ (shepherd-question--unsupported "Unsupported type %S for %s" type key)))
    (shepherd-question--field-create
     :key key :title title :required required :kind kind :choices choices
     :valid valid :expectation expectation
     :prompt (if (and (stringp description) (not (string-blank-p description)))
                 (format "%s (%s)" title (shepherd-question--display description))
               title)
     :answer (when (and default (funcall valid default)) default))))

(defun shepherd-question--read-number (prompt answer integer)
  (let ((text (string-trim (read-string prompt (and answer (number-to-string answer))))))
    (cond ((string-empty-p text) nil)
          ((string-match-p (if integer "\\`[+-]?[0-9]+\\'"
                             "\\`[+-]?\\(?:[0-9]+\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\(?:[eE][+-]?[0-9]+\\)?\\'")
                           text)
           (string-to-number text))
          (t :invalid))))

(defun shepherd-question--folded-choice (label choices)
  "Return LABEL's case-insensitive entry, nil, or `:ambiguous'."
  (when-let* ((first (assoc-string label choices t)))
    (if (assoc-string label (cdr (memq first choices)) t) :ambiguous first)))

(defun shepherd-question--picked-choice (label choices)
  "Resolve LABEL to its offered entry without changing the wire value.
Stock completion can return the user's spelling. Prefer an exact match
when labels differ only by case; don't guess between ambiguous matches."
  (or (assoc label choices)
      (let ((entry (shepherd-question--folded-choice label choices)))
        (and (consp entry) entry))))

(defun shepherd-question--completion-table (choices)
  (lambda (input pred action)
    (let ((result (complete-with-action action choices input pred)))
      ;; RET may expand a prefix or fix its case. Don't let it turn
      ;; ambiguous input into one of two case-distinct wire answers.
      (if (and (null action) (stringp result) (not (equal input result))
               (eq (shepherd-question--folded-choice result choices) :ambiguous))
          input
        result))))

(defun shepherd-question--read-array (prompt choices skip answer empty-allowed)
  (let* ((empty (when empty-allowed (shepherd-question--unique-label "No selections" choices)))
         (choices (if empty (cons (cons empty []) choices) choices))
         (conflict-p (lambda (separator)
                       (cl-some (lambda (choice) (string-search separator (car choice))) choices)))
         (separator (or (cl-find-if-not conflict-p '("," ";" "|"))
                        ;; An absent token must also be unable to overlap itself
                        ;; at a label boundary.  Only its first character is `;'.
                        (let ((n 1) (token ";1|"))
                          (while (funcall conflict-p token)
                            (setq n (1+ n) token (format ";%d|" n)))
                          token)))
         (crm-separator (concat "[ \t]*" (regexp-quote separator) "[ \t]*"))
         (initial (when (and answer (> (length answer) 0))
                    (mapconcat (lambda (value) (car (rassoc value choices))) answer
                               (concat separator " "))))
         (default (unless initial (if answer empty (or skip empty))))
         (labels (completing-read-multiple
                  (format "%s (separate choices with %s): " prompt separator)
                  (shepherd-question--completion-table choices) nil t initial nil default)))
    (if (null labels)
        (if default (cdr (assoc default choices)) :invalid)
      (catch 'result
        (vconcat (mapcar (lambda (label)
                           (let ((choice (shepherd-question--picked-choice label choices)))
                             (cond ((null choice) (throw 'result :invalid))
                                   ;; Skip and No selections must stand alone.
                                   ((or (null (cdr choice)) (vectorp (cdr choice)))
                                    (throw 'result (if (cdr labels) :invalid (cdr choice))))
                                   (t (cdr choice)))))
                         labels))))))

(defun shepherd-question--valid-answer-p (field value)
  (if value (funcall (shepherd-question--field-valid field) value)
    (not (shepherd-question--field-required field))))

(defun shepherd-question--read-choice (field)
  (let* ((choices (shepherd-question--field-choices field))
         (other (shepherd-question--field-other field))
         (custom (and other (shepherd-question--field-answer other)))
         (required (shepherd-question--field-required field))
         (array (equal (shepherd-question--field-kind field) "array"))
         ;; A required scalar must still send one listed wire value. Its
         ;; companion can accompany that value, but cannot satisfy the schema.
         (required-pair (and other required (not array)))
         (skip (unless required (shepherd-question--unique-label "Skip this field" choices)))
         (choices (if skip (append choices (list (cons skip nil))) choices))
         (answer (shepherd-question--field-answer field))
         (initial (cond ((or array required-pair)
                         (let ((named (if (and required-pair answer) (vector answer) answer)))
                           (if custom (vconcat named [:other]) named)))
                        (custom :other)
                        (t answer)))
         (prompt (concat (shepherd-question--field-prompt field)
                         (when required-pair " (one listed answer required; Other is optional)")))
         (label prompt) value want-text)
    (while
        (progn
          (setq value
                (if (or array required-pair)
                    (shepherd-question--read-array label choices skip initial
                                                   (and array (shepherd-question--valid-answer-p field [])))
                  (let* ((picked (completing-read (concat label ": ") (shepherd-question--completion-table choices)
                                                  nil t nil nil (if initial (car (rassoc initial choices)) skip)))
                         (choice (shepherd-question--picked-choice picked choices)))
                    (cond (choice (cdr choice))
                          ((and (not required) (string-empty-p picked)) nil)
                          (t :invalid))))
                want-text nil)
          (cond ((eq value :other) (setq want-text t value nil))
                ((and (vectorp value) (seq-contains-p value :other))
                 (setq want-text t value (cl-remove :other value))
                 (when (and (not required) (zerop (length value))) (setq value nil))))
          (when required-pair
            (setq value (if (and (vectorp value) (= (length value) 1)) (aref value 0) :invalid)))
          (unless (shepherd-question--valid-answer-p field value)
            (setq label (format "Expected %s. %s" (shepherd-question--field-expectation field) prompt)))))
    (when other
      (setf (shepherd-question--field-answer other)
            (when want-text
              (let ((prompt (concat (shepherd-question--field-prompt other) ": ")))
                (while (string-blank-p (setq custom (read-string prompt custom)))
                  (setq prompt "Enter a non-blank custom answer: "))
                custom))))
    (setf (shepherd-question--field-answer field) value)))

(defun shepherd-question--read-field (field &optional editing)
  (let ((kind (shepherd-question--field-kind field)))
    (if (member kind '(choice "array"))
        (shepherd-question--read-choice field)
      (let* ((answer (shepherd-question--field-answer field))
             (keep-empty (or (shepherd-question--field-required field)
                             (and (not editing) (equal answer ""))))
             (prompt (concat (shepherd-question--field-prompt field)
                             (unless keep-empty " (blank to skip)") ": "))
             (label prompt) value)
        (while
            (progn
              (setq value (if (equal kind "string")
                              (let ((text (read-string label answer)))
                                (when (or keep-empty (not (string-empty-p text))) text))
                            (shepherd-question--read-number label answer (equal kind "integer"))))
              (unless (shepherd-question--valid-answer-p field value)
                (setq label (format "Expected %s. %s" (shepherd-question--field-expectation field) prompt)))))
        (setf (shepherd-question--field-answer field) value)))))

(defun shepherd-question--answer-label (field)
  (let ((answer (shepherd-question--field-answer field))
        (choices (shepherd-question--field-choices field)))
    (cond ((null answer) nil)
          ((vectorp answer)
           (concat "[" (mapconcat (lambda (value)
                                    (shepherd-question--display (car (rassoc value choices)) t))
                                  answer ", ") "]"))
          (choices (car (rassoc answer choices)))
          ((equal answer "") "(empty text)")
          ((stringp answer) (shepherd-question--display answer))
          (t (number-to-string answer)))))

(defun shepherd-question--pick-review-action (choices submit)
  ;; Stock completion help writes the candidates into a shared buffer. Retire
  ;; it only if it still displays this review, including on quit or error.
  (let* (private-buffer
         (completion-setup-hook
          (cons (lambda ()
                  (when (eq standard-output (get-buffer "*Completions*"))
                    (setq private-buffer (and (eq minibuffer-completion-table choices) standard-output))))
                completion-setup-hook)))
    (unwind-protect
        (completing-read "Review answers (choose an answer to edit): " choices nil t nil nil submit)
      (when (buffer-live-p private-buffer) (kill-buffer private-buffer)))))

(defun shepherd-question--review (fields)
  (let ((submit "Submit answers"))
    (cl-loop
     for choices = (cons (list submit)
                         (cl-loop for field in fields for n from 1
                                  for other = (shepherd-question--field-other field)
                                  for named = (shepherd-question--answer-label field)
                                  for custom = (and other (shepherd-question--answer-label other))
                                  for answer = (if (and named custom) (concat named " + " custom)
                                                 (or named custom "(omitted)"))
                                  collect (cons (format "%d. %s — %s" n (shepherd-question--field-title field) answer)
                                                field)))
     for picked = (shepherd-question--pick-review-action choices submit)
     for field = (cdr (shepherd-question--picked-choice picked choices))
     while field do (shepherd-question--read-field field t))))

(defconst shepherd-question--other-label "Other (type your own)")

(defun shepherd-question--attach-other (field index)
  "Fold omp's optional custom-text FIELD into its named choice, if present.
INDEX maps wire names to (FIELD . SCHEMA). Match both the generated key
and the title: an unrelated text property can also end in `__other'."
  (let ((name (symbol-name (shepherd-question--field-key field))) (case-fold-search nil))
    (when (and (equal (shepherd-question--field-kind field) "string")
               (not (shepherd-question--field-required field))
               (string-match "\\`\\(.+\\)__other_*\\'" name))
      (let* ((base (match-string 1 name))
             (entry (gethash base index))
             (parent (car entry))
             (schema (cdr entry))
             (text (cdr (gethash name index)))
             (title (alist-get 'title text)))
        (when (and parent (member (shepherd-question--field-kind parent) '(choice "array"))
                   (not (shepherd-question--field-other parent))
                   (cl-every (lambda (prop) (or (memq (car prop) '(type title description _meta))
                                                (eq (cdr prop) :null))) text)
                   (or (and (string-match-p "\\`q[0-9]+__other\\'" name)
                            (equal title shepherd-question--other-label))
                       (and (stringp (alist-get 'title schema))
                            (equal title (concat (alist-get 'title schema) " — Other")))
                       ;; A lone checkbox uses its own label as its title.
                       (and (equal (alist-get 'type schema) "boolean")
                            (or (equal title (concat base " — Other"))
                                (and (stringp (alist-get 'description schema))
                                     (equal title (concat (alist-get 'description schema) " — Other")))))))
          (let* ((choices (shepherd-question--field-choices parent))
                 (label (shepherd-question--unique-label shepherd-question--other-label choices)))
            (setf (shepherd-question--field-other parent) field
                  (shepherd-question--field-choices parent) (append choices (list (cons label :other)))))
          t)))))

(defun shepherd-question-prepare (schema &optional merge-omp-other)
  "Prepare SCHEMA's fields for `shepherd-question-read' without prompting.
SCHEMA uses `json-parse-string' alists with symbol keys and vector arrays.
With MERGE-OMP-OTHER, fold omp's generated custom-text properties into choices.
Signal `shepherd-question-unsupported' if SCHEMA is not supported."
  (shepherd-question--check-keys schema '(type properties required))
  (let ((properties (alist-get 'properties schema))
        (required (shepherd-question--keyword 'required schema)))
    (unless (and (equal (alist-get 'type schema) "object")
                 (assq 'properties schema)
                 (shepherd-question--object-p properties)
                 (or (null required)
                     (and (vectorp required)
                          (cl-every (lambda (key)
                                      (and (stringp key)
                                           (cl-find key properties :test #'equal
                                                    :key (lambda (entry) (symbol-name (car entry))))))
                                    required))))
      (shepherd-question--unsupported "Expected an ACP form object with named fields"))
    (let ((index (when merge-omp-other (make-hash-table :test #'equal))) fields)
      (dolist (property properties)
        (let* ((key (car property))
               (name (symbol-name key))
               (field (shepherd-question--prepare-field key (cdr property) (cl-find name required :test #'equal))))
          (when index (puthash name (cons field (cdr property)) index))
          (push field fields)))
      (setq fields (nreverse fields))
      (if index
          (cl-delete-if (lambda (field) (shepherd-question--attach-other field index)) fields)
        fields))))

(defun shepherd-question-preview (message fields)
  "Describe MESSAGE and its offered FIELDS without reading or including answers.
Use the same labels as the completion picker, in the order the agent sent them."
  (let* ((message (string-trim message))
         (generic (or (equal message "Fill in the form")
                      (string-match-p "\\`Answer [0-9]+ questions\\'" message)))
         (single (null (cdr fields)))
         previous)
    (with-temp-buffer
      (unless (and generic fields) (insert message))
      (dolist (field fields)
        (let* ((title (shepherd-question--field-title field))
               (kind (shepherd-question--field-kind field)))
          (unless (and (not previous) (not generic)
                       (or (equal title message)
                           (and single (equal title (symbol-name (shepherd-question--field-key field))))))
            (unless (bobp) (insert "\n"))
            (insert title))
          (pcase kind
            ("string" (unless (string-suffix-p "(type your own)" title) (insert " (free text)")))
            ("array" (insert " (select multiple)")))
          (dolist (choice (shepherd-question--field-choices field))
            (insert "\n  • " (car choice)))
          (setq previous title)))
      (buffer-string))))

(defun shepherd-question-read (fields)
  "Read and review answers for prepared FIELDS in the minibuffer.
FIELDS comes from `shepherd-question-prepare' and is updated in place.
Return an alist of JSON-ready values on submission, or nil for no answers.
Signal `quit' on \\[keyboard-quit]."
  (let ((history-add-new-input nil)
        ;; Vertico's optional repeat extension keeps a separate, savehist-able history.
        (minibuffer-setup-hook (remq 'vertico-repeat-save minibuffer-setup-hook))
        (completion-ignore-case t))
    (mapc #'shepherd-question--read-field fields)
    (shepherd-question--review fields)
    (let (content)
      (dolist (field fields (nreverse content))
        (when-let* ((answer (shepherd-question--field-answer field)))
          (push (cons (shepherd-question--field-key field) answer) content))
        (when-let* ((other (shepherd-question--field-other field)) (answer (shepherd-question--field-answer other)))
          (push (cons (shepherd-question--field-key other) answer) content))))))

(provide 'shepherd-question)
;;; shepherd-question.el ends here
