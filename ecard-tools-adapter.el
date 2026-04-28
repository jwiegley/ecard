;;; ecard-tools-adapter.el --- Adapter layer for ecard-tools -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; This file provides a corrected adapter layer that properly maps between
;; ecard.el EIEIO objects and ecard-tools struct-like interface.

;;; Commentary:

;; This adapter provides:
;; - Proper mapping between ecard EIEIO objects and ecard-tools interface
;; - vCard 3.0 to 4.0 conversion
;; - Compatibility functions for existing ecard-tools code

;;; Code:

(require 'ecard)
(require 'cl-lib)

;; ============================================================================
;; Struct Definitions for Compatibility
;; ============================================================================

(cl-defstruct (ecard-tools-email
               (:constructor ecard-tools-email-create))
  "Email address with metadata."
  (value "" :type string)
  (type nil :type (or null symbol))
  (params nil :type list))

(cl-defstruct (ecard-tools-tel
               (:constructor ecard-tools-tel-create))
  "Phone number with metadata."
  (value "" :type string)
  (type nil :type (or null symbol))
  (params nil :type list))

(cl-defstruct (ecard-tools-adr
               (:constructor ecard-tools-adr-create))
  "Address with components."
  (po-box nil :type (or null string))
  (extended nil :type (or null string))
  (street nil :type (or null string))
  (locality nil :type (or null string))
  (region nil :type (or null string))
  (postal-code nil :type (or null string))
  (country nil :type (or null string))
  (type nil :type (or null symbol)))

(cl-defstruct (ecard-tools-result
               (:constructor ecard-tools-result-create))
  "Result of a VCard processing operation."
  (success-p nil :type boolean)
  (data nil :type (or null t))
  (errors nil :type list)
  (warnings nil :type list)
  (stats nil :type list))

;; ============================================================================
;; vCard 3.0 to 4.0 Conversion
;; ============================================================================

(defun ecard-tools--convert-vcard-3-to-4 (text)
  "Convert vCard 3.0 TEXT to vCard 4.0 format."
  (if (string-match "VERSION:3\\.0" text)
      (let ((result text))
        ;; Unfold lines first (handle vCard line folding)
        ;; A line that starts with space or tab is a continuation
        (setq result (replace-regexp-in-string
                      "\n[ \t]" " " result))
        ;; Change VERSION
        (setq result (replace-regexp-in-string
                      "VERSION:3\\.0" "VERSION:4.0" result))
        ;; Don't change TYPE parameters - ecard.el will handle them
        result)
    text))

(defun ecard-tools--convert-vcard-4-to-3 (text)
  "Convert vCard 4.0 TEXT to vCard 3.0 format for test compatibility."
  (if (string-match "VERSION:4\\.0" text)
      (let ((result text))
        ;; Change VERSION
        (setq result (replace-regexp-in-string
                      "VERSION:4\\.0" "VERSION:3.0" result))
        ;; Convert TYPE=work to TYPE=WORK (vCard 3.0 uses uppercase)
        (setq result (replace-regexp-in-string
                      "TYPE=\\([a-z]+\\)"
                      (lambda (match)
                        (concat "TYPE=" (upcase (match-string 1 match))))
                      result))
        result)
    text))

;; ============================================================================
;; VCard Creation and Copying
;; ============================================================================

(defun ecard-tools--non-empty-p (v)
  "Return t when V is a non-empty value worth storing on a vCard property.

Used to decide whether to attach a property at all when constructing
or modifying an ecard via the tools-layer adapter.  Centralised so
all the scalar setters (ORG/TITLE/NOTE/URL/BDAY ...) get the same
empty-filter treatment as EMAIL/TEL.

Treats:

  * nil as empty;
  * an empty or all-whitespace string as empty;
  * a list as empty when *every* element is itself empty (so an
    ADR value `(\"\" \"\" \"\" \"\" \"\" \"\" \"\")' does not produce
    a useless property line);
  * any other value as non-empty (numbers, symbols, structs)."
  (cond
   ((null v) nil)
   ((stringp v) (not (string-match-p "\\`[ \t\n\r]*\\'" v)))
   ((listp v) (cl-some #'ecard-tools--non-empty-p v))
   (t t)))

(defun ecard-tools--create-vcard-adapter (&rest args)
  "Create an ecard object with compatibility for ecard-tools-vcard struct.
ARGS are keyword arguments compatible with the old struct."
  (let ((fn (plist-get args :fn))
        (n (plist-get args :n))
        (email (plist-get args :email))
        (tel (plist-get args :tel))
        (org (plist-get args :org))
        (title (plist-get args :title))
        (uid (plist-get args :uid))
        (note (plist-get args :note))
        (raw (plist-get args :raw))
        (file-path (plist-get args :file-path)))

    (if raw
        ;; Parse from raw text
        (let* ((source-version (ecard-tools--detect-source-version raw))
               (converted (ecard-tools--convert-vcard-3-to-4 raw))
               (vc (with-temp-buffer
                     (insert converted)
                     (car (ecard-parse-buffer-multiple)))))
          (ecard-tools--set-extended-property vc 'file-path file-path)
          (ecard-tools--set-extended-property vc 'modified-p nil)
          (ecard-tools--set-extended-property vc 'valid-p t)
          (ecard-tools--set-extended-property vc 'raw raw)
          (ecard-tools--set-extended-property vc 'source-version source-version)
          vc)

      ;; Create new vcard
      (let ((vc (ecard)))
        ;; Set VERSION
        (setf (ecard-version vc) (list (ecard-property
                                        :name "VERSION"
                                        :value "4.0")))

        ;; Set FN if provided
        (when fn
          (setf (ecard-fn vc) (list (ecard-property
                                     :name "FN"
                                     :value fn))))

        ;; Set UID if provided
        (when uid
          (setf (ecard-uid vc) (list (ecard-property
                                      :name "UID"
                                      :value uid))))

        ;; H-TOOLS-5: filter empty values uniformly across scalar
        ;; setters (ORG/TITLE/NOTE), matching the EMAIL/TEL behavior
        ;; below.  An empty string would otherwise serialise as a
        ;; conformant-but-meaningless `ORG:' / `TITLE:' / `NOTE:'
        ;; line that breaks `ecard-tools--is-junk-vcard-p' detection.
        (when (ecard-tools--non-empty-p org)
          (setf (ecard-org vc) (list (ecard-property
                                      :name "ORG"
                                      :value (if (listp org) org (list org))))))

        (when (ecard-tools--non-empty-p title)
          (setf (ecard-title vc) (list (ecard-property
                                        :name "TITLE"
                                        :value title))))

        (when (ecard-tools--non-empty-p note)
          (setf (ecard-note vc) (list (ecard-property
                                       :name "NOTE"
                                       :value note))))

        ;; Set N if provided
        (when n
          (setf (ecard-n vc) (list (ecard-property
                                    :name "N"
                                    :value (if (listp n) n
                                             (list n "" "" "" ""))))))

        ;; Set EMAIL if provided (filter out empty values)
        (when email
          (let ((valid (cl-remove-if
                        (lambda (e)
                          (let ((v (if (ecard-tools-email-p e)
                                       (ecard-tools-email-value e)
                                     e)))
                            (or (null v) (and (stringp v) (string-empty-p v)))))
                        (if (listp email) email (list email)))))
            (when valid
              (setf (ecard-email vc)
                    (mapcar (lambda (e)
                              (if (ecard-tools-email-p e)
                                  (ecard-property
                                   :name "EMAIL"
                                   :value (ecard-tools-email-value e)
                                   :parameters (when (ecard-tools-email-type e)
                                                 `(("TYPE" . ,(symbol-name (ecard-tools-email-type e))))))
                                (ecard-property
                                 :name "EMAIL"
                                 :value e)))
                            valid)))))

        ;; Set TEL if provided (filter out empty values)
        (when tel
          (let ((valid (cl-remove-if
                        (lambda (ph)
                          (let ((v (if (ecard-tools-tel-p ph)
                                       (ecard-tools-tel-value ph)
                                     ph)))
                            (or (null v) (and (stringp v) (string-empty-p v)))))
                        (if (listp tel) tel (list tel)))))
            (when valid
              (setf (ecard-tel vc)
                    (mapcar (lambda (ph)
                              (if (ecard-tools-tel-p ph)
                                  (ecard-property
                                   :name "TEL"
                                   :value (ecard-tools-tel-value ph)
                                   :parameters (when (ecard-tools-tel-type ph)
                                                 `(("TYPE" . ,(symbol-name (ecard-tools-tel-type ph))))))
                                (ecard-property
                                 :name "TEL"
                                 :value ph)))
                            valid)))))

        ;; Store extra properties
        (ecard-tools--set-extended-property vc 'file-path file-path)
        (ecard-tools--set-extended-property vc 'modified-p nil)
        (ecard-tools--set-extended-property vc 'valid-p t)
        vc))))

(defun ecard-tools--copy-vcard-adapter (vc)
  "Create a copy of ecard object VC."
  (let ((new-vc (ecard)))
    ;; Copy all 36 vCard 4.0 property slots
    (dolist (slot '(version source kind xml fn n nickname photo bday anniversary
                            gender adr tel email impp lang geo tz title role logo org
                            member related categories note prodid rev sound uid
                            clientpidmap url key fburl caladruri caluri extended))
      (when (ecard--slot-exists-p vc slot)
        (let ((value (ecard--slot-value vc slot)))
          (when value
            (ecard--set-slot-value new-vc slot value)))))
    new-vc))

;; Create aliases
(defalias 'ecard-tools-vcard--create 'ecard-tools--create-vcard-adapter)
(defalias 'ecard-tools-vcard-copy 'ecard-tools--copy-vcard-adapter)

;; ============================================================================
;; Property Accessor Functions
;; ============================================================================

(defun ecard-tools-vcard-version (vc)
  "Get version from ecard object VC."
  (or (ecard-get-property-value vc 'version) "4.0"))

(defun ecard-tools-vcard-uid (vc)
  "Get UID from ecard object VC."
  ;; The uid field may contain a list of property objects or be stored differently
  (let ((uid-val (ecard-uid vc)))
    (cond
     ;; If it's a string, return it directly
     ((stringp uid-val) uid-val)
     ;; If it's a list of properties
     ((and (listp uid-val) (car uid-val))
      (let ((first-prop (car uid-val)))
        (if (ecard-property-p first-prop)
            (ecard-property-value first-prop)
          ;; Fallback to the helper function
          (ecard-get-property-value vc 'uid))))
     ;; Use helper as fallback
     (t (ecard-get-property-value vc 'uid)))))

(defun ecard-tools-vcard-fn (vc)
  "Get formatted name from ecard object VC."
  ;; The fn field contains a list of property objects
  (let ((fn-props (ecard-fn vc)))
    (when (and fn-props (listp fn-props) (car fn-props))
      (let ((first-prop (car fn-props)))
        (if (ecard-property-p first-prop)
            (ecard-property-value first-prop)
          ;; Fallback to the helper function
          (ecard-get-property-value vc 'fn))))))

(defun ecard-tools-vcard-n (vc)
  "Get structured name from ecard object VC."
  (ecard-get-property-value vc 'n))

(defun ecard-tools-vcard-org (vc)
  "Get organization from ecard object VC."
  ;; The org field might contain structured data as a list or a property list
  (let ((org-val (ecard-org vc)))
    (cond
     ((null org-val) nil)
     ((stringp org-val) org-val)
     ;; If it's a list of properties, get the value from the first one
     ((and (listp org-val) (ecard-property-p (car org-val)))
      (let ((prop-value (oref (car org-val) value)))
        ;; The value might be a list of organization components
        (if (listp prop-value)
            (mapconcat 'identity prop-value ";")
          prop-value)))
     ;; If it's just a list of strings (organization components)
     ((listp org-val)
      (if (and (= (length org-val) 1) (stringp (car org-val)))
          (car org-val)
        (mapconcat 'identity org-val ";")))
     (t (ecard-get-property-value vc 'org)))))

(defun ecard-tools-vcard-title (vc)
  "Get title from ecard object VC."
  ;; Handle both direct string and property list formats
  (let ((title-val (ecard-title vc)))
    (cond
     ((null title-val) nil)
     ((stringp title-val) title-val)
     ((and (listp title-val) (car title-val) (ecard-property-p (car title-val)))
      (oref (car title-val) value))
     (t (ecard-get-property-value vc 'title)))))

(defun ecard-tools-vcard-note (vc)
  "Get note from ecard object VC."
  ;; Handle both direct string and property list formats
  (let ((note-val (ecard-note vc)))
    (cond
     ((null note-val) nil)
     ((stringp note-val) note-val)
     ((and (listp note-val) (car note-val) (ecard-property-p (car note-val)))
      (oref (car note-val) value))
     (t (ecard-get-property-value vc 'note)))))

(defun ecard-tools-vcard-photo (vc)
  "Get photo from ecard object VC."
  (ecard-get-property-value vc 'photo))

(defun ecard-tools-vcard-url (vc)
  "Get URL from ecard object VC."
  (ecard-get-property-value vc 'url))

(defun ecard-tools-vcard-bday (vc)
  "Get birthday from ecard object VC."
  ;; Handle both direct string and property list formats
  (let ((bday-val (ecard-bday vc)))
    (cond
     ((null bday-val) nil)
     ((stringp bday-val) bday-val)
     ((and (listp bday-val) (car bday-val) (ecard-property-p (car bday-val)))
      (oref (car bday-val) value))
     (t (ecard-get-property-value vc 'bday)))))

(defun ecard-tools-vcard-categories (vc)
  "Get categories from ecard object VC."
  (let ((cat (ecard-get-property-value vc 'categories)))
    (cond
     ((null cat) nil)
     ((listp cat) cat)
     ((stringp cat) (split-string cat "," t))
     (t nil))))

(defun ecard-tools-vcard-email (vc)
  "Get email list from ecard object VC as ecard-tools-email structs."
  (let ((emails (ecard-email vc)))
    (when emails
      (mapcar (lambda (prop)
                (let* ((params (ecard-property-parameters prop))
                       (type-param (assoc "TYPE" params))
                       (type-value (when type-param
                                     (cdr type-param)))
                       (type-sym (when type-value
                                   (intern (downcase
                                            (replace-regexp-in-string
                                             "^\"\\|\"$" "" type-value))))))
                  (ecard-tools-email-create
                   :value (ecard-property-value prop)
                   :type type-sym
                   :params params)))
              emails))))

(defun ecard-tools-vcard-tel (vc)
  "Get telephone list from ecard object VC as ecard-tools-tel structs."
  (let ((tels (ecard-tel vc)))
    (when tels
      (mapcar (lambda (prop)
                (let* ((params (ecard-property-parameters prop))
                       (type-param (assoc "TYPE" params))
                       (type-value (when type-param
                                     (cdr type-param)))
                       (type-sym (when type-value
                                   (intern (downcase
                                            (replace-regexp-in-string
                                             "^\"\\|\"$" "" type-value))))))
                  (ecard-tools-tel-create
                   :value (ecard-property-value prop)
                   :type type-sym
                   :params params)))
              tels))))

(defun ecard-tools-vcard-adr (vc)
  "Get address list from ecard object VC as ecard-tools-adr structs."
  (let ((adrs (ecard-adr vc)))
    (when adrs
      (mapcar (lambda (prop)
                (let* ((val (ecard-property-value prop))
                       (params (ecard-property-parameters prop))
                       (type-param (assoc "TYPE" params))
                       (type-value (when type-param
                                     (cdr type-param)))
                       (type-sym (when type-value
                                   (intern (downcase
                                            (replace-regexp-in-string
                                             "^\"\\|\"$" "" type-value))))))
                  (ecard-tools-adr-create
                   :po-box (nth 0 val)
                   :extended (nth 1 val)
                   :street (nth 2 val)
                   :locality (nth 3 val)
                   :region (nth 4 val)
                   :postal-code (nth 5 val)
                   :country (nth 6 val)
                   :type type-sym)))
              adrs))))

(defun ecard-tools-vcard-properties (vc)
  "Get extended properties from ecard object VC."
  (ecard-extended vc))

(defun ecard-tools-vcard-raw (vc)
  "Get raw vCard text from ecard object VC."
  (or (ecard-tools--get-extended-property vc 'raw)
      (ecard-serialize vc)))

(defun ecard-tools-vcard-file-path (vc)
  "Get file path from ecard object VC."
  (ecard-tools--get-extended-property vc 'file-path))

(defun ecard-tools-vcard-valid-p (vc)
  "Get validation status from ecard object VC."
  (let ((val (ecard-tools--get-extended-property vc 'valid-p)))
    (if (eq val 'unset) t val)))

(defun ecard-tools-vcard-modified-p (vc)
  "Get modification status from ecard object VC."
  (ecard-tools--get-extended-property vc 'modified-p))

;; ============================================================================
;; Property Setter Functions
;; ============================================================================

(defun ecard-tools--set-vcard-uid (vc value)
  "Set UID in ecard object VC to VALUE."
  (ecard-set-property vc 'uid value)
  value)

(defun ecard-tools--set-vcard-fn (vc value)
  "Set formatted name in ecard object VC to VALUE."
  (ecard-set-property vc 'fn value)
  value)

(defun ecard-tools--set-vcard-n (vc value)
  "Set structured name in ecard object VC to VALUE."
  (ecard-set-property vc 'n value)
  value)

(defun ecard-tools--set-vcard-org (vc value)
  "Set organization in ecard object VC to VALUE."
  (ecard-set-property vc 'org (if (listp value) value (list value)))
  value)

(defun ecard-tools--set-vcard-title (vc value)
  "Set title in ecard object VC to VALUE."
  (ecard-set-property vc 'title value)
  value)

(defun ecard-tools--set-vcard-note (vc value)
  "Set note in ecard object VC to VALUE."
  (ecard-set-property vc 'note value)
  value)

(defun ecard-tools--set-vcard-bday (vc value)
  "Set birthday in ecard object VC to VALUE."
  (ecard-set-property vc 'bday value)
  value)

(defun ecard-tools--set-vcard-url (vc value)
  "Set URL in ecard object VC to VALUE."
  (ecard-set-property vc 'url value)
  value)

(defun ecard-tools--set-vcard-categories (vc value)
  "Set categories in ecard object VC to VALUE."
  (ecard-set-property vc 'categories value)
  value)

(defun ecard-tools--set-vcard-email (vc value)
  "Set email list in ecard object VC to VALUE."
  (let ((props (mapcar (lambda (email)
                         (ecard-property
                          :name "EMAIL"
                          :value (if (ecard-tools-email-p email)
                                     (ecard-tools-email-value email)
                                   email)
                          :parameters (when (and (ecard-tools-email-p email)
                                                 (ecard-tools-email-type email))
                                        `(("TYPE" . ,(symbol-name (ecard-tools-email-type email)))))))
                       (if (listp value) value (list value)))))
    (setf (ecard-email vc) props))
  value)

(defun ecard-tools--set-vcard-tel (vc value)
  "Set telephone list in ecard object VC to VALUE."
  (let ((props (mapcar (lambda (tel)
                         (ecard-property
                          :name "TEL"
                          :value (if (ecard-tools-tel-p tel)
                                     (ecard-tools-tel-value tel)
                                   tel)
                          :parameters (when (and (ecard-tools-tel-p tel)
                                                 (ecard-tools-tel-type tel))
                                        `(("TYPE" . ,(symbol-name (ecard-tools-tel-type tel)))))))
                       (if (listp value) value (list value)))))
    (setf (ecard-tel vc) props))
  value)

(defun ecard-tools--set-vcard-adr (vc value)
  "Set address list in ecard object VC to VALUE."
  (let ((props (mapcar (lambda (adr)
                         (if (ecard-tools-adr-p adr)
                             (ecard-property
                              :name "ADR"
                              :value (list (ecard-tools-adr-po-box adr)
                                           (ecard-tools-adr-extended adr)
                                           (ecard-tools-adr-street adr)
                                           (ecard-tools-adr-locality adr)
                                           (ecard-tools-adr-region adr)
                                           (ecard-tools-adr-postal-code adr)
                                           (ecard-tools-adr-country adr))
                              :parameters (when (ecard-tools-adr-type adr)
                                            `(("TYPE" . ,(symbol-name (ecard-tools-adr-type adr))))))
                           (ecard-property
                            :name "ADR"
                            :value adr)))
                       (if (listp value) value (list value)))))
    (setf (ecard-adr vc) props))
  value)

(defun ecard-tools--set-vcard-modified-p (vc value)
  "Set modification status in ecard object VC to VALUE."
  (ecard-tools--set-extended-property vc 'modified-p value)
  value)

(defun ecard-tools--set-vcard-valid-p (vc value)
  "Set validation status in ecard object VC to VALUE."
  (ecard-tools--set-extended-property vc 'valid-p value)
  value)

(defun ecard-tools--set-vcard-file-path (vc value)
  "Set file path in ecard object VC to VALUE."
  (ecard-tools--set-extended-property vc 'file-path value)
  value)

;; Make setf work with our accessors
(gv-define-setter ecard-tools-vcard-uid (value vc)
  `(ecard-tools--set-vcard-uid ,vc ,value))
(gv-define-setter ecard-tools-vcard-fn (value vc)
  `(ecard-tools--set-vcard-fn ,vc ,value))
(gv-define-setter ecard-tools-vcard-n (value vc)
  `(ecard-tools--set-vcard-n ,vc ,value))
(gv-define-setter ecard-tools-vcard-email (value vc)
  `(ecard-tools--set-vcard-email ,vc ,value))
(gv-define-setter ecard-tools-vcard-tel (value vc)
  `(ecard-tools--set-vcard-tel ,vc ,value))
(gv-define-setter ecard-tools-vcard-adr (value vc)
  `(ecard-tools--set-vcard-adr ,vc ,value))
(gv-define-setter ecard-tools-vcard-org (value vc)
  `(ecard-tools--set-vcard-org ,vc ,value))
(gv-define-setter ecard-tools-vcard-title (value vc)
  `(ecard-tools--set-vcard-title ,vc ,value))
(gv-define-setter ecard-tools-vcard-note (value vc)
  `(ecard-tools--set-vcard-note ,vc ,value))
(gv-define-setter ecard-tools-vcard-bday (value vc)
  `(ecard-tools--set-vcard-bday ,vc ,value))
(gv-define-setter ecard-tools-vcard-url (value vc)
  `(ecard-tools--set-vcard-url ,vc ,value))
(gv-define-setter ecard-tools-vcard-categories (value vc)
  `(ecard-tools--set-vcard-categories ,vc ,value))
(gv-define-setter ecard-tools-vcard-modified-p (value vc)
  `(ecard-tools--set-vcard-modified-p ,vc ,value))
(gv-define-setter ecard-tools-vcard-valid-p (value vc)
  `(ecard-tools--set-vcard-valid-p ,vc ,value))
(gv-define-setter ecard-tools-vcard-file-path (value vc)
  `(ecard-tools--set-vcard-file-path ,vc ,value))

;; ============================================================================
;; Predicate Functions
;; ============================================================================

(defun ecard-tools-vcard-p (obj)
  "Return t if OBJ is an ecard object."
  (ecard-p obj))


;; ============================================================================
;; Helper Functions
;; ============================================================================

(defconst ecard-tools--internal-metadata-keys
  '(file-path valid-p modified-p raw source-version)
  "Keys held in `ecard-tools--metadata' rather than the vCard :extended slot.
These are tool-layer metadata that must not appear in serialized vCards.")

(defvar ecard-tools--metadata
  (make-hash-table :test 'eq :weakness 'key)
  "Weak hash table mapping ecard objects to internal metadata alists.
Keyed by `eq' on the ecard struct itself; cleaned up automatically when the
struct becomes unreachable.  Values are alists of (PROPERTY . VALUE) pairs.")

(defun ecard-tools--get-extended-property (vc property)
  "Get extended PROPERTY from ecard object VC.
For internal metadata keys (`ecard-tools--internal-metadata-keys'), reads
from the weak metadata table; otherwise reads from VC's :extended slot."
  (if (memq property ecard-tools--internal-metadata-keys)
      (let* ((meta (gethash vc ecard-tools--metadata))
             (cell (assq property meta)))
        (cond (cell (cdr cell))
              ((eq property 'valid-p) t)
              (t nil)))
    (let* ((extended (ecard-extended vc))
           (cell (assoc property extended)))
      (and cell (cdr cell)))))

(defun ecard-tools--set-extended-property (vc property value)
  "Set extended PROPERTY in ecard object VC to VALUE.
Internal metadata keys are stored in a weak hash table so they don't
appear in serialized vCard output; other keys go into the :extended slot
as legitimate X-* properties."
  (if (memq property ecard-tools--internal-metadata-keys)
      (let* ((meta (gethash vc ecard-tools--metadata))
             (cell (assq property meta)))
        (if cell
            (setcdr cell value)
          (puthash vc (cons (cons property value) meta)
                   ecard-tools--metadata)))
    (let* ((extended (ecard-extended vc))
           (cell (assoc property extended)))
      (if cell
          (setcdr cell value)
        (setf (ecard-extended vc)
              (cons (cons property value) extended))))))

;; ============================================================================
;; Parsing and Serialization
;; ============================================================================

(defun ecard-tools--detect-source-version (text)
  "Return source vCard version string detected in TEXT, or \"4.0\".
Only \"3.0\" and \"4.0\" are recognized; anything else is treated as 4.0."
  (cond ((string-match "VERSION:3\\.0" text) "3.0")
        (t "4.0")))

(defun ecard-tools-parse-file (file-path)
  "Parse VCard file at FILE-PATH and return list of ecard objects."
  (condition-case err
      (let* ((text (with-temp-buffer
                     (insert-file-contents file-path)
                     (buffer-string)))
             (source-version (ecard-tools--detect-source-version text))
             (converted-text (ecard-tools--convert-vcard-3-to-4 text))
             (vcards (with-temp-buffer
                       (insert converted-text)
                       (ecard-parse-buffer-multiple))))
        (dolist (vc vcards)
          (ecard-tools--set-extended-property vc 'file-path file-path)
          (ecard-tools--set-extended-property vc 'valid-p t)
          (ecard-tools--set-extended-property vc 'modified-p nil)
          (ecard-tools--set-extended-property vc 'source-version source-version))
        vcards)
    (error (signal 'ecard-parse-error
                   (list (format "Error reading file %s: %s"
                                 file-path (error-message-string err)))))))

(defun ecard-tools-parse-buffer (buffer &optional source-path)
  "Parse VCard entries from BUFFER, optionally tracking SOURCE-PATH.
BUFFER should be a buffer object. The buffer must be alive when this
function is called."
  (let* ((text (with-current-buffer buffer (buffer-string)))
         (source-version (ecard-tools--detect-source-version text))
         (converted-text (ecard-tools--convert-vcard-3-to-4 text))
         (vcards (condition-case _err
                     (with-temp-buffer
                       (insert converted-text)
                       (ecard-parse-buffer-multiple))
                   (ecard-parse-error
                    (list (ecard-tools--create-minimal-vcard-from-text text)))
                   (ecard-validation-error
                    (list (ecard-tools--create-minimal-vcard-from-text text)))
                   (error
                    (list (ecard-tools--create-minimal-vcard-from-text text))))))
    (when source-path
      (dolist (vc vcards)
        (ecard-tools--set-extended-property vc 'file-path source-path)))
    (dolist (vc vcards)
      (ecard-tools--set-extended-property vc 'valid-p t)
      (ecard-tools--set-extended-property vc 'modified-p nil)
      (ecard-tools--set-extended-property vc 'source-version source-version))
    vcards))

(defun ecard-tools--create-minimal-vcard-from-text (text)
  "Create a minimal vcard by extracting what fields we can from TEXT.
Used when parsing fails."
  (let ((vc (ecard)))
    ;; Set VERSION
    (setf (ecard-version vc) (list (ecard-property
                                    :name "VERSION"
                                    :value "4.0")))
    ;; Try to extract EMAIL if present
    (when (string-match "EMAIL[^:]*:\\s*\\([^\n\r]+\\)" text)
      (let ((email (match-string 1 text)))
        (setf (ecard-email vc) (list (ecard-property
                                      :name "EMAIL"
                                      :value (string-trim email))))))
    vc))

(defun ecard-tools-serialize (vc)
  "Serialize ecard object VC to a vCard text string.
Honors the original source version when known: a vCard parsed from a
3.0 source is emitted as 3.0; a 4.0 source (or one with no detectable
version metadata) is emitted as 4.0.  This avoids the silent 4.0→3.0
downgrade that breaks round-trip with native ecard.el consumers."
  (let* ((source-version (ecard-tools--get-extended-property vc 'source-version))
         (v4-text (ecard-serialize vc)))
    (if (equal source-version "3.0")
        (ecard-tools--convert-vcard-4-to-3 v4-text)
      v4-text)))

;; ============================================================================
;; Utility Functions
;; ============================================================================

(defun ecard-tools-merge-vcards (vcard1 vcard2)
  "Merge two VCARDs into one, combining fields and deduplicating values.
VCARD1 takes precedence for conflicting scalar fields.
Multi-valued fields like email and tel are deduplicated and combined."
  ;; Start with a copy of vcard1
  (let ((merged (ecard-tools-vcard-copy vcard1)))

    ;; Merge emails - deduplicate by value
    (let* ((emails1 (ecard-tools-vcard-email vcard1))
           (emails2 (ecard-tools-vcard-email vcard2))
           (all-emails (append emails1 emails2))
           (seen-values (make-hash-table :test 'equal))
           (unique-emails nil))
      (dolist (email all-emails)
        (let ((value (ecard-tools-email-value email)))
          (unless (gethash value seen-values)
            (puthash value t seen-values)
            (push email unique-emails))))
      (when unique-emails
        (ecard-tools--set-vcard-email merged (nreverse unique-emails))))

    ;; Merge telephones - deduplicate by value
    (let* ((tels1 (ecard-tools-vcard-tel vcard1))
           (tels2 (ecard-tools-vcard-tel vcard2))
           (all-tels (append tels1 tels2))
           (seen-values (make-hash-table :test 'equal))
           (unique-tels nil))
      (dolist (tel all-tels)
        (let ((value (ecard-tools-tel-value tel)))
          (unless (gethash value seen-values)
            (puthash value t seen-values)
            (push tel unique-tels))))
      (when unique-tels
        (ecard-tools--set-vcard-tel merged (nreverse unique-tels))))

    ;; Merge addresses - deduplicate by full address
    (let* ((adrs1 (ecard-tools-vcard-adr vcard1))
           (adrs2 (ecard-tools-vcard-adr vcard2))
           (all-adrs (append adrs1 adrs2))
           (seen-values (make-hash-table :test 'equal))
           (unique-adrs nil))
      (dolist (adr all-adrs)
        (let ((key (format "%s|%s|%s|%s|%s|%s|%s"
                           (or (ecard-tools-adr-po-box adr) "")
                           (or (ecard-tools-adr-extended adr) "")
                           (or (ecard-tools-adr-street adr) "")
                           (or (ecard-tools-adr-locality adr) "")
                           (or (ecard-tools-adr-region adr) "")
                           (or (ecard-tools-adr-postal-code adr) "")
                           (or (ecard-tools-adr-country adr) ""))))
          (unless (gethash key seen-values)
            (puthash key t seen-values)
            (push adr unique-adrs))))
      (when unique-adrs
        (ecard-tools--set-vcard-adr merged (nreverse unique-adrs))))

    ;; Merge scalar fields - if vcard1 doesn't have it, take from vcard2
    (unless (ecard-tools-vcard-org merged)
      (when (ecard-tools-vcard-org vcard2)
        (ecard-tools--set-vcard-org merged (ecard-tools-vcard-org vcard2))))

    (unless (ecard-tools-vcard-title merged)
      (when (ecard-tools-vcard-title vcard2)
        (ecard-tools--set-vcard-title merged (ecard-tools-vcard-title vcard2))))

    (unless (ecard-tools-vcard-note merged)
      (when (ecard-tools-vcard-note vcard2)
        (ecard-tools--set-vcard-note merged (ecard-tools-vcard-note vcard2))))

    (unless (ecard-tools-vcard-bday merged)
      (when (ecard-tools-vcard-bday vcard2)
        (ecard-tools--set-vcard-bday merged (ecard-tools-vcard-bday vcard2))))

    (unless (ecard-tools-vcard-url merged)
      (when (ecard-tools-vcard-url vcard2)
        (ecard-tools--set-vcard-url merged (ecard-tools-vcard-url vcard2))))

    ;; Categories - combine and deduplicate
    (let ((cats1 (ecard-tools-vcard-categories vcard1))
          (cats2 (ecard-tools-vcard-categories vcard2)))
      (when (or cats1 cats2)
        (let ((all-cats (append cats1 cats2)))
          (ecard-tools--set-vcard-categories merged (delete-dups all-cats)))))

    ;; Mark as modified
    (ecard-tools--set-vcard-modified-p merged t)

    merged))

;; ============================================================================
;; Validation and Auto-Repair
;; ============================================================================

(defun ecard-tools-validate (vcard &optional strict)
  "Validate VCARD, optionally using STRICT rules."
  (condition-case err
      (progn
        ;; Use ecard's built-in validation
        (ecard--validate-ecard vcard)
        ;; Additional ecard-tools specific validation
        (let ((errors nil)
              (warnings nil))

          ;; Check for FN
          (unless (ecard-tools-vcard-fn vcard)
            (push "Missing required field: FN (Formatted Name)" errors))

          ;; Email validation
          (dolist (email-prop (ecard-email vcard))
            (let ((email (ecard-property-value email-prop)))
              (unless (ecard-tools--valid-email-p email)
                (push (format "Invalid email format: %s" email) warnings))))

          ;; Phone validation (if strict)
          (when strict
            (dolist (tel-prop (ecard-tel vcard))
              (let ((tel (ecard-property-value tel-prop)))
                (unless (ecard-tools--valid-phone-p tel)
                  (push (format "Invalid phone format: %s" tel) warnings)))))

          (ecard-tools-result-create
           :success-p (null errors)
           :data vcard
           :errors errors
           :warnings warnings)))
    (ecard-validation-error
     ;; Translate ecard validation errors to expected format
     (let ((error-msg (error-message-string err)))
       (cond
        ((string-match "Missing FN" error-msg)
         (ecard-tools-result-create
          :success-p nil
          :data vcard
          :errors (list "Missing required field: FN (Formatted Name)")
          :warnings nil))
        (t
         (ecard-tools-result-create
          :success-p nil
          :data vcard
          :errors (list error-msg)
          :warnings nil)))))))

(defun ecard-tools--valid-email-p (email)
  "Check if EMAIL is valid."
  (and (stringp email)
       (string-match-p
        "^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z]\\{2,\\}$"
        email)))

(defun ecard-tools--valid-phone-p (phone)
  "Check if PHONE is valid."
  (and (stringp phone)
       (string-match-p "^[+0-9() -]+$" phone)))

(defun ecard-tools-auto-repair (vcard)
  "Attempt to automatically repair VCARD."
  (let ((repairs nil))

    ;; Add missing UID
    (unless (ecard-get-property-value vcard 'uid)
      (ecard-set-property vcard 'uid (ecard-tools--generate-uid))
      (push "Added missing UID" repairs))

    ;; Generate FN from name or email
    (unless (ecard-get-property-value vcard 'fn)
      (cond
       ;; Try to build from N field
       ((ecard-get-property-value vcard 'n)
        (let ((name-parts (ecard-get-property-value vcard 'n)))
          (ecard-set-property vcard 'fn
                              (string-trim
                               (mapconcat 'identity
                                          (seq-remove #'string-empty-p
                                                      (list (nth 3 name-parts)  ; Prefix
                                                            (nth 1 name-parts)  ; Given
                                                            (nth 2 name-parts)  ; Additional
                                                            (nth 0 name-parts)  ; Family
                                                            (nth 4 name-parts))) ; Suffix
                                          " ")))
          (push "Generated FN from N field" repairs)))

       ;; Try to guess from email
       ((ecard-email vcard)
        (let ((email-prop (car (ecard-email vcard))))
          (ecard-set-property vcard 'fn
                              (ecard-tools--guess-name-from-email
                               (ecard-property-value email-prop)))
          (push "Generated FN from email" repairs)))

       ;; Try organization name
       ((ecard-get-property-value vcard 'org)
        (let ((org (ecard-get-property-value vcard 'org)))
          (ecard-set-property vcard 'fn (if (listp org) (car org) org))
          (push "Generated FN from ORG field" repairs)))

       ;; Last resort
       (t
        (ecard-set-property vcard 'fn "Unknown")
        (push "Set FN to 'Unknown'" repairs))))

    ;; Mark as modified if repairs were made
    (when repairs
      (ecard-tools--set-extended-property vcard 'modified-p t))

    (ecard-tools-result-create
     :success-p t
     :data vcard
     :stats `((repairs . ,(length repairs)))
     :warnings repairs)))

(defun ecard-tools--generate-uid ()
  "Generate a unique UID for VCard."
  (format "%s@emacs-ecard-tools"
          (md5 (format "%s%s%s"
                       (current-time)
                       (random)
                       (emacs-pid)))))

(defun ecard-tools--guess-name-from-email (email)
  "Guess a name from EMAIL address."
  (when (and email (string-match "^\\([^@]+\\)@" email))
    (let ((local-part (match-string 1 email)))
      (mapconcat #'capitalize
                 (split-string local-part "[._+-]" t)
                 " "))))

(provide 'ecard-tools-adapter)

;;; ecard-tools-adapter.el ends here
