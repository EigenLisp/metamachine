;;;; description.lisp
;;;; Reading descriptions as data.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(in-package #:eigl-metamachine)

(define-condition description-error (error)
  ((message :initarg :message :reader description-error-message
            :documentation "A description of the problem.")
   (form :initarg :form :initform nil :reader description-error-form
         :documentation "The form of the description in which the problem was
found, or NIL."))
  (:report (lambda (condition stream)
             (format stream "~A~@[~%In: ~S~]"
                     (description-error-message condition)
                     (description-error-form condition))))
  (:documentation "Signalled when a description is not valid."))

(defun %fail (form control &rest arguments)
  "Signal a DESCRIPTION-ERROR for FORM, with a message made from CONTROL and
ARGUMENTS as by FORMAT."
  (error 'description-error
         :message (apply #'format nil control arguments)
         :form form))

(defpackage #:eigl-description
  (:use)
  (:documentation "The package into which descriptions are read. It uses no
other package, so that reading a description interns nothing elsewhere."))

(defclass description ()
  ((name :initarg :name :reader description-name
         :documentation "The name of the description, a symbol.")
   (kind :initarg :kind :reader description-kind
         :documentation "Either :MACHINE or :TARGET.")
   (word-size :initarg :word-size :reader description-word-size
              :documentation "The width of a word of the machine, in bits.")
   (byte-order :initarg :byte-order :initform :little
               :reader description-byte-order
               :documentation "The order of bytes in a word: :LITTLE or :BIG.")
   (options :initarg :options :initform nil :reader description-options
            :documentation "The remaining options of the header, a property list.")
   (forms :initarg :forms :reader description-forms
          :documentation "The forms of the description that follow its header."))
  (:documentation "A description of a machine or of a target, as read from a file
and checked for its header, before expansion."))

(defmethod print-object ((description description) stream)
  (print-unreadable-object (description stream :type t)
    (format stream "~A ~(~A~)" (description-name description)
            (description-kind description))))

(defun named-p (object name)
  "True when OBJECT is a symbol whose name is NAME, compared without regard to
case. Descriptions are read into their own package, so their symbols are
compared by name."
  (and (symbolp object) (string-equal (symbol-name object) name)))

(defun form-kind (form)
  "Return the name of the kind of FORM, the symbol at its head, as a keyword,
or signal an error when FORM is not a list headed by a symbol."
  (unless (and (consp form) (symbolp (first form)))
    (%fail form "A form of a description must be a list headed by a symbol."))
  (intern (symbol-name (first form)) :keyword))

(defun read-forms (stream)
  "Read every form from STREAM as data: with *READ-EVAL* false, in the standard
syntax, into the package EIGL-DESCRIPTION. Return the list of forms."
  (with-standard-io-syntax
    (let ((*read-eval* nil)
          (*package* (find-package '#:eigl-description)))
      (loop with end = (list :end)
            for form = (read stream nil end)
            until (eq form end)
            collect form))))

(defun parse-description (forms)
  "Make a DESCRIPTION from FORMS, whose first element must be a header of the
form (DESCRIPTION name :kind kind :word-size bits ...). A description of kind
:LAYER holds forms that are added to a machine, such as the routines of its
host operating system. A description of kind :INSTRUCTION-SET gives the
registers and the encodings of the instructions of a native instruction set."
  (let ((header (first forms)))
    (unless (and (consp header) (eq (form-kind header) :description)
                 (symbolp (second header)))
      (%fail header "A description must begin with (description name ...)."))
    (destructuring-bind (name &rest options &key kind word-size
                                                 (byte-order :little)
                         &allow-other-keys)
        (rest header)
      (unless (member kind '(:machine :target :layer :instruction-set))
        (%fail header "The kind of a description must be :MACHINE, :TARGET, :LAYER or :INSTRUCTION-SET."))
      (unless (member word-size '(32 64))
        (%fail header "The word size must be 32 or 64."))
      (make-instance 'description
                     :name name :kind kind :word-size word-size
                     :byte-order byte-order :options options
                     :forms (rest forms)))))

(defun read-description (pathname)
  "Read the description in the file at PATHNAME."
  (with-open-file (stream pathname :external-format :utf-8)
    (parse-description (read-forms stream))))
