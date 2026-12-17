(in-package #:cbor-protocol)

(define-condition cbor-error (error)
  ((message :initarg :message :reader cbor-error-message :initform nil)
   (cause :initarg :cause :reader cbor-error-cause :initform nil
          :documentation "The condition behind this one (invalid UTF-8), or NIL."))
  (:report (lambda (c s)
             (format s "CBOR error~@[: ~a~]" (cbor-error-message c)))))

(define-condition cbor-encode-error (cbor-error) ())

(define-condition cbor-parse-error (cbor-error) ())

(define-condition cbor-limit-error (cbor-error) ())

(define-condition cbor-parse-limit-error (cbor-parse-error cbor-limit-error)
  ((limit :initarg :limit :reader cbor-limit-error-limit :initform nil
          :documentation ":MAX-DEPTH.")
   (value :initarg :value :reader cbor-limit-error-value :initform nil
          :documentation "The limit in force."))
  (:documentation "DECODE input exceeds a limit (see *CBOR-MAX-DEPTH*). A
CBOR-PARSE-ERROR and a CBOR-LIMIT-ERROR. Signalled with a USE-VALUE restart
that puts a value in place of the item over the limit and goes on after it."))
