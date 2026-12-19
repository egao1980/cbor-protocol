(in-package #:cbor-protocol/tests)

;;; Review 2026-12-17 (cl-stack#892): declared lengths (#3), nesting depth
;;; (#4), valid input refused / malformed input accepted (#5).

(defun %simple (octets)
  "OCTETS as a simple octet vector: no fill pointer to read past."
  (coerce octets '(simple-array (unsigned-byte 8) (*))))

(defun %nested (prefix count tail)
  "COUNT copies of the octets PREFIX, then the octets TAIL."
  (let* ((p (length prefix))
         (out (make-array (+ (* p count) (length tail)) :element-type '(unsigned-byte 8))))
    (dotimes (i count)
      (replace out prefix :start1 (* i p)))
    (replace out tail :start1 (* p count))
    out))

(defmacro %bounded ((&key (bytes 1000000) (seconds 2)) &body body)
  "Run BODY; return its condition type (or :NO-ERROR), whether it consed
less than BYTES (SBCL; elsewhere T), and whether it took less than SECONDS."
  `(let ((start (get-internal-real-time))
         (consed #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
     (values (handler-case (progn ,@body :no-error)
               (error (c) (type-of c)))
             (< (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 consed) ,bytes)
             (< (- (get-internal-real-time) start)
                (* ,seconds internal-time-units-per-second)))))

(defun %float-kind (x)
  (cond ((not (floatp x)) nil)
        ((float-features:float-nan-p x) :nan)
        ((float-features:float-infinity-p x) (if (plusp x) :inf :-inf))
        (t nil)))

(defun %expected= (expected actual)
  "ACTUAL matches the appendix-a.sexp form EXPECTED."
  (cond
    ((member expected '(:inf :-inf :nan)) (eq expected (%float-kind actual)))
    ((and (consp expected) (eq (first expected) :bytes))
     (and (typep actual '(vector (unsigned-byte 8))) (equalp (coerce (rest expected) 'vector) actual)))
    ((and (consp expected) (eq (first expected) :map))
     (and (hash-table-p actual)
          (= (length (rest expected)) (hash-table-count actual))
          (loop for (k . v) in (rest expected)
                always (multiple-value-bind (x found) (gethash k actual)
                         (and found (%expected= v x))))))
    ((and (consp expected) (eq (first expected) :tag))
     (and (cbor-tag-p actual)
          (= (second expected) (cbor-tag-number actual))
          (%expected= (third expected) (cbor-tag-value actual))))
    ((and (vectorp expected) (not (stringp expected)))
     (and (vectorp actual) (not (stringp actual))
          (= (length expected) (length actual))
          (every #'%expected= expected actual)))
    ((numberp expected) (and (numberp actual) (= expected actual)))
    ((stringp expected) (and (stringp actual) (string= expected actual)))
    (t (eq expected actual))))

(defun %appendix-a ()
  (with-open-file (in (asdf:system-relative-pathname "cbor-protocol" "tests/fixtures/appendix-a.sexp")
                      :external-format :utf-8)
    (let ((*read-eval* nil)
          (*package* (find-package '#:cbor-protocol/tests)))
      (loop for row = (read in nil)
            while row
            collect row))))

(deftest rfc8949-appendix-a-table
  (let ((rows (%appendix-a))
        (agree 0)
        (skipped 0))
    (ok (= 82 (length rows)))
    (dolist (row rows)
      (destructuring-bind (hex expected) row
        (if (and (consp expected) (eq (first expected) :skip))
            (incf skipped)
            (let ((actual (handler-case (decode (%simple (%hex hex)))
                            (error (c) c))))
              (when (%expected= expected actual)
                (incf agree))
              (ok (%expected= expected actual) (format nil "decode ~a" hex))
              ;; integers, bignums included, encode back to the same bytes
              (when (integerp expected)
                (ok (equalp (%hex hex) (encode expected)) (format nil "encode ~a" hex)))))))
    (ok (= 3 skipped) "simple(16), simple(24), simple(255) have no Lisp mapping")
    (ok (= 79 agree) (format nil "~d of 79 agree" agree))))

(deftest declared-length-checked-before-allocation
  (dolist (hex '("9a01000000" "9affffffff" "9bffffffffffffffff" "9b0000000100000000"
                 "baffffffff" "bbffffffffffffffff" "5affffffff" "7bffffffffffffffff"
                 "81" "a101"))
    (multiple-value-bind (type small fast) (%bounded () (decode (%simple (%hex hex))))
      (ok (eq type 'cbor-parse-error) hex)
      (ok small (format nil "~a conses < 1 MB" hex))
      (ok fast (format nil "~a under 2 s" hex)))))

(deftest truncated-indefinite-is-a-parse-error
  (dolist (hex '("9f" "bf0102" "9f01" "bf" "5f" "5f4101" "7f"))
    (ok (signals (decode (%simple (%hex hex))) 'cbor-parse-error) hex)))

(deftest nesting-limit
  (ok (= 512 *cbor-max-depth*))
  (dolist (prefix (list #(#x81) #(#xc1) #(#x9f) #(#xa1 #x00)))
    (multiple-value-bind (type small fast)
        (%bounded () (decode (%nested prefix 100000 #(0))))
      (ok (eq type 'cbor-parse-limit-error) (format nil "~x" prefix))
      (ok small)
      (ok fast)))
  (ok (signals (decode (%nested #(#x81) 3 #(0)) :max-depth 2) 'cbor-parse-error))
  (let ((c (handler-case (decode (%nested #(#x81) 3 #(0)) :max-depth 2)
             (cbor-parse-limit-error (c) c))))
    (ok (eq :max-depth (cbor-limit-error-limit c)))
    (ok (= 2 (cbor-limit-error-value c))))
  (ok (%lisp= #(#(0)) (decode (%nested #(#x81) 2 #(0)) :max-depth 2)))
  (ok (= 600 (loop for v = (decode (%nested #(#x81) 600 #(0)) :max-depth nil)
                     then (aref v 0)
                   while (vectorp v)
                   count t)))
  (let ((*cbor-max-depth* 2))
    (ok (signals (decode (%nested #(#x81) 3 #(0))) 'cbor-parse-limit-error))))

(deftest nesting-limit-use-value
  ;; USE-VALUE replaces the too-deep item; the rest still decodes.
  ;; [[ [_ 1, {"a": h'02'}, (_ "x") ] ], 3] with max-depth 2
  (let ((value (handler-bind ((cbor-parse-limit-error
                                (lambda (c) (use-value :deep c))))
                 (decode (%hex "82 81 9f 01 a1 61 61 41 02 7f 61 78 ff ff 03") :max-depth 2))))
    (ok (%lisp= #(#(:deep) 3) value)))
  ;; a tag counts as a level
  (let ((value (handler-bind ((cbor-parse-limit-error
                                (lambda (c) (use-value :deep c))))
                 (decode (%hex "82 c1 c1 01 02") :max-depth 1))))
    (ok (%lisp= #(:deep 2) (map 'vector (lambda (x) (if (cbor-tag-p x) (cbor-tag-value x) x))
                                value)))))

(deftest indefinite-only-where-allowed
  (dolist (hex '("1f" "3f" "df01" "ff"))
    (ok (signals (decode (%simple (%hex hex))) 'cbor-parse-error) hex)))

(deftest half-float-specials
  (ok (eq :inf (%float-kind (decode (%hex "f97c00")))))
  (ok (eq :-inf (%float-kind (decode (%hex "f9fc00")))))
  (ok (eq :nan (%float-kind (decode (%hex "f97e00"))))))

(deftest float-encode-round-trips
  ;; RFC 8949 appendix A single and double vectors (infinities, NaN, extremes)
  ;; decode and encode back to the same bytes; half floats decode to doubles.
  (loop for (hex) in (%appendix-a)
        when (member (subseq hex 0 2) '("fa" "fb") :test #'string=)
          do (ok (equalp (%hex hex) (encode (decode (%hex hex)))) hex))
  (ok (equalp (%hex "fb7ff0000000000000") (encode (decode (%hex "f97c00"))))
      "half +infinity encodes as a double")
  (ok (equalp (%hex "fa00000001") (encode (decode (%hex "fa00000001"))))
      "single denormal")
  (ok (equalp (%hex "fb0000000000000001") (encode (decode (%hex "fb0000000000000001"))))
      "double denormal")
  (ok (equalp (%hex "fbfff8000000000001") (encode (decode (%hex "fbfff8000000000001"))))
      "NaN sign and payload kept"))

(deftest bignums
  (dolist (n (list (expt 2 64) (1- (expt 2 200)) (- (expt 2 64)) (- -1 (expt 2 64))
                   (- (expt 2 300))))
    (ok (= n (decode (encode n))) (princ-to-string n)))
  (ok (equalp (%hex "c249010000000000000000") (encode (expt 2 64))))
  (ok (equalp (%hex "c349010000000000000000") (encode (- -1 (expt 2 64)))))
  ;; a large bignum decodes in linear-ish time
  (let* ((n 200000)
         (octets (make-array (+ 6 n) :element-type '(unsigned-byte 8) :initial-element #xab)))
    (replace octets (vector #xc2 #x5a (ldb (byte 8 24) n) (ldb (byte 8 16) n)
                            (ldb (byte 8 8) n) (ldb (byte 8 0) n)))
    (multiple-value-bind (type small fast) (%bounded (:bytes 50000000) (decode octets))
      (ok (eq type :no-error))
      (ok small "200 KB bignum conses < 50 MB")
      (ok fast))))

(deftest malformed-text-is-a-parse-error
  (ok (signals (decode (%hex "62c328")) 'cbor-parse-error))
  (ok (signals (decode (%hex "7f62c328ff")) 'cbor-parse-error))
  (let ((c (handler-case (decode (%hex "62c328"))
             (cbor-parse-error (c) c))))
    (ok (typep (cbor-error-cause c) 'error))))
