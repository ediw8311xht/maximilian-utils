
(in-package :maximilian-utils/tests)

(def-suite hash-functions-suite
  :description "data-structures testing"
  :in utils-suite)
(in-suite hash-functions-suite)

(defparameter *ht* (make-hash-table))

(test test-values
  (let ((ht (make-hash-table))
        (keys (list :a :b :c :d :e :f :g))
        (vals (list  1  2  3  4  5  6  7)))
    (mapc #'(lambda (x y) (setf (gethash x ht) y)) 
          keys vals)
    (is (equal (hash-keys ht)   keys))
    (is (equal (hash-values ht) vals))))
