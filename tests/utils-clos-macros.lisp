
(in-package :maximilian-utils/tests)

(def-suite clos-macros-suite
  :description "clos-macros testing"
  :in utils-suite)
(in-suite clos-macros-suite)

(defclass-with-helpers
  (my-class :accessor-name test-access
            :with-value (+ a b)
            :export nil) ()
  ((a :accessor no-override-a :initarg :a :initform 0 :type integer)
   b))

(defclass-with-helpers (my-class-2
                         :with-value (+ a b)
                         :accessor-name nil) ()
  ((a :initarg :a :type number)
   (b :initarg :b :type number)))

(test value-comparing
  (let ((obj-1 (make-instance 'my-class :a 10))
        (obj-2 (make-instance 'my-class :a 11)))
    (setf (slot-value obj-1 'b) 12)
    (setf (slot-value obj-2 'b) 10)
    (is (= 22 (my-class-value obj-1) ))
    (is (= 21 (my-class-value obj-2) ))
    (loop for (fn out) in '((my-class= nil) (my-class< nil) (my-class<= nil) (my-class> t) (my-class>= t) (my-class/= t))
          do (is (equal out (funcall fn obj-1 obj-2))))))

(test accessors
  (let ((obj-1 (make-instance 'my-class :a 1)))
    (setf (test-access-b obj-1) 2)

    (is (= 1 (no-override-a obj-1)))
    (is (= 2 (test-access-b obj-1)))))

(test no-accessors
  (let ((obj-1 (make-instance 'my-class-2 :a 1 :b 2)))
    (is (= 1 (slot-value obj-1 'a)))
    (is (= 2 (slot-value obj-1 'b)))
    (is (= 3 (my-class-2-value obj-1)))))

