
(in-package :maximilian-utils)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun make-val-method (method-name class form slot-names)
    (let ((g-object-arg (gensym "OBJECT")))
      (list
        `(defgeneric ,method-name (object))
        `(defmethod  ,method-name ((,g-object-arg ,class))
           (with-slots ,slot-names ,g-object-arg
             ,form)))))
  (defun make-val-compare-method (method-name val-fn class fn)
    (let ((g-object-arg1 (gensym "OBJECT-1"))
          (g-object-arg2 (gensym "OBJECT-2")))
      (list
        `(defgeneric ,method-name (object1 object2))
        `(defmethod  ,method-name ((,g-object-arg1 ,class) (,g-object-arg2 ,class))
           (,fn (,val-fn ,g-object-arg1) (,val-fn ,g-object-arg2))))))
  (defun extract-slot-name (slot)
    (if (consp slot)
        (car slot)
        slot))
  (defun set-slot-accessors (package accessor-name class-slots)
    (mapcar #'(lambda (slot)
                (let ((slot (if (consp slot) 
                                slot 
                                (list slot))))
                  (unless (getf (cdr slot) :accessor)
                    (setf (getf (cdr slot) :accessor) 
                          (join-symbols-package "-" package accessor-name (car slot))))
                  slot))
            class-slots)))

(defmacro defclass-with-helpers ((name &key 
                                       (conc-name name)  
                                       export 
                                       (accessor-name conc-name)
                                       (value-name 'value)
                                       with-value)
                                 (&rest super-classes) (&rest slots) &body class-options)
"Creates a class with optional helper methods.

Accessors are set with default name if not defined in slot. Set accessor-name: nil to disable. 


Keyword Opts:
  - CONC-NAME:  used to define prefix of value methods and accessor methods 
  - ACCESSOR-NAME: set accessor names for slots 
                   set to nil to disable automatic accessor names
  - VALUE-NAME: postfix of value function. 
                `CONC-NAME` + `-` + `VALUE-NAME`

  - WITH-VALUE: form to define value for value-function and 
                when comparing two objects of class using 
                `CONC-NAME` + ( =, <, >, <=, >=, /= )
"

    (let* ((generic-list '()) ; generics
           (method-list  '()) ; methods
           (to-export    '()) ; symbols to export
           (package         (or (symbol-package name) *package*))
           (slots           (if accessor-name
                                (set-slot-accessors package accessor-name slots)
                                slots))
           (slot-names      (mapcar #'extract-slot-name slots))
           (val-method-name (join-symbols-package "-" package conc-name value-name))
           )

      (when export 
        (push name to-export))
      (when with-value
        (destructuring-bind (generic method) (make-val-method val-method-name name with-value slot-names)
          (push generic generic-list)
          (push method method-list))
        (when export (push val-method-name to-export))

        (loop for fn in '(= < > <= >= /=)
              do (let ((method-name (join-symbols-package "" package conc-name fn)))
                   (destructuring-bind (generic method) (make-val-compare-method method-name val-method-name name fn)
                     (push generic generic-list)
                     (push method method-list))
                   (when export (push method-name to-export)))))
      `(prog1
         (defclass ,name (,@super-classes) (,@slots) ,@class-options)
         ,@(reverse generic-list)
         ,@(reverse method-list)
         ,(when (and export to-export)
            ;`(export ',(reverse to-export))
            `(export ',(reverse to-export))))))
