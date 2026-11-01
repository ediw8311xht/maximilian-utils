(in-package :maximilian-utils)

(defun hash-values (ht) 
  (loop for x being the hash-values of ht
        collect x))

(defun hash-keys (ht)
  (loop for x being the hash-keys of ht
        collect x))
