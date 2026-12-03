(defun flines (file-spec)
  (with-open-file (is file-spec :direction :input
                                :element-type 'character
                                :if-does-not-exist :error)
    (do* ((l (read-line is nil nil)
             (read-line is nil nil))
          (acc (if l (list l) nil)
               (if l (cons l acc) acc)))
         ((not l) (nreverse acc)))))

(setf shit (mapcar #'read-from-string (flines "biginput")))

(defun freqs (lst)
  (let ((acc (make-hash-table)))
    (dolist (i lst)
      (setf (gethash i acc)
            (let ((i (gethash i acc))) (if i (1+ i) 1))))
    acc))

(defmacro while-true (&body body) `(do () (nil) ,@body))

(defun hash-table-keyvals (ht)
  (let ((acc (list)))
    (with-hash-table-iterator (gen-fn ht)
      (while-true
        (multiple-value-bind (more? key val) (gen-fn)
          (if (not more?)
              (return-from hash-table-keyvals acc)
              (push (cons key val) acc)))))))

(let* ((it (hash-table-keyvals (freqs shit)))
       (it (sort it #'> :key #'cdr))
       (it (subseq it 0 3))
       (it (mapcar #'car it))
       (it (reduce #'* it :initial-value 1)))
  it)
