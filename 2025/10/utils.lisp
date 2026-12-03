(defmacro doline ((linesym filepath) &body body)
  "runs `body' for every line `linesym' the file at `filepath',
basically `dolist' but with file lines"

  (unless (symbolp linesym)
	(error "DOLINE: linesym must be a symbol, received ~a instead ~%" linesym))

  (let ((filepath-sym (gensym "filepath"))
		(istream-sym (gensym "istream")))

	`(let ((,filepath-sym ,filepath))
	   (with-open-file (,istream-sym ,filepath-sym
									 :direction :input)
		 (do ((,linesym (read-line ,istream-sym nil nil)
						(read-line ,istream-sym nil nil)))
			 ((null l))
		   ,@body
		   )))))

(defun mapfile (fn filepath)
  "`mapcar' equivalent on the file lines of the file at `filepath'
applies `fn' in order to every line in file `filepath', puts all the results in a list, and returns that list"
  (let* ((acc (list)))
	(doline (l filepath)
	  (push (funcall fn l) acc))
	(nreverse acc)))

(defmacro apply-all (data &rest fns)
  ;; for one datum you can write it like either
  ;; (apply-all 10 (lambda (x) (* x x)) (lambda (x) (+ x 10)))   => '(100 20)
  ;; or
  ;; (apply-all (10) (lambda (x) (* x x)) (lambda (x) (+ x 10))) => '(100 20)
  ;; 
  ;; for multiple data
  ;; (apply-all (10 20) + (lambda (x y) (+ x 10))) => '(30 20)
  ;; and so on

  ;; make singletons lists for user convenience
  ;; (if you wanna call all functions with just one list you'll have to nest it)
  (unless (listp data) (setq data (list data)))

  (let* ((binds
		   (mapcar #'list
				   (loop for i from 1 to (length data)
						 collect (gensym (format nil "datum-~a-" i)))
				   data))
		 (boundto (mapcar #'car binds)))
	`(let ,binds
	   (list
		,@(mapcar (lambda (x) (cons x boundto)) fns)
		))))

(defun to-bitarr (seq)
  (let ((bits (make-array (length seq) :element-type 'bit
									   :initial-element 0)))
	(typecase seq
	  (list
		   (loop for elt in seq
				 for i from 0
				 do (setf (bit bits i) (if elt 1 0))))
	   (array
			(loop for i from 0 upto (1- (length seq))
				 do (setf (bit bits i) (if (aref seq i) 1 0))))
	   (otherwise
		(error "you're on your own kid")))
	bits))
