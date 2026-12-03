(load "utils.lisp")
  
(defun seq-strip (seq)
  (subseq seq 1 (1- (length seq))))

(defun splits-to-turn (splits)
  (to-bitarr (map 'vector
				  (lambda (x) (char= x #\#))
				  (seq-strip (car splits)))))

(defun splits-joltages (splits)
  (mapcar #'read-from-string
		  (uiop:split-string (seq-strip (car (last splits)))
							 :separator '(#\,))))

;; turn buttons into 2d bit array
;; my lisp is starting to look like python and apl pretending to be each other
;; whilst forgetting what the fuck a lisp is
(defun splits-buttons (splits)
  (let* ((str-places
		   (mapcar
			(lambda (x) (uiop:split-string (seq-strip x) :separator '(#\,)))
			(seq-strip splits)))
		 (places (mapcar (lambda (x) (mapcar #'read-from-string x))
						 str-places))
		 (maxplace (reduce #'max
						   (mapcar (lambda (x) (reduce #'max x)) places))))

	(let ((bits (make-array `(,(length places) ,(1+ maxplace))
							:element-type 'bit
							:initial-element 0)))
	  (loop for elt in places
			for i from 0
			do (loop for place in elt
					 do (setf (bit bits i place) 1)))
	  bits)))

(defstruct (line)
  to-turn
  buttons
  joltages)

(defun parse-line (line)
  (declare (string line))
  (let ((splits (uiop:split-string line)))
	(make-line :to-turn (splits-to-turn splits)
			   :buttons (splits-buttons splits)
			   :joltages (splits-joltages splits))))

;; this is what I get for tryna use cl like bqn
(defun line-button (line button-index)
  (let ((ncols (array-dimension (line-buttons line) 1)))
	(make-array ncols :element-type 'bit
					  :displaced-to (line-buttons line)
					  :displaced-index-offset (* ncols button-index))))

(defun next-combo (upbound combo)
  (do ((i (1- (length combo)) (1- i))
	   (up (1- upbound) (1- up)))
	  ((< i 0) nil)
	(when (< (svref combo i) up)
	  (incf (svref combo i))
	  (do ((j i (1+ j))
		   (val (svref combo i) (1+ val)))
		  ((>= j (length combo)))
		(setf (svref combo j) val))
	  (return-from next-combo combo))))

(defmacro do-combos ((combosym &key size upbound (retform nil)) &body body)
  (unless (symbolp combosym)
	(error "DO-COMBOS: expected combo sym to be symbol but got ~a" combosym))

  (let ((size-sym (gensym "size"))
		(upbound-sym (gensym "upbound"))
		(initial-sym (gensym "initial")))
	`(let* ((,size-sym ,size)
			(,upbound-sym ,upbound)
			;; idk how else to initialize the elements to an iota
			;; sorry
			(,initial-sym
			  (map 'vector (lambda (x) x) (loop for i from 0 below ,size-sym
												collect i))))
	   (do ((,combosym ,initial-sym (next-combo ,upbound-sym ,combosym)))
		   ((null ,combosym) ,retform)
		 ,@body))))


;; min buttons
(defun try-size (line size)
  (do-combos (combo :size size
					:upbound (array-dimension (line-buttons line) 0))
	(when (equal
		   (line-to-turn line)
		   (reduce #'bit-xor
				   (map 'vector (lambda (x) (line-button line x)) combo)))
	  (print combo)
	  (return-from try-size t)))
  nil)

(defun min-size (line)
  (do ((size 1 (1+ size)))
	  ((= size (length (line-to-turn line))) nil)
	(when (try-size line size)
	  (return-from min-size size))))
