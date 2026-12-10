(defpackage #:clcomp.ssa
  (:use #:cl #:clcomp)
  (:nicknames #:cssa))

(in-package #:clcomp.ssa)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (declaim (optimize (debug 3) (safety 3) (speed 0))))

(defstruct immediate-constant constant)

(defstruct place)
(defstruct (named-place (:include place)) name allocation dtype itype)

(defstruct (fixed-place (:include place)))
(defstruct (arg-place (:include fixed-place)) index)

(defstruct (rcv-argument-place (:include arg-place)) min-count)
(defstruct (argument-place (:include arg-place)) count)
(defstruct (return-value-place (:include arg-place)))
(defstruct (argument-count-place (:include fixed-place)))
(defstruct (function-value-place (:include fixed-place)))
(defstruct (operand-place (:include fixed-place)) operand)

(defun operand-place-type (place)
  (let ((operand (operand-place-operand place)))
    (etypecase operand
      (keyword :register)
      (cons :stack))))

(defstruct (virtual-place (:include named-place)) variable)
(defstruct (phi-place
	    (:print-function (lambda (struct stream depth)
			       (declare (ignore depth))
			       (format stream "#S(PHI-PLACE :NAME ~A :REDUCED ~A)"
				       (named-place-name struct)
				       (funcall (phi-place-reduced struct)))))
	    (:include named-place)) reduced)
(defstruct (var-place (:include named-place)) closure-captured)
(defstruct (env-captured-place (:include named-place)) env-index)

(defstruct (mvb-place (:include place)) var-places)

(defstruct (fixup (:include named-place)))
(defstruct (anonymous-function-fixup (:include fixup)))
(defstruct (compile-function-fixup (:include fixup)) function)
(defstruct (load-time-eval-fixup (:include fixup)))
(defstruct (compile-time-constant-fixup (:include fixup)) form)
(defstruct (compile-time-bootstrap-constant-fixup (:include fixup)) form)
(defstruct lexenv scope)
(defstruct ssa-env labels blocks)
(defstruct decls safety speed debug inline types ignore ignorable)
(defstruct lambda-ssa id form declarations name contains-rest-arg blocks (delayed-blocks (make-hash-table)) intervals
  alloc asm (blocks-index (make-hash-table)) (block-order-index (make-hash-table))
  (env (make-ssa-env)) fixups sub-lambdas (all-phis (make-hash-table))
  (phi-connections (make-hash-table)) loop-header-blocks loop-end-blocks
  (redundant-phis (make-hash-table :test #'equalp)) (nodes-id-var-cache (make-hash-table :test #'eql))
  env-place closed-over-vars)

(defstruct ssa-block index order ir ir-last-cons ssa succ cond-jump uncond-jump
  predecessors is-loop-end is-header (branch-to-count 0) sealed processed label
  defined phis live-in virtuals live-gen live-kill live-out live-phi-operands
  exit cond-jump-moves uncond-jump-moves succ-moves spill-moves)

(defstruct ssa-form index)

(defstruct (ssa-nop (:include ssa-form)))

;; This means that this form can clobber arguments passing/return values registers
(defstruct (ssa-kill-form (:include ssa-form)))

(defstruct (lambda-entry (:include ssa-kill-form)))
(defstruct (arg-check (:include ssa-form)) arg-count min-arg-count)
(defstruct (deallocate-function-frame (:include ssa-form)) count)
(defstruct (allocate-stack (:include ssa-form)) count)
(defstruct (deallocate-stack (:include ssa-form)) count)
(defstruct (ssa-function-epilogue (:include ssa-kill-form)))

(defstruct (maybe-mv-adjust-stack (:include ssa-form)))
(defstruct (ssa-embedded-instr (:include ssa-kill-form)) instruction)

(defstruct (ssa-form-rw (:include ssa-form)))

(defstruct (ssa-load (:include ssa-form-rw)) to from)

(defstruct (ssa-jump (:include ssa-form)) label)
(defstruct (ssa-go (:include ssa-jump)))
(defstruct (ssa-label (:include ssa-form)) label)

;;; Do we need SSA-VALUE ??
(defstruct (ssa-value (:include ssa-form-rw)) value)

(defstruct (ssa-return (:include ssa-kill-form)))
(defstruct (ssa-unknown-return (:include ssa-return)))
(defstruct (ssa-multiple-return (:include ssa-return)) count)

(defstruct (ssa-vop (:include ssa-form-rw)) name return-values args )

(defstruct (ssa-rest-listify (:include ssa-kill-form)) count)

(defstruct (ssa-fun-call (:include ssa-kill-form)) fun)
(defstruct (ssa-unknown-values-fun-call (:include ssa-fun-call)))

(defstruct (ssa-if (:include ssa-form-rw)) test true-block true-block-label false-block-label)

(defstruct (ssa-mvb-bind (:include ssa-form-rw)) places)


(defstruct (ir1-ssa-form (:include ssa-form)))
(defstruct (ir1-ssa-form-rw (:include ssa-form-rw)))
(defstruct (ir1-ssa-receive-arguments (:include ir1-ssa-form-rw)) arg-count min-args restify binding)
(defstruct (ir1-ssa-fun-call (:include ir1-ssa-form-rw)) fun return-values args tail)
(defstruct (ir1-ssa-mv-return (:include ir1-ssa-form-rw)) return-value)


(defun decl-from-declaration-node (dnode)
  (make-decls :safety (or (clcomp::declaration-node-safety dnode) 1)
	      :speed (or (clcomp::declaration-node-speed dnode) 1)
	      :debug (or (clcomp::declaration-node-debug dnode) 1)
	      :inline (clcomp::declaration-node-inline dnode)
	      :types (clcomp::declaration-node-types dnode)
	      :ignore (clcomp::declaration-node-ignore dnode)
	      :ignorable (clcomp::declaration-node-ignorable dnode)))

(defun ret-places-as-list (place)
  (etypecase place
    (mvb-place
     (mvb-place-var-places place))
    (t (when place
	 (list place)))))

(defun ir1-ssa-mv-return-ret-places (ir)
  (let ((ret-place (ir1-ssa-mv-return-return-value ir)))
    (ret-places-as-list ret-place)))

(eval-when (:load-toplevel :compile-toplevel :execute)
  (defparameter *fun-optimize-level* '(declare (optimize debug))))

(defun instr-fun-call-p (instr)
  (typep instr 'ssa-fun-call))

;;; we can have more then one level of reduced value
;;; try to get reduced value of already reduced one until we get NIL
(defun get-phi-place-reduced-value (place &optional last)
  (if (and (phi-place-p place)
	   (phi-place-reduced place))
      (let ((red (funcall (phi-place-reduced place))))
	(if red
	    (get-phi-place-reduced-value red red)
	    last))
      last))

(defun create-binding-var-place (node lambda-ssa closure-captured)
  #.*fun-optimize-level*
  (let* ((id (clcomp::tnode-id node)))
    (assert (typep node 'clcomp::lexical-var-node))
    (let ((place (if closure-captured
		     (make-var-place :name (clcomp::get-lexical-variable-name node)
				     :closure-captured t)
		     (make-var-place :name (clcomp::get-lexical-variable-name node)))))
      (setf (gethash id (lambda-ssa-nodes-id-var-cache lambda-ssa)) place)
      place)))

(defun create-or-get-cached-var-place (node lambda-ssa  &optional (error-if-not-cached t))
  #.*fun-optimize-level*
  (let* ((id (clcomp::tnode-id node))
	 (cached-place (gethash id (lambda-ssa-nodes-id-var-cache lambda-ssa))))
    (assert (typep node 'clcomp::lexical-var-node ))
    (if (= (lambda-ssa-id lambda-ssa)
	   (clcomp::lexical-var-node-lambda-id node))
	(or cached-place
	    (if error-if-not-cached
		(error "Can't find cached var place")
		(let ((place (make-var-place :name (clcomp::get-lexical-variable-name node))))
		  (setf (gethash id (lambda-ssa-nodes-id-var-cache lambda-ssa)) place)
		  place)))
	;; closed over variable
	(or cached-place
	    (let ((env-index (position node (lambda-ssa-closed-over-vars lambda-ssa))))
	      (assert env-index)
	      (make-env-captured-place :name (clcomp::get-lexical-variable-name node) :env-index env-index))))))

;;; because of REDUCED in PHI-PLACE we need custom NAMED-PLACE-NAME function
(defun get-place-name (place)
  (named-place-name (get-phi-place-reduced-value place place)))

(defun get-maybe-reduced-place (place)
  (get-phi-place-reduced-value place place))

(defun place-is-phi (place)
  (and (typep place 'phi-place)
       (not (funcall (phi-place-reduced place)))))

(defparameter *testb* nil)

(defparameter *instr-offset* 2)

(defparameter *optimize-redundant-phis* t)
(defparameter *optimize-redundant-blocks* t)

(defparameter *error-on-ir-touch* nil)
(defparameter *error-on-ssa-touch* nil)

(defun error-if-touch-ir ()
  (when *error-on-ir-touch*
    (error "Too late to touch IR")))

(defun error-if-touch-ssa ()
  (when *error-on-ssa-touch*
    (error "Too early to touch SSA")))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;; DEBUG
(defparameter *debug-stream* t)

(defparameter *debug-print* nil)
(defmacro debug-print (&rest rest)
  (let ((ev (gensym)))
    `(let((,ev (list ,@(mapcan (lambda (x) (list `',x x)) rest))))
       (when *debug-print*
	   (print ,ev))
       (car (last ,ev)))))

(defparameter *debug-block-optimisation* nil)
(defmacro debug-blocks-print (&rest rest)
  (let ((ev (gensym)))
    `(let((,ev (list ,@(mapcan (lambda (x) (list `',x x)) rest))))
       (when *debug-block-optimisation*
	 (print ,ev))
       (car (last ,ev)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(defparameter *gen-symbol-counter* 0)

(defparameter *block-header-counter* 0)
(defun get-block-unique-header-number ()
  (prog1 *block-header-counter*
    (incf *block-header-counter*)))

(defparameter *ssa-symbol-counter* 0)
(defun generate-virtual-place (&optional (s "T-") variable)
  (prog1
      (make-virtual-place :name (make-symbol (concatenate 'string s (write-to-string *ssa-symbol-counter*)))
			  :variable variable)
    (incf *ssa-symbol-counter*)))

(defun generate-number-of-virtual-places (n)
  (let (places)
    (dotimes (i n)
      (push (generate-virtual-place) places))
    places))

(defparameter *if-label-counter* 0)
(defun generate-if-label-symbol ()
  (prog1
      (make-symbol (concatenate 'string "IF-NEXT-BLOCK-LABEL-" (write-to-string *ssa-symbol-counter*)))
    (incf *ssa-symbol-counter*)))

(defun generate-label-for-string (str)
  (prog1
      (make-symbol (concatenate 'string (string-upcase str) "-" (write-to-string *ssa-symbol-counter*)))
    (incf *ssa-symbol-counter*)))

(defun generate-label-for-block-if-needed (sblock str)
  (or (ssa-block-label sblock)
      (generate-label-for-string str)))

(defparameter *ssa-block-counter* 0)
(defun make-new-ssa-block (lambda-ssa)
  (let ((block (make-ssa-block :index *ssa-block-counter*)))
    (setf (gethash *ssa-block-counter*
		   (lambda-ssa-blocks-index lambda-ssa)) block)
    (incf *ssa-block-counter*)
    block))

(defun destroy-ssa-block (block lambda-ssa)
  (remhash (ssa-block-index block) (lambda-ssa-blocks-index lambda-ssa))
  (remhash (ssa-block-order block) (lambda-ssa-block-order-index lambda-ssa))
  nil)

(defun lambda-ssa-delete-blocks (lambda-ssa dblocks)
  #.*fun-optimize-level*
  (let ((bs (lambda-ssa-blocks lambda-ssa))
	(new nil))
    (dolist (b bs)
      (if (find (ssa-block-index b) dblocks)
	  (destroy-ssa-block b lambda-ssa)
	  (push b new)))
    (setf (lambda-ssa-blocks lambda-ssa) (reverse new))
    (fill-blocks-ordering lambda-ssa)))

(defparameter *fixup-symbol-counter* 0)
(defun generate-fixup-symbol ()
  (prog1
      (make-symbol (concatenate 'string "FIXUP-" (write-to-string *fixup-symbol-counter*)))
    (incf *fixup-symbol-counter*)))

(defparameter *phi-place-symbol-counter* 0)
(defun generate-phi-place (lambda-ssa)
  (let ((symbol (make-symbol (concatenate 'string "PHI-PLACE-" (write-to-string *phi-place-symbol-counter*)))))
    (let ((place (make-phi-place :name symbol :reduced nil)))
      (setf (phi-place-reduced place)
	    (lambda ()
	      (gethash place (lambda-ssa-redundant-phis lambda-ssa))))
      (incf *phi-place-symbol-counter*)
      place)))

(defun generate-return-places (n)
  (let (rets)
    (dotimes (i n)
      (push (make-return-value-place :index i) rets))
    (reverse rets)))

(defun return-ir-p (ir)
  (or (typep ir 'ssa-return)
      (typep ir 'ir1-ssa-mv-return)))

(defun lambda-ssa-find-phi (lambda-ssa phi-place)
  (gethash phi-place (lambda-ssa-all-phis lambda-ssa)))

(defun lambda-add-fixup (fixup lambda-ssa)
  (push fixup (lambda-ssa-fixups lambda-ssa)))

(defun lambda-ssa-find-header-index (lambda-ssa end-block-index)
  (cdr (assoc end-block-index (lambda-ssa-loop-end-blocks lambda-ssa))))

(defun lambda-ssa-find-block-at-end-index (lambda-ssa index)
  (dolist (b (lambda-ssa-blocks lambda-ssa))
    (when (= index (+ 2 (ssa-block-last-index b)))
      (return-from lambda-ssa-find-block-at-end-index b))))

(defun lambda-ssa-find-block-at-index (lambda-ssa index)
  (dolist (b (lambda-ssa-blocks lambda-ssa))
    (when (and (>= index (ssa-block-first-index b))
	       (<= index (ssa-block-last-index b)))
      (return-from lambda-ssa-find-block-at-index b))))

(defun lambda-ssa-add-block-after-block (lambda-ssa after-index block)
  (do ((tail (lambda-ssa-blocks lambda-ssa) (cdr tail)))
      ((null tail))
    (when (= (ssa-block-index (car tail)) after-index)
      (setf (cdr tail) (cons block (cdr tail)))
      (return))))

(defun lambda-ssa-clear-data-moves (lambda-ssa)
  (dolist (b (lambda-ssa-blocks lambda-ssa))
    (setf (ssa-block-cond-jump-moves b) nil)
    (setf (ssa-block-uncond-jump-moves b) nil)
    (setf (ssa-block-succ-moves b) nil)
    (setf (ssa-block-spill-moves b) nil)))

;;; FIXME, check this one
(defun lambda-ssa-find-end-blocks (lambda-ssa header-block-index)
  (dolist (hb (lambda-ssa-loop-header-blocks lambda-ssa))
    (when (= (first hb) header-block-index)
      (return (rest hb)))))

(defun lambda-ssa-add-loop-end-block (header-index end-index lambda-ssa)
  (let ((ends (assoc header-index (lambda-ssa-loop-header-blocks lambda-ssa))))
    (if
     ends
     (setf (cdr ends) (cons end-index (cdr ends)))
     (push (cons header-index (list end-index))
	   (lambda-ssa-loop-header-blocks lambda-ssa)))))

(defun lambda-ssa-get-block-by-order (lambda-ssa order)
  (gethash order (lambda-ssa-block-order-index lambda-ssa)))

(defun lambda-ssa-get-previous-order-block (lambda-ssa sblock)
  (do ((order (ssa-block-order sblock) (1- order)))
      ((= order -1) nil)
    (let ((b (lambda-ssa-get-block-by-order lambda-ssa order)))
      (when b
	(return-from lambda-ssa-get-previous-order-block b)))))

(defun lambda-ssa-is-next-block (lambda-ssa block-index next-block-index)
  (let ((b (ssa-find-block-by-index lambda-ssa block-index))
	(nb (ssa-find-block-by-index lambda-ssa next-block-index) ))
    (= (+ 1 (ssa-block-order b)) (ssa-block-order nb))))

(defun lambda-ssa-get-next-order-block (lambda-ssa sblock)
  (let ((maxord (apply #'max (clcomp::hash-keys (lambda-ssa-block-order-index lambda-ssa)))))
    (do ((order (+ 1 (ssa-block-order sblock)) (1+ order)))
	((> order maxord) nil)
      (let ((b (lambda-ssa-get-block-by-order lambda-ssa order)))
	(when b
	  (return-from lambda-ssa-get-next-order-block b))))
    nil))

(defun lambda-ssa-find-greatest-end-block (lambda-ssa header-block-index)
  (declare (optimize (debug 3) (safety 3) (speed 0)))
  (let* ((indexes (lambda-ssa-find-end-blocks lambda-ssa header-block-index))
	 (blocks (mapcar (lambda (i)
			   (ssa-find-block-by-index lambda-ssa i)) indexes)))
    (ssa-block-index (first (sort blocks (lambda (b1 b2)
					   (>= (ssa-block-order b1) (ssa-block-order b2))))))))

(defun ssa-block-successor-type (b succ-block-index)
  (cond ((eql succ-block-index (ssa-block-succ b))
	 :succ)
	((eql succ-block-index (ssa-block-cond-jump b))
	 :cond-jump)
	((eql succ-block-index (ssa-block-uncond-jump b))
	 :uncond-jump)
	(t (error "Wrong succ-block-index"))))

(defun ssa-block-is-next-block (b1 b2 lambda-ssa)
  (do* ((blocks (lambda-ssa-blocks lambda-ssa) (cdr blocks))
	(b (car blocks) (car blocks)))
       ((= (ssa-block-index b1) (ssa-block-index b))
	(let ((next-block (cadr blocks)))
	  (and next-block
	       (= (ssa-block-index next-block)
		  (ssa-block-index b2)))))))

(defun ssa-block-add-phi (ssa-block phi lambda-ssa)
  (push phi (ssa-block-phis ssa-block))
  (let ((all-phis-map (lambda-ssa-all-phis lambda-ssa)))
    (setf (gethash (phi-place phi) all-phis-map) phi)))

(defun ssa-block-get-predecessors-blocks (sblock lambda-ssa)
  (let (blocks)
    (dolist (bindex (ssa-block-predecessors sblock))
      (let* ((pblock (ssa-find-block-by-index lambda-ssa bindex)))
	(assert pblock)
	(push pblock blocks)))
    blocks))

(defun get-block-real-phis (sblock)
  (let (real-phis)
    (dolist (phi (ssa-block-phis sblock))
      (unless (get-phi-place-reduced-value (phi-place phi))
	(push phi real-phis)))
    real-phis))

(defun add-phi-connections (phi operand lambda-ssa)
  (unless (equalp (phi-place phi) operand)
    (let ((name (named-place-name operand)))
      (push phi (gethash name (lambda-ssa-phi-connections lambda-ssa))))))

(defun get-phi-connections (phi-place lambda-ssa)
  (gethash (named-place-name phi-place) (lambda-ssa-phi-connections lambda-ssa)))

;;; FIXME, when adding replacement we need to create new operand to PHI connection
(defun add-phi-value-replacement (phi value lambda-ssa)
  (let ((phi-place (phi-place phi)))
    (setf (gethash phi-place (lambda-ssa-redundant-phis lambda-ssa)) value)
    ;; not point off adding conections to PHI if VALUE is not PHI-PLACE
    (when (phi-place-p value)
      (add-phi-connections phi value lambda-ssa))))

(defun ssa-add-block (lambda-ssa block)
  (if (lambda-ssa-blocks lambda-ssa)
      (push block (cdr (last (lambda-ssa-blocks lambda-ssa))))
      (push block (lambda-ssa-blocks lambda-ssa))))

(defun ssa-add-delayed-block (lambda-ssa block)
  (setf (gethash (ssa-block-index block) (lambda-ssa-delayed-blocks lambda-ssa)) block))

(defun ssa-connect-blocks (b1 b2)
  #.*fun-optimize-level*
  (if (ssa-block-succ b1)
      (error "Block already have successor !")
      (progn
	(setf (ssa-block-succ b1) (ssa-block-index b2))
	(push (ssa-block-index b1) (ssa-block-predecessors b2)))))

(defun ssa-block-remove-predecessor (from-index block)
  (setf (ssa-block-predecessors block)
	(remove from-index (ssa-block-predecessors block))))

;; FIXME, see where else we use this, maybe inserting SSA-GO brakes something else
(defun ssa-maybe-connect-blocks (b1 b2)
  (declare (optimize debug))
  (if (ssa-block-uncond-jump b1)
      (error "Block already have UNCOND-JUMP")
      (ssa-connect-blocks b1 b2)))

(defun insert-block-conditional-jump (block to-block)
  (setf (ssa-block-cond-jump block) (ssa-block-index to-block))
  (push (ssa-block-index block) (ssa-block-predecessors to-block)))

(defun simple-insert-block-unconditional-jump (block to-block)
  (setf (ssa-block-uncond-jump block) (ssa-block-index to-block))
  (push (ssa-block-index block) (ssa-block-predecessors to-block)))

(defun insert-block-unconditional-jump (block to-block)
  (if (ssa-block-uncond-jump block)
      (error "Block already have UNCOND-JUMP")
      (progn
	(setf (ssa-block-uncond-jump block) (ssa-block-index to-block))
	(push (ssa-block-index block) (ssa-block-predecessors to-block))
	(when (ssa-go-p (ssa-block-ir-last-instr block))
	  (error "Block already have GO instruction"))
	(maybe-insert-or-fix-jump-instr block to-block "LABEL"))))

(defun pop-lexenv (lambda-ssa &key block-ret)
  (let ((ssa-env (lambda-ssa-env lambda-ssa)))
    (if block-ret
	(pop (ssa-env-blocks ssa-env))
	(pop (ssa-env-labels ssa-env)))))

(defun push-lexenv (lambda-ssa &key block-ret)
  (let ((ssa-env (lambda-ssa-env lambda-ssa)))
    (if block-ret
	(push (make-lexenv) (ssa-env-blocks ssa-env))
	(push (make-lexenv) (ssa-env-labels ssa-env)))))

(defun label-ssa-block (block label &optional (emit t))
  (when (ssa-block-label block)
    (error "We already have label"))
  (when emit
    (emit-ir-first (make-ssa-label :label label) block))
  (setf (ssa-block-label block) label))


(defun ssa-block-add-instruction-to-start (ssa-block instructions)
  (let ((first-instr (ssa-block-first-instruction ssa-block)))
    (if (typep first-instr 'ssa-label)
	(setf (ssa-block-ssa ssa-block)
	      (cons first-instr (append instructions
					(cdr (ssa-block-ssa ssa-block)) )))
	(setf (ssa-block-ssa ssa-block)
	      (append instructions
		      (ssa-block-ssa ssa-block) )))))

(defun ssa-block-add-instruction-to-end (ssa-block instructions)
  (let ((last-instr (ssa-block-last-instruction ssa-block)))
    ;; if last instruction is IF we don't know what to do
    (assert (not (typep last-instr 'ssa-if)))
    (assert (not (return-ir-p last-instr)))
    (if (or (typep last-instr 'ssa-go))
	(setf (ssa-block-ssa ssa-block)
	      (append (butlast (ssa-block-ssa ssa-block))
		      instructions
		      (list last-instr)))
	(setf (ssa-block-ssa ssa-block)
	      (append (ssa-block-ssa ssa-block)
		      instructions )))))


(defun ssa-add-block-label (lambda-ssa block label label-gen)
  (let* ((env (lambda-ssa-env lambda-ssa))
	 (lexenv (first (ssa-env-labels env))))
    (label-ssa-block block label-gen)
    (push (list label (ssa-block-index block) label-gen)
	  (lexenv-scope lexenv))))

(defun ssa-find-block-index-by-label (lambda-ssa label)
  (let* ((env (lambda-ssa-env lambda-ssa))
	 (lexenvs (ssa-env-labels env)))
    (dolist (lexenv lexenvs)
      (let ((lb (assoc label (lexenv-scope lexenv))))
	(when lb
	  (return-from ssa-find-block-index-by-label (second lb)))))))

;;; FIXME, this is the same code as two functions above,
;;; make generic version
(defun ssa-add-exit-block-for-block/return-label (lambda-ssa
						  exit-block
						  block/return-label
						  block/return-label-gen
						  place
						  leaf)
  (declare (optimize (debug 3) (speed 0)))
  (let* ((env (lambda-ssa-env lambda-ssa))
	 (blocks-lexenv (first (ssa-env-blocks env))))
    (label-ssa-block exit-block block/return-label-gen)
    (when (lexenv-scope blocks-lexenv)
      (error "We should not have already set lexenv here"))
    (setf (lexenv-scope blocks-lexenv)
	  (list :block-label block/return-label
		:block-index (ssa-block-index exit-block)
		:block-gen-label block/return-label-gen
		:place place
		:is-leaf leaf))))

(defun ssa-get-lexenv-for-block-label (lambda-ssa label)
  (let* ((env (lambda-ssa-env lambda-ssa))
	 (lexenvs (ssa-env-blocks env)))
    (dolist (lexenv lexenvs)
      (when (eq label
		(getf (lexenv-scope lexenv) :block-label))
	(return-from ssa-get-lexenv-for-block-label (lexenv-scope lexenv))))))

(defun ssa-find-block-by-index (lambda-ssa index)
  (gethash index (lambda-ssa-blocks-index lambda-ssa)))

(defun ssa-find-delayed-block-by-index (lambda-ssa index)
  (gethash index (lambda-ssa-delayed-blocks lambda-ssa)))

(defun blocks-have-same-index (b1 b2)
  (= (ssa-block-index b1)
     (ssa-block-index b2)))

(defun add-sub-lambda (lambda-ssa sub-lambda-ssa fixup-symbol)
  (push (cons fixup-symbol sub-lambda-ssa)
	(lambda-ssa-sub-lambdas lambda-ssa)))

(defparameter *ir-index-counter* 0)
(defun emit-ir (ssa block)
  #.*fun-optimize-level*
  (error-if-touch-ir)
  (when (ssa-block-exit block)
    (error "Emiting instructions to exited block"))
  (if (or (and (ssa-block-uncond-jump block)
	       (ssa-go-p (first (ssa-block-ir block))))
	  (ssa-block-exit block))
      (debug-print "Skipping dead code " ssa)
      (progn
	(if (ssa-form-p ssa)
	    (progn
	      (setf (ssa-form-index ssa) *ir-index-counter*)
	      (incf *ir-index-counter*))
	    (break))
	(if (ssa-block-ir-last-cons block)
	    ;; NOTE just a stupid trick not to do O(n) when adding instruction
	    ;; just add it to the last cons
	    (progn
	      (let ((new (cons ssa nil)))
		(setf (cdr (ssa-block-ir-last-cons block)) new)
		(setf (ssa-block-ir-last-cons block) new)))
	    (progn
	      (setf (ssa-block-ir block) (cons ssa nil))
	      (setf (ssa-block-ir-last-cons block) (ssa-block-ir block))))))
  (when (return-ir-p ssa)
    (setf (ssa-block-exit block) t)))

(defun emit-ssa-ir (ssa block)
  #.*fun-optimize-level*
  (if (ssa-block-ir-last-cons block)
      (progn
	(let ((new (cons ssa nil)))
	  (setf (cdr (ssa-block-ir-last-cons block)) new)
	  (setf (ssa-block-ir-last-cons block) new)))
      (progn
	(setf (ssa-block-ssa block) (cons ssa nil))
	(setf (ssa-block-ir-last-cons block) (ssa-block-ssa block)))))

(defun emit-ir2-ssa (ssa block)
  (setf (ssa-form-index ssa) *ir-index-counter*)
  (incf *ir-index-counter* 2)
  (emit-ssa-ir ssa block))

(defun finish-block-ir2 (block)
  #.*fun-optimize-level*
  ;; (setf (ssa-block-ssa block)
  ;; 	(reverse (ssa-block-ssa block)))
  ;; (setf (ssa-block-ir-last-cons block) (last (ssa-block-ssa block)))
  ;; (when (return-ir-p (first (ssa-block-ir-last-cons block)))
  ;;   (setf (ssa-block-exit block) t))
  block)

(defun emit-ir-first (ssa block)
  (error-if-touch-ir)
  ;; if there is no IR we must use EMIT-IR  because how we operate with IR code
  (if (null (ssa-block-ir block))
      (emit-ir ssa block)
      (progn
	(if (ssa-form-p ssa)
	    (progn
	      (setf (ssa-form-index ssa) *ir-index-counter*)
	      (incf *ir-index-counter*))
	    (break))
	(setf (ssa-block-ir block)
	      (cons ssa (ssa-block-ir block))))))

(defun ssa-block-ir-last-instr (block)
  (car (last (ssa-block-ir block))))

(defun ssa-block-ir-first-instr (block)
  (car (ssa-block-ir block)))

(defun ssa-block-last-instruction (block)
  (error-if-touch-ssa)
  (car (last (ssa-block-ssa block))))

(defun ssa-block-first-instruction (block)
  (error-if-touch-ssa)
  (car (ssa-block-ssa block)))

(defun ssa-block-first-index (block)
  (ssa-form-index (ssa-block-first-instruction block)))

(defun ssa-block-last-index (block)
  (ssa-form-index (ssa-block-last-instruction block)))

(defun is-last-instr-jump (block)
  (declare (optimize (debug 3)))
  (let ((last-instr (ssa-block-ir-last-instr block)))
    (and (or (ssa-go-p last-instr)
	     (ssa-if-p last-instr))
	 last-instr)))

(defun is-first-instr-label (block)
  (and (ssa-label-p (ssa-block-first-instruction block))
       (ssa-block-first-instruction block)))

(defun remove-last-ir-instruction (block)
  (error-if-touch-ir)
  (setf (ssa-block-ir block) (butlast (ssa-block-ir block))))

;; (defun remove-last-instruction (block)
;;   (error-if-touch-ssa)
;;   (setf (ssa-block-ssa block) (butlast (ssa-block-ssa block))))

(defun emit-unwrap-bcell (from block lambda-ssa &optional to want-bcell)
  #.*fun-optimize-level*
  (assert (or (not to)
	      (not (binding-place-p to))))
  (cond ((and (var-place-p from)
	      (var-place-closure-captured from))
	 (let ((to (or to (generate-virtual-place "TMP-UNWRAP-PLACE-"))))
	   (emit-ir (make-ssa-vop :name 'clcomp::get-bcell-value :return-values (list to)
				  :args (list from))
		    block)
	   to))
	((env-captured-place-p from)
	 (let ((tmp-place (generate-virtual-place "TEMP-ENV-BCELL-"))
	       (to (or to (generate-virtual-place "TMP-UNWRAP-PLACE-"))))
	   (emit-ir (make-ssa-vop :name 'clcomp::get-bcell-from-closure-env
				  :return-values (list tmp-place)
				  :args (list (lambda-ssa-env-place lambda-ssa)
					      (make-immediate-constant :constant (env-captured-place-env-index from))))
		    block)
	   (emit-ir (make-ssa-vop :name 'clcomp::get-bcell-value :return-values (list to)
				  :args (list tmp-place))
		    block)
	   to))
	;; if there is TO place than we need to move FROM even if it's CONSTANT
	((and (not want-bcell)
	      to)
	 (emit-simple-move from to block lambda-ssa))
	((virtual-place-p from)
	 from)
	;; FIXUP ?
	((and
	  (not want-bcell)
	  (immediate-constant-p from))
	 from)
	(t
	 (error "BUG"))))

;;; -----------------------------------------------------------------------------------------------------------
;;; IR1 LOWERING
;;; NOTE, here we have GROUP-IR beside main IR1, this are instructions that are connected with main IR1 instruction
;;; currently this are just BCELL boxing instructions which we handle at the time of variable binding
;;; so when lowering IR1 we need to know where we want to insert lowered IR1 instructions
;;; not very proud of this

(defstruct instr-stream instructions)

(defun instr-stream-next (is)
  (pop (instr-stream-instructions is)))

(defun instr-stream-peek (is)
  (first (instr-stream-instructions is)))

(defun instr-stream-push (is instr)
  (push instr (instr-stream-instructions is)))

(defun lower-ir1-receive-arguments (ir1 istream block lambda-ssa)
  #.*fun-optimize-level*
  (declare (ignore istream))
  (declare (ignore lambda-ssa))
  (let ((arg-count (ir1-ssa-receive-arguments-arg-count ir1))
	(min-args-count (ir1-ssa-receive-arguments-min-args ir1))
	(restify (ir1-ssa-receive-arguments-restify ir1))
	(binding-places (ir1-ssa-receive-arguments-binding ir1))
	(arg-index 0))
    (emit-ir2-ssa (make-arg-check :arg-count (unless restify arg-count)
				  :min-arg-count (when restify min-args-count))
		  block)
    (when restify
      (emit-ir2-ssa (make-ssa-rest-listify :count min-args-count) block))
    (dolist (argument binding-places)
      (when (if restify
		(and (> arg-index 0)
		     (>= arg-index min-args-count))
		(= arg-index arg-count))
	(return))
      (emit-ir2-ssa (make-simple-move (make-rcv-argument-place :index arg-index :min-count min-args-count)  argument)
		    block)
      (incf arg-index))))

(defun lower-ir1-mv-return (ir1 istream block lambda-ssa)
  #.*fun-optimize-level*
  (declare (ignore istream))
  (let ((ret-value (ir1-ssa-mv-return-return-value ir1)))
    (typecase ret-value
      (mvb-place  (lower-i1-values ret-value lambda-ssa block))
      (t
       (emit-ir2-ssa (make-simple-move ret-value (make-return-value-place :index 0)) block)
       (emit-ir2-ssa (make-deallocate-function-frame) block)
       (emit-ir2-ssa (make-ssa-function-epilogue) block)
       (emit-ir2-ssa (make-ssa-multiple-return :count 1) block)))))

(defun lower-ir1-fun-call (ir1 istream block lambda-ssa)
  #.*fun-optimize-level*
  (declare (ignore istream))
  (let* ((fun (ir1-ssa-fun-call-fun ir1))
	 (return-value (ir1-ssa-fun-call-return-values ir1))
	 (args (ir1-ssa-fun-call-args ir1))
	 (args-count (length args))
	 (arg-diff (- args-count (length *fun-arguments-regs*)))
	 (stack-arguments (if (evenp arg-diff)
			      arg-diff
			      (1+ arg-diff))))
    ;; maybe allocate stack for arguments
    (when (> stack-arguments 0)
      (emit-ir2-ssa (make-allocate-stack :count stack-arguments) block))
    ;; move arguments to function argument physical places
    (let ((arg-index 0))
      (dolist (p args)
	(emit-ir2-ssa (make-simple-move p (make-argument-place :index arg-index :count args-count)) block)
	(incf arg-index)))
    ;; set number of arguments register
    (emit-ir2-ssa (make-simple-move (make-immediate-constant :constant args-count) (make-argument-count-place))
		  block)
    ;; set function-address-register
    (emit-ir2-ssa (make-simple-move (get-or-create-compile-function-fixup fun lambda-ssa) (make-function-value-place))
		  block)
    ;; if we have return value places move return values
    (if (null return-value)
	(progn
	  (emit-ir2-ssa (make-ssa-unknown-values-fun-call :fun fun)
			block)
	  (unless (ir1-ssa-fun-call-tail ir1)
	    (emit-ir2-ssa (make-maybe-mv-adjust-stack) block))
	  (when (> stack-arguments 0)
	    (emit-ir2-ssa (make-deallocate-stack :count stack-arguments) block)))
	(progn
	  (emit-ir2-ssa (make-ssa-unknown-values-fun-call :fun fun) block)
	  (typecase return-value
	    (mvb-place
	     (emit-ir2-ssa (make-ssa-mvb-bind :places (mvb-place-var-places return-value)) block))
	    (otherwise
	     (emit-ir2-ssa (make-simple-move (make-return-value-place :index 0) return-value ) block)))
	  ;; here we can have bcell boxing instructions
	  (emit-ir2-ssa (make-maybe-mv-adjust-stack) block)
	  (when (> stack-arguments 0)
	    (emit-ir2-ssa (make-deallocate-stack :count stack-arguments) block))))))

(defun lower-i1-fun-to-vop (ir1 istream block lambda-ssa vop)
  #.*fun-optimize-level*
  (declare (ignorable lambda-ssa))
  (let* ((arguments (ir1-ssa-fun-call-args ir1))
	 (ret-places (ret-places-as-list (ir1-ssa-fun-call-return-values ir1)))
	 (vop-arguments (clcomp::vop-arguments vop))
	 (vop-res (clcomp::vop-res vop)))
    (assert (= (length arguments)
	       (length vop-arguments)))
    (if (ir1-ssa-fun-call-tail ir1)
	;; when function is at tail position we need to fill up return places
	;; also next instruction is UNKNOWN-RETURN which we can transform tu known number of return values
	;; because we know how many values VOP returns
	(progn
	  ;; when fun is at tail position we should not have arguments set
	  (assert (null ret-places))
	  (let ((ret-places (generate-number-of-virtual-places (length vop-res)))
		(ret-instr (instr-stream-next istream)))
	    (assert (ssa-unknown-return-p ret-instr))
	    (emit-ir2-ssa (make-ssa-vop
			   :name (clcomp::vop-name vop)
			   :return-values ret-places
			   :args arguments)
			  block)
	    (instr-stream-push istream (make-ir1-ssa-mv-return :index (ssa-form-index ret-instr)
							       :return-value (if (= (length ret-places) 1)
										 (first ret-places)
										 (make-mvb-place :var-places ret-places))))))
	(let ((ret-diff (- (length vop-res) (length ret-places))))
	  (assert (>= ret-diff 0))
	  ;; when we bind less values than vop returns we need to generate enough return places for VOP
	  (when (> ret-diff 0)
	    (setf ret-places (reverse ret-places))
	    (dotimes (i ret-diff)
	      (push (generate-virtual-place) ret-places)))
	  (emit-ir2-ssa (make-ssa-vop
			 :name (clcomp::vop-name vop)
			 :return-values (reverse ret-places)
			 :args arguments)
			block)))))

(defun maybe-use-vop (fun lambda-ssa)
  (and (find fun (decls-inline (lambda-ssa-declarations lambda-ssa)) :test #'eq)
       (clcomp::get-vop fun)))

;;; FIXME, for now we just look if function is inline and there is matching VOP
;;; NOTE, if FUN is TAIL = T we know how many return values it will have
(defun lower-ir1-fun-call-or-vop (ir1 istream block lambda-ssa)
  (let ((vop (maybe-use-vop (ir1-ssa-fun-call-fun ir1) lambda-ssa)))
    (if vop
	(lower-i1-fun-to-vop ir1 istream block lambda-ssa vop)
	(lower-ir1-fun-call ir1 istream block lambda-ssa))))

;;;MULTIPLE VALUE CALLING CONVENTION
;;;If we have more values than registers extra values are put in the extended caller stack frame
;;;we are extending caller stack frame just bellow caller original stack pointer
;;;compiler first evaluate every VALUES form and puts result in the variables that are marked to be allocated on the stack
;;;stack allocation of forms result is important because before we start copying it to caller stack frame we need
;;;to restore calle-saved-register because copy process will overwrite those slots
;;;so we first need to restore those registers and that means that result of VALUES forms evaluation can't be saved in those registers
;;;second important thing that this stack-allocated variables need to be allocated in the order of copying to caller stack
;;;if they are not there is danger of overwrite during copy process
;;; original   stack frame           stack just before return
;;; RBP+8          RIP                      EMPTY (alignmen slot)
;;; RBP            RBP                     VALUE-5
;;; RBP-8     calle-saved-reg-1            VALUE-6
;;; RBP-16    calle-saved-reg-2            VALUE-7
;;; RBP-24    calle-saved-reg-3              RIP  (RSP points here before return)
;;; RBP-32    calle-saved-reg-4
;;; RBP-40      calle stack
;;;
;;; For caller it's required in *regular function call* to adjust it's own stack
;;; after copying stack-allocated-values to it's own stack frame
(defun lower-i1-values (mvb lambda-ssa block)
  #.*fun-optimize-level*
  (declare (ignore lambda-ssa))
  (let* ((vals (mvb-place-var-places mvb))
	 (vals-count (length vals)))
    (if (zerop  vals-count)
	;; empty (VALUES) form, just load NIL to first return value register
	(progn
	  (emit-ir2-ssa (make-simple-move (make-immediate-constant :constant clcomp::*nil*)
					  (make-return-value-place :index 0))
			block)
	  (emit-ir2-ssa (make-deallocate-function-frame) block)
	  (emit-ir2-ssa (make-ssa-function-epilogue) block)
	  (emit-ir2-ssa (make-ssa-multiple-return :count 0)
			block))
	;; we have VALUES
	(progn
	  ;; handle values that goes to registers
	  (dotimes (index (length *fun-arguments-regs*))
	    (let ((value-place (nth index vals)))
	      (if value-place
		  (emit-ir2-ssa (make-simple-move value-place (make-return-value-place :index index)) block)
		  (return))))
	  ;; return early if we don't have more values than registers
	  (unless (> (length vals)
		     (length *fun-arguments-regs*))
	    (emit-ir2-ssa (make-deallocate-function-frame) block)
	    (emit-ir2-ssa (make-ssa-function-epilogue) block)
	    (emit-ir2-ssa (make-ssa-multiple-return :count vals-count) block)
	    (return-from lower-i1-values))

	  ;; process stack values
	  ;; NOTE, mine, in next sequence we need to guarantee that Allocator will not assign or use any of the temp registers
	  ;; so when loading values from stack to stack we already use *tmp-reg-2* so that Allocator doesn't use any temp reg
	  ;; later optimizations should remove not needed itermediate moves (peephole optimizer ?)
	  (let* ((stack-vals (- vals-count (length *fun-arguments-regs*))))
	    (when (> stack-vals 0)
	      ;; calculate alignment, this part need to be align, when we push RIP back on stack it should not be
	      (let* ((align-slot-needed (not (evenp stack-vals)))
		     (stack-alloc-count (if align-slot-needed
					    (1+ stack-vals)
					    stack-vals)))

		(assert (> stack-alloc-count 1))
		;; restore caller registers
		(let ((index 1))
		  (dolist (reg (reverse *preserved-regs*))
		    (emit-ir2-ssa (make-ssa-embedded-instr
				   :instruction (list :mov reg (@ *base-pointer-reg* nil nil (- (* index clcomp::*word-size*)))))
				  block)
		    (incf index)))

		;; save caller RBP
		(emit-ir2-ssa (make-ssa-embedded-instr :instruction (list :mov *tmp-reg* (@ *base-pointer-reg*))) block)
		;; save RIP to RCX, we don't need RCX at this point
		(emit-ir2-ssa (make-ssa-embedded-instr
			       :instruction (list :mov *fun-number-of-arguments-reg* (@ *base-pointer-reg*
											nil
											nil
											clcomp::*word-size*)))
			      block)
		;; Next sequence will use temporary reg if it's move between two memory locations
		;; in this case we don't actually want this, because we are using temp regs in this asm sequence
		;; possible solution, leave it like this and peephole optimizer will remove unnecessary moves to temp reg
		;; this means that we can't leave this allocation to allocation process
		;; if we have alignment first slot is empty, values starts from [RBP]

		;; FIXME - BUG, here we already restored caller RBP but we are using it in next sequence
		;; (print (list 'align-slot-needed align-slot-needed))
		(let ((displacement (if align-slot-needed
					0
					clcomp::*word-size*)))
		  (dolist (place (nthcdr (length *fun-arguments-regs*) vals))
		    (emit-ir2-ssa (make-simple-move place (make-operand-place :operand *tmp-reg-2*)) block)
		    (emit-ir2-ssa (make-simple-move (make-operand-place :operand *tmp-reg-2*)
						    (make-operand-place :operand (@ *base-pointer-reg* nil nil displacement)))
				  block)
		    (decf displacement clcomp::*word-size*)))

		;; resize stack
		;; NOTE, double check this
		(emit-ir2-ssa
		 (make-ssa-embedded-instr
		  :instruction (list :lea *stack-pointer-reg*
				     (@ *base-pointer-reg* nil nil (* clcomp::*word-size* (- 2 stack-alloc-count)))))
		 block)
		;; restore RBP
		(emit-ir2-ssa
		 (make-ssa-embedded-instr
		  :instruction (list :mov  *base-pointer-reg* *tmp-reg*))
		 block)
		;; push RIP
		(emit-ir2-ssa
		 (make-ssa-embedded-instr
		  :instruction (list :push *fun-number-of-arguments-reg*))
		 block)
		(emit-ir2-ssa (make-ssa-multiple-return :count vals-count)
			      block))))))))

(defun lower-ir1-instruction (ir istream block lambda-ssa)
  #.*fun-optimize-level*
  (etypecase ir
    (ir1-ssa-receive-arguments (lower-ir1-receive-arguments ir istream block lambda-ssa))
    (ir1-ssa-fun-call (lower-ir1-fun-call-or-vop ir istream block lambda-ssa))
    (ir1-ssa-mv-return (lower-ir1-mv-return ir istream block lambda-ssa))
    (t (emit-ir2-ssa ir block)))) ; FIXME, consume instruction

(defun lower-ir1-block (block lambda-ssa)
  #.*fun-optimize-level*
  (let* ((instructions (ssa-block-ssa block))
	 (instr-stream (make-instr-stream :instructions instructions)))
    (setf (ssa-block-ssa block) nil)
    (setf (ssa-block-ir-last-cons block) nil)
    (tagbody loop
       (lower-ir1-instruction (instr-stream-next instr-stream) instr-stream block lambda-ssa)
       (when (instr-stream-instructions instr-stream)
	 (go loop)))
    (finish-block-ir2 block)))

(defun lower-ir1-lambda (lambda-ssa)
  (let ((*ir-index-counter* 0))
    (dolist (block (lambda-ssa-blocks lambda-ssa))
      (lower-ir1-block block lambda-ssa))))

;;; -----------------------------------------------------------------------------------------------------------

(defun emit-single-return-sequence (place block lambda-ssa &optional (return-values 1))
  #.*fun-optimize-level*
  (declare (ignore return-values))
  (when (binding-place-p place)
    (let ((tmp-place (generate-virtual-place "TEMP-UNWRAP-PLACE-")))
      (move-from-to-simple-place place tmp-place block lambda-ssa)
      (setf place tmp-place)))
  (emit-ir (make-ir1-ssa-mv-return :return-value place) block))

;;; FIXME, set block LABEL fieds
;;; FIXME, we are allways moving value to specific place, we can omit that and use existing place (and force it to register)
(defun emit-if-node-ssa (if-node lambda-ssa leaf place block)
  (declare (optimize debug))
  (let* ((test-node (clcomp::if-node-test-form if-node))
	 (test-place (generate-virtual-place))
	 (block (emit-ssa test-node lambda-ssa nil test-place block))
	 (false-block (make-new-ssa-block lambda-ssa))
	 (true-block (make-new-ssa-block lambda-ssa))
	 (next-block (unless leaf (make-new-ssa-block lambda-ssa))))
    ;; we can just set successor if this block is last block
    ;; if not set UNCOND-JUMP
    ;; (when (= (ssa-block-index block)
    ;; 	     (ssa-block-index (car (last (lambda-ssa-blocks lambda-ssa)))))
    ;;   (ssa-connect-blocks block false-block))
    (ssa-add-block lambda-ssa false-block)
    (ssa-add-block lambda-ssa true-block)
    (let ((true-form-ret-block (emit-ssa (clcomp::if-node-true-form if-node)
					 lambda-ssa leaf place true-block))
	  (false-form-ret-block (emit-ssa
				 (clcomp::if-node-false-form if-node)
				 lambda-ssa leaf place false-block)))
      (unless leaf
	(if (blocks-have-same-index true-block true-form-ret-block)
	    (insert-block-unconditional-jump true-block next-block)
	    (insert-block-unconditional-jump true-form-ret-block next-block))
	(if (blocks-have-same-index false-block false-form-ret-block)
	    (insert-block-unconditional-jump false-block next-block)
	    (insert-block-unconditional-jump false-form-ret-block next-block))))
    ;; it's important to add next-block after emiting IR for false and true blocks
    ;; if any of false/true blocks creates new blocks then we keep good block order
    (unless leaf
      (ssa-add-block lambda-ssa next-block))
    (insert-block-conditional-jump block true-block)
    (let ((true-block-label (unless (ssa-block-label true-block)
			      (generate-label-for-string "TBLOCK")))
	  (false-block-label (unless (ssa-block-label false-block)
			       (generate-label-for-string "FBLOCK"))))
      (when true-block-label
	(label-ssa-block true-block true-block-label))
      (when false-block-label
	(label-ssa-block false-block false-block-label))
      (emit-ir (make-ssa-if
		:test test-place
		:true-block (ssa-block-index true-block)
		:true-block-label (ssa-block-label true-block)
		;; FIXME, sometimes we do want to label block ?? (in a case of BLOCK/RETURN-FROM) ?
		;; :false-block-label false-block-label
		;; because false block is always next in order so it's always SUCC
		;; previous comment is wrong, false block is not always SUCC
		:false-block-label (ssa-block-label false-block))
	       block)
      (simple-insert-block-unconditional-jump block false-block)
      ;; (unless (ssa-block-succ block)
      ;; 	(insert-block-unconditional-jump block false-block))
      )
    next-block))

(defun binding-place-p (place)
  (or (env-captured-place-p place)
      (and (var-place-p place)
	   (var-place-closure-captured place))))

(defun emit-vop (vop-name return-places arg-places block lambda-ssa)
  #.*fun-optimize-level*
  (let ((vop (clcomp::get-vop vop-name))
	(new-arg-places nil))
    (assert vop)
    (let ((vop-arg-metadata (clcomp::vop-arguments-metadata vop)))
      (do ((vmtds vop-arg-metadata (cdr vmtds))
	   (argps arg-places (cdr argps)))
	  ((null argps))
	(let* ((mtd (first vmtds))
	       (place (first argps))
	       (need-bcell (clcomp::vop-argument-metadata-bcell mtd)))
	  (if need-bcell
	      (progn
		(assert (or (and (var-place-p place)
				 (var-place-closure-captured place))
			    (env-captured-place-p place)))
		(if (var-place-p place)
		    (push place new-arg-places)
		    (progn
		      (assert (env-captured-place-p place))
		      (let ((tmp-place (generate-virtual-place "TEMP-GET-BCELL-FROM-CLOSURE-ENV-")))
			(emit-ir (make-ssa-vop :name 'clcomp::get-bcell-from-closure-env
					       :return-values (list tmp-place)
					       :args (list (lambda-ssa-env-place lambda-ssa)
							   (make-immediate-constant :constant (env-captured-place-env-index place))))
				 block)
			(push tmp-place new-arg-places)))))
	      (push (emit-unwrap-bcell place block lambda-ssa) new-arg-places)))))
    (emit-ir (make-ssa-vop :name vop-name :return-values return-places :args (reverse new-arg-places)) block )))

(defun make-simple-move (from to)
  (assert (and (not (binding-place-p from))
	       (not (binding-place-p to))) )
  (make-ssa-load :to to :from from))

(defun emit-simple-move (from to block lambda-ssa)
  (declare (ignore lambda-ssa))
  (assert (and (not (binding-place-p from))
	       (not (binding-place-p to))) )
  (emit-ir (make-simple-move from to) block))

(defun move-from-to-simple-place (from to block lambda-ssa)
  (assert (not (binding-place-p to)))
  (etypecase from
    ((or env-captured-place var-place)
     (emit-unwrap-bcell from block lambda-ssa to))
    (virtual-place
     (emit-simple-move from to block lambda-ssa))
    ((or immediate-constant fixup)
     (emit-simple-move from to block lambda-ssa))))

(defun move-from-simple-to-place (from to block lambda-ssa)
  (assert (not (binding-place-p from)))
  (etypecase to
    (env-captured-place
     (error "Bug"))
    (var-place
     (if (var-place-closure-captured to)
	 (emit-ir (make-ssa-vop :name 'clcomp::make-bcell :return-values (list to)
				:args (list from))
		  block)

	 (emit-simple-move from to block lambda-ssa)))
    (virtual-place
     (emit-simple-move from to block lambda-ssa))))

(defun maybe-box-bindings (places block lambda-ssa)
  (dolist (p places)
    (when (and (var-place-p p)
	       (var-place-closure-captured p))
      (emit-vop 'clcomp::make-bcell (list  p) (list p) block lambda-ssa))))

(defun move-from-to-place (from to block lambda-ssa)
  (let ((temp-to-place (if (or (env-captured-place-p from)
			       (and (var-place-p to)
				    (var-place-closure-captured to)))
			   (generate-virtual-place "TEMP-TO-BCELL-")
			   to)))
    (move-from-to-simple-place from temp-to-place block lambda-ssa)
    (unless (eq temp-to-place to)
      (move-from-simple-to-place temp-to-place to block lambda-ssa))))

(defun set-place-from-simple-place (from to block lambda-ssa)
  (assert (not (binding-place-p from)))
  (etypecase to
    (env-captured-place
     (let ((tmp-place (generate-virtual-place "ENV-VAR-BCELL-")))
       (emit-ir (make-ssa-vop :name 'clcomp::get-bcell-from-closure-env
			      :return-values (list tmp-place)
			      :args (list (lambda-ssa-env-place lambda-ssa)
					  (make-immediate-constant :constant (env-captured-place-env-index to))))
		block)
       (emit-ir (make-ssa-vop :name 'clcomp::set-bcell-value :return-values (list)
			      :args (list tmp-place from))
		block)))
    (var-place
     (if (var-place-closure-captured to)
	 (emit-ir (make-ssa-vop :name 'clcomp::set-bcell-value :return-values (list)
				:args (list to from))
		  block)
	 (emit-simple-move from to block lambda-ssa)))
    (virtual-place
     (emit-simple-move from to block lambda-ssa))))

(defun emit-binding-move  (node lambda-ssa leaf place block)
  #.*fun-optimize-level*
  (assert (not leaf))
  (etypecase node
    (clcomp::immediate-constant-node
     (move-from-simple-to-place  (make-immediate-constant :constant (clcomp::immediate-constant-node-value node))
			place block lambda-ssa)
     block)
    (clcomp::lexical-var-node
     (let ((from-place (create-or-get-cached-var-place node lambda-ssa  t)))
       (move-from-to-place from-place place block lambda-ssa))
     block)
    (t (emit-ssa node lambda-ssa leaf place block))))

;; FIXME, why we just dont do MOVE-FROM-TO-PLACE here ???
(defun maybe-emit-direct-load (node lambda-ssa leaf place block)
  #.*fun-optimize-level*
  (assert (not (binding-place-p place)))
  (etypecase node
    (clcomp::immediate-constant-node
     (emit-simple-move  (make-immediate-constant :constant (clcomp::immediate-constant-node-value node)) place block lambda-ssa)
     block
     (when leaf
       (emit-single-return-sequence place block lambda-ssa))
     block)
    (clcomp::lexical-var-node
     (let ((from-place (create-or-get-cached-var-place node lambda-ssa  t)))
       (move-from-to-simple-place from-place place block lambda-ssa))
     (when leaf
       (emit-single-return-sequence place block lambda-ssa))
     block)
    (t (emit-ssa node lambda-ssa leaf place block))))

;;; FIXME, there is more here
(defun make-direct-place-or-nil (node lambda-ssa)
  (etypecase node
    (clcomp::immediate-constant-node (make-immediate-constant :constant (clcomp::immediate-constant-node-value node)))
    (clcomp::lexical-var-node (create-or-get-cached-var-place node lambda-ssa t))
    ;; (clcomp::rip-relative-node (error "FIXME"))
    (t nil)))

;;; If forms is not direct place create new and emit all forms
(defun emit-evaluate-forms-to-stack (lambda-ssa block forms)
  #.*fun-optimize-level*
  (let ((result-places nil)
	(stack-allocation (> (length forms)
			     (length *fun-arguments-regs*))))
    (dolist (form forms)
      (let ((direct-place (make-direct-place-or-nil form lambda-ssa)))
	(if direct-place
	    (progn
	      (when (and stack-allocation (var-place-p direct-place))
		(setf (named-place-allocation direct-place) :stack))
	      (push direct-place result-places))
	    (let* ((place (generate-virtual-place))
		   (new-block (maybe-emit-direct-load form lambda-ssa nil place block)))
	      (when stack-allocation
		(setf (named-place-allocation place) :stack))
	      (setf block new-block)
	      (push place result-places)))))
    (cons (reverse result-places) block)))

(defun maybe-make-bcell-boxing-binding (place)
  (typecase place
    (mvb-place (let ((binding (mapcar (lambda (p)
					(if (binding-place-p p)
					    (list p (generate-virtual-place "TEMP-RET-VAL-"))
					    (list p nil)))
				      (mvb-place-var-places place))))
		 (list (make-mvb-place :var-places (mapcar (lambda (b)
							     (or (second b)
								 (first b)))
							   binding))
		       binding)))
    (otherwise (if (binding-place-p place)
		   (let ((tmp-place (generate-virtual-place "TEMP-RET-VAL-") ))
		     (list tmp-place (list place tmp-place)))
		   (list place nil)))))

;;; Does this FIXME stand ?
;;; FIXME, we don't need to fill all return places, if we need only one supply NIL for rest of VOP return values
(defun emit-call-node-ssa (node lambda-ssa tail place block)
  #.*fun-optimize-level*
  (let* ((fun (clcomp::call-node-function node))
	 (arguments (clcomp::call-node-arguments node))
	 (temp-args-places nil)
	 (args-places nil))
    (dolist (arg arguments)
      (let ((direct-place (make-direct-place-or-nil arg lambda-ssa)))
	(if direct-place
	    (push direct-place temp-args-places)
	    (let* ((place (generate-virtual-place))
		   (new-block (maybe-emit-direct-load arg lambda-ssa nil place block)))
	      (setf block new-block)
	      (push place temp-args-places)))))
    ;; Here we maybe need to unpack BCELLS or CLOSURE-ENV variables
    (dolist (p (reverse temp-args-places))
      (if (binding-place-p p)
	  (let ((tmp-place (generate-virtual-place "TEMP-FUN-ARG-PLACE-")))
	    (move-from-to-simple-place p tmp-place block lambda-ssa)
	    (push tmp-place args-places))
	  (push p args-places)))
    ;; maybe we need to box return value to BCELL
    (let* ((maybe-bcell-binding (maybe-make-bcell-boxing-binding place))
	   (new-place (first maybe-bcell-binding))
	   (tmp-binding (second maybe-bcell-binding)))
      (emit-ir (make-ir1-ssa-fun-call :fun fun
				      :return-values new-place
				      :args (reverse args-places)
				      :tail tail)
	       block)
      (typecase new-place
	(mvb-place
	 (dolist (bin tmp-binding)
	   (when (second bin)
	     (emit-ir (make-ssa-vop :name 'clcomp::make-bcell :return-values (list (first bin))
				    :args (list (second bin)))
		      block))))
	(otherwise (when tmp-binding
		     (emit-ir (make-ssa-vop :name 'clcomp::make-bcell :return-values (list (first tmp-binding))
					    :args (list (second tmp-binding)))
			      block))))
      (when tail
	(emit-ir (make-ssa-unknown-return) block)))
    block))

;;; VOP that work on BCELL need's BCELL as argument instead of unboxed BCELL (which is default behavior)
;;; FIX to work W
(defun vop-evaluate-form (node arg-metadata lambda-ssa block)
  (etypecase node
    (clcomp::immediate-constant-node
     (list block (make-immediate-constant :constant (clcomp::immediate-constant-node-value node))))
    (clcomp::lexical-var-node
     (let ((var-place (create-or-get-cached-var-place node lambda-ssa  t)))
       (list block
	     (etypecase var-place
	       (var-place (if (var-place-closure-captured var-place)
			      (if (clcomp::vop-argument-metadata-bcell arg-metadata)
				  (progn
				    (assert (var-place-closure-captured var-place))
				    var-place)
				  (let ((tmp-place (generate-virtual-place "TEMP-UNBOXED-BCELL-")))
				    (emit-ir (make-ssa-vop :name 'clcomp::get-bcell-value :return-values (list tmp-place)
							   :args (list var-place))
					     block)
				    tmp-place))
			      (progn
				(assert (not (clcomp::vop-argument-metadata-bcell arg-metadata)))
				var-place)))
	       (env-captured-place
		(let ((tmp-place (generate-virtual-place "TEMP-ENV-VAR-VALUE-")))
		  (emit-unwrap-bcell var-place block lambda-ssa tmp-place)
		  tmp-place))))))
    (t (let ((tmp-place (generate-virtual-place "TMP-FORM-PLACE-")))
	 (list (emit-ssa node lambda-ssa nil tmp-place block) tmp-place)))))

(defun make-n-virtual-mvb-place (places-count)
  (let ((places nil))
    (dotimes (i places-count)
      (push (generate-virtual-place) places))
    (make-mvb-place :var-places places)))

(defun emit-lexical-binding-node-ssa (node lambda-ssa leaf block)
  (declare (ignore leaf))
  (let ((form (clcomp::lexical-binding-node-form node))
	(var (create-binding-var-place (clcomp::lexical-binding-node-bin-node node)
				       lambda-ssa (clcomp::lexical-binding-node-closed-over node))))
    (let ((var-type (clcomp::lexical-var-node-type (clcomp::lexical-binding-node-bin-node node))))
      (setf (var-place-dtype var) var-type))
    (emit-binding-move form lambda-ssa nil var block)))

(defun emit-let-node-ssa (node lambda-ssa leaf place block)
  (dolist (n (clcomp::let-node-bindings node))
    (let ((new-block (emit-lexical-binding-node-ssa n lambda-ssa nil block)))
      (setf block new-block)))
  (emit-ssa (clcomp::let-node-form node) lambda-ssa leaf place block))

;;; FIXME, we can omit SSA-VALUE when it's not leaf ?
(defun emit-immediate-node-ssa (node lambda-ssa leaf place block)
  (let ((constant (make-immediate-constant :constant (clcomp::immediate-constant-node-value node)) ))
    (if place
	(emit-simple-move constant place block lambda-ssa)
	(when leaf
	  (emit-single-return-sequence constant block lambda-ssa))))
  block)

;;; FIXME, we can omit SSA-VALUE when it's not leaf ?
(defun emit-lexical-var-node-ssa (node lambda-ssa leaf place block)
  (let ((var (create-or-get-cached-var-place node lambda-ssa t) ))
    (if place
	(emit-simple-move var place block lambda-ssa)
	(if leaf
	    (emit-single-return-sequence  var block lambda-ssa)
	    (emit-ir (make-ssa-value :value var) block))))
  block)

(defun emit-progn-node-ssa (node lambda-ssa leaf place block)
  (do* ((forms (clcomp::progn-node-forms node) (cdr forms))
	(form-node (car forms) (car forms)))
       ((null forms) block)
    (if (cdr forms)
	(setf block (emit-ssa form-node lambda-ssa nil nil block))
	(setf block (emit-ssa form-node lambda-ssa leaf place block)))))

;;; how this handle multiple TAGBODY inside each other with the same LABEL ?
;;; TODO, we need environment that will transfer LABELS/BLOCKS
;;; The same issue we will have with BLOCK/RETURN-FROM
;;; also wrong in a context of dynamic extent, check CLHS for TAGBODOY (non local exit)
(defun emit-tagbody-node-ssa (node lambda-ssa leaf place block)
  (declare (optimize (debug 3) (safety 3) (speed 0)))
  (push-lexenv lambda-ssa)
  (let ((labels-blocks (make-hash-table))
	(current-block block))
    (dolist (node (clcomp::tagbody-node-forms node))
      (when (clcomp::label-node-p node)
	(let* ((label-block (make-new-ssa-block lambda-ssa))
	       (label (clcomp::label-node-label node))
	       (label-gen (generate-label-for-string (symbol-name label))))
	  (ssa-add-block-label lambda-ssa label-block label label-gen)
	  (when (gethash (clcomp::label-node-label node) labels-blocks)
	    (error "Duplicate label in tagbody form"))
	  (setf (gethash (clcomp::label-node-label node) labels-blocks) label-block))))
    (dolist (form-node (clcomp::tagbody-node-forms node))
      (if (clcomp::label-node-p form-node)
	  (let ((lblock (gethash (clcomp::label-node-label form-node) labels-blocks)))
	    ;; connect previus block with this label block only if there is no direct jump from previous to other block
	    (ssa-add-block lambda-ssa lblock)
	    ;; when current block doesn't have GO just connect blocks
	    (when (null (ssa-block-uncond-jump current-block))
	      (insert-block-unconditional-jump current-block lblock)
	      ;; (ssa-connect-blocks current-block lblock)
	      )
	    ;; we are inserting SSA-LABEL with SSA-ADD-BLOCK-LABEL
	    ;; (emit-ir (make-ssa-label :label (label-node-label form-node)) ;; don't use MAKE-SSA-LABEL directly
	    ;; 	  lblock)
	    (setf current-block lblock))
	  (setf current-block (emit-ssa form-node lambda-ssa nil nil current-block)))
      (setf block current-block))
    (pop-lexenv lambda-ssa)
    (if place
	;; (emit-ir (make-ssa-load :to place :from (make-immediate-constant :constant clcomp::*nil*)) block)
	(emit-simple-move (make-immediate-constant :constant clcomp::*nil*) place block lambda-ssa)
	(when leaf
	  (emit-single-return-sequence (make-immediate-constant :constant clcomp::*nil*) block lambda-ssa)
	  ;; FIXME, need this ?
	  ;; (emit lambda-ssa (make-immediate-constant :constant *nil*) block)
	  ))
    current-block))

;;; FIXME, delete unreachable code, look at EMIT function, it will ignore instructions after SSA-GO
(defun emit-go-node-ssa (node lambda-ssa leaf place block)
  (declare (ignore leaf place))
  (let ((label-name (clcomp::label-node-label (clcomp::go-node-label-node node))))
    (insert-block-unconditional-jump block (ssa-find-block-by-index lambda-ssa
								    (ssa-find-block-index-by-label lambda-ssa label-name)))
    ;; we are emiting SSA-GO with INSERT-BLOCK-UNCONDITIONAL-JUMP
    ;; (emit-ir (make-ssa-go :label label-name) block)
    ;; reset successor to nil, if we have GO direct successor in this block is never active
    (setf (ssa-block-succ block) nil)
    (make-new-ssa-block lambda-ssa)))

(defun emit-setq-node-ssa (node lambda-ssa leaf place block)
  (declare (optimize debug))
  (let* ((var-place (create-or-get-cached-var-place (clcomp::setq-node-var node) lambda-ssa t))
	 (direct-place (make-direct-place-or-nil (clcomp::setq-node-form node) lambda-ssa))
	 (tmp-place (unless direct-place (generate-virtual-place "TEMP-SETQ-")))
	 (new-block (if direct-place block
			(maybe-emit-direct-load (clcomp::setq-node-form node)
						lambda-ssa leaf tmp-place
						block))))
    (set-place-from-simple-place (or direct-place tmp-place) var-place new-block lambda-ssa)
    (when place
      (move-from-to-place (or direct-place tmp-place) place new-block lambda-ssa))
    (when leaf
      (emit-single-return-sequence (or direct-place tmp-place) block lambda-ssa ))
    new-block))

(defun get-minimum-number-of-args (args)
  (let ((i 0))
    (dolist (arg args)
      (unless (clcomp::lexical-binding-node-rest arg)
	(incf i)))
    i))

(defun emit-lambda-arguments-ssa (arguments lambda-decls lambda-ssa block)
  #.*fun-optimize-level*
  (let ((restify (some (lambda (bn)
			 (clcomp::lexical-binding-node-rest bn))
		       arguments))
	(min-args (get-minimum-number-of-args arguments))
	(bindings (mapcar (lambda (argument)
			    (let* ((lexical-var (clcomp::lexical-binding-node-bin-node argument))
				   (var (create-binding-var-place lexical-var
								  lambda-ssa (clcomp::lexical-binding-node-closed-over argument)))
				   (tmp-place (when (clcomp::lexical-binding-node-closed-over argument)
						(generate-virtual-place "TEMP-RECV-ARG-")))
				   (type (clcomp::declaration-type-for-var lambda-decls (clcomp::lexical-var-node-name lexical-var))))
			      (if tmp-place
				  (setf (named-place-dtype tmp-place) type)
				  (setf (named-place-dtype var) type))
			      (list var tmp-place)))
			  arguments)))
    (when restify
      (setf (lambda-ssa-contains-rest-arg lambda-ssa) t))
    (emit-ir (make-ir1-ssa-receive-arguments :min-args min-args
					     :arg-count (length arguments)
					     :restify restify
					     :binding (mapcar (lambda (b)
								(or (second b)
								    (first b)))
							      bindings))
	     block)
    (dolist (bin bindings)
      (when (second bin)
	(emit-ir (make-ssa-vop :name 'clcomp::make-bcell
			       :return-values (list (first bin))
			       :args (list (second bin)))
		 block)))
    block))

(defun get-or-create-compile-function-fixup (function lambda-ssa)
  #.*fun-optimize-level*
  (dolist (fixup (lambda-ssa-fixups lambda-ssa))
    (when (and (compile-function-fixup-p fixup)
	       (eq (compile-function-fixup-function fixup) function))
      (return-from get-or-create-compile-function-fixup fixup)))
  (let ((fixup (make-compile-function-fixup :name (generate-fixup-symbol)
					    :function function)))
    (lambda-add-fixup fixup lambda-ssa)
    fixup))

(defun rip-relative-node-to-fixup (node lambda-ssa)
  (let ((fixup-sym (generate-fixup-symbol)))
    (etypecase node
      (clcomp::lambda-node (make-anonymous-function-fixup :name fixup-sym))
      (clcomp::load-time-value-node (make-load-time-eval-fixup :name fixup-sym))
      (clcomp::fun-rip-relative-node (get-or-create-compile-function-fixup (clcomp::fun-rip-relative-node-form node) lambda-ssa))
      (clcomp::compile-time-bootstrap-constant-node
       (make-compile-time-bootstrap-constant-fixup :name fixup-sym
						   :form (clcomp::compile-time-bootstrap-constant-node-form node)))
      (clcomp::compile-time-constant-node
       (make-compile-time-constant-fixup :name fixup-sym
					 :form (clcomp::compile-time-constant-node-form node))))))

(defun get-rip-node-lambda (rip-node)
  (etypecase rip-node
    (clcomp::load-time-value-node (clcomp::load-time-value-node-node rip-node))
    (clcomp::lambda-node rip-node)))

(defun emit-closure-boxing-sequence (closed-over-vars-nodes block fixup lambda-ssa)
  #.*fun-optimize-level*
  (let ((env-place (generate-virtual-place "CLOSURE-ENV-"))
	(rip-value-place (generate-virtual-place "CLOSURE-ENV-RIP-LAMBDA-"))
	(ret-place (generate-virtual-place "CLOSURE-PLACE-")))
    (emit-vop 'clcomp::make-closure-env (list env-place)
	      (list (make-immediate-constant :constant (length closed-over-vars-nodes)))
	      block lambda-ssa)
    (let ((i 0))
      (dolist (cov-node closed-over-vars-nodes)
	(let ((var-place (create-or-get-cached-var-place cov-node lambda-ssa t)))
	  (emit-vop 'clcomp::set-bcell-in-closure-env (list)
		    (list env-place
			  (make-immediate-constant :constant i)
			  var-place)
		    block lambda-ssa))
	(incf i)))
    (emit-ir (make-ssa-load :to rip-value-place :from fixup) block)
    (emit-vop 'clcomp::make-closure (list ret-place)
	      (list env-place rip-value-place)
	      block lambda-ssa) 
    ret-place))

#+nil
(defun emit-closure-boxing-sequence (closed-over-vars-nodes block fixup lambda-ssa)
  #.*fun-optimize-level*
  (let ((ret-place (generate-virtual-place "CLOSURE-PLACE-"))
	(closed-over-args (mapcar (lambda (n)
				    (create-or-get-cached-var-place n lambda-ssa t))
				  closed-over-vars-nodes)))
    (emit-ir (make-ir1-ssa-make-closure :return-value ret-place :args closed-over-args :fixup fixup) block)
    ret-place))

(defun emit-rip-relative-node-ssa (node lambda-ssa leaf place block)
  #.*fun-optimize-level*
  (let ((fixup (rip-relative-node-to-fixup node lambda-ssa)))
    (etypecase node
      (clcomp::load-time-value-node
       (add-sub-lambda lambda-ssa
		       (lambda-construct-ssa (clcomp::load-time-value-node-node node)) fixup))
      (clcomp::lambda-node
       (add-sub-lambda lambda-ssa
		       (lambda-construct-ssa node (lambda-ssa-env lambda-ssa)) fixup))
      ((or clcomp::compile-time-bootstrap-constant-node
	   clcomp::fun-rip-relative-node)))
    (lambda-add-fixup fixup lambda-ssa)
    (let* ((full-closure (and (clcomp::lambda-node-p node)
			      (clcomp::lambda-node-closed-over-vars node)))
	   (closure-place (when full-closure
			    (emit-closure-boxing-sequence
			     (clcomp::lambda-node-closed-over-vars node) block fixup lambda-ssa))))
      (if place
	  ;; FIXME, PLACE can be BINDING CELL
	  ;; (emit-simple-move (or closure-place fixup) place block lambda-ssa)
	  (move-from-simple-to-place (or closure-place fixup) place block lambda-ssa)
	  (if leaf
	      (emit-ir (make-ir1-ssa-mv-return :return-value (or closure-place fixup)) block)
	      ;; FIXME, we can omit SSA-VALUE node here ???
	      (emit-ir (make-ssa-value :value (or closure-place fixup)) block))))
    block))

(defun emit-m-v-b-node-ssa (node lambda-ssa leaf place block)
  #.*fun-optimize-level*
  (let* ((decl (clcomp::m-v-b-node-declaration node))
	 (mvb-place (make-mvb-place
		     :var-places (mapcar (lambda (b)
					   (let* ((lexical-node (clcomp::m-v-b-binding-node-bin-node b))
						  (var (create-binding-var-place lexical-node lambda-ssa
										 (clcomp::m-v-b-binding-node-closed-over b)))
						  (var-name (clcomp::lexical-var-node-name lexical-node))
						  (var-type (clcomp::declaration-type-for-var decl var-name)))
					     (setf (var-place-dtype var) var-type)
					     var))
					 (clcomp::m-v-b-node-bindings node)))))
    (let ((block (emit-ssa (clcomp::m-v-b-node-form node) lambda-ssa nil mvb-place block)))
      (emit-ssa (clcomp::m-v-b-node-body node) lambda-ssa leaf place block)))) ; which BLOCK we need here 


(defun emit-values-node-ssa (node lambda-ssa leaf place block)
  #.*fun-optimize-level*
  ;; can this happen ?
  (assert (not (and leaf place)))
  (if leaf
      (let* ((result (emit-evaluate-forms-to-stack lambda-ssa block (clcomp::values-node-forms node)))
	     (values-places (car result))
	     (new-block (cdr result)))
	(setf block new-block)
	(emit-ir (make-ir1-ssa-mv-return :return-value (make-mvb-place :var-places values-places))
		 block))
      ;; not a leaf form
      (progn
	(let ((ret-index 0))
	  (dolist (form (clcomp::values-node-forms node))
	    (if place
		(typecase place
		  (mvb-place
		   (setf block
			 (let ((var-place (nth ret-index (mvb-place-var-places place))))
			   (if var-place
			       (let ((tmp-place (if (binding-place-p var-place)
						    (generate-virtual-place "TEMP-VALUES-BINDING-PLACE-")
						    var-place)))
				 (maybe-emit-direct-load form lambda-ssa nil tmp-place block)
				 (unless (eq tmp-place var-place)
				   (move-from-to-place tmp-place var-place block lambda-ssa))
				 block)
			       (emit-ssa form lambda-ssa nil nil block)))))
		  ;; evaluate every form of course but just load first one
		  (otherwise (setf block (if (zerop ret-index)
					     (maybe-emit-direct-load form lambda-ssa nil place block)
					     (emit-ssa form lambda-ssa nil nil block)))))
		(emit-ssa form lambda-ssa nil nil block))
	    (incf ret-index)))
	;; if there are more M-V-B variables than VALUES we need to set extra ones to NIL
	(when (and (mvb-place-p place)
		   (< (length (clcomp::values-node-forms node))
		      (length (mvb-place-var-places place))))
	  (dolist (p (nthcdr (length (clcomp::values-node-forms node)) (mvb-place-var-places place)))
	    (emit-simple-move (make-immediate-constant :constant clcomp::*nil*) p block lambda-ssa)))))
  block)

(defun emit-block-node-ssa (node lambda-ssa leaf place block)
  (declare (optimize debug))
  (let* ((exit-block (make-new-ssa-block lambda-ssa))
	 (block-name (clcomp::block-node-name node))
	 (block-form (clcomp::block-node-form node))
	 (block-name-gen (generate-label-for-string (symbol-name block-name))))
    (ssa-add-delayed-block lambda-ssa exit-block)
    (push-lexenv lambda-ssa :block-ret t)
    (ssa-add-exit-block-for-block/return-label lambda-ssa exit-block block-name block-name-gen place leaf)
    (let ((current-block (emit-ssa block-form lambda-ssa leaf place block)))
      (when (and current-block
		 (not leaf))
	;; we need JMP here, can't just connect
	;; FIXME, we should add exit-block here so it's just a successor to CURRENT-BLOCK
	;; NOTE, this was bug with EMIT-IF when exit-block (next-block) is not after current-block(true-block) in order
	;; (ssa-maybe-connect-blocks current-block exit-block)
	(insert-block-unconditional-jump current-block exit-block)
	(ssa-add-block lambda-ssa exit-block))
      (pop-lexenv lambda-ssa :block-ret t)
      exit-block)))

(defun emit-return-from-node-ssa (node lambda-ssa leaf place block)
  (declare (optimize debug) (ignore leaf place))
  (let* ((return-from-label (clcomp::return-from-node-name node))
	 (scope (ssa-get-lexenv-for-block-label lambda-ssa return-from-label))
	 (exit-block (ssa-find-delayed-block-by-index lambda-ssa (getf scope :block-index)))
	 (label-gen (getf scope :block-gen-label))
	 (block-place (getf scope :place))
	 (block-leaf (getf scope :is-leaf)))
    (declare (ignore label-gen))
    (let ((form-block (emit-ssa (clcomp::return-from-node-form node)
				lambda-ssa block-leaf block-place
				block)))
      (unless block-leaf
	;; maybe this is SUCCESSOR but we will fix this later
	(insert-block-unconditional-jump form-block exit-block))
      (make-new-ssa-block lambda-ssa))))

(defun emit-ssa (node lambda-ssa leaf place block)
  #.*fun-optimize-level*
  (etypecase node
    (clcomp::if-node (emit-if-node-ssa node lambda-ssa leaf place block))
    (clcomp::call-node (emit-call-node-ssa node lambda-ssa leaf place block))
    (clcomp::let-node (emit-let-node-ssa node lambda-ssa leaf place block))
    (clcomp::progn-node (emit-progn-node-ssa node lambda-ssa leaf place block))
    (clcomp::lexical-var-node (emit-lexical-var-node-ssa node lambda-ssa leaf place block))
    (clcomp::immediate-constant-node (emit-immediate-node-ssa node lambda-ssa leaf place block))
    (clcomp::tagbody-node (emit-tagbody-node-ssa node lambda-ssa leaf place block))
    (clcomp::go-node (emit-go-node-ssa node lambda-ssa leaf place block))
    (clcomp::setq-node (emit-setq-node-ssa node lambda-ssa leaf place block))
    (clcomp::rip-relative-node (emit-rip-relative-node-ssa node lambda-ssa leaf place block))
    (clcomp::m-v-b-node (emit-m-v-b-node-ssa node lambda-ssa leaf place block))
    (clcomp::values-node (emit-values-node-ssa node lambda-ssa leaf place block))
    (clcomp::block-node (emit-block-node-ssa node lambda-ssa leaf place block))
    (clcomp::return-from-node (emit-return-from-node-ssa node lambda-ssa leaf place block))))

(defun fix-cond-jump-index (from-block to-block)
  (declare (optimize (debug 3)))
  (let ((last-instr (ssa-block-ir-last-instr from-block)))
    (unless (ssa-if-p last-instr)
      (error "Last instruction is not SSA-IF"))
    (setf (ssa-if-true-block last-instr) (ssa-block-index to-block))
    (let ((label (ssa-block-label to-block)))
      (unless label
	(debug-print  "FIX-COND-JUMP-INDEX: Creating new label for block " (ssa-block-index to-block))
	(setf label (generate-label-for-string "IF-FBLOCK") )
	(label-ssa-block to-block label))
      (setf (ssa-if-true-block-label last-instr) label))))

(defun maybe-insert-or-fix-jump-instr (from-block to-block &optional (slabel "IF-FBLOCK"))
  #.*fun-optimize-level*
  (let ((label (ssa-block-label to-block)))
    (unless label
      (debug-blocks-print "MAYBE-INSERT-OR-FIX-JUMP-INSTR: Creating new label for block " (ssa-block-index to-block))
      (setf label (generate-label-for-string slabel))
      (label-ssa-block to-block label))
    (let ((jump-instruction (is-last-instr-jump from-block)))
      (if jump-instruction
	  (progn
	    (debug-blocks-print
	     "MAYBE-INSERT-OR-FIX-JUMP-INSTR: Fixing JUMP instruction in block " (ssa-block-index from-block))
	    (if (ssa-go-p jump-instruction)
		(setf (ssa-go-label jump-instruction) label)
		(setf (ssa-if-false-block-label jump-instruction) label)))
	  (progn
	    (debug-blocks-print
	     "MAYBE-INSERT-OR-FIX-JUMP-INSTR: Fixing block jump, emiting SSA-GO for block "
	     (ssa-block-index from-block))
	    (emit-ir (make-ssa-go :label label) from-block))))))

(defun lambda-ssa-fix-instruction-indexes (lambda-ssa &optional (what #'ssa-block-ir))
  #.*fun-optimize-level*
  (when (eq what #'ssa-block-ir)
    (error-if-touch-ir))
  (let ((ir-index 0))
    (dolist (b (lambda-ssa-blocks lambda-ssa))
      (dolist (ir (funcall what b))
	(setf (ssa-form-index ir) ir-index)
	(incf ir-index *instr-offset*))))
  lambda-ssa)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; value numbering
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defstruct phi operands operands-blocks incomplete variable place block-index folded)

(defun phi-add-operand (phi operand lambda-ssa block-index)
  (when (phi-place-p operand)
    (add-phi-connections phi operand lambda-ssa))
  (etypecase operand
    ((or virtual-place phi-place)
     (push operand (phi-operands phi))
     (push block-index (phi-operands-blocks phi)))))

(defun get-block-def (block symbol)
  (cdr (assoc symbol (ssa-block-defined block))))

(defun set-block-def (block var value)
  (let ((cons (assoc var (ssa-block-defined block))))
    (if cons
	(setf (cdr cons) value)
	(setf (ssa-block-defined block)
	      (acons var value (ssa-block-defined block))))
    value))

(defun replace-phi-operand (phi old new)
  (let (newops)
    (dolist (op (phi-operands phi))
      (if (equalp op old)
	  (push new newops)
	  (push op newops)))
    (setf (phi-operands phi)
	  (reverse newops))))

(defun ssa-write-variable (place block env)
  (declare (ignore env)
	   (optimize debug))
  (let ((vplace (generate-virtual-place "V-" (named-place-name place))))
    (setf (virtual-place-allocation vplace) (named-place-allocation place))
    (setf (virtual-place-dtype vplace) (named-place-dtype place))
    (set-block-def block (named-place-name place) vplace)))

;;; we need to use reduced value here
(defun try-remove-trivial-phi (phi block lambda-ssa)
  #.*fun-optimize-level*
  (declare (ignore block))
  ;; (when (get-phi-place-reduced-value (phi-place phi))
  ;;   (return-from try-remove-trivial-phi phi))
  (let ((same nil)
	(phi-place (phi-place phi)))
    (dolist (operand (phi-operands phi))
      (let ((operand (get-maybe-reduced-place operand)))
	(cond ((or (eql operand same)
		   (eql operand (phi-place phi))))
	      ((not (null same))
	       (return-from try-remove-trivial-phi phi))
	      (t (setf same operand)))))
    (assert same) ; by paper this can be nil (phi without operands), but not in our case
    ;; FIXME, when adding replacement, if replacement is new PHI then we need to fix PHI operand usages
    (add-phi-value-replacement phi same lambda-ssa)
    (let ((phi-usages (get-phi-connections phi-place lambda-ssa)))
      (when phi-usages
	(dolist (uphi phi-usages)
	  ;; to prevent endless recursion skip PHI's that are already reduced to value
	  (unless (get-phi-place-reduced-value (phi-place uphi))
	    (replace-phi-operand uphi phi-place same)
	    (try-remove-trivial-phi uphi
				    (ssa-find-block-by-index lambda-ssa (phi-block-index uphi))
				    lambda-ssa)))))
    same))

(defun phi-add-operands (place phi predecessors block lambda-ssa)
  #.*fun-optimize-level*
  (dolist (pblock predecessors)
    (let* ((pred-block (ssa-find-block-by-index lambda-ssa pblock))
	   (operand (ssa-read-variable place pred-block lambda-ssa)))
      (phi-add-operand phi operand lambda-ssa pblock)
      (push (cons phi operand) (ssa-block-live-phi-operands pred-block))))
  (try-remove-trivial-phi phi block lambda-ssa))

(defun seal-block (ssa-block lambda-ssa)
  (declare (optimize (debug 3) (safety 3) (speed 0)))
  (let ((phis (ssa-block-phis ssa-block)))
    (dolist (phi phis)
      (when (phi-incomplete phi)
	(setf (phi-incomplete phi) nil)
	(phi-add-operands (phi-variable phi) phi (ssa-block-predecessors ssa-block) ssa-block lambda-ssa)))
    (setf (ssa-block-sealed ssa-block) t)))

(defun read-variable-recursive (place block lambda-ssa)
  (declare (optimize (debug 3) (safety 3) (speed 0)))
  (let ((predecessors (ssa-block-predecessors block)))
    (if (not (ssa-block-sealed block))
	(let* ((phi-place (generate-phi-place lambda-ssa))
	       (phi (make-phi :incomplete t :variable place
			      :place phi-place :block-index (ssa-block-index block))))
 	  (ssa-block-add-phi block phi lambda-ssa)
	  (set-block-def block (named-place-name place) phi-place))
	(when predecessors
	  (if (= (length predecessors) 1)
	      (set-block-def block (named-place-name place)
			     (ssa-read-variable place (ssa-find-block-by-index lambda-ssa (first predecessors)) lambda-ssa))
	      (let* ((phi-place (generate-phi-place lambda-ssa))
		     (phi (make-phi :variable place :place phi-place
				    :block-index (ssa-block-index block))))
		(ssa-block-add-phi block phi lambda-ssa)
		(set-block-def block (named-place-name place) phi-place)
		(phi-add-operands place phi predecessors block lambda-ssa)
		phi-place))))))

(defun ssa-form-rw-reads-writes (ir)
  (typecase ir
    (ssa-form-rw
     (etypecase ir
       (ssa-load
	(list (list (ssa-load-from ir))
	      (list (ssa-load-to ir))))
       (ssa-value
	(list (list (ssa-value-value ir)) nil))
       (ssa-if
	(list (list (ssa-if-test ir)) nil))
       (ssa-mvb-bind
	(list nil  (ssa-mvb-bind-places ir)))
       (ssa-vop
	(list (ssa-vop-args ir)
	      (ssa-vop-return-values ir)))
       (ir1-ssa-receive-arguments
	(list nil (ir1-ssa-receive-arguments-binding ir)))
       (ir1-ssa-fun-call
	(list (ir1-ssa-fun-call-args ir)
	      (typecase (ir1-ssa-fun-call-return-values ir)
		(mvb-place (mvb-place-var-places (ir1-ssa-fun-call-return-values ir)))
		(t (when (ir1-ssa-fun-call-return-values ir)
		     (list (ir1-ssa-fun-call-return-values ir)))))))
       (ir1-ssa-mv-return
	(list (typecase (ir1-ssa-mv-return-return-value ir)
		(mvb-place (mvb-place-var-places (ir1-ssa-mv-return-return-value ir)))
		(t (when (ir1-ssa-mv-return-return-value ir)
		     (list (ir1-ssa-mv-return-return-value ir)))))
	      nil))))
    (t nil)))

(defun ssa-form-rw-replace-reads (ir old-virt new-virt)
  (flet ((replace-in-list (l old new)
	   (let ((pos (position old l)))
	     (when pos
	       (setf (nth pos l) new)))))
    (etypecase ir
      (ssa-load
       (when (eq old-virt (ssa-load-from ir))
	 (setf (ssa-load-from ir) new-virt)))
      (ssa-value
       (when (eq old-virt (ssa-value-value ir))
	 (setf (ssa-value-value ir) new-virt)))
      (ssa-if
       (when (eq old-virt (ssa-if-test ir))
	 (setf (ssa-if-test ir) new-virt)))
      (ssa-mvb-bind
       t)
      (ssa-vop
       (let ((pos (position old-virt (ssa-vop-args ir))))
	 (when pos
	   (setf (nth pos (ssa-vop-args ir)) new-virt))))
      (ir1-ssa-receive-arguments
       (break))
      (ir1-ssa-fun-call
       (replace-in-list (ir1-ssa-fun-call-args ir) old-virt new-virt))
      (ir1-ssa-mv-return
       (typecase (ir1-ssa-mv-return-return-value ir)
	 (mvb-place
	  (replace-in-list (mvb-place-var-places (ir1-ssa-mv-return-return-value ir)) old-virt new-virt))
	 (t
	  (when (eq old-virt (ir1-ssa-mv-return-return-value ir))
	    (setf (ir1-ssa-mv-return-return-value ir) new-virt)))))
      (phi
       (replace-in-list (phi-operands ir) old-virt new-virt)))))

(defun ssa-read-variable (place block lambda-ssa)
  #.*fun-optimize-level*
  (or (get-block-def block (named-place-name place)) 
      (read-variable-recursive place block lambda-ssa)))

(defun transform-write (place block lambda-ssa)
  #.*fun-optimize-level*
  (typecase place
    (named-place
     (ssa-write-variable place block lambda-ssa))
    (t place)))

(defun transform-read (place block lambda-ssa)
  #.*fun-optimize-level*
  (typecase  place
    (fixup place)
    (named-place (ssa-read-variable place block lambda-ssa))
    (t place)))

(defun ssa-transform-block-ir (b lambda-ssa)
  #.*fun-optimize-level*
  ;; need to reset IR-LAST-CONS  because EMIT-SSA-IR uses it
  (setf (ssa-block-ir-last-cons b) nil)
  (dolist (ir (ssa-block-ir b))
    (let ((irssa
	    (typecase ir
	      (ssa-form-rw
	       (etypecase ir
		 ;; NOTE NOTE
		 ;; with every IR we first need to transform read place
		 (ssa-load (let ((read (transform-read (ssa-load-from ir) b lambda-ssa) ))
			     (make-ssa-load :index (ssa-load-index ir)
					    :to (transform-write (ssa-load-to ir) b lambda-ssa)
					    :from read)))
		 (ssa-value (make-ssa-value :index (ssa-value-index ir)
					    :value (transform-read (ssa-value-value ir) b lambda-ssa)))
		 (ssa-if (make-ssa-if :index (ssa-if-index ir)
				      :test (transform-read (ssa-if-test ir) b lambda-ssa)
				      :true-block (ssa-if-true-block ir)
				      :true-block-label (ssa-if-true-block-label ir)
				      :false-block-label (ssa-if-false-block-label ir)))
		 (ssa-mvb-bind (make-ssa-mvb-bind
				:index (ssa-mvb-bind-index ir)
				:places (mapcar (lambda (p)
						  (transform-write p b lambda-ssa))
						(ssa-mvb-bind-places ir))))
		 (ssa-vop (let ((args (mapcar (lambda (p)
						(transform-read p b lambda-ssa))
					      (ssa-vop-args ir))))
			    (make-ssa-vop
			     :index (ssa-vop-index ir)
			     :name (ssa-vop-name ir)
			     :args args
			     :return-values (mapcar (lambda (p)
						      (transform-write p b lambda-ssa))
						    (ssa-vop-return-values ir)))))

		 (ir1-ssa-receive-arguments
		  (make-ir1-ssa-receive-arguments :index (ssa-form-index ir)
						  :min-args (ir1-ssa-receive-arguments-min-args ir)
						  :arg-count (ir1-ssa-receive-arguments-arg-count ir)
						  :restify (ir1-ssa-receive-arguments-restify ir)
						  :binding (mapcar (lambda (p)
								     (transform-write p b lambda-ssa))
								   (ir1-ssa-receive-arguments-binding ir))))
		 (ir1-ssa-fun-call
		  (let ((args (mapcar (lambda (p)
					(transform-read p b lambda-ssa))
				      (ir1-ssa-fun-call-args ir))))
		    (make-ir1-ssa-fun-call :index (ssa-form-index ir)
					   :fun (ir1-ssa-fun-call-fun ir)
					   :args args
					   :tail (ir1-ssa-fun-call-tail ir)
					   :return-values (typecase (ir1-ssa-fun-call-return-values ir)
							    (mvb-place
							     (make-mvb-place
							      :var-places (mapcar (lambda (p)
										    (transform-write p b lambda-ssa))
										  (mvb-place-var-places
										   (ir1-ssa-fun-call-return-values ir)))))
							    (t (transform-write
								(ir1-ssa-fun-call-return-values ir) b lambda-ssa))))))
		 (ir1-ssa-mv-return
		  (make-ir1-ssa-mv-return :index (ssa-form-index ir)
					  :return-value
					  (typecase (ir1-ssa-mv-return-return-value ir)
					    (mvb-place
					     (make-mvb-place
					      :var-places (mapcar (lambda (p)
								    (transform-read p b lambda-ssa))
								  (mvb-place-var-places (ir1-ssa-mv-return-return-value ir)))))
					    (t (transform-read (ir1-ssa-mv-return-return-value ir) b lambda-ssa)))))))
	      (t ir))))
      (emit-ssa-ir irssa b))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; remove not needed PHI in a case of irreducible loop

(defun transpose-graph (successors-map)
  (let ((transposed-successors-map (make-hash-table)))
    (dolist (index (clcomp::hash-keys successors-map))
      (dolist (succ-index (gethash index successors-map))
	(push index (gethash succ-index transposed-successors-map))))
    transposed-successors-map))


(defun compute-scc (successors nodes)
  #.*fun-optimize-level*
  (labels ((fill-order (node visited stack)
	     (setf (gethash node visited) t)
	     (dolist (snode (gethash node successors))
	       (unless (gethash snode visited)
		 (fill-order snode visited stack)))
	     (vector-push-extend node stack))
	   (dfs-util (node visited adj result)
	     (setf (gethash  node visited) t)
	     (push node (car result))
	     (dolist (n (gethash node adj))
	       (unless (gethash n visited)
		 (dfs-util n visited adj result)))
	     result))
    (let* ((visited (make-hash-table))
	   (stack (make-array (length nodes) :adjustable t :fill-pointer 0))
	   (transposed (transpose-graph successors))
	   (res nil))
      (dolist (node nodes)
	(unless (gethash node visited)
	  (fill-order node visited stack)))
      (clrhash visited)
      (tagbody
       start
	 (if (= 0 (length stack))
	     (go end)
	     (progn
	       (let ((node (vector-pop stack)))
		 (unless (gethash node visited)
		   (push (car (dfs-util node visited transposed
					(cons nil nil)))
			 res))
		 (go start))))
       end)
      res)))

#+nil(defun lambda-ssa-find-and-replace-phis (lambda-ssa phi-places value)
  (dolist (sblock (lambda-ssa-blocks lambda-ssa))
    (dolist (phi-place phi-places)
      (when (ssa-block-maybe-replace-phi sblock phi-place value)
	(setf phi-places (remove phi-place phi-places))))
    (when (null phi-places)
      (return-from lambda-ssa-find-and-replace-phis)))
  (unless (null phi-places)
    (error "Can't find all PHI's to replace")))

(defun replace-scc-by-value (phc scc-phis value lambda-ssa)
  #.*fun-optimize-level*
  (let ((phi-places nil))
    (dolist (phi-node scc-phis)
      (let ((phi-place (phc-get-place phc phi-node)))
	(push phi-place phi-places)
	(add-phi-value-replacement (phc-get-phi phc phi-place) value lambda-ssa)))
    ;; FIXME, ??
    ;; (lambda-ssa-find-and-replace-phis lambda-ssa phi-places value)
    ))

(defun process-scc (scc phc lambda-ssa)
  (declare (optimize (debug 3) (speed 0)))
  (when (> (length scc) 1)
    (let ((inner nil)
	  (outer-ops nil))
      (dolist (phi-node scc)
	(let ((is-inner t))
	  (let ((phi (phc-get-phi-by-node phc phi-node)))
	    (dolist (operand (phi-operands phi))
	      (let ((operand (get-maybe-reduced-place operand)))
	       (when (not (find operand (mapcar (lambda (node)
						  (phc-get-place phc node))
						scc)))
		 (pushnew operand outer-ops)
		 (setf is-inner nil))))
	    (when is-inner
	      (pushnew phi inner)))))
      (cond ((= 1 (length outer-ops))
	     (replace-scc-by-value phc scc (first outer-ops) lambda-ssa))
	    ((> (length outer-ops) 1)
	     (remove-redundant-phis inner phc lambda-ssa))))))

(defun remove-redundant-phis (nodes phc lambda-ssa)
  (declare (optimize debug))
  (let* ((sccs (compute-scc (phis-connections-successors phc) nodes)))
    (setf sccs
	  (sort sccs (lambda (x y)
		       (> (phis-connections-scc-conections x y phc)
			  (phis-connections-scc-conections y x phc)))))
    (dolist (scc sccs)
      (process-scc scc phc lambda-ssa))
    ;; now try again to remove trivial PHI's
    (dolist (b (lambda-ssa-blocks lambda-ssa))
      (dolist (phi (ssa-block-phis b))
	(when (and (phi-p phi)
		   (not (get-phi-place-reduced-value  (phi-place  phi))))
	  (try-remove-trivial-phi phi b lambda-ssa))))))

(defun collect-maybe-redundant-phis (lambda-ssa)
  (declare (optimize debug))
  (let (good-phis)
    (dolist (sblock (lambda-ssa-blocks lambda-ssa))
      (let ((phis (ssa-block-phis sblock)))
	(dolist (maybe-phi phis)
 	  (when  (phi-p maybe-phi)
	    ;; FIXME, check this
	    ;; but we can't simplify PHI's that don't have other PHI's as operabd
	    ;; (and (phi-p maybe-phi)
	    ;;      (some #'place-is-phi (phi-operands maybe-phi)))
	    (push maybe-phi good-phis)))))
    good-phis))

(defstruct phis-connections
  (successors (make-hash-table))
  (init 0)
  (identity (make-hash-table))
  (reverse-index (make-hash-table))
  (phis (make-hash-table))
  graphs
  sccs)

(defun phis-connections-scc-conections (to from phc)
  "Return number of predecessors in FROM to TO"
  (let ((count 0))
    (dolist (i to)
      (let ((predecessors (gethash i (phis-connections-successors phc))))
	(dolist (node from)
	  (when (find node predecessors :test #'eql)
	    (incf count)))))
    count))

(defun phc-add-phi (phc place phi)
  (setf (gethash place (phis-connections-phis phc)) phi))

(defun phc-get-place (phc node)
  (gethash node (phis-connections-reverse-index phc)))

(defun phc-get-phi (phc place)
  (gethash place (phis-connections-phis phc)))

(defun phc-get-phi-by-node (phc node)
  (phc-get-phi phc (phc-get-place phc node)))

(defun get-or-make-identity (phc identity)
  (let ((i (gethash identity (phis-connections-identity phc))))
    (or i
	(progn
	  (setf (gethash identity  (phis-connections-identity phc))
		(incf (phis-connections-init phc)))
	  (setf (gethash (phis-connections-init phc) (phis-connections-reverse-index phc)) identity)
	  (phis-connections-init phc)))))

(defun identity-phi (index phc)
  (let ((value (gethash index (phis-connections-reverse-index phc))))
    (and value
	 (phi-place-p value)
	 value)))

(defun make-places-connections (phis)
  "Make successors map for every PHI operand"
  (declare (optimize debug))
  (let ((phc (make-phis-connections)))
    (dolist (phi phis)
      (phc-add-phi phc (phi-place phi) phi)
      (let ((phi-index (get-or-make-identity phc (phi-place phi))))
	(dolist (operand (phi-operands phi))
	  (let ((operand (get-maybe-reduced-place operand)))
	    (when (place-is-phi operand)
	      (let ((op-index (get-or-make-identity phc operand)))
		(push phi-index (gethash op-index (phis-connections-successors phc)))))))))
    (setf (phis-connections-graphs phc)
	  (make-graphs-from-successors (phis-connections-successors phc)))
    phc))


(defun make-graphs-from-successors (successors)
  "Create list of graphs from list of phis"
  (labels ((all-nodes (successors)
	     (remove-duplicates (append (clcomp::hash-keys successors)
					(mapcan #'nconc (copy-tree (clcomp::hash-values successors))))))
	   (dfs (node links visited current)
	     (setf (gethash node visited) t)
	     (setf (gethash node current) t)
	     (dolist (ln (gethash node links))
	       (unless (gethash ln visited)
		 (dfs ln links visited current))))
	   (get-linked-nodes (successors)
	     (let ((predecessors (transpose-graph  successors))
		   (linked (make-hash-table)))
	       (dolist (k (clcomp::hash-keys successors))
		 (let ((sucs (gethash k successors))
		       (preds (gethash k predecessors)))
		   (setf (gethash k linked) (remove-duplicates (append sucs preds)))))
	       linked)))    
    (let ((nodes (all-nodes successors))
	  (links (get-linked-nodes successors))
	  (visited (make-hash-table))
	  (graphs nil))
      (dolist (node nodes)
	(unless (gethash node visited)
	  (let ((current (make-hash-table)))
	    (dfs node links visited current)
	    (push (clcomp::hash-keys current) graphs))))
      graphs)))

(defun optimize-redundant-phis (lambda-ssa)
  #.*fun-optimize-level*
  (let* ((phis (collect-maybe-redundant-phis lambda-ssa))
	 (phc (make-places-connections phis))
	 ;; FIXME, this is not topological sort, see paper
	 (indexes (sort (clcomp::hash-values (phis-connections-identity phc)) #'< )))
    (remove-redundant-phis indexes phc lambda-ssa)))

;;; END
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



(defun every-predecessor-processed-p (predecessor-indexes lambda-ssa)
  (dolist (pblock predecessor-indexes)
    (let ((block (ssa-find-block-by-index lambda-ssa pblock)))
      (unless (ssa-block-processed block)
	(return-from every-predecessor-processed-p nil))))
  t)

(defun maybe-seal-block (ssa-block lambda-ssa)
  (declare (optimize (debug 3) (safety 3) (speed 0)))
  (unless (ssa-block-sealed ssa-block)
    (when (every-predecessor-processed-p (ssa-block-predecessors ssa-block) lambda-ssa)
      (seal-block ssa-block lambda-ssa))))

;;; FIXME, RECURSIVE, possible stack overflow in compiler when it's built
(defun ssa-block-do-construction (ssa-block lambda-ssa)
  (declare (optimize (debug 3) (safety 3) (speed 3)))
  (maybe-seal-block ssa-block lambda-ssa)
  (unless (ssa-block-processed ssa-block)
    (ssa-transform-block-ir ssa-block lambda-ssa)
    (setf (ssa-block-processed ssa-block) t)
    (dolist (sblock (ssa-block-successors ssa-block lambda-ssa))
      (ssa-block-do-construction sblock lambda-ssa))
    (maybe-seal-block ssa-block lambda-ssa)))

(defun construct-ssa (lambda-ssa)
  (ssa-block-do-construction (first (lambda-ssa-blocks lambda-ssa))
			     lambda-ssa))

(defun ssa-reset-original-ir (lambda-ssa)
  (dolist (block (lambda-ssa-blocks lambda-ssa))
    (unless (ssa-block-sealed block)
      (error "Block not seaeled !!"))    
    (setf (ssa-block-ir block) nil))
  lambda-ssa)

(defun set-block-virtuals (lambda-ssa)
  (dolist (block (lambda-ssa-blocks lambda-ssa))
    (setf (ssa-block-virtuals block)
	  (collect-block-virtuals block lambda-ssa))))

(defun fill-blocks-ordering (lambda-ssa)
  (clrhash  (lambda-ssa-block-order-index lambda-ssa))
  (let ((start 0))
    (dolist (block (lambda-ssa-blocks lambda-ssa))
      (setf (ssa-block-order block) start)
      (setf (gethash start (lambda-ssa-block-order-index lambda-ssa))  block)
      (incf start))))

(defun traverse-and-mark-accessible-blocks (block lambda-ssa visited)
  (unless (gethash (ssa-block-index block) visited)
    (setf (gethash (ssa-block-index block) visited) t)
    (dolist (sblock (ssa-block-successors block lambda-ssa))
      (traverse-and-mark-accessible-blocks sblock lambda-ssa visited))))

(defun maybe-remove-redundant-blocks (sblocks lambda-ssa)
  #.*fun-optimize-level*
  (dolist (sblock-cons sblocks)
    (let* ((sblock (car sblock-cons))
	   (sbtype (cdr sblock-cons))
	   ;; here we now that it's only one successor
	   (suc (first (ssa-block-successors-types-and-indexes sblock)))
	   (succ-index (cdr suc))
	   (predecessors-types (ssa-block-predecessors-types-and-indexes sblock lambda-ssa)))
      (unless
	  ;; We search through predecessors, if we found that one of predecessors have our *redundant* block
	  ;; in succ but uncond-jump is filled then we can't remove block
	  ;; This can't happen though
	  ;; So, when predecessor have our block as :succ then we change it to :uncond-jump
	  ;; if :cond-jump or :uncond-jump we just fix index
	  (dolist (pcons predecessors-types)
	    (when (and (eq (car pcons) 'succ)
		       (ssa-block-uncond-jump (ssa-find-block-by-index lambda-ssa (cdr pcons))))
	      (debug-blocks-print
	       (format t "Skipping to remove block ~A, SUCC + UNCOND-JUMP case from ~A" (ssa-block-index sblock)
		       (car pcons)))
	      (error "This should not happen")
	      ;; (return t)
	      )
	    (when (= (cdr pcons) (ssa-block-index sblock))
	      ;; WHAT ?
	      (debug-blocks-print (format t "Skipping to remove block ~A, jump to self" (ssa-block-index sblock)))
	      (return t)))
	;; we are clear to remove our block
	(debug-blocks-print "Removing REDUNDANT BLOCK " (ssa-block-index sblock))
	;; replace predecessors jumps with empty block successor
	(dolist (pcons predecessors-types)
	  (let* ((pblock (cdr pcons))
		 (pblock-block (ssa-find-block-by-index lambda-ssa pblock))
		 (type (car pcons))
		 (succ-block (ssa-find-block-by-index lambda-ssa succ-index)))
	    (ecase type
	      (succ
	       (setf (ssa-block-uncond-jump pblock-block) succ-index)
	       (setf (ssa-block-succ pblock-block) nil)
	       (maybe-insert-or-fix-jump-instr pblock-block succ-block))
	      (cond-jump
	       (setf (ssa-block-cond-jump pblock-block) succ-index)
	       (fix-cond-jump-index pblock-block succ-block ))
	      (uncond-jump
	       (setf (ssa-block-uncond-jump pblock-block) succ-index)
	       (maybe-insert-or-fix-jump-instr pblock-block succ-block)))
	    (when (eq sbtype 'ssa-go))))
	;; remove block from list
	(setf (lambda-ssa-blocks lambda-ssa)
	      (delete (ssa-block-index sblock) (lambda-ssa-blocks lambda-ssa) :test (lambda (index b)
										      (= index (ssa-block-index b)))))
	(destroy-ssa-block  sblock lambda-ssa)
	;; fix predecessors on block which we connected to
	(let ((del-block-index (ssa-block-index sblock))
	      (succ-block (ssa-find-block-by-index lambda-ssa succ-index))
	      (new-predecessors (mapcar #'cdr predecessors-types)))
	  (setf (ssa-block-predecessors succ-block)
		(append new-predecessors
			(delete del-block-index (ssa-block-predecessors succ-block)))))))))

(defun is-block-maybe-redundant (sblock)
  "Decide if block can be deleted.
   Block maybe can be deleted if there is LABEL instruction before SSA-VALUE or SSA-GO inst.
   Also block need to have only 1 successor"
  (when (= 1 (length (ssa-block-successors-indexes sblock)))
    (let ((last nil))
      (dolist (instr (ssa-block-ir sblock))
	(typecase instr
	  (ssa-label (if last
			 (error "Label after instruction")
			 (setf last 'ssa-label)))
	  (ssa-go (if (eq last 'ssa-go)
		      (error "Two SSA-GO instructions")
		      (setf last 'ssa-go)))
	  (ssa-value (if (eq last 'ssa-go)
			 (error "SSA-VALUE after SSA-GO instruction")
			 (setf last 'ssa-value)))
	  (t (return-from is-block-maybe-redundant nil))))
      (or last 'empty))))

(defun remove-redundant-blocks (lambda-ssa)
  "Sometimes we create a block with no IR, dettach predecessors and connect it to empty block successor.
 There is also case when block only contain one GO instruction, we can also delete this block and fix predecessors/successors connections"
  (let (maybe-redundant-blocks)
    (dolist (sblock (lambda-ssa-blocks lambda-ssa))
      (let ((redundant (is-block-maybe-redundant sblock)))
	(when redundant
	  (push (cons sblock redundant) maybe-redundant-blocks))))
    (when maybe-redundant-blocks
      (maybe-remove-redundant-blocks maybe-redundant-blocks lambda-ssa))))

(defun remove-not-accessible-blocks (lambda-ssa)
  (let* ((blocks (lambda-ssa-blocks lambda-ssa))
	 (entry-block (first blocks))
	 (visited (make-hash-table)))
    (traverse-and-mark-accessible-blocks entry-block lambda-ssa visited)
    (let ((new-blocks nil))
      (dolist (block blocks)
	(if (gethash (ssa-block-index block) visited)
	    (push block new-blocks)
	    (progn
	      (debug-blocks-print "REMOVE-NOT-ACCESSIBLE-BLOCKS: Removing block: " (ssa-block-index block))
	      (dolist (sblock (ssa-block-successors block lambda-ssa))
		(when sblock
		  (when (gethash (ssa-block-index sblock) visited)
		    (setf (ssa-block-predecessors sblock)
			  (remove (ssa-block-index block) (ssa-block-predecessors sblock))))))
	      (destroy-ssa-block block lambda-ssa))))
      (setf (lambda-ssa-blocks lambda-ssa) (reverse new-blocks)))
    ;; remove empty blocks that are stil in LAMBDA-SSA-BLOCKS-INDEX
    ;; FIXME, do we need this ?
    (dolist (block (clcomp::hash-values (lambda-ssa-blocks-index lambda-ssa )))
      (unless (gethash (ssa-block-index block) visited)
	(dolist (index (ssa-block-successors-indexes block))
	  (let ((sblock (ssa-find-block-by-index lambda-ssa index)))
	    (when sblock
	      (setf (ssa-block-predecessors sblock)
		    (remove (ssa-block-index block) (ssa-block-predecessors sblock))))))
	(debug-blocks-print "REMOVE-NOT-ACCESSIBLE-BLOCKS: What, Removing again block: " (ssa-block-index block))
	(destroy-ssa-block block lambda-ssa)))))

;;; FIXME, here we can insert SSA-GO even if block is successor
(defun ssa-block-fold-if (block test-value lambda-ssa)
  #.*fun-optimize-level*
  (let ((last-instr (ssa-block-last-instruction block)))
    (assert (ssa-if-p last-instr))
    (let ((succ (ssa-block-succ block)))
      (if test-value
	  (progn
	    (if (lambda-ssa-is-next-block lambda-ssa (ssa-block-index block)
					  (ssa-block-cond-jump block))
		(progn
		  (setf (car (ssa-block-ir-last-cons block))
			(make-ssa-nop :index (ssa-form-index last-instr)))
		  (setf (ssa-block-succ block) (ssa-block-cond-jump block))
		  (setf (ssa-block-cond-jump block) nil)
		  (setf (ssa-block-uncond-jump block) nil))
		(progn
		  (setf (car (ssa-block-ir-last-cons block))
			(make-ssa-go :label (ssa-if-true-block-label last-instr) :index (ssa-form-index last-instr)))
		  (setf (ssa-block-succ block) nil)
		  (setf (ssa-block-uncond-jump block) nil))))
	  (progn
	    (setf (ssa-block-cond-jump block) nil)
	    (if succ
		(progn
		  (assert (ssa-block-cond-jump block))
		  (assert (null (ssa-block-uncond-jump block)))
		  (setf (car (ssa-block-ir-last-cons block))
			(make-ssa-nop :index (ssa-form-index last-instr))))
		(progn
		  (assert (ssa-block-uncond-jump block))
		  (assert (ssa-block-cond-jump block))
		  (if (lambda-ssa-is-next-block lambda-ssa (ssa-block-index block)
						(ssa-block-uncond-jump block))
		      (progn
			(setf (car (ssa-block-ir-last-cons block))
			      (make-ssa-nop :index (ssa-form-index last-instr)))
			(setf (ssa-block-succ block) (ssa-block-uncond-jump block))
			(setf (ssa-block-cond-jump block) nil)
			(setf (ssa-block-uncond-jump block) nil))
		      (progn
			(setf (car (ssa-block-ir-last-cons block))
			      (make-ssa-go :label (ssa-if-false-block-label last-instr) :index (ssa-form-index last-instr)))
			(setf (ssa-block-succ block) nil)
			(setf (ssa-block-cond-jump block) nil))))))))))

(defun ssa-block-change-succ-to-uncond-jump (lambda-ssa block)
  (let* ((succ-index (ssa-block-succ block))
	 (succ-block (ssa-find-block-by-index lambda-ssa succ-index))
	 (last-instr (ssa-block-last-instruction block)))
    (assert (= (1+ (ssa-block-order block))
	       (ssa-block-order succ-block)))
    (unless (ssa-block-label succ-block)
      (let ((succ-block-label (generate-label-for-string "SUCC-BLOCK-LABEL-")))
	(label-ssa-block succ-block succ-block-label)))
    (if (typep last-instr 'ssa-if)
	(progn
	  (assert (null (ssa-if-false-block-label last-instr)))
	  (setf (ssa-if-false-block-label last-instr) (ssa-block-label succ-block)))
	(progn
	  (error "This should now happen !")
	  ;; (assert (not (typep last-instr 'ssa-go)))
	  ;; (emit-ir (make-ssa-go :label (ssa-block-label succ-block)) block)
	  ))))

(defun maybe-fix-uncond-jumps-to-succ (lambda-ssa)
  #.*fun-optimize-level*
  (flet ((change-uncond-jump-to-succ (ssa-block)
	   ;; if last instruction is GO remove it
	   ;; if last instruction is IF set FALSE-BLOCK-LABEL to NIL
	   (let* ((last-instruction (ssa-block-ir-last-instr ssa-block)))
	     (typecase last-instruction
	       (ssa-go (remove-last-ir-instruction ssa-block))
	       (ssa-if (setf (ssa-if-false-block-label last-instruction) nil))
	       (t (error "Unknown last instruction"))))))
    (let ((blocks (lambda-ssa-blocks lambda-ssa)))
      (do* ((bs blocks (cdr bs))
	    (b1 (first bs) (first bs))
	    (b2 (second bs) (second bs)))
	   ((null bs))
	(let ((b1-succ (ssa-block-succ b1))
	      ;; FIXME, if cond-jump BLOCK is just JUMP instruction then cond-jump BLOCK can be deleted
	      ;; and JUMP target just can replace this block JUMP
	      ;; (b1-cond-jump (ssa-block-cond-jump b1))
	      (b1-uncond-jump (ssa-block-uncond-jump b1)))
	  (cond ((and (null b1-succ)
		      b1-uncond-jump
		      b2
		      (= b1-uncond-jump (ssa-block-index b2)))
		 (setf (ssa-block-succ b1) b1-uncond-jump)
		 (setf (ssa-block-uncond-jump b1) nil)
		 (change-uncond-jump-to-succ b1)
		 (debug-blocks-print "Fixing UNCOND-JUMP to SUCC for " (ssa-block-index b1) (ssa-block-index b2)))
		((and b1-succ
		      b2
		      (/= b1-succ (ssa-block-index b2)))
		 (error (format nil "Wrong SUCC index for BLOCK ~A" (ssa-block-index b1))))))))))

;;; Insert new block in between two blocks that have COND JUMP as connection
;;; new block will be inserted right after FROM-BLOCK
;;; if FROM-BLOCK have SUCC it will be changed to UNCOND-JUMP
(defun lambda-ssa-insert-block-in-between-cond-jump (lambda-ssa from-block to-block)
  #.*fun-optimize-level*
  ;; We are onlu doing this for COND connections so this is only with IF instruction
  (assert (= (ssa-block-cond-jump from-block)
	     (ssa-block-index to-block)))
  (let ((new-block (make-new-ssa-block lambda-ssa))
	(if-instr (ssa-block-last-instruction from-block))
	(new-block-label (generate-label-for-string "PHI-COND-BLOCK-MOVES"))
	(cond-jump-index (ssa-block-cond-jump from-block)))
    (assert (= cond-jump-index (ssa-block-index to-block)))
    (assert (typep if-instr 'ssa-if))
    ;; initialize new block
    (setf (ssa-block-label new-block) new-block-label)
    (ssa-block-add-instruction-to-start new-block (list
						   (make-ssa-label :label new-block-label)))
    (setf (ssa-block-cond-jump new-block) cond-jump-index)
    (setf (ssa-block-predecessors new-block) (list (ssa-block-index from-block)))
    (ssa-block-add-instruction-to-end new-block (list
						 (make-ssa-go :label (ssa-if-true-block-label if-instr))))
    ;; fix SSA-IF label and COND-JUMP index for FROM-BLOCK
    (setf (ssa-if-true-block-label if-instr) new-block-label)
    (setf (ssa-block-cond-jump from-block) (ssa-block-index new-block))
    ;; fix predecessors from TO-BLOCK
    (setf (ssa-block-predecessors to-block)
	  (substitute (ssa-block-index new-block)
		      (ssa-block-index from-block)
		      (ssa-block-predecessors to-block)))

    ;; new block will be in between of this block and successor block (if exist)
    ;; so we maybe need to change SUCC to UNCOND-JUMP
    (when (ssa-block-succ from-block)
      (ssa-block-change-succ-to-uncond-jump lambda-ssa from-block))
    (lambda-ssa-add-block-after-block lambda-ssa (ssa-block-index from-block) new-block)
    new-block))

(defun lambda-ssa-insert-block-in-between-uncond-or-succ (lambda-ssa from-block)
  #.*fun-optimize-level*
  (assert (not (and (ssa-block-succ from-block)
		    (ssa-block-uncond-jump from-block))))
  (let ((new-block (make-new-ssa-block lambda-ssa)))
    (if (ssa-block-succ from-block)
	;; if it is still successor only we know that we didn't inserted block for COND-MOVES
	(let* ((succ-index (ssa-block-succ from-block))
	       (succ-block (ssa-find-block-by-index lambda-ssa succ-index)))
	  (assert succ-block)
	  ;; connect to new block
	  (ssa-connect-blocks from-block new-block)
	  ;; fix succ-block predecessors
	  (setf (ssa-block-predecessors succ-block)
		(substitute (ssa-block-index new-block)
			    (ssa-block-index from-block)
			    (ssa-block-predecessors succ-block))))
	(let* ((jump-index (ssa-block-uncond-jump from-block))
	       (jump-block (ssa-find-block-by-index lambda-ssa jump-index))
	       (new-block-label (generate-label-for-string "PHI-UNCOND-MOVE"))
	       (if-instr (ssa-block-last-instruction from-block)))
	  (assert (typep if-instr 'ssa-if))
	  ;; initialize  new block
	  (setf (ssa-block-label new-block) new-block-label)
	  (ssa-block-add-instruction-to-start new-block (list
							 (make-ssa-label :label new-block-label)))
	  (setf (ssa-block-uncond-jump new-block) jump-index)
	  (setf (ssa-block-predecessors new-block) (list (ssa-block-index from-block)))
	  (assert (ssa-block-label jump-block))
	  (ssa-block-add-instruction-to-end new-block (list (make-ssa-go :label (ssa-block-label jump-block))))
	  ;; fix FROM-BLOCK
	  (setf (ssa-if-false-block-label if-instr) new-block-label)
	  (setf (ssa-block-uncond-jump from-block) (ssa-block-index new-block))
	  ;; fix predecessor to jump block
	  (setf (ssa-block-predecessors jump-block)
		(substitute (ssa-block-index new-block)
			    (ssa-block-index from-block)
			    (ssa-block-predecessors jump-block)))))
    (lambda-ssa-add-block-after-block lambda-ssa (ssa-block-index from-block) new-block)
    new-block))

(defun check-predecessors (lambda-ssa)
  #.*fun-optimize-level*
  (let ((predecessors (make-hash-table)))
    (dolist (sblock (lambda-ssa-blocks lambda-ssa))
      (let ((block-successors (ssa-block-successors-indexes sblock)))
	(dolist (succ block-successors)
	  (push (ssa-block-index sblock) (gethash succ predecessors)))))
    (dolist (sblock (lambda-ssa-blocks lambda-ssa))
      (unless (equal (sort (ssa-block-predecessors sblock) #'<)
		     (sort (gethash (ssa-block-index sblock) predecessors) #'<))

	(error "We have error in predecessors field")))))


(defparameter *copy-prop-1* nil)
(defparameter *copy-prop-2* t)
(defparameter *sccp* t)
(defparameter *adce* t)

(declaim (ftype (function (t)) clcomp.ssa.opt::do-copy-prop-1))
(declaim (ftype (function (t)) clcomp.ssa.opt::do-sccp))
(declaim (ftype (function (t t)) clcomp.ssa.opt::do-adce))

;;; FIXME, insert (GO TAG) at the end of instruction list in blocks that have UNCOND-JUMP
;;; FIXME, in SSA-IF form our JUMP is econded as INDEX, replace INDEX with BLOCK LABEL
(defun lambda-construct-ssa (lambda-node &optional ssa-env)
  #.*fun-optimize-level*
  (let* ((*ssa-block-counter* 0)
	 (*ir-index-counter* 0)
	 (*ssa-symbol-counter* 0)
	 (*phi-place-symbol-counter* 0)
	 (*error-on-ir-touch* nil)
	 (*error-on-ssa-touch* t)
	 (lambda-ssa (make-lambda-ssa :env (or ssa-env
					       (make-ssa-env))
				      :id (clcomp::lambda-node-id lambda-node)))
	 (entry-block (make-new-ssa-block lambda-ssa)))
    (setf (lambda-ssa-declarations lambda-ssa)
	  (decl-from-declaration-node (clcomp::lambda-node-declarations lambda-node)))
    (ssa-add-block lambda-ssa entry-block)
    (emit-ir (make-lambda-entry) entry-block)
    (emit-lambda-arguments-ssa (clcomp::lambda-node-arguments lambda-node) (clcomp::lambda-node-declarations lambda-node)
			       lambda-ssa entry-block)
    (when (clcomp::lambda-node-closed-over-vars lambda-node)
      (let* ((env-name (gensym "CLOSURE-ENV-"))
	     (env-place (make-virtual-place :name env-name :variable env-name :allocation :register)))
	(emit-vop 'clcomp::get-closure-env-from-fun-ptr  (list env-place) (list) entry-block lambda-ssa)
	(setf (lambda-ssa-env-place lambda-ssa)
	      env-place)
	(setf (lambda-ssa-closed-over-vars lambda-ssa)
	      (clcomp::lambda-node-closed-over-vars lambda-node))))
    (emit-ssa (clcomp::lambda-node-body lambda-node) lambda-ssa t nil entry-block)
    (remove-not-accessible-blocks lambda-ssa)
    (fill-blocks-ordering lambda-ssa)
    (when *optimize-redundant-blocks*
      ;; FIXME
      ;; we've added LABEL instruction so now we don't remove blocks
      (remove-redundant-blocks lambda-ssa))
    (check-predecessors lambda-ssa)
    (lambda-ssa-fix-instruction-indexes lambda-ssa)
    (fill-blocks-ordering lambda-ssa)
    (maybe-fix-uncond-jumps-to-succ lambda-ssa)
    (setf *error-on-ssa-touch* nil)
    (construct-ssa lambda-ssa)
    (ssa-reset-original-ir lambda-ssa)
    (setf *error-on-ir-touch* t)
    ;; FIXME
    (when (and (> (decls-speed (lambda-ssa-declarations lambda-ssa))
		  (decls-debug (lambda-ssa-declarations lambda-ssa)))
	       (> (decls-speed (lambda-ssa-declarations lambda-ssa))
		  (decls-safety (lambda-ssa-declarations lambda-ssa))))
      (when *copy-prop-1*
	(clcomp.ssa.opt::do-copy-prop-1 lambda-ssa))
      (let ((ssa-graph
	      (when *sccp*
		(clcomp.ssa.opt::do-sccp lambda-ssa))))
	(when *adce*
	  (clcomp.ssa.opt::do-adce lambda-ssa ssa-graph))))
    (lower-ir1-lambda lambda-ssa)
    (set-block-virtuals lambda-ssa)
    (when *optimize-redundant-phis*
      (optimize-redundant-phis lambda-ssa))
    (fill-blocks-ordering lambda-ssa)
    (compute-block-order lambda-ssa)
    (lambda-ssa-fix-instruction-indexes lambda-ssa #'ssa-block-ssa)
    lambda-ssa))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; block order

;;; 
;;; FIXME 
;;; Sometimes we can mark direct predecessor block as LOOP-END block
;;; remove LOOP-END from BLOCK in which LOOP-HEADER BLOCK is direct successor

#+nil
(defun select-and-mark-loop-end (block lambda-ssa)
  (let* ((header-block-index (ssa-block-index block))
	 (orders (mapcar (lambda (i)
			   (cons i (ssa-block-order (ssa-find-block-by-index lambda-ssa i))))
			 (ssa-block-predecessors block)))
	 (loop-end-indexes (sort orders (lambda (a b)
					  (> (cdr a) (cdr b))))))
    (dolist (pair loop-end-indexes)
      (let ((index (car pair))
	    (order (cdr pair)))
	;; we are not marking forward branch as loop-end
	(when (>= order
		 (ssa-block-order block))
	  (setf (ssa-block-is-loop-end (ssa-find-block-by-index lambda-ssa index)) t)
	  (push (cons index header-block-index) (lambda-ssa-loop-end-blocks lambda-ssa))
	  (push (cons header-block-index index) (lambda-ssa-loop-header-blocks lambda-ssa)))))))

#+nil
(defun mark-loop-end-blocks (lambda-ssa)
  (dolist (block (lambda-ssa-blocks lambda-ssa))
    (when (ssa-block-is-header block)
      (select-and-mark-loop-end block lambda-ssa))))

(defun cbo-visit (block previous-block lambda-ssa visited active)
  #.*fun-optimize-level*
  (debug-print "CBO-VISIT " (ssa-block-index block))
  (let* ((index (ssa-block-index block))
	 (b-visited (gethash index visited))
	 (b-active (gethash index active))
	 (successors (ssa-block-successors block lambda-ssa)))
    (unless b-visited
      (setf (gethash index visited) t))
    (if (> b-active 0)
	(progn
	  (debug-print "SSA-BLOCK-IS-HEADER " (ssa-block-index block) "END BLOCK " (ssa-block-index previous-block))
	  (lambda-ssa-add-loop-end-block (ssa-block-index block) (ssa-block-index previous-block) lambda-ssa)
	  (unless (ssa-block-is-header block)
	    (setf (ssa-block-is-header block) (get-block-unique-header-number)))
	  (incf (ssa-block-branch-to-count block)))
	(progn
	  (incf (gethash index active))
	  (dolist (sblock successors)
	    (cbo-visit sblock block lambda-ssa visited active))
	  (decf (gethash index active))))))

(defun trace-end-block (end-block header-block lambda-ssa)
  (declare (ignore end-block header-block lambda-ssa)))

(defun follow-end-blocks (loop-end-blocks header-block lambda-ssa)
  (dolist (end-block loop-end-blocks)
    (trace-end-block end-block header-block lambda-ssa)))

(defun mark-loop-blocks (lambda-ssa)
  (dolist (header-end-blocks (lambda-ssa-loop-header-blocks lambda-ssa))
    (let ((header-block (first header-end-blocks))
	  (loop-end-blocks (rest header-end-blocks)))
      (follow-end-blocks loop-end-blocks header-block lambda-ssa))))

;;; FIXME, this still doesn't implement block order from:
;;; "Linear Scan Register Allocation for the Java HotSpotTM Client Compiler"
;;; based on block loop index weight 
(defun compute-block-order (lambda-ssa)
  #.*fun-optimize-level*
  (let ((visited (make-hash-table))
	(active (make-hash-table))
	(*block-header-counter* 0))
    (dolist (block (lambda-ssa-blocks lambda-ssa))
      (setf (gethash (ssa-block-index block) active) 0))
    (cbo-visit (first (lambda-ssa-blocks lambda-ssa)) nil lambda-ssa visited active)
    ;; check
    (dolist (block (lambda-ssa-blocks lambda-ssa))
      (unless (gethash (ssa-block-index block) visited)
	(error "Not all blocks are visited")))
    (mark-loop-blocks lambda-ssa)
    ;; (mark-loop-end-blocks lambda-ssa)
    lambda-ssa))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; interval building

(defparameter *interval-counter* 0)
(defstruct interval name (number (incf *interval-counter*)) ranges register stack child parent)
(defstruct range start end use-positions)
(defstruct use-pos index need-reg)
(defstruct (use-write-pos (:include use-pos)))
(defstruct (use-read-pos (:include use-pos)))

(defun interval-add-child (alloc i1 i2)
  (let ((i1-parent (interval-parent i1))
	(i1-ranges (interval-ranges i1))
	(i1-num (interval-number i1))
	(i2-num (interval-number i2)))
    (if i1-ranges
	(progn
	  (setf (interval-parent i2) i1-num)
	  (setf (interval-child i1) i2-num))
	(progn
	  (let ((parent-interval (alloc-get-handled-interval alloc i1-parent)))
	    (setf (interval-child parent-interval) i2-num)
	    (setf (interval-parent i2) i1-parent))))))

(defun intervals-same-storage-p (i1 i2 &optional (compare-name t))
  (and
   (or (not compare-name)
       (eq (interval-name i1) (interval-name i2)))
   (equalp (interval-register i1) (interval-register i2))
   (equalp (interval-stack i1) (interval-stack i2))))

;;; FIXME
(defun make-interval-storage (interval)
  (let ((register (interval-register interval))
	(stack (interval-stack interval)))
    (or register
	(make-stack-op (calculate-local-var-stack stack)))))

(defun interval-end (interval)
  (range-end (car (last (interval-ranges interval)))))

(defun interval-start (interval)
  (range-start (first (interval-ranges interval))))

(defun interval-contains-index (interval index)
  (dolist (range (interval-ranges interval))
    (when (and (>= index (range-start range))
	       (< index (range-end range)))
      (return-from interval-contains-index t))))

(defun interval-live-at-index-p (interval index)
  (dolist (range (interval-ranges interval))
    (when (and (>= index (range-start range))
	       (< index (range-end range)))
      (return-from interval-live-at-index-p t))))

(defun ssa-place (place)
  (etypecase place
    (fixed-place nil)
    (virtual-place place)
    (phi-place place)
    (phi (phi-place place))
    (list (remove nil (mapcar #'ssa-place place)))
    (immediate-constant nil)
    (compile-function-fixup nil)
    ;; FIXME, check this
    (var-place place)
    ;; FIXME, check this also, fixup doesn't have place ??
    (fixup nil)))

(defun ssa-form-write-place (ssa-form)
  (etypecase ssa-form
    (ssa-form-rw
     (etypecase ssa-form
       (ssa-load (ssa-load-to ssa-form))
       (ssa-value nil)
       (ssa-if nil)
       (ssa-mvb-bind (ssa-mvb-bind-places ssa-form))
       (ssa-vop (ssa-vop-return-values ssa-form))
       (ir1-ssa-receive-arguments (ir1-ssa-receive-arguments-binding ssa-form))
       (ir1-ssa-fun-call nil)
       (ir1-ssa-mv-return nil)
       ;; (ir1-ssa-make-closure (ir1-ssa-make-closure-return-value ssa-form))
       ))
    (t nil)))

(defun ssa-form-read-place (ssa-form)
  (etypecase ssa-form
    (ssa-form-rw
     (etypecase ssa-form
       (ssa-load (ssa-load-from ssa-form))
       (ssa-value (ssa-value-value ssa-form))
       (ssa-if (ssa-if-test ssa-form))
       (ssa-mvb-bind nil)
       (ssa-vop (ssa-vop-args ssa-form))
       (ir1-ssa-receive-arguments nil)
       (ir1-ssa-fun-call (ir1-ssa-fun-call-args ssa-form))
       (ir1-ssa-mv-return (ir1-ssa-mv-return-ret-places ssa-form))
       ;; (ir1-ssa-make-closure (ir1-ssa-make-closure-args ssa-form))
       ))
    (t nil)))

(defun collect-block-virtuals (block lambda-ssa)
  (declare (ignorable lambda-ssa))
  (error-if-touch-ssa)
  (let ((reads nil)
	(writes nil))
    (dolist (ir (ssa-block-ssa block))
      (let* ((ws (ssa-place (ssa-form-write-place ir)))
	     (lread (ssa-place (ssa-form-read-place ir)))
	     ;; (read (maybe-get-simplified-phi-value orig-read block lambda-ssa))
	     )
	(when ws
	  ;; WS can be LIST in a case of SSA-MVB-BIND
	  (dolist (write (if (listp ws) ws (list ws)))
	    (pushnew write writes :test #'equalp)))
	(when lread
	  ;; LREAD can be LIST in a case of SSA-VOP
	  (dolist (orig-read (if (listp lread) lread (list lread)))
	    (let ((read (get-maybe-reduced-place orig-read)))
	      (pushnew read reads :test #'equalp))))))
    (list reads writes)))

(defun is-block-loop-header (block lambda-ssa)
  ;; FIXME, recognize if block is loop header
  (dolist (b (lambda-ssa-blocks lambda-ssa))
    (when (= (ssa-block-index block)
	     (or (ssa-block-cond-jump b)
		 (ssa-block-uncond-jump b)
		 most-positive-fixnum))
      (return t))))

(defun ssa-block-branching-p (ssa-block)
  (let ((count 0))
    (when (ssa-block-succ ssa-block)
      (incf count))
    (when (ssa-block-uncond-jump ssa-block)
      (incf count))
    (when (ssa-block-cond-jump ssa-block)
      (incf count))
    (> count 1)))

(defun ssa-block-predecessors-types-and-indexes (ssa-block lambda-ssa)
  (let ((res nil)
	(index (ssa-block-index ssa-block)))
    (dolist (bindex (ssa-block-predecessors ssa-block))
      (let* ((sblock (ssa-find-block-by-index lambda-ssa bindex))
	     (type (cond ((= (or (ssa-block-succ sblock) -1) index)
			  'succ)
			 ((= (or (ssa-block-uncond-jump sblock) -1) index)
			  'uncond-jump)
			 ((= (or (ssa-block-cond-jump sblock) -1) index)
			  'cond-jump)
			 (t
			  (error "Can't find our jump target")))))
	(push (cons type bindex) res)))
    res))

(defun ssa-block-successors-indexes (ssa-block)
  (remove-if #'null (list (ssa-block-succ ssa-block)
			  (ssa-block-cond-jump ssa-block)
			  (ssa-block-uncond-jump ssa-block))))

(defun ssa-block-successors-types-and-indexes (ssa-block)
  (remove-if (lambda (cons)
	       (null (cdr cons)))
	     (list (cons 'succ (ssa-block-succ ssa-block))
		   (cons 'cond-jump (ssa-block-cond-jump ssa-block))
		   (cons 'uncond-jump (ssa-block-uncond-jump ssa-block)))))

(defun ssa-block-successors (ssa-block lambda-ssa)
  (mapcar (lambda (index)
	    (ssa-find-block-by-index lambda-ssa index))
	  (ssa-block-successors-indexes ssa-block)))

(defun merge-all-blocks-live-in (successors-live-in)
  (let ((live nil))
    (dolist (li successors-live-in)
      (setf live (union live li :test #'equalp)))
    live))

(defun remove-from-live (live place)
  (remove place live :test #'equalp))

(defun make-intervals ()
  (make-hash-table))

(defun make-use-positions ()
  (make-hash-table))

(defun add-use-positions (use-positions virtual use-position)
  (setf (gethash virtual use-positions)
	(cons use-position
	      (gethash virtual use-positions))))

(defun get-use-positions (use-positions vname)
  (gethash vname use-positions))

(defun get-interval (intervals name)
  (gethash name intervals))

(defun add-interval (intervals interval)
  (setf (gethash (interval-name interval) intervals) interval))

(defun intervals-merge (s1 e1 s2 e2)
  (flet ((overlap (s1 e1 s2 e2)
	   (and (<= s1 e2)
		(>= e1 s2))))
    (when (overlap s1 e1 s2 e2)
      (list (min s1 s2)
	    (max e1 e2)))))

(defun ranges-merge-loop (range current-range rest-ranges &optional first-merge result-ranges)
  #.*fun-optimize-level*
  (if current-range
      (let ((merge (intervals-merge (range-start current-range) (range-end current-range)
				    (range-start range) (range-end range))))
	(if merge
	    (let ((new-range (make-range :start (first merge) :end (second merge))))
	      (ranges-merge-loop new-range (car rest-ranges) (cdr rest-ranges) t result-ranges))
	    (if first-merge
		(append (reverse result-ranges) (cons range (cons current-range rest-ranges)))
		(ranges-merge-loop range (car rest-ranges) (cdr rest-ranges) nil (cons current-range result-ranges)))))
      (cons range (reverse result-ranges))))

(defun add-range-loop (interval start end)
  #.*fun-optimize-level*
  (let ((ranges (interval-ranges interval)))
    (sort  (ranges-merge-loop (make-range :start start :end end) (car ranges) (cdr ranges))
	   (lambda (r1 r2)
	     (< (range-start r1) (range-start r2))))))

(defun add-range (intervals name start end)
  #.*fun-optimize-level*
  (let ((interval (get-interval intervals name)))
    (if interval
	(setf (interval-ranges interval) (add-range-loop interval start end))
	(let ((interval (make-interval :name name :ranges (list (make-range :start start :end end)))))
	  (add-interval intervals interval)))))

(defun shorten-current-range (intervals place start)
  #.*fun-optimize-level*
  (let* ((interval (get-interval intervals place)))
    (if interval
	(let ((range (first (interval-ranges interval))))
	  (setf (range-start range) start))
	(progn
	  (debug-print "Missing range, probably single WRITE no READ" place)
	  nil))))

(defun range-split (range position)
  (if (= position (range-start range))
      (values nil range)
      (if (and (> position (range-start range))
	       (< position (range-end range)))
	  (let ((old-range (make-range :start (range-start range) :end position))
		(new-range (make-range :start position :end (range-end range))))
	    (dolist (pos (range-use-positions range))
	      (if (>= (use-pos-index pos)
		      (range-start new-range))
		  (push pos (range-use-positions new-range))
		  (push pos (range-use-positions old-range))))
	    (setf (range-use-positions old-range)
		  (reverse (range-use-positions old-range)))
	    (setf (range-use-positions new-range)
		  (reverse (range-use-positions new-range)))
	    (values old-range new-range))
	  range)))

(defun interval-get-next-use (interval &optional (index 0))
  (prog1 most-positive-fixnum
    (dolist (range (interval-ranges interval))
      (unless (< (range-end range) index)
	(dolist (use-pos (range-use-positions range))
	  (let ((up-index (use-pos-index use-pos)))
	    (when (>= up-index index)
	      (return-from interval-get-next-use up-index))))))))

;; NOTE we are mutating original INTERVAL, do wee need to do that ?
(defun split-interval (interval position)
  #.*fun-optimize-level*
  (let ((range-position (position position (interval-ranges interval)
				  :test (lambda (v e)
					  (and (>= v (range-start e))
					       (< v (range-end e)))))))
    (if range-position
	(let* ((interval-ranges (interval-ranges interval))
	       (rest-ranges (nthcdr range-position (interval-ranges interval)))
	       (split-range (first rest-ranges))
	       (interval-name (interval-name interval)))
	  (multiple-value-bind (first-range second-range)
	      (range-split split-range position)
	    (when second-range
	      (setf (interval-ranges interval)
		    (append
		     (subseq interval-ranges 0 range-position)
		     (if first-range
			 (list first-range)
			 (list)))))
	    (values (when (interval-ranges interval)
		      interval)
		    (when second-range
		      (make-interval :name interval-name
				     :number (if (interval-ranges interval)
						 (incf *interval-counter*)
						 (interval-number interval))
				     :parent (unless (interval-ranges interval)
					       (interval-parent interval))
				     :child (unless (interval-ranges interval)
					      (interval-child interval))
				     :ranges (cons second-range (cdr rest-ranges)))))))
	interval)))

(defun ranges-intersection (r1 r2)
  (block nil
    (tagbody
     loop-start
       (when (or (null r1)
		 (null r2))
	 (return  nil))
       (let ((first-range (first r2))
	     (first-c-range (first r1)))
	 (when (>= (range-start first-range)
		   (range-end first-c-range))
	   (setf r1 (cdr r1))
	   (go loop-start))
	 (when (>= (range-start first-c-range)
		   (range-end first-range))
	   (setf r2 (cdr r2))
	   (go loop-start))
	 (return (max (range-start first-range )
		      (range-start first-c-range)))))))

;;; fixme / QUESTIONABLE
(defun intervals-first-intersection (i1 i2)
  (ranges-intersection (interval-ranges i1)
		       (interval-ranges i2)))

(defun interval-first-range-after-index (interval index)
  (dolist (range (interval-ranges interval))
    (when (> (range-start range) index)
      (return range))))

(defun fill-use-positions (interval pos)
  (let ((spos (sort pos #'< :key #'use-pos-index)))
    (dolist (range (interval-ranges interval))
      (do* ((sspos spos (cdr sspos))
	    (pos (car sspos) (car sspos)))
	   ((or
	     (null pos)
	     (when (< (use-pos-index pos)
		      (range-start range))
	       (error "Bad ranges/positions"))
	     (> (use-pos-index pos)
		(range-end range)))
	    (setf (range-use-positions range)
		  (reverse (range-use-positions range))))
	(push pos (range-use-positions range))
	(pop spos)))))

(defun add-intervals-use-positions (intervals use-positions)
  (let (itls)
    (maphash (lambda (name interval)
	       (fill-use-positions interval (get-use-positions use-positions name))
	       (push interval itls))
	     intervals)
    itls))

;;; FIXME, RANGE-END should be exclusive
(defun build-intervals (lambda-ssa)
  #.*fun-optimize-level*
  (compute-local-live-sets lambda-ssa)
  (compute-global-live-sets lambda-ssa)
  (let ((intervals (make-intervals))
	(use-positions (make-use-positions)))
    (dolist (b (reverse (lambda-ssa-blocks lambda-ssa)))
      (when (ssa-block-first-instruction b)
	(let ((start (ssa-form-index (ssa-block-first-instruction b)))
	      (end (+ 2 (ssa-form-index (ssa-block-last-instruction b))))
	      (live-out (ssa-block-live-out b)))

	  (dolist (place live-out)
	    (add-range intervals place start end))

	  ;; FIXME, SSA-PLACE currently only works on VIRTUAL-PLACE and PHI-PLACE
	  ;; extend this logic to handle all the places (physical registers too)
	  ;; Look at "fixed intervals" from the "Linear scan" paper

	  (dolist (instr (reverse (ssa-block-ssa b)))
	    (let* ((instr-index (ssa-form-index instr))
		   (writes (ssa-place (ssa-form-write-place instr)))
		   (reads (ssa-place (ssa-form-read-place instr))))
	      (when writes
		;; in a case of SSA-MVB-BIND we can have multiple places
		(dolist (write (if (listp writes)
				   writes
				   (list writes)))
		  (let ((write (get-maybe-reduced-place write)))
		    (unless (shorten-current-range intervals write instr-index)
		      ;; NOTE, this is for just one write to place that is never read
		      ;; we sure need to allocate register for this
		      (add-range intervals write instr-index (+ 1 instr-index)))
		    (add-use-positions use-positions write (make-use-write-pos :index instr-index)))))
	      ;; READS can be LIST in a case of SSA-VOP
	      (when reads
		(dolist (orig-read (if (listp reads) reads (list reads)))
		  (let ((read (get-maybe-reduced-place orig-read)))
		    (add-range intervals read start instr-index)
		    (add-use-positions use-positions read (make-use-read-pos :index instr-index))))))))))
    (let ((ints (add-intervals-use-positions intervals use-positions)))
      (sort ints #'< :key #'interval-start))))

(defun lambda-build-intervals (lambda-ssa)
  (setf (lambda-ssa-intervals lambda-ssa) (build-intervals lambda-ssa))
  (dolist (ls (lambda-ssa-sub-lambdas lambda-ssa))
    (lambda-build-intervals (cdr ls))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Alternative Intervals building/Linear Scan from "Linear scan register allocation for Java HotSpot Client Compiler"
;;; we are not using original Wimmer & Franz algorithm because of irreducible loops
;;; It's a pity because now we are using fixpoint computation to calculate intervals

(defun compute-local-live-sets (lambda-ssa)
  #.*fun-optimize-level*
  (dolist (block (lambda-ssa-blocks lambda-ssa))
    (setf (ssa-block-live-gen block) nil)
    (setf (ssa-block-live-kill block) nil)
    (setf (ssa-block-live-in block) nil)
    (setf (ssa-block-live-out block) nil)
    (dolist (phi (ssa-block-phis block))
      (when (and (phi-p phi)
		 (not (phi-folded phi)))
	(let ((reduced-place (get-phi-place-reduced-value (phi-place phi))))
	  ;; NOTE, this can't happen tough, GET-PHI-PLACE-REDUCED-VALUE is recursive
	  (assert (null (get-phi-place-reduced-value reduced-place)))
	  (if reduced-place
	      (pushnew reduced-place (ssa-block-live-gen block))
	      (pushnew (phi-place phi) (ssa-block-live-kill block))))))
    (dolist (sform (ssa-block-ssa block))
      (let ((reads (ssa-place (ssa-form-read-place sform)))
	    (writes (ssa-place (ssa-form-write-place sform))))
	(when writes
	  ;; writes can be LIST in a case of SSA-MVB-BIND
	  (dolist (write (if (listp writes)
			     writes
			     (list writes)))
	    ;; write places can't be reduced ?
	    (assert (null (get-phi-place-reduced-value write)))
	    (pushnew write (ssa-block-live-kill block))))
	(when reads
	  ;; reads can be LIST in a case of SSA-VOP
	  (dolist (read (if (listp reads)
			    reads
			    (list reads)))
	    (let ((read (get-maybe-reduced-place read)))
	      (when (and read
			 (not (find read (ssa-block-live-kill block))))
		(pushnew read (ssa-block-live-gen block))))))))))

(defun get-block-phi-operands-out (b succ-block &optional only-phi)
  #.*fun-optimize-level*
  (let ((operands nil)
	(succ-index (ssa-block-index succ-block)))
    (dolist (phi-cons (ssa-block-live-phi-operands b))
      (let ((phi (car phi-cons)))
	(when (and (phi-p phi)
		   (or (null only-phi) (eq phi only-phi))
		   ;; we need to match PHI index with B index, we only want operands if it matches
		   (= (phi-block-index phi) succ-index)
		   (not (get-phi-place-reduced-value (phi-place phi))))
	  (let ((operand (get-maybe-reduced-place (cdr phi-cons))))
	    (when operand
	      (pushnew operand operands))))))
    operands))

(defun compute-global-live-sets (lambda-ssa)
  #.*fun-optimize-level*
  (let ((blocks (reverse (lambda-ssa-blocks lambda-ssa)))
	(changed nil))
    (tagbody
     start
       (setf changed nil)
       (dolist (block blocks)
	 (let ((live-out nil))
	   (dolist (sblock (ssa-block-successors block lambda-ssa))
	     (setf live-out (union live-out
				   (ssa-block-live-in sblock)))
	     ;; this take care of PHI operands that need to be in the LIVE-OUT
	     (setf live-out (union live-out
				   (get-block-phi-operands-out block sblock))))
	   (setf (ssa-block-live-out block) live-out)
	   (let ((old-live-in (ssa-block-live-in block))
		 (live-in (union (set-difference (ssa-block-live-out block)
						 (ssa-block-live-kill block))
				 (ssa-block-live-gen block)
				 :test #'eql)))
	     (when (or (set-difference live-in old-live-in)
		       (set-difference old-live-in live-in))
	       (setf changed t))
	     (setf (ssa-block-live-in block) live-in))))
       (when changed
	 (go start)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Actual LINEAR-SCAN implementation
(defstruct alloc unhandled active inactive handled (per-name-handled (make-hash-table))
  intervals-index spill-moves edge-moves phi-moves stack-index)

(defun get-stack-index (alloc)
  (incf (alloc-stack-index alloc)))

(defun alloc-get-number-of-stack-slots (alloc)
  (- (alloc-stack-index alloc) -1))

(defun alloc-maybe-align-stack (alloc)
  (let* ((stack-slots (alloc-get-number-of-stack-slots alloc))
	 (align (oddp (+ stack-slots (length *preserved-regs*)))))
    (when align
      (incf (alloc-stack-index alloc)))))

(defun alloc-add-unhandled (alloc interval)
  (push interval (alloc-unhandled alloc))
  (setf (alloc-unhandled alloc)
	(sort (alloc-unhandled alloc) #'< :key #'interval-start)))

(defun alloc-remove-active (alloc interval)
  (alloc-remove-active-by-number alloc (interval-number interval)))

(defun alloc-remove-active-by-number (alloc int-number)
  (setf (alloc-active alloc)
	(remove int-number
		(alloc-active alloc) :key #'interval-number)))

(defun alloc-add-active (alloc interval)
  (push interval (alloc-active alloc)))

(defun alloc-remove-inactive (alloc interval)
  (alloc-remove-inactive-by-number alloc (interval-number interval)))

(defun alloc-remove-inactive-by-number (alloc int-number)
  (setf (alloc-inactive alloc)
	(remove int-number
		(alloc-inactive alloc) :key #'interval-number)))

(defun alloc-add-handled (alloc interval)
  (setf (alloc-handled alloc)
	(acons (interval-number interval) interval
	       (alloc-handled alloc)))
  (let ((name (interval-name interval)))
    (push interval (gethash name (alloc-per-name-handled alloc))))
  (alloc-remove-active alloc interval)
  (alloc-remove-inactive alloc interval))

(defun alloc-get-handled-interval (alloc interval-num)
  (cdr (assoc interval-num (alloc-handled alloc))))

(defun alloc-add-inactive (alloc interval)
  (push interval (alloc-inactive alloc)))

(defun alloc-delete-moves (alloc)
  (setf (alloc-phi-moves alloc) nil)
  (setf (alloc-spill-moves alloc) nil)
  (setf (alloc-edge-moves alloc) nil))

(defun collect-interval-childs (alloc interval)
  (let ((current-interval interval)
	(childs nil))
    (tagbody
     start
       (let ((child-num (interval-child current-interval)))
	 (when child-num
	   (let ((child-interval (alloc-get-handled-interval alloc child-num)))
	     (push child-interval childs)
	     (setf current-interval child-interval)
	     (go start)))))
    (when childs
      (cons interval (reverse childs)))))

(defun maybe-insert-interval-move (alloc from-interval to-interval split-index)
  (unless (intervals-same-storage-p from-interval to-interval nil)
    (let ((from-number (interval-number from-interval))
	  (to-number (interval-number to-interval)))
      (push (list :from-interval from-number :to-interval to-number :split-index split-index)
	    (alloc-spill-moves alloc)))))

(defun maybe-insert-interval-edge-move (alloc from-interval from-block to-interval to-block)
  (unless (intervals-same-storage-p from-interval to-interval nil)
    (let ((from-number (interval-number from-interval))
	  (to-number (interval-number to-interval)))
      (push (list :from-block (ssa-block-index from-block) :from-interval from-number
		  :to-block (ssa-block-index to-block) :to-interval to-number)
	    (alloc-edge-moves alloc)))))

(defun maybe-insert-phi-move (alloc from-interval from-block to-interval to-block)
  (unless (intervals-same-storage-p from-interval to-interval nil)
    (let ((from-number (interval-number from-interval))
	  (to-number (interval-number to-interval)))
      (push (list :from-block from-block :from-interval from-number :to-interval to-number :to-block to-block)
	    (alloc-phi-moves alloc)))))

(defun make-positions ()
  (make-hash-table))

(defun add-position (positions position register)
  (when position
    (let ((pos (gethash register positions)))
      (when (or (null pos)
		(< position pos))
       (setf (gethash register positions) position)))))

(defun get-register-with-max-position (positions)
  (let ((rp (cons nil nil)))
    (maphash (lambda (k v)
	       (if (or (null (car rp))
 		       (> v (cdr rp)))
		   (setf  rp (cons k v))))
	     positions)
    rp))

(defun find-interval-that-use-reg (intervals register)
  (let (res)
    (dolist (i intervals)
      (when (eq register (interval-register i))
	(push i res)))
    res))

(defun spill-interval (alloc interval)
  (setf (interval-stack interval) (get-stack-index alloc))
  (setf (interval-register interval) nil)
  (alloc-add-handled alloc interval))

(defun get-interval-parent (interval alloc)
  (when (interval-parent interval)
    (let ((parent (alloc-get-handled-interval alloc (interval-parent interval))))
      (or parent
	  (error "Can't find interval parent")))))

(defun try-allocate-free-reg (current-interval current-position alloc)
  #.*fun-optimize-level*
  (declare (ignore current-position))
  (let ((fup (make-positions)))
    
    (dolist (reg *preserved-regs*)
      (add-position fup most-positive-fixnum reg))
    
    (dolist (interval (alloc-active alloc))
      (add-position fup 0 (interval-register interval)))
    
    (dolist (interval (alloc-inactive alloc))
      (let ((intersection-index (intervals-first-intersection current-interval interval)))
	(when intersection-index
	  (add-position fup intersection-index (interval-register interval)))))
    
    (let* ((reg-pair (get-register-with-max-position fup))
	   (reg (car reg-pair))
	   (reg-pos (cdr reg-pair)))
      (cond ((zerop reg-pos)
	     nil)
	    ((<= (interval-end current-interval) reg-pos)
	     (setf (interval-register current-interval) reg)
	     (alloc-add-active alloc current-interval)
	     t)
	    ;; if interval starts exactly at this position then we can't do anything here
	    ;; if we add interval to unhandled we can enter infinite loop
	    ((<= reg-pos (interval-start current-interval))
	     nil)
	    (t
	     (multiple-value-bind (original-interval new-interval)
		 (split-interval current-interval reg-pos)
	       (assert new-interval)
	       (when original-interval
		 (maybe-insert-interval-move alloc original-interval new-interval reg-pos)
		 (interval-add-child alloc original-interval new-interval)
		 (setf (interval-register original-interval) reg)
		 (alloc-add-active alloc original-interval)
		 (alloc-add-unhandled alloc new-interval))))))))

;;; TODO
;;; Implement fixed intervals
;;; Currently we don't look if USE-POS needs register so we dont' split at those position
;;; FIXME, implement splitting at USE-POS that needs register (for VOP for example)
;; FIXME, in DOLIST, should we check if interval has REG as alocation (it's not possible, we are adding stack intervals to handled)
(defun allocate-blocked-reg (current-interval alloc)
  #.*fun-optimize-level*
  (let ((fup (make-positions))
	(current-index (interval-start current-interval))
	(current-first-usage (interval-get-next-use current-interval)))
    
    (dolist (reg *preserved-regs*)
      (add-position fup most-positive-fixnum reg))
    
    (dolist (interval (alloc-active alloc))
      (add-position fup (interval-get-next-use interval current-index) (interval-register interval)))
    
    (dolist (interval (alloc-inactive alloc))
      (when (intervals-first-intersection current-interval interval)
	(add-position fup (interval-get-next-use interval current-index) (interval-register interval))))
    
    (let* ((reg-pair (get-register-with-max-position fup))
	   (reg (car reg-pair))
	   (reg-pos (cdr reg-pair)))
      (cond ((>= current-first-usage reg-pos)
	     ;; paper here say that we split on index where REG is required
	     ;; in our current implementation this is not required
	     ;; TODO, fix later when we have stable implementation
	     (spill-interval alloc current-interval))
	    (t
	     ;; spill interval that blocks the reg
	     (let ((active-reg-intervals (find-interval-that-use-reg (alloc-active alloc) reg)))
	       (assert (= 1 (length active-reg-intervals)))
	       (let* ((active-interval (first active-reg-intervals))
		      (active-int-num (interval-number active-interval)))
		 (multiple-value-bind (int sint) (split-interval active-interval current-index)
		   ;; since this is still active interval we should always have SINT
		   ;; if it starts at the same POSITION as CURRENT-INTERVAL then it will not have INT
		   (assert sint)
		   (if int
		       (progn
			 (maybe-insert-interval-move alloc int sint current-index)
			 (interval-add-child alloc int sint)
			 (alloc-add-handled alloc int))
		       (alloc-remove-active-by-number alloc active-int-num))
		   (spill-interval alloc sint)))
	       (setf (interval-register current-interval) reg)
	       (alloc-add-active alloc current-interval)
	       (let ((inactive-reg-intervals (find-interval-that-use-reg (alloc-inactive alloc) reg)))
		 (dolist (inactive-interval inactive-reg-intervals)
		   (let ((next-range (interval-first-range-after-index inactive-interval current-index))
			 (next-intersection (intervals-first-intersection current-interval  inactive-interval)))
		     (when (and next-range next-intersection)
		       (multiple-value-bind (old new) (split-interval inactive-interval next-intersection)
			 ;; We should always have both old and new
			 (assert (and old new))
			 (maybe-insert-interval-move alloc old new next-intersection)
			 (interval-add-child alloc old new)
			 (alloc-add-handled alloc old)
			 (spill-interval alloc new))))))))))))

;;; FIXME, recheck if we spill variable that has :allocation register
(defun linear-scan (intervals)
  #.*fun-optimize-level*
  (let ((alloc (make-alloc :unhandled intervals :stack-index -1)))
    (tagbody
     START
       (let ((current-interval (pop (alloc-unhandled alloc))))
	 (when current-interval
	   (when (eq :stack (named-place-allocation (interval-name current-interval)))
	     (spill-interval alloc current-interval)
	     (go START))
	   (progn

	     (let ((position (interval-start current-interval)))
	       
	       (dolist (act-interval (alloc-active alloc))
		 (cond ((<= (interval-end act-interval) position)
			(alloc-remove-active alloc act-interval)
			(alloc-add-handled alloc act-interval))
		       ((not (interval-live-at-index-p act-interval position))
			(alloc-remove-active alloc act-interval)
			(alloc-add-inactive alloc act-interval))))

	       (dolist (ia-interval (alloc-inactive alloc))
		 (cond ((<= (interval-end ia-interval) position)
			(alloc-remove-inactive alloc ia-interval)
			(alloc-add-handled alloc ia-interval))
		       ((interval-live-at-index-p ia-interval position)
			(alloc-remove-inactive alloc ia-interval)
			(alloc-add-active alloc ia-interval))))

	       (let ((allocated (try-allocate-free-reg current-interval position alloc)))
		 (unless allocated
		   (allocate-blocked-reg current-interval alloc))))

	     (go START)))))
    
    (dolist (int (alloc-active alloc))
      (alloc-add-handled alloc int))

    (dolist (int (alloc-inactive alloc))
      (alloc-add-handled alloc int))
    (make-interval-index alloc)))


(defun lambda-linear-scan (lambda-ssa)
  (setf (lambda-ssa-alloc lambda-ssa)
	(linear-scan (lambda-ssa-intervals lambda-ssa)))
  (alloc-maybe-align-stack (lambda-ssa-alloc lambda-ssa))
  (dolist (ls (lambda-ssa-sub-lambdas lambda-ssa))
    (lambda-linear-scan (cdr ls))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; SPILL/EDGE/PHI moves resolution

(defun make-interval-index (alloc)
  (let ((intervals (mapcar #'cdr (alloc-handled alloc)))
	(root-intervals (make-hash-table))
	(all-intervals (make-hash-table)))
    (dolist (interval intervals)
      (setf (gethash (interval-number interval) all-intervals) interval)
      (unless (interval-parent interval)
	(setf (gethash (interval-name interval) root-intervals)
	      interval)))
    (setf (alloc-intervals-index alloc)
	  (cons root-intervals all-intervals))
    alloc))

(defun get-root-interval (alloc place)
  (gethash place (first (alloc-intervals-index alloc))))

(defun alloc-get-interval (alloc num)
  (gethash num (cdr (alloc-intervals-index alloc))))

(defun get-interval-at-index (alloc root-interval index)
  (let ((current root-interval))
    (tagbody
     loop
       (when (interval-contains-index current index)
	 (return-from get-interval-at-index current))
       (let ((child-num (interval-child current)))
	 (assert child-num)
	 (let ((child-interval (gethash child-num (cdr (alloc-intervals-index alloc)))))
	   (assert child-interval)
	   (setf current child-interval)
	   (go loop))))))

(defun generate-edge-moves (lambda-ssa alloc)
  #.*fun-optimize-level*
  (dolist (blck (lambda-ssa-blocks lambda-ssa))
    (let ((succ-indexes (ssa-block-successors-indexes blck)))
      (dolist (si succ-indexes)
	(let ((sblock (ssa-find-block-by-index lambda-ssa si)))
	  (assert sblock)
	  (dolist (live-place (ssa-block-live-in sblock))
	    (let ((root-interval (get-root-interval alloc live-place))
		  (from-last-index (ssa-block-last-index blck))
		  (to-first-index (ssa-block-first-index sblock)))
	      (assert root-interval)
	      (let ((from (get-interval-at-index alloc root-interval from-last-index))
		    (to (get-interval-at-index alloc root-interval to-first-index)))
		(assert (and from to))
		(maybe-insert-interval-edge-move alloc from blck to sblock))))))))
  alloc)

(defun generate-phi-moves (lambda-ssa alloc)
  #.*fun-optimize-level*
  (dolist (blck (lambda-ssa-blocks lambda-ssa))
    (let ((phis (get-block-real-phis blck)))
      (when phis
	(let* ((pblocks (ssa-block-get-predecessors-blocks blck lambda-ssa)))
	  (dolist (phi phis)
	    (when (= (phi-block-index phi) (ssa-block-index blck))
	      (dolist (pblock pblocks)
		(let ((pblock-phi-operands (get-block-phi-operands-out pblock blck phi)))
		  ;; we should only have 1 operand from each block
		  (assert (= 1 (length pblock-phi-operands)))
		  (dolist (operand pblock-phi-operands )
		    (let* ((operand-root-interval (get-root-interval alloc operand))
			   (_ (assert operand-root-interval))
			   (operand-interval (get-interval-at-index alloc operand-root-interval
								    (ssa-block-last-index pblock)))
			   (phi-root-interval (get-root-interval alloc (phi-place phi)))
			   (__ (assert phi-root-interval))
			   (phi-interval (get-interval-at-index alloc phi-root-interval (ssa-block-first-index blck))))
		      (declare (ignore _ __))
		      (maybe-insert-phi-move alloc operand-interval (ssa-block-index pblock)
					     phi-interval (ssa-block-index blck))
		      (assert (and operand-interval phi-interval))))))))))))
  alloc)

(defun add-edge-move (move block succ-type)
  (ecase succ-type
    (:succ (push move (ssa-block-succ-moves block)))
    (:cond-jump (push move (ssa-block-cond-jump-moves block)))
    (:uncond-jump (push move (ssa-block-uncond-jump-moves block)))))

(defun resolve-spill-moves (lambda-ssa alloc)
  #.*fun-optimize-level*
  (dolist (move (alloc-spill-moves alloc))
    (let* ((from-interval (alloc-get-interval alloc (getf move :from-interval)))
	   (to-interval (alloc-get-interval  alloc(getf move :to-interval))))
      (assert (and from-interval to-interval))
      (let* ((split-index (getf move :split-index)))

	(let ((any-index-block (lambda-ssa-find-block-at-index lambda-ssa split-index))
	      (move-instr (list split-index
				(make-ssa-load :to (make-operand-place
						    :operand (make-interval-storage to-interval))
					       :from (make-operand-place
						      :operand (make-interval-storage from-interval))))))
	  (assert any-index-block)
	  (if (= split-index (ssa-block-first-index any-index-block))
	      ;; We can have move duplicate between :split and :edge move
	      ;; If it's :split move at exact block boundary (last_block_index+2)
	      ;; then we also emmited same :edge move
	      ;; issue that we do not compute moves with :edge and :split (spill) moves together
	      (debug-print "Skipping :split move" move)
	      (push move-instr (ssa-block-spill-moves any-index-block))))))))

(defun resolve-edge-moves (lambda-ssa alloc moves)
  (dolist (move moves)
    (let* ((from-block (ssa-find-block-by-index lambda-ssa (getf move :from-block)))
	   (to-block-index (getf move :to-block))
	   (from-interval (alloc-get-interval alloc (getf move :from-interval)))
	   (from-storage (make-interval-storage from-interval))
	   (to-interval (alloc-get-interval  alloc(getf move :to-interval)))
	   (to-storage (make-interval-storage to-interval))
	   (succ-block-branch-type (ssa-block-successor-type from-block to-block-index)))
      (assert (and from-block to-block-index from-interval to-interval succ-block-branch-type))
      (add-edge-move (make-ssa-load :to (make-operand-place :operand to-storage)
				    :from (make-operand-place :operand from-storage))
		     from-block
		     succ-block-branch-type))))

(defun resolve-moves (lambda-ssa alloc)
  (resolve-spill-moves lambda-ssa alloc)
  (resolve-edge-moves lambda-ssa alloc (alloc-edge-moves alloc))
  (resolve-edge-moves lambda-ssa alloc (alloc-phi-moves alloc)))

(defun parallel-move-helper (src dst i status tmp out)
  (if (equalp (aref src i) (aref dst i))
      (setf (aref status i) :MOVED)
      (progn
	(setf (aref status i) :BEING-MOVED)
	(dotimes (j (length src))
	  (block iter
	    (when (not (equalp (aref src j)
			       (aref dst i)))
	      (return-from iter nil))
	    (cond
	      ((eq (aref status j) :TO-MOVE)
	       (parallel-move-helper src dst j status tmp out))

	      ((eq (aref status j) :BEING-MOVED)
	       (let ((move (make-ssa-load :to tmp
					  :from (aref src j))))
		 (rplacd out (cons move (cdr out)))
		 (setf (aref src j) tmp))))))

	(rplacd out (cons (make-ssa-load :to (aref dst i) :from (aref src i)) (cdr out)))
	(setf (aref status i) :MOVED))))

;; https://compiler.club/parallel-moves/
(defun parallel-move (moves scratch-storage)
  (let* ((src (mapcar (lambda (move) (ssa-load-from move)) moves))
	 (dst (mapcar (lambda (move) (ssa-load-to move)) moves))
	 (srca (make-array (length src) :initial-contents src))
	 (dsta (make-array (length dst) :initial-contents dst))
	 (status (make-array (length src) :initial-element :TO-MOVE))
	 (out (cons 'MOVES nil)))
    (dotimes (i (length srca))
      (when (eq (aref status i) :TO-MOVE)
	(parallel-move-helper srca dsta i status scratch-storage out)))
    (reverse (cdr out))))

(defun resolve-data-moves-order (moves scratch-storage)
  #.*fun-optimize-level*
  ;; Current invariant: stack destinations are unique, so *->stack can go first.
  (if (< (length moves) 2)
      moves
      (let ((stack-moves nil)
	    (non-stack-moves nil))
	(dolist (move moves)
	  (if (eq :stack (operand-place-type (ssa-load-to move)))
	      (push move stack-moves)
	      (push move non-stack-moves)))
	(append stack-moves (parallel-move non-stack-moves scratch-storage)))))

(defun resolve-indexed-data-moves-order (moves scratch-storage)
  (let ((moves (sort moves #'< :key #'first))
	(res nil))
    (dolist (move moves)
      (let* ((index (first move))
	     (loads (second move))
	     (ordered-moves (resolve-data-moves-order loads scratch-storage)))
	(push (list index ordered-moves) res)))
    (reverse res)))

(defun group-indexed-spill-moves (moves)
  (let ((moves (sort moves #'< :key #'car))
	(res nil)
	(current nil))
    (dolist (move moves)
      (let* ((index (first move))
	     (spill (second move)))
	(if (null current)
	    (setf current (list index (list spill)))
	    (if (= (first current) index)
		(push spill (second current))
		(progn
		  (push current res)
		  (setf current (list index (list spill))))))))
    (when current
      (push current res))
    (reverse res)))

(defun resolve-lambda-moves-order (lambda-ssa scratch-storage)
  #.*fun-optimize-level*
  (dolist (b (lambda-ssa-blocks lambda-ssa))
    (setf (ssa-block-cond-jump-moves b)
	  (resolve-data-moves-order (ssa-block-cond-jump-moves b) scratch-storage))
    (setf (ssa-block-uncond-jump-moves b)
	  (resolve-data-moves-order (ssa-block-uncond-jump-moves b) scratch-storage))
    (setf (ssa-block-succ-moves b)
	  (resolve-data-moves-order (ssa-block-succ-moves b) scratch-storage))
    ;; spill moves are all write to stack slot + are indexed, no need for any order
    (setf (ssa-block-spill-moves b)
	  (resolve-indexed-data-moves-order (group-indexed-spill-moves (ssa-block-spill-moves b)) scratch-storage))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; Merging PHI moves and spill moves

;;; Just simple insert at the end of the block
;;; if there is GO instruction at the end just insert moves before GO
;;; This only works if there are no branches, just simple fall-through or GO
(defun merge-simple-edge-moves (sblock moves)
  #.*fun-optimize-level*
  (assert (= 1 (length (ssa-block-successors-indexes sblock))))
  (ssa-block-add-instruction-to-end sblock moves))

(defun block-merge-moves (lambda-ssa sblock)
  #.*fun-optimize-level*
  (if (= 1 (length (ssa-block-successors-indexes  sblock)))
      (let ((moves (remove nil (list (ssa-block-cond-jump-moves sblock)
				     (ssa-block-uncond-jump-moves sblock)
				     (ssa-block-succ-moves sblock)))))
	(assert (<= (length moves) 1))
	(assert (not (ssa-block-cond-jump-moves sblock) ))
	(merge-simple-edge-moves sblock (first moves)))
      ;; this can be only inside of block that have SSA-IF instruction
      ;; here we maybe need to create new block
      ;; Our move combinations can be
      ;; COND + SUCC (IF without false-block label)
      ;; COND + UNCOND (IF with both true and false block labels)
      ;; UNCOND + SUCC (currently we should now have state like this but semantically it's possible ??)
      (let ((succ-moves (ssa-block-succ-moves sblock))
	    (cond-moves (ssa-block-cond-jump-moves sblock))
	    (uncond-moves (ssa-block-uncond-jump-moves sblock)))
	(assert (<= (length (remove nil (list succ-moves cond-moves uncond-moves)))
		    2))
	(assert (not (and succ-moves uncond-moves)))
	(when cond-moves
	  ;; For cond-moves we will insert new block right after current block and fix jumps
	  (let* ((cond-block-index (ssa-block-cond-jump sblock))
		 (cond-block (ssa-find-block-by-index lambda-ssa cond-block-index)))
	    (assert cond-block)
	    (let ((new-block (lambda-ssa-insert-block-in-between-cond-jump lambda-ssa sblock cond-block)))
	      (ssa-block-add-instruction-to-start new-block cond-moves))))
	(let ((moves (or succ-moves uncond-moves))
	      (last-instr (ssa-block-last-instruction sblock)))
	  (when moves
	    ;; we need another new block here
	    ;; we are free to insert another block right after current block
	    ;; (even after new block is already for cond-moves)
	    ;; becase cond is jump so we can safely insert block in the middle
	    (assert (typep last-instr 'ssa-if))
	    (let ((new-block (lambda-ssa-insert-block-in-between-uncond-or-succ lambda-ssa sblock)))
	      (ssa-block-add-instruction-to-start new-block moves)))))))

;;; this merge edge moves (phi + edge interval moves)
(defun lambda-merge-edge-moves (lambda-ssa)
  #.*fun-optimize-level*
  ;; copy list since we are adding new blocks
  (dolist (sblock (copy-list (lambda-ssa-blocks lambda-ssa)))
    (when (or (ssa-block-cond-jump-moves sblock)
	      (ssa-block-uncond-jump-moves sblock)
	      (ssa-block-succ-moves sblock))
      (block-merge-moves lambda-ssa sblock))))

(defun lambda-merge-spill-moves (lambda-ssa)
  #.*fun-optimize-level*
  (dolist (sblock (lambda-ssa-blocks lambda-ssa))
    (let ((new-insts nil)
	  (spills (ssa-block-spill-moves sblock )))
      (setf spills (sort spills #'< :key #'first))
      (dolist (ir (ssa-block-ssa sblock))
	(let ((index (ssa-form-index ir))
	      (spill-index (first (first spills))))
	  (when (and spill-index index ( = index spill-index))
	    (dolist (move (second (first spills)))
	      (push move new-insts))
	    (setf spills (cdr spills)))
	  (push ir new-insts)))
      (setf (ssa-block-ssa sblock) (reverse new-insts)))))

;;; This inserts moves as instructions without numner
;;; we can't index instructions again because our allocation storage depends on instruction numbers
;;; at the time allocation was done
(defun resolve-data-flow (lambda-ssa alloc)
  (lambda-ssa-clear-data-moves lambda-ssa)
  ;; (alloc-delete-moves alloc) ;; this deletes moves from LINEAR-SCAN
  (generate-edge-moves lambda-ssa alloc)
  (generate-phi-moves lambda-ssa alloc)
  (resolve-moves lambda-ssa alloc)
  (resolve-lambda-moves-order lambda-ssa
			      (make-operand-place :operand *tmp-reg*))
  (lambda-merge-edge-moves lambda-ssa)
  (lambda-merge-spill-moves lambda-ssa)
  (fill-blocks-ordering lambda-ssa))

(defun lambda-resolve-data-flow (lambda-ssa)
  (resolve-data-flow lambda-ssa (lambda-ssa-alloc lambda-ssa))
  (dolist (l (lambda-ssa-sub-lambdas lambda-ssa))
    (lambda-resolve-data-flow (cdr l))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defparameter *alignment* 16)


(defstruct ir2asm-translator registers locations code)

(defun get-storage-type (storage)
  (etypecase storage
    (keyword :register)
    (list :memory)
    (number :immediate)))

(defun make-stack-op (displacement &optional (base *base-pointer-reg*))
  (@ base nil nil displacement))

(defun make-ea-op (base index scale displacement)
  (@ base index scale displacement))

(defun make-reg-op (reg)
  reg)

(defun make-memory-op ())

(defun make-inst (&rest inst)
  inst)

(defun get-fun-argument-storage (argument-place arguments-count)
  (let ((arg-reg-count (length *fun-arguments-regs*))
	(place-index (+ 1 (argument-place-index argument-place))))
    (assert (<= place-index arguments-count))
    (if (> place-index arg-reg-count)
	(make-stack-op (* clcomp::*word-size*
			  (- arguments-count place-index))
		       *stack-pointer-reg*)
	(make-reg-op (nth (- place-index 1) *fun-arguments-regs*)))))

(defun make-return-value-storage (place)
  (let ((index (return-value-place-index place)))
    ;; index starts from 0
    (if (<= (+ 1 index) (length *fun-arguments-regs*))
	(make-reg-op (nth index *fun-arguments-regs*))
	(make-stack-op  (- (* clcomp::*word-size*
			      (- index (length *fun-arguments-regs*))))
			*stack-pointer-reg*))))

(defun make-recv-arg-place (place lambda-contains-rest)
  (let ((arg-reg-count (length *fun-arguments-regs*))
	(index (+ 1 (rcv-argument-place-index place))))
    (if (> index arg-reg-count)
	(if lambda-contains-rest
	    ;; NOTE, this is only valid with RCX after SSA-REST-LISTIFY instruction
	    ;; later in function body when RCX changes after first fun call this will be invalid
	    ;; this is important if we do some registe optimisation later
	    ;; FIXME, check what SSA-REST-LISTIFY does with RCX
	    (@ *base-pointer-reg* *fun-number-of-ret-values-reg*
				  nil (- (* clcomp::*word-size* (- index arg-reg-count 1))))
	    (make-stack-op (+ 16
			      (* clcomp::*word-size*
				 (- (rcv-argument-place-min-count place) index)))))
	(make-reg-op (nth (- index 1) *fun-arguments-regs*)))))

(defun get-fixed-place-storage (place lambda-ssa)
  #.*fun-optimize-level*
  (etypecase place
    (argument-count-place (make-reg-op *fun-number-of-arguments-reg*))
    (rcv-argument-place (make-recv-arg-place place (lambda-ssa-contains-rest-arg lambda-ssa)))
    (argument-place (get-fun-argument-storage place (argument-place-count place)))
    (return-value-place (make-return-value-storage place))
    (function-value-place (make-reg-op *fun-address-reg*))
    (operand-place (operand-place-operand place))))

(defun get-rip-location-storage (place)
  (etypecase place
    (compile-function-fixup
     (make-stack-op (list 'clcomp::displacement (list 'clcomp::rip (compile-function-fixup-function place)))
		    *instruction-pointer-reg*))
    ((or load-time-eval-fixup anonymous-function-fixup )
     (make-stack-op (list 'clcomp::displacement (list 'clcomp::rip (named-place-name place)))
		    *instruction-pointer-reg*))
    (compile-time-bootstrap-constant-fixup
     (make-stack-op (list 'clcomp::displacement (list 'clcomp::rip (named-place-name place)))
		    *instruction-pointer-reg*))))

(defun calculate-local-var-stack (stack)
  (- (* clcomp::*word-size* (+ stack (length *preserved-regs*) 1))))


;;; FIXME, we need proper format for this :reg for register storage
;;; or (:reg ....) for memory or stack storage
(defun get-alloc-storage (alloc name index)
  #.*fun-optimize-level*
  (let ((intervals (gethash name (alloc-per-name-handled alloc))))
    (unless intervals
      (error "Unknown name"))
    ;;; FIXME, RECHECK this
    (dolist (interval intervals)
      ;; FIXME, is this ok ?
      ;; check how RANGE works
      (dolist (range (interval-ranges interval))
	(when (and (<= (range-start range) index)
		   (>= (range-end range) index))
	  (let ((reg (interval-register interval))
		(stack (interval-stack interval)))
	    (return-from get-alloc-storage (if reg
					       (make-reg-op reg)
					       (make-stack-op (calculate-local-var-stack stack))))))))
    (error "Can't find storage for name")))

(defun get-storage (slambda place index)
  #.*fun-optimize-level*
  (let ((alloc (lambda-ssa-alloc slambda)))
    (etypecase place
      (fixed-place (get-fixed-place-storage place slambda))
      (phi-place (let ((reduced (get-phi-place-reduced-value place)))
                   (get-alloc-storage alloc (or reduced place) index)))
      (virtual-place (get-alloc-storage alloc place index))
      (immediate-constant (immediate-constant-constant place))
      ;; FIXME, fixup is wrong, check old  compiler for FIXUP format
      (fixup (get-rip-location-storage place)))))

(defun emit-ir-assembly (translator alloc &rest instructions)
  (declare (ignore alloc))
  (setf (ir2asm-translator-code translator)
	(nconc (ir2asm-translator-code translator) (remove nil instructions))))

(defun emit-adjust-function-stack-frame (translator alloc method)
  (unless (member method '(:sub :add))
    (error "Unknown method"))
  (let* ((stack-slots (alloc-get-number-of-stack-slots alloc)))
    (when (> stack-slots 0)
      (emit-ir-assembly translator alloc
			(make-inst method (make-reg-op *stack-pointer-reg*)
				   (* clcomp::*word-size* 
				      ;; FIXME reverse stack arguments
				      ;; 16 byte aligment
				      stack-slots))))))

(defun translate-lambda-entry (ir translator alloc sblock lambda-ssa)
  (declare (ignore sblock lambda-ssa ir))
  (apply #'emit-ir-assembly translator alloc
	 (clcomp::generate-function-prologue))
  (emit-adjust-function-stack-frame translator alloc :sub))

(defun translate-arg-check (ir translator alloc sblock lambda-ssa)
  (declare (ignore sblock lambda-ssa))
  (let ((arg-count (arg-check-arg-count ir))
	(min-arg-count (arg-check-min-arg-count ir)))
    (emit-ir-assembly translator alloc
		      (make-inst :cmp (make-reg-op *fun-number-of-arguments-reg*) (or arg-count min-arg-count))
		      ;; FIXME, use unique :wrong-arg-count-label symbol
		      (make-inst :jump-fixup (if arg-count :jne :jl) :wrong-arg-count-label))))

(defun translate-allocate-stack (ir translator alloc sblock lambda-ssa)
  (declare (ignore sblock lambda-ssa))
  (emit-ir-assembly translator alloc
		    (make-inst :sub *stack-pointer-reg* (* clcomp::*word-size* (allocate-stack-count ir)))))

(defun translate-deallocate-stack (ir translator alloc sblock lambda-ssa)
  (declare (ignore sblock lambda-ssa))
  (emit-ir-assembly translator alloc
		    (make-inst :add *stack-pointer-reg* (* clcomp::*word-size* (deallocate-stack-count ir)))))

(defun translate-fun-call (ir translator alloc sblock lambda-ssa)
  (declare (ignore ir))
  (translate-vop (make-ssa-vop :name 'clcomp::%call-dispatch :args (list (make-operand-place :operand *fun-address-reg*)))
		  translator alloc sblock lambda-ssa))

(defun translate-return (ir translator alloc sblock lambda-ssa)
  (declare (ignore sblock lambda-ssa))
  (emit-ir-assembly translator alloc
		    (make-inst :mov *fun-number-of-arguments-reg* (ssa-multiple-return-count ir)))
  (emit-ir-assembly translator alloc
		    (make-inst :ret)
		    (make-inst :label :wrong-arg-count-label)
		    (make-inst :ud2)))

(defun translate-load (ir translator alloc sblock lambda-ssa)
  (declare (ignore sblock))
  (let* ((to-storage (get-storage lambda-ssa (ssa-load-to ir) (ssa-form-index ir)))
	 (to-type (get-storage-type to-storage))
	 (from-storage (get-storage lambda-ssa (ssa-load-from ir) (ssa-form-index ir)) )
	 (from-type (get-storage-type from-storage)))
    (if (and (eq to-type :memory)
	     (eq from-type :memory))
	(progn
	  (emit-ir-assembly translator alloc
			    (make-inst :mov *tmp-reg*
				       from-storage))
	  (emit-ir-assembly translator alloc
			    (make-inst :mov to-storage
				       *tmp-reg*)))
	
	(emit-ir-assembly translator alloc
			  (make-inst :mov to-storage from-storage)))))

(defun translate-mvb-bind (ir translator alloc sblock slambda)
  (declare (ignore sblock))
  (let ((storages (mapcar (lambda (p)
			    (get-storage slambda  p (ssa-form-index ir)))
			  (ssa-mvb-bind-places ir))))
    (when (position nil storages)
      (error "Can't find storage for MVB"))
    (apply #'emit-ir-assembly translator alloc (clcomp::multiple-value-bind-generator storages))))


;;; FIXME, implement VOP storage stuff in reg allocator (when vop ret/args requirements doesn't match to current variables)
(defun translate-vop (ir translator alloc sblock lambda-ssa)
  (declare (ignore sblock))
  #.*fun-optimize-level*
  (flet ((storage-type-match (vop-type ir-type)
	   (or (find ir-type vop-type)
	       (and (eq ir-type :memory)
		    (find :stack vop-type)))))
    (assert (clcomp::get-vop (ssa-vop-name ir)))
    (let* ((ir-index (ssa-form-index ir))
	   (name (ssa-vop-name ir))
	   (args-storage (mapcar #'(lambda (p)
				     (get-storage lambda-ssa p ir-index))
				 (ssa-vop-args ir)))
	   (ret-vals-storage (mapcar #'(lambda (p)
					 (get-storage lambda-ssa p ir-index))
				     (ssa-vop-return-values ir)))
	   (vop (clcomp::get-vop name))
	   (vop-ret-types (clcomp::get-res-types vop))
	   (vop-args-types (clcomp::get-args-types vop))
	   (vop-clobber-regs (clcomp::vop-clobber vop))
	   ;; for now we will use argument/return passing registers
	   (available-regs *fun-arguments-regs*)
	   (final-ret-storages nil)
	   (final-args-storage nil)
	   (ret-storage-moves nil))
      (assert (= (length args-storage) (length vop-args-types)))
      (assert (= (length ret-vals-storage) (length vop-ret-types)))
      ;; FIXME, currently we  know that we can clobber onlu RDX and RAX so we handle only those (we don't save RAX for now)
      ;; check all the other regs and push them to stack if needed
      (setf available-regs (set-difference available-regs vop-clobber-regs :test #'eq))
      ;; not smart but fastest way to do this for now
      ;; return values (currently we can have only one)
      (do ((vrts vop-ret-types (cdr vrts))
	   (irs ret-vals-storage (cdr irs)))
	  ((null vrts))
	(let* ((vrt (first vrts))
	       (ir (first irs))
	       (irt (get-storage-type ir)))
	  (if (storage-type-match vrt irt)
	      (push ir final-ret-storages)
	      (progn
		(assert available-regs)
		;; for now we only have cases like this
		(assert (and (eq :memory irt)
			     (eq :register vrt)))
		(emit-ir-assembly translator alloc
				  (make-inst :mov (first available-regs) ir))
		(push (make-inst :mov ir (first available-regs)) ret-storage-moves)
		(push (first available-regs) final-ret-storages)
		(setf available-regs (cdr available-regs))))))
      ;; same as above for arguments
      ;; we will throw error if we don't have as many reserve registers as we need
      ;; TODO, spill some if needed
      (do ((vats vop-args-types (cdr vats))
	   (ias args-storage (cdr ias)))
	  ((null vats))
	(let* ((vat (first vats))
	       (ia (first ias))
	       (iat (get-storage-type ia)))
	  (if (storage-type-match vat iat)
	      (push ia final-args-storage)
	      (progn
		(assert available-regs)
		(emit-ir-assembly translator alloc
				  (make-inst :mov (first available-regs) ia))
		(push (first available-regs) final-args-storage)
		(setf available-regs (cdr available-regs))))))
      (progn
	(apply #'emit-ir-assembly translator alloc
	       (clcomp::get-vop-code vop
				     (append (reverse final-ret-storages) (reverse final-args-storage)
					     (list (make-stack-op
						    ;; FIXME (alloc-get-number-of-stack-slots alloc) is this good ?
						    (calculate-local-var-stack (alloc-get-number-of-stack-slots alloc))))) ))
	(when ret-storage-moves
	  (dolist (inst (reverse ret-storage-moves))
	    (emit-ir-assembly translator alloc inst)))))))

(defun translate-if (ir translator alloc sblock lambda-ssa)
  (declare (ignore sblock)
	   (optimize (debug 3) (speed 0)))
  (let* ((test-place (ssa-if-test ir))
	 (test-place-storage (get-storage lambda-ssa test-place (ssa-form-index ir)))
	 (true-label (ssa-if-true-block-label ir))
	 (false-label (ssa-if-false-block-label ir)))
    (declare (ignorable false-label))
    (emit-ir-assembly translator alloc
		      (make-inst :cmp test-place-storage clcomp::*nil*)
		      (make-inst :jump-fixup :jne true-label))
    (when false-label
      (emit-ir-assembly translator alloc
			(make-inst :jump-fixup :jmp false-label)))))

(defun translate-block (sblock lambda-ssa alloc translator)
  #.*fun-optimize-level*
  (dolist (ir (ssa-block-ssa sblock))
    (etypecase ir
      (lambda-entry
       (translate-lambda-entry ir translator alloc sblock lambda-ssa))
      (deallocate-function-frame
       (emit-adjust-function-stack-frame translator alloc :add))
      (ssa-function-epilogue (apply #'emit-ir-assembly translator alloc
				    (clcomp::generate-function-epilogue)))
      (arg-check
       (translate-arg-check ir translator alloc sblock lambda-ssa))
      (allocate-stack
       (translate-allocate-stack ir translator alloc sblock lambda-ssa))
      (deallocate-stack
       (translate-deallocate-stack ir translator alloc sblock lambda-ssa))
      (ssa-rest-listify (apply #'emit-ir-assembly translator alloc
			       (clcomp::listify-code-generator (ssa-rest-listify-count ir))))
      (ssa-load
       (translate-load ir translator alloc sblock lambda-ssa ))
      (ssa-mvb-bind
       (translate-mvb-bind ir translator alloc sblock lambda-ssa))
      (ssa-if
       (translate-if ir translator alloc sblock lambda-ssa))
      (ssa-go
       (emit-ir-assembly translator alloc (make-inst :jump-fixup :jmp (ssa-go-label ir))))
      (ssa-label
       (emit-ir-assembly translator alloc (make-inst :label (ssa-label-label ir))))
      (ssa-vop
       (translate-vop ir translator alloc sblock lambda-ssa))
      (ssa-unknown-values-fun-call 
       (translate-fun-call ir translator alloc sblock lambda-ssa))
      (ssa-unknown-return
       (apply #'emit-ir-assembly translator alloc
      	      (clcomp::unknown-return-generator (alloc-get-number-of-stack-slots alloc)))
       ;; FIXME, need better way for this
       (emit-ir-assembly translator alloc
			 (make-inst :label :WRONG-ARG-COUNT-LABEL)
			 (make-inst :ud2)))
      (ssa-multiple-return
       (translate-return ir translator alloc sblock lambda-ssa))
      (maybe-mv-adjust-stack (apply #'emit-ir-assembly translator alloc
				    (clcomp::maybe-mv-adjust-stack-generator)))
      (ssa-embedded-instr (emit-ir-assembly translator alloc (ssa-embedded-instr-instruction ir)))
      (ssa-nop ))))

(defun translate-to-asm (lambda-ssa alloc)
  (let ((translator (make-ir2asm-translator)))
    (dolist (sblock (lambda-ssa-blocks lambda-ssa))
      (translate-block sblock lambda-ssa alloc translator))
    (setf (lambda-ssa-asm lambda-ssa)
	  (ir2asm-translator-code translator))))

(defun lambda-translate-to-asm (lambda-ssa)
  (translate-to-asm lambda-ssa (lambda-ssa-alloc lambda-ssa))
  (dolist (l (lambda-ssa-sub-lambdas lambda-ssa))
    (lambda-translate-to-asm (cdr l))))

(defun clcomp-compile (name exp)
  #.*fun-optimize-level*
  (let* ((lambda-ssa (lambda-construct-ssa (clcomp::map-to-nodes (clcomp::clcomp-macroexpand exp)))))
    (setf (lambda-ssa-form lambda-ssa) (list name exp))
    (lambda-build-intervals lambda-ssa)
    (lambda-linear-scan lambda-ssa)
    (lambda-resolve-data-flow lambda-ssa)
    (lambda-translate-to-asm lambda-ssa)
    (setf (lambda-ssa-name lambda-ssa) name)
    lambda-ssa))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;; TODOs
;;; - Don't duplicate PLACE's in PHI-OPERANDS
;;; - Search for this comment: FIXME, recursive write/read issue
;;; Allocator:
;;; - reuse stack slots, (currently we allocate stack slot per "place", simpler but dumb)
;;; - use "all registers" in allocation, currently we don't use registers that are selected for arguments or return values

(defun load-clcomp ()
  (push "/Users/milan/projects/cl-dot/" asdf:*central-registry*)
  (push "/Users/milan/projects/clcomp.github/" asdf:*central-registry*)
  (ql:quickload "cl-dot")
  (ql:quickload "clcomp")
  (load "/Users/milan/projects/clcomp.github/compiler/cldot.lisp"))

;;; DEBUG STUFF

(defun make-nodes (form)
  (clcomp::map-to-nodes (clcomp::clcomp-macroexpand form)))

(defun debug-translate-block (sblock lambda-ssa alloc translator)
  #.*fun-optimize-level*
  (do* ((c (ssa-block-ssa sblock) (cdr c))
	(ir (car c) (car c)))
       ((null c))
    (setf (ir2asm-translator-code translator) nil)
    (etypecase ir
      (lambda-entry (translate-lambda-entry ir translator alloc sblock lambda-ssa))
      (deallocate-function-frame
       (emit-adjust-function-stack-frame translator alloc :add))
      (ssa-function-epilogue (apply #'emit-ir-assembly translator alloc
				    (clcomp::generate-function-epilogue)))
      (arg-check
       (translate-arg-check ir translator alloc sblock lambda-ssa))
      (allocate-stack
       (translate-allocate-stack ir translator alloc sblock lambda-ssa))
      (deallocate-stack
       (translate-deallocate-stack ir translator alloc sblock lambda-ssa))
      (ssa-rest-listify (apply #'emit-ir-assembly translator alloc
			       (clcomp::listify-code-generator (ssa-rest-listify-count ir))))
      (ssa-load
       (translate-load ir translator alloc sblock lambda-ssa ))
      (ssa-mvb-bind
       (translate-mvb-bind ir translator alloc sblock lambda-ssa))
      (ssa-if
       (translate-if ir translator alloc sblock lambda-ssa))
      (ssa-go
       (emit-ir-assembly translator alloc (make-inst :jump-fixup :jmp (ssa-go-label ir))))
      (ssa-label
       (emit-ir-assembly translator alloc (make-inst :label (ssa-label-label ir))))
      (ssa-vop
       (translate-vop ir translator alloc sblock lambda-ssa))
      (ssa-unknown-values-fun-call 
       (translate-fun-call ir translator alloc sblock lambda-ssa))
      (ssa-unknown-return (apply #'emit-ir-assembly translator alloc
				 (clcomp::maybe-copy-mv-stack-frame-and-return-generator (alloc-get-number-of-stack-slots alloc))))
      (ssa-multiple-return
       (translate-return ir translator alloc sblock lambda-ssa))
      (maybe-mv-adjust-stack (apply #'emit-ir-assembly translator alloc
				    (clcomp::maybe-mv-adjust-stack-generator)))
      (ssa-embedded-instr (emit-ir-assembly translator alloc  (ssa-embedded-instr-instruction ir))))
    (if (ssa-form-index ir)
	(let ((instruction (ir2asm-translator-code translator)))
	  (if (= 1 (length (ir2asm-translator-code translator)))
	      (setf (car c)
		    (list ir instruction))
	      (setf (car c)
		    (list ir nil))))
	(list ir nil))))

(defun debug-translate-to-asm (lambda-ssa alloc)
  (let ((translator (make-ir2asm-translator)))
    (dolist (sblock (lambda-ssa-blocks lambda-ssa))
      (debug-translate-block sblock lambda-ssa alloc translator))
    (setf (lambda-ssa-asm lambda-ssa)
	  (ir2asm-translator-code translator))))

(defun debug-lambda-translate-to-asm (lambda-ssa)
  (debug-translate-to-asm lambda-ssa (lambda-ssa-alloc lambda-ssa))
  (dolist (l (lambda-ssa-sub-lambdas lambda-ssa))
    (lambda-translate-to-asm (cdr l))))

#+nil
(defun generate-lambda-html (form &optional include-asm)
  (let ((lambda-ssa (clcomp-compile nil form)))
    ;; (when include-asm
    ;;   (debug-lambda-translate-to-asm lambda-ssa))
    (clcomp.ssa-json::ssa-to-json lambda-ssa)
    (uiop::run-program '("/Users/milan/python/lsp-bridge/bin/python3"
			 "/Users/milan/projects/clcomp/ssa_viz.py"
			 "/Users/milan/projects/clcomp/output/lambda.json"
			 "/Users/milan/projects/clcomp/output/lambda.html")
		       :output nil)))

(defparameter *generate-graph-fun* nil)

(defun generate-graph (ssa file)
  (when *generate-graph-fun*
    (funcall *generate-graph-fun* ssa file)))

(defun make-lssa (exp &optional file (optimize-blocks t) (optimize-phis t))
  (let ((*optimize-redundant-blocks* optimize-blocks)
	(*optimize-redundant-phis* optimize-phis))
    (let ((lssa (lambda-construct-ssa (clcomp::map-to-nodes (clcomp::clcomp-macroexpand exp)))))
      (when file
	(generate-graph lssa file))
      lssa)))

(defun make-lssa-intervals (exp)
  (let* ((lambda-ssa (lambda-construct-ssa (clcomp::map-to-nodes (clcomp::clcomp-macroexpand exp))))
	 (intervals (build-intervals lambda-ssa)))
    (values lambda-ssa intervals)))

(defun make-ssa-write-graph (exp &optional (optimize-blocks t) (optimize-phis t) (graph-name "default"))
  (let ((lambda-ssa (make-lssa exp optimize-blocks optimize-phis)))
    (generate-graph lambda-ssa graph-name)))

(defun test-ssa (exp &optional (graph-name "default"))
  #.*fun-optimize-level*
  (let* ((lambda-ssa (lambda-construct-ssa (clcomp::map-to-nodes (clcomp::clcomp-macroexpand exp))))
	 (_ (generate-graph lambda-ssa graph-name))
	 (intervals (build-intervals lambda-ssa))
	 (alloc (linear-scan intervals)))
    (declare (ignore _))
    (resolve-data-flow lambda-ssa alloc)
    (values lambda-ssa intervals alloc)))
