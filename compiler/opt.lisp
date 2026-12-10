(defpackage #:clcomp.ssa.opt
  (:use #:cl))

(in-package :clcomp.ssa.opt)

;; this is just simple LOAD VIRTUAl, VIRTUAL elimination so gdb tracing is easier to follow

(defun copy-prop-1 (lambda-ssa)
  (let ((loads (make-hash-table))
	(ir-indexes (make-hash-table)))
    (dolist (b (clcomp.ssa::lambda-ssa-blocks lambda-ssa))
      (dolist (ir (clcomp.ssa::ssa-block-ssa b))
	(typecase ir
	  (clcomp.ssa::ssa-load (let ((to (clcomp.ssa::ssa-load-to ir))
				      (from (clcomp.ssa::ssa-load-from ir))
				      (ir-index (clcomp.ssa::ssa-load-index ir)))
				  (when (and (clcomp.ssa::virtual-place-p to)
					     (clcomp.ssa::virtual-place-p from))
				    (setf (gethash to loads) from)
				    (setf (gethash to ir-indexes) ir-index))))
	  (otherwise t))))
    (values loads ir-indexes)))

(defun get-final-replace (loads v1 &optional current)
  (let ((v2 (gethash v1 loads)))
    (if v2
	(get-final-replace loads v2 v2)
	current)))

(defun copy-prop-replace-phi-operands (lambda-ssa loads)
  (declare (optimize debug))
  (let ((replacable (clcomp::hash-keys loads)))
    (dolist (phi (clcomp::hash-values (clcomp.ssa::lambda-ssa-all-phis lambda-ssa)))
      (when (and (clcomp.ssa::phi-p phi)
		 (not (clcomp.ssa::get-phi-place-reduced-value (clcomp.ssa::phi-place phi))))
	(let ((old-places (intersection replacable (clcomp.ssa::phi-operands phi))))
	  (when old-places
	    (dolist (old old-places)
	      (let ((index (position old (clcomp.ssa::phi-operands phi)))
		    (replace (get-final-replace loads old)))
		(assert replace)
		(setf (nth index (clcomp.ssa::phi-operands phi)) replace)))))))
    ;; patch live-phi-operands
    (dolist (b (clcomp.ssa::lambda-ssa-blocks lambda-ssa))
      (let* ((live-phi-operands (clcomp.ssa::ssa-block-live-phi-operands b))
	     (places (mapcar #'cdr live-phi-operands))
	     (olds (intersection replacable places)))
	(when olds
	  (dolist (old olds)
	    ;; PLACES jave the same order as LIVE-PHI-OPERANDS
	    (let ((index (position old places))
		  (replace (get-final-replace loads old)))
	      (assert replace)
	      (setf (cdr (nth index live-phi-operands)) replace))))))))

(defun copy-prop-1-patch-lambda (lambda-ssa loads ir-indexes)
  (let ((replacable (clcomp::hash-keys loads))
	(remove-indexes (clcomp::hash-values ir-indexes)))
    (dolist (b (clcomp.ssa::lambda-ssa-blocks lambda-ssa))
      (let ((filtered-irs nil))
	(dolist (ir (clcomp.ssa::ssa-block-ssa b))
	  (unless (find (clcomp.ssa::ssa-form-index ir) remove-indexes)
	    (typecase ir
	      (clcomp.ssa::ssa-form-rw
	       (let ((reads-write (clcomp.ssa::ssa-form-rw-reads-writes ir)))
		 (let ((old-places (intersection replacable (first reads-write))))
		   (when old-places
		     (dolist (old old-places)
		       (let ((replace (get-final-replace loads old)))
			 (assert replace)
			 (clcomp.ssa::ssa-form-rw-replace-reads ir old replace))))))))
	    (push ir filtered-irs)))
	(setf (clcomp.ssa::ssa-block-ssa b) (reverse filtered-irs))))))

;; TODO, we should actually re-run process of PHI simplifying
(defun copy-prop-fix-redundant-phis (lambda-ssa loads)
  (let* ((rphis (clcomp.ssa::lambda-ssa-redundant-phis lambda-ssa))
	 (keys (clcomp::hash-keys rphis)))
    (dolist (k keys)
      (let ((replace-value (gethash k rphis)))
	(when (gethash replace-value loads)
	  (setf (gethash k rphis) (get-final-replace loads replace-value)))))))

;; FIXME, revisit this whole thing in the light of reduced PHI's
(defun do-copy-prop-1 (lambda-ssa)
  (declare (optimize debug))
  (multiple-value-bind (loads ir-indexes) (copy-prop-1 lambda-ssa)
    (when loads
      (copy-prop-1-patch-lambda lambda-ssa loads ir-indexes)
      (copy-prop-replace-phi-operands lambda-ssa loads)
      (copy-prop-fix-redundant-phis lambda-ssa loads))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constant Propagation with Conditional
;; Branches
;; MARK N. WEGMAN and F. KENNETH ZADECK
;; 3.4 Algorithm

;;; Our lattice symbols
;;; TOP -> not yet evaluated
;;; BOTTOM - > not a constant
;;; CONSTANT = literal value (CSSA::IMMEDIATE-CONSTANT)
;;; FIXME, should FIXUP be a constant ? Any other type ?

;;; NOTE, currently we don't have constant-folding info for functions or VOP's
;;; so we are not doing constant propagation across function calls and VOP calls
;;; but implementation will support that though

(defparameter *debug-print-scc* nil)
(defmacro sccp-debug-print (&rest rest)
  (let ((ev (gensym)))
    `(let((,ev (list ,@(mapcan (lambda (x) (list `',x x))
			       rest))))
       (when *debug-print-scc*
	 (print ,ev))
       (car (last ,ev)))))

(defun get-place (place)
  (etypecase place
    (cssa::phi (cssa::get-maybe-reduced-place (cssa::phi-place place)))
    (cssa::phi-place (cssa::get-maybe-reduced-place place))
    (cssa::named-place place)
    (cssa::immediate-constant place)))

(defstruct ssa-graph def uses index-block flow-edges blocks reachable-blocks successors folded)

(defun make-default-graph (lambda-ssa)
  (let ((blocks (make-hash-table)))
    (dolist (b (cssa::lambda-ssa-blocks lambda-ssa))
      (setf (gethash (cssa::ssa-block-index b) blocks) b))
    (make-ssa-graph :def (make-hash-table)
		    :uses (make-hash-table)
		    :index-block (make-hash-table)
		    :flow-edges (make-hash-table :test 'equal)
		    :blocks blocks
		    :reachable-blocks (make-hash-table)
		    :successors (make-hash-table)
		    :folded (make-hash-table))))

(defun ssa-graph-is-folded (ir ssa-graph)
  (nth-value 1 (gethash (cssa::ssa-form-index ir) (ssa-graph-folded ssa-graph))))

(defun ssa-graph-get-use (graph v)
  (gethash v (ssa-graph-uses graph)))

(defun ssa-graph-add-use (graph v use)
  (push use
	(gethash v (ssa-graph-uses graph))))

(defun ssa-graph-add-def (graph v def-form)
  (when (gethash v (ssa-graph-def graph))
    (error "Cant have more than 1 DEF"))
  (setf (gethash v (ssa-graph-def graph))
	def-form))

(defun ssa-graph-get-def (graph v)
  (gethash v (ssa-graph-def graph)))

(defun ssa-graph-connect-ir-block (graph index block-index)
  (setf (gethash index (ssa-graph-index-block graph)) block-index))

(defun ssa-graph-get-ir-block-index (graph ir)
  (gethash (cssa::ssa-form-index ir) (ssa-graph-index-block graph)))

(defun ssa-graph-get-flow-edge-executable (graph edge)
  (gethash edge (ssa-graph-flow-edges graph)))

(defun ssa-graph-update-flow-edge-executable (graph edge)
  (let ((current-edge-value (gethash edge (ssa-graph-flow-edges graph))))
    (if current-edge-value
	(setf (gethash edge (ssa-graph-flow-edges graph)) (1+ current-edge-value))
	(setf (gethash edge (ssa-graph-flow-edges graph)) 1))))

(defun ssa-graph-get-block (graph block-index)
  (gethash block-index (ssa-graph-blocks graph)))

(defun ssa-graph-is-block-reachable (graph block-index)
  (gethash block-index (ssa-graph-reachable-blocks graph)))

(defun ssa-graph-set-block-reachable (graph block-index)
  (setf (gethash block-index (ssa-graph-reachable-blocks graph)) t))

(defun ssa-graph-add-block-successors (graph block-index successors)
  (setf (gethash block-index (ssa-graph-successors graph)) successors))

(defun ssa-graph-get-block-successors (graph block-index)
  (let ((successors (gethash block-index (ssa-graph-successors graph))))
    successors))

(defun ssa-graph-get-block-cond-succ (graph block-index)
  (getf (ssa-graph-get-block-successors graph block-index) :cond))

(defun ssa-graph-get-block-uncond-succ (graph block-index)
  (getf (ssa-graph-get-block-successors graph block-index) :uncond))

(defun ssa-graph-get-block-fall-trough-succ (graph block-index)
  (getf (ssa-graph-get-block-successors graph block-index) :fall-trough))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; TODO, we should use the same SCCP pass for inferring types
(defstruct lattice-value constant type)

(defun default-lattice-value ()
  (make-lattice-value :constant 'TOP))

(defun lattice-meet (l1 l2)
  (declare (ignore l1 l2))
  (error "TODO"))

(defun lattice-value-equal (l1 l2)
  (if (or (lattice-value-p l1)
	  (lattice-value-p l2))
      (error "Still don't suport LATTICE-VALUE")
      (equalp l1 l2)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun add-block-successors (graph b)
  (let ((cond-succ (cssa::ssa-block-cond-jump b))
	(uncond-succ (cssa::ssa-block-uncond-jump b))
	(fall-trough-succ (cssa::ssa-block-succ b)))
    (ssa-graph-add-block-successors graph (cssa::ssa-block-index b)
				    (list :cond cond-succ
					  :uncond uncond-succ
					  :fall-trough fall-trough-succ))))

;;; FIXME, we should collect every usage of every variable
;;; because at the end we must replace every use of some variable with constant value
(defun collect-ssa-edges-from-block (graph block)
  (declare (optimize debug))
  (dolist (phi (cssa::ssa-block-phis block))
    (unless (cssa::get-phi-place-reduced-value (cssa::phi-place phi))
      (ssa-graph-add-def graph (cssa::phi-place phi) phi)
      (dolist (operand (cssa::phi-operands phi))
	(ssa-graph-add-use graph operand phi))))
  (let ((instructions (cssa::ssa-block-ssa block))
	(block-index (cssa::ssa-block-index block)))
    (dolist (ir instructions)
      (if (cssa::ssa-form-rw-p ir)
	  (let* ((rws (cssa::ssa-form-rw-reads-writes ir))
		 (reads (first rws))
		 (writes (second rws)))
	    ;; we want IR that has READ and WRITE places but also we want SSA-IF
	    (when (or reads writes)
	      (dolist (write writes)
		(typecase write
		  (cssa::named-place
		   (ssa-graph-add-def graph write ir))))
	      (dolist (read reads)
		(typecase read
		  (cssa::named-place
		   (ssa-graph-add-use graph read ir)))))
	    ;; set block index for instruction
	    (ssa-graph-connect-ir-block graph (cssa::ssa-form-index ir) block-index))
	  ;; (print (list 'collect-ssa-edges-from-block 'skip ir))
	  ))))

(defun init-lattice-map (lambda-ssa)
  (declare (optimize debug))
  (let ((lattice-map (make-hash-table)))
    (dolist (b (clcomp.ssa::lambda-ssa-blocks lambda-ssa))
      (dolist (phi (cssa::ssa-block-phis b))
	(unless (cssa::get-phi-place-reduced-value (cssa::phi-place phi))
	  (set-lattice-value (cssa::phi-place phi) 'TOP lattice-map)))
      (dolist (ir (clcomp.ssa::ssa-block-ssa b))
	(typecase ir
	  (cssa::ssa-form-rw 
	   (let* ((reads-writes (clcomp.ssa::ssa-form-rw-reads-writes ir))
		  (writes (second reads-writes )))
	     (dolist (write writes)
	       (when (or (clcomp.ssa::virtual-place-p write)
			 (clcomp.ssa::phi-place-p  write))
		 (assert (null (gethash (get-place write) lattice-map)))
		 (set-lattice-value (get-place write) 'TOP lattice-map))))))))
    lattice-map))

(defun set-lattice-value (place value lattice-map)
  (setf (gethash place lattice-map) value))

(defun maybe-change-lattice (p lattice-value lattice-map)
  (let ((old (gethash p lattice-map)))
    (when (not (lattice-value-equal old lattice-value))
      (set-lattice-value p lattice-value lattice-map))))

(defun get-constant-places (lattice-map)
  (let (res)
    (dolist (k (clcomp::hash-keys lattice-map))
      (when (is-constant (get-lattice-value k lattice-map))
	(push k res)))
    res))

(defun is-constant (p)
  (cssa::immediate-constant-p p))

(defun is-nil-constant (p)
  (and (cssa::immediate-constant-p p)
       (= clcomp::*nil* (cssa::immediate-constant-constant p))))


(defun get-lattice-value (p lattice-map)
  (typecase p
    (cssa::immediate-constant p)
    (cssa::fixup 'BOTTOM)
    (t
     (gethash p lattice-map))))

(defun init-ssa-graph (lambda-ssa)
  (declare (optimize debug))
  (let ((graph (make-default-graph lambda-ssa)))
    (dolist (b (clcomp.ssa::lambda-ssa-blocks lambda-ssa))
      (collect-ssa-edges-from-block graph b)
      (add-block-successors graph b))
    graph))

(defun meet (a b)
  (if (eq a b)
      a
      (cond ((or (eq 'BOTTOM a)
		 (eq 'BOTTOM b))
	     'BOTTOM)
	    ((or (eq 'TOP a)
		 (eq 'TOP b))
	     (if (eq 'TOP a)
		 b
		 a))
	    ((lattice-value-equal a b) a)
	    (t 'BOTTOM))))

(defun meet-all-values (vals)
  (reduce #'meet vals :initial-value 'TOP))

(defun meet-all (lattice-map places)
  (declare (optimize debug))
  (let ((start 'TOP))
    (dolist (p places)
      (let ((lv (get-lattice-value p lattice-map)))
	(assert lv)
	(setf start (meet start lv))))
    start))

(defun visit-phi (phi ssa-graph lattice-map)
  (declare (optimize debug))
  (let ((phi-block (cssa::phi-block-index phi))
	(current-lattice-value (get-lattice-value (get-place phi) lattice-map))
	(lattice-values nil))
    (assert current-lattice-value)
    (do ((operands (cssa::phi-operands phi) (cdr operands))
	 (pred-blocks (cssa::phi-operands-blocks phi) (cdr pred-blocks)))
	((null operands))
      (let ((operand (first operands))
	    (pred-block (first pred-blocks)))
	(assert (and operand pred-block))
	(let ((edge (cons pred-block phi-block)))
	  ;; only evaluate operand if flow edge is active
	  (if (ssa-graph-get-flow-edge-executable ssa-graph edge)
	      (let ((operand-lattice-value (get-lattice-value (get-place operand) lattice-map)))
		(assert operand-lattice-value)
		(push operand-lattice-value lattice-values))
	      ;; If EDGE is not active lattice value is TOP
	      (push 'TOP lattice-values)))))
    (let ((meet (meet-all-values lattice-values)))
      (if (lattice-value-equal current-lattice-value meet)
	  (values nil nil)
	  (progn
	    (set-lattice-value (get-place phi) meet lattice-map)
	    (values nil
		    (ssa-graph-get-use ssa-graph (get-place phi))))))))

;; FIXME, we need more thinking about this
(defun ir-produce-bottom (ir)
  (typecase ir
    (cssa::ssa-load nil)
    ;; ((or cssa::ir1-ssa-receive-arguments
    ;; 	 cssa::ir1-ssa-fun-call)
    ;;  t)
    (t t)))

(defun visit-expression (ir lattice-map ssa-graph block-index)
  (declare (optimize debug))
  (let ((ssa-work-list nil)
	(flow-edges nil))
    (typecase ir
      (cssa::phi
       (visit-phi ir ssa-graph lattice-map))
      ;; FIXME, we can have SSA-IF but flow-trough will not have SSA-GO after this IF
      (cssa::ssa-if
       (let* ((test-place (cssa::ssa-if-test ir))
	      (test-lattice (get-lattice-value test-place lattice-map)))
	 (assert test-lattice)
	 (let ((cond-succ (ssa-graph-get-block-cond-succ ssa-graph block-index))
	       (uncond-succ (ssa-graph-get-block-uncond-succ ssa-graph block-index))
	       (fall-trough-succ (ssa-graph-get-block-fall-trough-succ ssa-graph block-index)))
	   (setf uncond-succ (or uncond-succ fall-trough-succ))
	   (case test-lattice
	     (TOP
	      ;; do nothing
	      ) 
	     (BOTTOM
	      (when cond-succ
		(push (cons block-index cond-succ) flow-edges))
	      (when uncond-succ
		(push (cons block-index uncond-succ ) flow-edges))) 
	     (otherwise
	      (if (is-nil-constant test-lattice)
		  (when uncond-succ
		    (push (cons block-index uncond-succ ) flow-edges))
		  (when cond-succ
		    (push (cons block-index cond-succ) flow-edges))))))))
      (cssa::ssa-go 
       (let ((uncond-succ (ssa-graph-get-block-uncond-succ ssa-graph block-index))
	     (fall-trough-succ (ssa-graph-get-block-fall-trough-succ ssa-graph block-index)))
	 (assert (not (equal uncond-succ fall-trough-succ)))
	 (push  (cons block-index uncond-succ) flow-edges)))
      (cssa::ssa-form-rw
       (let* ((rws (cssa::ssa-form-rw-reads-writes ir))
	      (reads (mapcar #'get-place (first rws)))
	      (writes (second rws))
	      (fixed-place-read (some #'cssa::fixed-place-p reads))
	      (produce-bottom (ir-produce-bottom ir))
	      (reads-meet (when reads (meet-all lattice-map reads))))
	 (assert (not fixed-place-read))
	 (dolist (w writes)
	   (assert (cssa::named-place-p w))
	   (if produce-bottom
	       ;; NOTE, we currently don't have any constant-folding metadata for our functions and VOP's
	       ;; so currently all forms beside LOAD will produce BOTTOM
	       (when (maybe-change-lattice w 'BOTTOM lattice-map)
		 (let ((uses (ssa-graph-get-use ssa-graph w)))
		   (setf ssa-work-list uses)))
	       (when (and reads-meet
			  (not (eq reads-meet (get-lattice-value w lattice-map))))
		 (set-lattice-value w reads-meet lattice-map)
		 (let ((uses (ssa-graph-get-use ssa-graph w)))
		   (setf ssa-work-list (append ssa-work-list uses))))))))
      (t ;; (print (list 'visit-expression 'skip ir))
       ))
    (values flow-edges ssa-work-list)))

(defun visit-expression-if-block-reachable (ir lattice-map ssa-graph)
  (declare (optimize debug))
  (let ((block-index (ssa-graph-get-ir-block-index ssa-graph ir)))
    (assert block-index)
    (when (ssa-graph-is-block-reachable ssa-graph block-index)
      (visit-expression ir lattice-map ssa-graph block-index)))) ;; FIXME

(defun maybe-visit-expression (expr lattice-map ssa-graph)
  (etypecase expr
    (cssa::phi (visit-phi expr ssa-graph lattice-map))
    (cssa::ssa-form-rw (visit-expression-if-block-reachable expr lattice-map ssa-graph))))

;; VISIT block will handle creating new FLOW EDGES
(defun visit-block (b lattice-map ssa-graph)
  (declare (optimize debug))
  (let ((block-index (cssa::ssa-block-index b))
	(ssa-work-list nil)
	(flow-edges))
    (ssa-graph-set-block-reachable ssa-graph block-index)
    (dolist (ir (cssa::ssa-block-ssa b))
      (multiple-value-bind (new-edges new-ssa-work-list) (visit-expression ir lattice-map ssa-graph block-index)
	(setf ssa-work-list (append ssa-work-list new-ssa-work-list))
	(setf flow-edges (append flow-edges new-edges))))
    ;; special case for fall through block, we don't have IR for that so we need to do it like this
    (when (and (cssa::ssa-block-succ b)
	       (not (cssa::ssa-block-cond-jump b))
	       (not (cssa::ssa-block-uncond-jump b)))
      (push (cons (cssa::ssa-block-index b)
		  (cssa::ssa-block-succ b))
	    flow-edges))
    (values flow-edges ssa-work-list)))

;; FIXME, this need to return new SSA-WORK-LIST and FLOW-WORK-LIST
(defun process-flow-edge (edge lattice-map graph)
  (declare (optimize debug))
  (let ((exec-flag (ssa-graph-get-flow-edge-executable graph edge))
	(ssa-work-list nil)
	(flow-work-list nil))
    (unless exec-flag
      (ssa-graph-update-flow-edge-executable graph edge)
      (let ((b (ssa-graph-get-block graph (cdr edge))))
	;; process PHI's
	(dolist (phi (cssa::ssa-block-phis b))
	  (unless (cssa::get-phi-place-reduced-value (cssa::phi-place phi))
	    (multiple-value-bind (_ new-ssa-work-list) (visit-phi phi graph lattice-map)
	      (declare (ignore _))
	      (setf ssa-work-list (append ssa-work-list new-ssa-work-list)))))
	;; process block only if this is first time we arrived to this edge (block)
	(when (= 1 (ssa-graph-get-flow-edge-executable graph edge))
	  (multiple-value-bind (new-edges new-ssa-work-list) (visit-block b lattice-map graph)
	    (setf flow-work-list (append flow-work-list new-edges))
	    (setf ssa-work-list (append ssa-work-list new-ssa-work-list))))))
    (values flow-work-list ssa-work-list)))


;;; Remove unreachable blocks, if they provide PHI operands remove that PHI operand
;;; this function doesn't remove connections from block to the block that we are deleting
;;; REWRITE-INSTRUCTION will do this when removing IF
(defun remove-unreachable-flow-edges (lambda-ssa graph)
  (declare (optimize debug))
  (let* ((reachable-blocks (clcomp::hash-keys (ssa-graph-reachable-blocks graph)))
	 (all-blocks (clcomp::hash-keys (ssa-graph-blocks graph)))
	 (unreachable (set-difference all-blocks reachable-blocks)))
    (dolist (ubl-index unreachable)
      (sccp-debug-print "Deleting block" ubl-index)
      (let* ((ubl (ssa-graph-get-block graph ubl-index))
	     (successors (cssa::ssa-block-successors ubl lambda-ssa)))
	(dolist (succ-block successors)
	  (dolist (phi (cssa::ssa-block-phis succ-block))
	    (unless (cssa::get-phi-place-reduced-value (cssa::phi-place phi))
	      (let ((pos (position ubl-index (cssa::phi-operands-blocks phi))))
		(when pos
		  (sccp-debug-print  "Rewrite" phi pos)
		  (setf (cssa::phi-operands phi)
			(remove-if (constantly t) (cssa::phi-operands phi) :start pos :count 1))
		  (setf (cssa::phi-operands-blocks phi)
			(remove-if (constantly t) (cssa::phi-operands-blocks phi) :start pos :count 1))
		  ;; simplify PHI if only one operand left
		  (when (= 1 (length (cssa::phi-operands phi)))
		    (cssa::add-phi-value-replacement phi  (first (cssa::phi-operands phi)) lambda-ssa))
		  (sccp-debug-print "Post rewrite" phi)))))

	  ;; remove ubl block from predecessors
	  (cssa::ssa-block-remove-predecessor ubl-index succ-block)
	  (unless (cssa::ssa-block-predecessors succ-block )
	    ;; this block doesn't have any more predecessors block
	    ;; it must be in unreachable list
	    (assert (find (cssa::ssa-block-index succ-block) unreachable))))))
    unreachable))

;;; We need to set FOLDED in every PHI because of intervals calculation
(defun fold-phi (lambda-ssa phi-place)
  (let ((phi (cssa::lambda-ssa-find-phi lambda-ssa phi-place)))
    (assert phi)
    (setf (cssa::phi-folded phi) t)))

(defun rewrite-instructions (lambda-ssa graph lattice-map)
  (declare (optimize debug))
  (let ((constant-places (get-constant-places lattice-map)))
    (when constant-places
      (dolist (place constant-places)
	(when (cssa::phi-place-p place)
	  (fold-phi lambda-ssa place))
	(let ((usage (ssa-graph-get-use graph place)))
	  ;; (sccp-debug-print place usage)
	  (dolist (ir usage)
	    (let* ((rw (cssa::ssa-form-rw-reads-writes ir))
		   (reads (first rw))
		   (writes (second rw)))
	      (declare (ignore writes))
	      (let ((reads-intersection (intersection constant-places reads)))
		(when reads-intersection
		  (sccp-debug-print "Rewriting IR" ir)
		  (dolist (old-place reads-intersection)
		    (let ((lattice-value (get-lattice-value old-place lattice-map)))
		      (assert lattice-value)
		      (cssa::ssa-form-rw-replace-reads ir old-place lattice-value )))
		  (sccp-debug-print "New IR" ir)
		  ;; If we have IF then we need to replace it with SSA-GO
		  (when (cssa::ssa-if-p ir)
		    (let* ((is-false-test (is-nil-constant (cssa::ssa-if-test ir)))
			   (instr-block-index (ssa-graph-get-ir-block-index graph ir))
			   (if-block (ssa-graph-get-block graph instr-block-index)))
		      (cssa::ssa-block-fold-if if-block (not is-false-test) lambda-ssa))))))))))))

(defun sccp-rewrite (lambda-ssa graph lattice-map)
  (declare (optimize debug))
  (let ((deleted-blocks (remove-unreachable-flow-edges lambda-ssa graph)))
    (cssa::lambda-ssa-delete-blocks lambda-ssa deleted-blocks)
    (rewrite-instructions lambda-ssa  graph lattice-map)))

(defun do-sccp (lambda-ssa)
  (declare (optimize debug))
  (let* ((ssa-graph (init-ssa-graph lambda-ssa))
	 (lattice-map (init-lattice-map lambda-ssa))
	 (block1 (first (clcomp.ssa::lambda-ssa-blocks lambda-ssa))))

    (multiple-value-bind (flow-work-list ssa-work-list) (visit-block block1 lattice-map ssa-graph)
      (let ((new-flow-work-list nil)
	    (new-ssa-work-list nil))

	(tagbody start
	   (unless (or flow-work-list ssa-work-list)
	     (go end))

	   (dolist (ir ssa-work-list)
	     (multiple-value-bind (edges ssas) (maybe-visit-expression ir lattice-map ssa-graph)
	       (setf new-flow-work-list (append new-flow-work-list edges))
	       (setf new-ssa-work-list (append new-ssa-work-list ssas))))

	   (dolist (flow-edge flow-work-list)
	     (multiple-value-bind (edges ssas) (process-flow-edge flow-edge lattice-map ssa-graph)
	       (setf new-flow-work-list (append new-flow-work-list edges))
	       (setf new-ssa-work-list (append new-ssa-work-list ssas))))

	   (setf flow-work-list new-flow-work-list)
	   (setf new-flow-work-list nil)

	   (setf ssa-work-list new-ssa-work-list)
	   (setf new-ssa-work-list nil)

	   (go start)

	 end)))
    (sccp-rewrite lambda-ssa ssa-graph lattice-map)
    ssa-graph))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; DCE

(defun build-successors-map (lambda-ssa)
  (let ((map (make-hash-table)))
    (dolist (b (cssa::lambda-ssa-blocks lambda-ssa))
      (setf (gethash (cssa::ssa-block-index b) map) (cssa::ssa-block-successors-indexes b)))
    map))

(defun find-sink-sccs (sccs succ-map)
  (let (sinks)
    (dolist (scc sccs)
      (block sink-check
	(dolist (node scc)
	  (when (set-difference (gethash node succ-map) scc)
	    (return-from sink-check)))
	(push scc sinks)))
    sinks))

(defun make-virtual-exit-block (block-index term-blocks lambda-ssa)
  (let ((virtual-exit-block (cssa::make-ssa-block :index block-index)))
    (setf (cssa::ssa-block-predecessors virtual-exit-block) (mapcar #'cssa::ssa-block-index term-blocks))
    (setf (gethash block-index (cssa::lambda-ssa-blocks-index lambda-ssa)) virtual-exit-block)))

(defun connect-term-blocks-to-virt-exit (term-blocks virtual-block-index)
  (dolist (tb term-blocks)
    (assert (null (cssa::ssa-block-succ tb)))
    (setf (cssa::ssa-block-succ tb) virtual-block-index)))

(defun connect-sccs-to-exit (sink-sccs-block lambda-ssa exit-block-index)
  (declare (optimize debug))
  (dolist (bi sink-sccs-block)
    (let* ((b (cssa::ssa-find-block-by-index lambda-ssa bi)))
      (assert b)
      (unless (cssa::ssa-block-succ b)
	(setf (cssa::ssa-block-succ b) exit-block-index)
	(return))
      (unless (cssa::ssa-block-cond-jump b)
	(setf (cssa::ssa-block-cond-jump b) exit-block-index)
	(return))
      (unless (cssa::ssa-block-uncond-jump b)
	(setf (cssa::ssa-block-uncond-jump b) exit-block-index)))))

(defun disconnect-sccs-from-exit (blocks lambda-ssa exit-block-index)
  (dolist (bi blocks)
    (let* ((b (cssa::ssa-find-block-by-index lambda-ssa bi)))
      (assert b)
      (when (= exit-block-index (cssa::ssa-block-succ b))
	(setf (cssa::ssa-block-succ b) nil)
	(return))
      (when (= exit-block-index (cssa::ssa-block-cond-jump b))
	(setf (cssa::ssa-block-cond-jump b) nil)
	(return))
      (when (= exit-block-index (cssa::ssa-block-uncond-jump b))
	(setf (cssa::ssa-block-uncond-jump b) nil)))))

(defun reachable-blocks-dfs (start-block lambda-ssa reached &optional res)
  (declare (optimize debug))
  (let ((predecessors (cssa::ssa-block-predecessors start-block)))
    (if predecessors
	(progn
	  (dolist (p predecessors)
	    (unless (gethash p reached)
	      (setf (gethash p reached) t)
	      (setf res
		    (reachable-blocks-dfs (cssa::ssa-find-block-by-index lambda-ssa p) lambda-ssa reached (cons p res)))))
	  res)
	res)))

(defun reachable-blocks-bfs (start-block lambda-ssa reached)
  (declare (optimize debug))
  (labels ((process-level (level-blocks res)
             (if (null level-blocks)
                 res
                 (let ((next-level nil))
                   (dolist (block level-blocks)
                     (dolist (p (cssa::ssa-block-predecessors block))
                       (unless (gethash p reached)
                         (setf (gethash p reached) t)
                         (push p res)
                         (push (cssa::ssa-find-block-by-index lambda-ssa p)
                               next-level))))
                   (process-level (nreverse next-level) res)))))
    (reverse (process-level (list start-block) nil))))

(defun build-post-dominators-helper (blocks pdoms identity-pdoms lambda-ssa)
  (declare (optimize debug))
  (tagbody start
     (let ((changed nil))
       (dolist (b-index blocks)
	 (let* ((b-block (cssa::ssa-find-block-by-index lambda-ssa b-index))
		(successors (cssa::ssa-block-successors-indexes b-block))
		(block-pdom (gethash b-index pdoms)))
	   (assert block-pdom)
	   (let ((new-pdom (if successors (logior (gethash b-index identity-pdoms)
						  (reduce #'logand (mapcar (lambda (bi)
									     (gethash bi pdoms))
									   successors)))
			       (gethash b-index identity-pdoms))))
	     (unless (= block-pdom new-pdom)
	       (setf (gethash b-index pdoms) new-pdom)
	       (setf changed t)))))
       (if changed (go start) (go exit)))
   exit)
  pdoms)

;;; FIXME, irreducible loops that doesn't reach RETURN block - DONE ?
;;; https://en.wikipedia.org/wiki/Dominator_(graph_theory)
(defun build-post-dominators (lambda-ssa virtual-exit-block)
  (declare (optimize debug))
  (let* ((pdom (make-hash-table))
	 (identity-pdoms (make-hash-table))
	 (virtual-block-index (cssa::ssa-block-index virtual-exit-block)))
    ;; initialize pdom
    (let ((reachable-blocks (reachable-blocks-bfs virtual-exit-block lambda-ssa (make-hash-table))))
      ;; (print (list 'reachable-blocks reachable-blocks))
      (setf (gethash virtual-block-index pdom) 1) ;; virtual block is first in all-blocks
      (let* ((all-blocks (cons virtual-block-index reachable-blocks))
	     (blocks-len (length all-blocks))
	     (bits-num (1- (expt 2 blocks-len))))
	;; fill identity pdoms
	(do ((ab all-blocks (cdr ab))
	     (index 0 (1+ index)))
	    ((null ab))
	  (setf (gethash (car ab) identity-pdoms) (ash 1 index)))
	(dolist (b (cssa::lambda-ssa-blocks lambda-ssa))
	  (setf (gethash (cssa::ssa-block-index b) pdom)
		bits-num))
	(let ((pds (build-post-dominators-helper reachable-blocks pdom identity-pdoms lambda-ssa))
	      (doms-map (make-hash-table)))
	  (maphash (lambda (k v)
		     (let ((dominators nil)
			   (index 0))
		       (dolist (rb all-blocks)
			 (when (= (ldb (byte 1 index) v) 1)
			   (when (and (/= rb virtual-block-index)
				      (/= rb k))
			     (push rb dominators)))
			 (incf index))
		       (setf (gethash k doms-map) (reverse dominators))))
		   pds)
	  doms-map)))))

;;; immediate pdom is just a post dom that has most post dominators (futher from the EXIT block, most post dominators)
(defun make-immediate-pdoms (pdoms)
  (let ((ipdoms (make-hash-table)))
    (maphash (lambda (k v)
	       (if v
		   (let ((ipdom (if (= 1 (length v))
				    (first v)
				    (first (sort v #'> :key (lambda (dom)
							      (length (gethash dom pdoms))))))))
		     (setf (gethash k ipdoms) ipdom))
		   (setf (gethash k ipdoms) nil)))
	     pdoms)
    ipdoms))

;;;Reverse Dominance Frontiers
(defun build-rdf (ipdoms lambda-ssa)
  (declare (optimize debug))
  (let ((rdf (make-hash-table)))
    (dolist (k (clcomp::hash-keys ipdoms))
      (setf (gethash k rdf) nil))
    (let ((blocks (clcomp::hash-keys ipdoms)))
      (dolist (bi blocks)
	(let* ((b (cssa::ssa-find-block-by-index lambda-ssa bi))
	       (successors (cssa::ssa-block-successors-indexes b)))
	  (when (> (length successors) 1)
	    (dolist (succ successors)
	      (let ((runner succ))
		(tagbody start
		   (when (and runner
			      (and (gethash bi ipdoms)
				   (/= runner (gethash bi ipdoms))))
		     (push bi (gethash runner rdf))
		     (setf runner (gethash runner ipdoms))
		     (go start)))))))))
    rdf))

(defun get-rdf (rdf block)
  (gethash block rdf))

(defstruct adce-live-set live new-live (added (make-hash-table)))

(defun als-add-live (als ir)
  (push ir (adce-live-set-live als))
  (setf (gethash (cssa::ssa-form-index ir) (adce-live-set-added als)) t))

(defun als-added-p (als ir)
  (etypecase ir
    (cssa::phi (gethash (cssa::phi-place ir) (adce-live-set-added als)))
    (cssa::ssa-form (gethash (cssa::ssa-form-index ir) (adce-live-set-added als)))))

(defun als-is-live (als ir)
  (gethash (cssa::ssa-form-index ir) (adce-live-set-added als)))

(defun als-add-new (als ir)
  (push ir (adce-live-set-new-live als))
  (etypecase ir
    (cssa::phi (setf (gethash (cssa::phi-place ir) (adce-live-set-added als)) t))
    (cssa::ssa-form (setf (gethash (cssa::ssa-form-index ir) (adce-live-set-added als)) t))))

(defun als-switch-live (als)
  (setf (adce-live-set-live als)
	(adce-live-set-new-live als))
  (setf (adce-live-set-new-live als) nil)
  (adce-live-set-live als))

(defun collect-live-inst (lambda-ssa als ssa-graph)
  (dolist (b (cssa::lambda-ssa-blocks lambda-ssa))
    (dolist (ssa (cssa::ssa-block-ssa b))
      (unless (ssa-graph-is-folded ssa ssa-graph)
	(typecase ssa
	  ((or cssa::lambda-entry cssa::ir1-ssa-fun-call cssa::ir1-ssa-mv-return cssa::ssa-vop)
	   (als-add-live als ssa))
	  ;; FIXME
	  ;; for now add IR1-SSA-RECEIVE-ARGUMENTS but we should actually split it into CHECK-ARGUMENTS and RECEIVE-ARGUMENTS
	  ;; so we can completely var binding in RECEIVE-ARGUMENTSA
	  (cssa::ir1-ssa-receive-arguments (als-add-live als ssa))
	  (otherwise)))))
  als)

(defun handle-rdfs (b rdf lambda-ssa)
  (let ((live-instr nil)
	(rdfsb (get-rdf rdf b)))
    (dolist (rbi rdfsb)
      (let* ((rb (cssa::ssa-find-block-by-index lambda-ssa rbi))
	     (if-instr (first  (cssa::ssa-block-ir-last-cons rb))))
	(assert (cssa::ssa-if-p if-instr))
	(push if-instr live-instr)))
    live-instr))

(defun phi-pred-block-maybe-branch (bi lambda-ssa)
  (let ((block (cssa::ssa-find-block-by-index bi lambda-ssa)))
    (assert block)
    (let ((maybe-if (first (cssa::ssa-block-ir-last-cons block))))
      (when (cssa::ssa-if-p maybe-if)
	maybe-if))))

(defun propagate-live (lambda-ssa als rdf ssa-graph sink-sccs-block)
  (declare (optimize debug))
  (let ((live-blocks (make-hash-table)))
    (dolist (sb sink-sccs-block)
      (unless (gethash sb live-blocks)
	(setf (gethash sb live-blocks) t)
	;; RDF block handling
	(dolist (instr (handle-rdfs sb rdf lambda-ssa))
	  (als-add-new als instr))))
    (tagbody start
       (dolist (ir (adce-live-set-live als))
	 (etypecase ir
	   (cssa::phi
	    (unless (cssa::get-phi-place-reduced-value (cssa::phi-place ir))
	      (let ((operand-blocks (cssa::phi-operands-blocks ir)))
		(dolist (ob operand-blocks)
		  (unless (gethash ob live-blocks)
		    (setf (gethash ob live-blocks) t)
		    ;; RDF block handling
		    (dolist (instr (handle-rdfs ob rdf lambda-ssa))
		      (als-add-new als instr))
		    ;; if predecessor block has branch instruction (SSA-IF) we need to mark it live
		    (let ((if-instr (phi-pred-block-maybe-branch ob lambda-ssa)))
		      (when (and if-instr
				 (not (als-added-p als if-instr)))
			(als-add-new als if-instr))))))))
	   (cssa::ssa-form-rw
	    (let* ((rws (cssa::ssa-form-rw-reads-writes ir))
		   (reads (mapcar #'get-place (first rws)))
		   (ir-block (ssa-graph-get-ir-block-index ssa-graph ir)))
	      (unless (gethash ir-block live-blocks)
		(setf (gethash ir-block live-blocks) t)
		;; RDF block handling
		(dolist (instr (handle-rdfs ir-block rdf lambda-ssa))
		  (als-add-new als instr )))
	      (dolist (r reads)
		(when (cssa::named-place-p r)
		  (let ((r-def-ir (ssa-graph-get-def ssa-graph r)))
		    (unless (als-added-p als r-def-ir)
		      (als-add-new als r-def-ir)))))))
	   (cssa::lambda-entry
	    (let* ((ir-block (ssa-graph-get-ir-block-index ssa-graph ir)))
	      (unless (gethash ir-block live-blocks)
		(setf (gethash ir-block live-blocks) t))))))
       (when (als-switch-live als)
	 (go start)))
    (values als live-blocks)))

(defun find-first-live-ipdom (start-block live-blocks ipdoms)
  (let ((start-index start-block))
    (tagbody start
       (let ((ipdom (gethash start-index ipdoms)))
	 (assert ipdom)
	 (if (gethash ipdom live-blocks)
	     (return-from find-first-live-ipdom ipdom)
	     (progn
	       (setf start-index ipdom)
	       (go start)))))))

(defun adce-rewrite (lambda-ssa als ssa-graph ipdoms live-blocks)
  (declare (optimize debug))
  (let ((new-blocks nil))
    (dolist (b (cssa::lambda-ssa-blocks lambda-ssa))
      (when (gethash (cssa::ssa-block-index b) live-blocks)
	(let ((ssa (cssa::ssa-block-ssa b))
	      (last-instr (first (cssa::ssa-block-ir-last-cons b)))
	      (block-index (cssa::ssa-block-index b))
	      (succ (cssa::ssa-block-succ b))
	      (cond-jump (cssa::ssa-block-cond-jump b))
	      (uncond-jump (cssa::ssa-block-uncond-jump b)))
	  (setf (cssa::ssa-block-ssa b) nil)
	  (setf (cssa::ssa-block-ir-last-cons b) nil)
	  (dolist (ir ssa)
	    (when (als-is-live als ir)
	      (cssa::emit-ssa-ir ir b)))
	  (when (> (length (cssa::ssa-block-successors-indexes b)) 1)
	    (assert (cssa::ssa-if-p last-instr))
	    (unless (als-is-live als last-instr)
	      (let* ((live-ipdom (find-first-live-ipdom block-index live-blocks ipdoms)))
		;; FIXME, maybe ipdom is fall through block so we don't need JUMP ?
		(setf (cssa::ssa-block-uncond-jump b) live-ipdom)
		(setf (cssa::ssa-block-succ b) nil)
		(setf (cssa::ssa-block-cond-jump b) nil)
		;; FIXME, maybe we need to create a lable
		;; (cssa::emit-ssa-ir (cssa::make-ssa-go :label 'FIXME)
		)))
	  ;; FIXME, we need to rewrite SSA-IF and SSA-GO instructions also
	  (when (and succ (not (gethash succ live-blocks)))
	    (setf (cssa::ssa-block-succ b) (find-first-live-ipdom succ live-blocks ipdoms)))
	  (when (and cond-jump (not (gethash cond-jump live-blocks)))
	    (setf (cssa::ssa-block-succ b) (find-first-live-ipdom cond-jump live-blocks ipdoms)))
	  (when (and uncond-jump (not (gethash uncond-jump live-blocks)))
	    (setf (cssa::ssa-block-succ b) (find-first-live-ipdom uncond-jump live-blocks ipdoms))))
	(push b new-blocks)))
    (setf (cssa::lambda-ssa-blocks lambda-ssa) (reverse new-blocks))))

(defun do-adce (lambda-ssa ssa-graph)
  (declare (optimize debug))
  (let* ((ssa-graph (or ssa-graph (init-ssa-graph lambda-ssa)))
	 (block-indexes (mapcar #'cssa::ssa-block-index (cssa::lambda-ssa-blocks lambda-ssa)))
	 (term-blocks (remove-if-not #'cssa::ssa-block-exit (cssa::lambda-ssa-blocks lambda-ssa)))
	 (virt-exit-block-index (1+ (apply #'max block-indexes)))
	 (virtual-exit-block (make-virtual-exit-block virt-exit-block-index term-blocks lambda-ssa))
	 (blocks-succ-map (build-successors-map lambda-ssa))
	 (sccs (cssa::compute-scc blocks-succ-map block-indexes))
	 (sink-sccs (find-sink-sccs sccs blocks-succ-map))
	 ;; exit nodes will create single node SCC, remove it
	 (sink-sccs (remove-if (lambda (scc)
				 (and (= 1 (length scc))
				      (find (first scc) term-blocks :key #'cssa::ssa-block-index)))
			       sink-sccs))
	 (sink-sccs-block (mapcar #'first sink-sccs))
	 (_ (connect-sccs-to-exit sink-sccs-block lambda-ssa virt-exit-block-index))
	 (pdoms (build-post-dominators lambda-ssa virtual-exit-block))
	 (ipdoms (make-immediate-pdoms pdoms))
	 (rdf (build-rdf ipdoms lambda-ssa))
	 (als (collect-live-inst lambda-ssa (make-adce-live-set) ssa-graph)))
    (declare (ignore _))
    (multiple-value-bind (als live-blocks) (propagate-live lambda-ssa als rdf ssa-graph sink-sccs-block)
      ;; (maphash (lambda (k v)
      ;; 		 (print (list 'block k 'dominators v)))
      ;; 	       pdoms)
      ;; (maphash (lambda (k v)
      ;; 		 (print (list 'block k 'immediate-dominator v)))
      ;; 	       ipdoms)
      ;; (maphash (lambda (k v)
      ;; 		 (print (list 'block k 'rdf v)))
      ;; 	       rdf)
      (adce-rewrite lambda-ssa als ssa-graph ipdoms live-blocks)
      ;; remove fake exit block
      (dolist (b (remove-if-not #'cssa::ssa-block-exit (cssa::lambda-ssa-blocks lambda-ssa)))
	(setf (cssa::ssa-block-succ b) nil))
      ;; remove fake exit block from sink sccs
      (disconnect-sccs-from-exit sink-sccs-block lambda-ssa virt-exit-block-index))))

;;; TODO
;;; GVN

#+nil 
(cssa::clcomp-compile nil '(lambda ()
			    (let ((a t)
				  (b nil))
			      (if a
				  (setf b 1)
				  (setf b 2))
			      b)))

#+nil
(defun test1 ()
  (let ((nodes (list 0 1 2 3 4 5 6 7 8 9))
	(s (make-hash-table)))
    (setf (gethash 0 s) (list 1 4))
    (setf (gethash 1 s) (list 2))
    (setf (gethash 2 s) (list 1 3))
    (setf (gethash 3 s) (list))
    (setf (gethash 4 s) (list 5 6))
    (setf (gethash 5 s) (list 6))
    (setf (gethash 6 s) (list 5))
    (setf (gethash 7 s) (list 7))
    (setf (gethash 8 s) (list 9))
    (setf (gethash 9 s) (list 8))
    (let ((sccs (cssa::compute-scc s nodes)))
      (print sccs)
      (find-sink-sccs sccs s))))


#+nil
(cssa::clcomp-compile nil '(lambda ()  (declare (optimize (speed 3)))
			    (let ((a t) (c nil)
				  (b nil))
			      (if a
				  (if c 
				      (setf b 1)
				      (setf b 2))
				  (if c
				      (setf b 3)
				      (setf b 4)))
			      b)))

