(defknown (+ -)
    ((&rest number) number)
  (foldable flushable movable))

(defknown (list)
    ((&rest t) t)
  (movable flushable))

(defknown (cons)
    ((t t) cons)
  (movable flushable))
