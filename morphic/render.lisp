(in-package #:touchtoy-morphic)

;;; Trial's scene storage is not a painter's order (removal can reorder it).
;;; Rendering must follow the same owner/submorph order used by hit-testing.
(define-shader-pass morphic-render-pass (trial:render-pass) ())
(defmethod trial:sort-frame ((pass morphic-render-pass) frame)
  (let ((ranks (make-hash-table :test 'eq)) (roots nil) (rank 0))
    (loop for (object . program) across frame do
      (when (typep object 'morph-mixin)
        (let ((root (loop for node = object then (owner node) while (owner node) finally (return node))))
          (pushnew root roots :test #'eq))))
    (dolist (root (nreverse roots))
      (map-morphs-including-self (lambda (m) (setf (gethash m ranks) (incf rank))) root))
    (stable-sort frame #'< :key (lambda (entry) (gethash (car entry) ranks -1)))))
(defmethod trial:render-frame :around ((pass morphic-render-pass) frame)
  (trial:with-pushed-features
    (trial:disable-feature :depth-test)
    (trial:enable-feature :blend)
    (call-next-method)))
