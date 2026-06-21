;; Bootstrap — load everything in CL-USER first
(require :asdf)
(asdf:load-system :fiveam)
(asdf:load-system :touchtoy :force t)

(defpackage #:touchtoy-tests
  (:use #:cl #:5am #:touchtoy)
  (:export #:run-tests))

(in-package #:touchtoy-tests)

(defvar *points*
  (let ((pt (lambda (x y) (make-point :x (coerce x 'double-float) :y (coerce y 'double-float))))
        (cx 300d0) (cy 300d0) (r 80d0))
    `(:line-e       ,(loop for i from 0 below 50 collect (funcall pt (+ 100 i 2d0) 200))
      :line-n       ,(loop for i from 0 below 50 collect (funcall pt 300 (- 400 i 2d0)))
      :corner-ne    ,(loop for i from 0 below 50 collect (funcall pt (+ 100 i 2d0) (- 400 i 2d0)))
      :circle       ,(loop for i from 0 below 70 for a = (* 2d0 pi (/ i 69))
                            collect (funcall pt (+ cx (* r (cos a))) (+ cy (* r (sin a)))))
      :3/4-circle   ,(loop for i from 0 below 70 for a = (* 1.5d0 pi (/ i 69))
                            collect (funcall pt (+ cx (* r (cos a))) (+ cy (* r (sin a)))))
      :half-circle  ,(loop for i from 0 below 70 for a = (* 1d0 pi (/ i 69))
                           collect (funcall pt (+ cx (* r (cos a))) (+ cy (* r (sin a)))))
      :scratch-line ,(let* ((out (loop for i from 0 below 40 collect (funcall pt 200 (- 500 (* i 2.5d0)))))
                            (back (loop for i from 0 below 40 collect (funcall pt 200 (+ 400 (* i 2.5d0))))))
                       (append out back))
      :scratch-corner ,(let* ((R 100d0) (n 40)
                              (out (loop for i from 0 below n for a = (* 0.5d0 pi (/ i (1- n)))
                                         collect (funcall pt (+ cx (* R (sin a))) (- cy (* R (cos a))))))
                              (back (loop for i from 0 below n for a = (* 0.5d0 pi (- 1d0 (/ i (1- n))))
                                          collect (funcall pt (+ cx (* R (sin a))) (- cy (* R (cos a)))))))
                         (append out back))
      :half-scratch ,(let* ((R 100d0)
                            (out (loop for i from 0 below 30 for a = (* 0.5d0 pi (/ i 29))
                                       collect (funcall pt (+ cx (* R (sin a))) (- cy (* R (cos a))))))
                            (back (loop for i from 0 below 25 for a = (* 0.5d0 pi (- 1d0 (/ i 29)))
                                        collect (funcall pt (+ cx (* R (sin a))) (- cy (* R (cos a)))))))
                       (append out back)))))

(defun classify-key (key)
  (classify (make-stroke :points (getf *points* key) :finger 0 :start 0 :end 1000000)))

(defun first-type (key)
  (type-of (car (classify-key key))))

(def-suite* touchtoy-tests)

(test dot
  (is (typep (car (classify-key :line-e)) 'line) nil)
  (is (typep (car (classify
                   (make-stroke :points (list (make-point :x 100d0 :y 200d0)
                                              (make-point :x 101d0 :y 201d0))
                                :finger 0 :start 0 :end 1)))
              'dot)))

(test line-cardinal
  (is (eql 'line (first-type :line-e)))
  (is (eq :e (gesture-direction (car (classify-key :line-e)))))
  (is (eql 'line (first-type :line-n)))
  (is (eq :n (gesture-direction (car (classify-key :line-n))))))

(test corner-diagonal
  (is (eql 'corner (first-type :corner-ne)))
  (is (eq :ne (gesture-direction (car (classify-key :corner-ne))))))

(test circle
  (is (eql 'circle (first-type :circle)))
  (is (eql 'circle (first-type :3/4-circle))))

(test half-circle-is-line
  (is (eql 'line (first-type :half-circle))))

(test scratch
  (is (eql 'scratch (first-type :scratch-line)))
  (is (eql 'scratch (first-type :scratch-corner))))

(test half-scratch
  (is (eql 'half-scratch (first-type :half-scratch))))

(defun run-tests ()
  (run! 'touchtoy-tests))
