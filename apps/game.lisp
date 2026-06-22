(in-package #:touchtoy)

;;; ============================================================
;;; JESTURE: Sigil Duel
;;;
;;; A real-time sigil-dueling card game for a laptop touchpad.  You vs the
;;; Jester.  Your spellbook is a row of cards along the bottom; each card is a
;;; SIGIL (a sequence of gestures).  Draw a card's sigil to cast it.  No precise
;;; taps required: everything is direction, shape, scratch, multitouch and a
;;; held modifier.
;;;
;;; This app is the stress test for the whole framework:
;;;   * gesture LANGUAGE: sigils are sequences fed through the rule engine,
;;;     resolved with a chord timeout (emacs-style key sequences).
;;;   * SPEED: energy regenerates in real time and the Jester casts on its own
;;;     clock, so you must act live.
;;;   * LIVENESS: two-finger pan scrolls the book and pinch charges, streamed
;;;     while your fingers are still down (not on lift).
;;;   * ZONES + MODIFIER: a held finger in the bottom-left corner is GUARD
;;;     (the spec's reserved global corner).
;;;   * MULTITOUCH: expand = AMPLIFY the next cast, shrink = SURGE energy.
;;; Cards are drawn AS their sigils (no text/font dependency); the card *is* the
;;; glyph you must draw.
;;; ============================================================

(defstruct gcard id name pattern cost type power color cooldown)

(defparameter *spellbook*
  (list
   (make-gcard :id :jab     :name "Jab"     :pattern '(:line)            :cost 1 :type :attack  :power 2 :color '(235 95 60)  :cooldown 350)
   (make-gcard :id :arc     :name "Arc"     :pattern '(:corner)          :cost 1 :type :attack  :power 2 :color '(235 150 60) :cooldown 500)
   (make-gcard :id :ward    :name "Ward"    :pattern '(:circle)          :cost 2 :type :ward    :power 5 :color '(80 165 235) :cooldown 1500)
   (make-gcard :id :pierce  :name "Pierce"  :pattern '(:half-scratch)    :cost 2 :type :pierce  :power 4 :color '(205 80 205) :cooldown 1200)
   (make-gcard :id :reverse :name "Reverse" :pattern '(:scratch)         :cost 3 :type :counter :power 0 :color '(240 220 90) :cooldown 1500)
   (make-gcard :id :nova    :name "Nova"    :pattern '(:corner :line)    :cost 4 :type :attack  :power 6 :color '(240 120 200):cooldown 2500)))

(defparameter *jester-moves*
  '((:claw "Claw"  3 (240 120 120))
    (:gaze "Gaze"  4 (200 120 240))
    (:hex  "Hex"   5 (240 90  90))))

(defparameter *chord-ms* 480 "Idle time before a partial incantation resolves.")
(defparameter *max-hp* 20)
(defparameter *max-energy* 10)

(defclass game-app ()
  ((width   :reader game-w :initarg :width  :initform 900)
   (height  :reader game-h :initarg :height :initform 620)
   (session :accessor session :initform nil)
   (water   :accessor game-water :initform nil)
   ;; combat state
   (player-hp :accessor player-hp :initform *max-hp*)
   (jester-hp :accessor jester-hp :initform *max-hp*)
   (shield    :accessor shield    :initform 0)
   (energy    :accessor energy    :initform 4)
   (last-regen :accessor last-regen :initform 0)
   (amplify-until :accessor amplify-until :initform 0)
   (surge-ready   :accessor surge-ready   :initform 0)
   (guard-until   :accessor guard-until   :initform 0)
   (cooldowns :accessor cooldowns :initform (make-hash-table))
   ;; jester
   (jester-next   :accessor jester-next   :initform 0)
   (jester-attack :accessor jester-attack :initform nil) ; plist or nil
   ;; ui / liveness
   (book-scroll :accessor book-scroll :initform 0d0)
   (pending     :accessor pending     :initform nil)  ; kinds of in-progress sigil
   (last-emit   :accessor last-emit   :initform 0)
   (effects     :accessor effects     :initform nil)  ; floating rings
   (shake       :accessor shake       :initform 0d0)
   (flash       :accessor game-flash  :initform nil)  ; (r g b until)
   (banner      :accessor banner      :initform nil)  ; (text-color until)
   (over        :accessor game-over   :initform nil)))

(defun now-ms (app) (declare (ignore app)) (sdl2:get-ticks))

(defun reset-game (app)
  (setf (player-hp app) *max-hp* (jester-hp app) *max-hp* (shield app) 0
        (energy app) 4 (last-regen app) (now-ms app)
        (amplify-until app) 0 (surge-ready app) 0 (guard-until app) 0
        (jester-next app) (+ (now-ms app) 2600) (jester-attack app) nil
        (effects app) nil (shake app) 0d0 (game-flash app) nil
        (banner app) nil (game-over app) nil (pending app) nil)
  (clrhash (cooldowns app))
  (reset-buffer))

;;; ============================================================
;;; Effects
;;; ============================================================

(defun spawn-ring (app x y color &optional (r0 8d0))
  (push (list :x x :y y :born (now-ms app) :color color :r0 r0) (effects app)))

(defun do-flash (app r g b &optional (ms 130))
  (setf (game-flash app) (list r g b (+ (now-ms app) ms))))

(defun add-shake (app amt) (setf (shake app) (min 26d0 (+ (shake app) amt))))

(defun show-banner (app color ms) (setf (banner app) (list color (+ (now-ms app) ms))))

;;; ============================================================
;;; Combat logic
;;; ============================================================

(defun amplified-p (app) (< (now-ms app) (amplify-until app)))

(defun cooldown-ready-p (app card)
  (>= (now-ms app) (gethash (gcard-id card) (cooldowns app) 0)))

(defun damage-jester (app amount color)
  (setf (jester-hp app) (max 0 (- (jester-hp app) amount)))
  (spawn-ring app (* 0.5 (game-w app)) 86d0 color (+ 8d0 (* 4 amount)))
  (add-shake app (+ 4 amount))
  (when (<= (jester-hp app) 0)
    (setf (game-over app) :win) (show-banner app '(120 240 150) 999999)))

(defun damage-player (app amount color)
  (let* ((guard (if (< (now-ms app) (guard-until app)) 0.5d0 1.0d0))
         (raw   (max 0 (- amount (shield app))))
         (dmg   (round (* raw guard))))
    (setf (shield app) (max 0 (- (shield app) amount)))
    (setf (player-hp app) (max 0 (- (player-hp app) dmg)))
    (spawn-ring app (* 0.5 (game-w app)) (- (game-h app) 70d0) color (+ 8d0 (* 4 dmg)))
    (do-flash app 180 40 40 150) (add-shake app (+ 5 dmg))
    (when (<= (player-hp app) 0)
      (setf (game-over app) :lose) (show-banner app '(240 90 90) 999999))))

(defun fizzle (app)
  (do-flash app 90 90 110 90) (show-banner app '(150 150 170) 350))

(defun cast-card (app card &rest gestures)
  (declare (ignore gestures))
  (when (game-over app) (return-from cast-card))
  (unless (and (cooldown-ready-p app card) (>= (energy app) (gcard-cost card)))
    (fizzle app) (return-from cast-card))
  (decf (energy app) (gcard-cost card))
  (setf (gethash (gcard-id card) (cooldowns app))
        (+ (now-ms app) (gcard-cooldown card)))
  (let* ((amp (and (amplified-p app) (member (gcard-type card) '(:attack :pierce))))
         (power (if amp (* 2 (gcard-power card)) (gcard-power card))))
    (when amp (setf (amplify-until app) 0))   ; consume amplify
    (ecase (gcard-type card)
      ((:attack :pierce)
       (damage-jester app power (gcard-color card))
       (show-banner app (gcard-color card) 400))
      (:ward
       (setf (shield app) (min 12 (+ (shield app) power)))
       (spawn-ring app (* 0.5 (game-w app)) (- (game-h app) 70d0) (gcard-color card) 30d0)
       (show-banner app (gcard-color card) 400))
      (:counter
       (let ((atk (jester-attack app)))
         (if atk
             (progn                                   ; reflect the telegraphed spell
               (damage-jester app (getf atk :power) (gcard-color card))
               (setf (jester-attack app) nil)
               (show-banner app (gcard-color card) 600))
             (progn (setf (shield app) (min 12 (+ (shield app) 2)))
                    (show-banner app (gcard-color card) 300))))))))

(defun jester-think (app)
  (let ((t0 (now-ms app)))
    (cond
      ((game-over app))
      ;; resolve a telegraphed attack whose timer expired
      ((and (jester-attack app) (>= t0 (getf (jester-attack app) :deadline)))
       (let ((a (jester-attack app)))
         (damage-player app (getf a :power) (getf a :color))
         (setf (jester-attack app) nil
               (jester-next app) (+ t0 (+ 2400 (random 1800))))))
      ;; start a new telegraph
      ((and (null (jester-attack app)) (>= t0 (jester-next app)))
       (destructuring-bind (id name power color) (nth (random (length *jester-moves*)) *jester-moves*)
         (declare (ignore id))
         (setf (jester-attack app)
               (list :name name :power power :color color
                     :deadline (+ t0 2600) :born t0)))))))

(defun regen-energy (app)
  (loop while (and (< (energy app) *max-energy*)
                   (>= (- (now-ms app) (last-regen app)) 1000))
        do (incf (energy app)) (incf (last-regen app) 1000)))

(defun game-tick (app)
  "Per-frame logic update."
  (unless (game-over app)
    (regen-energy app)
    (jester-think app)
    ;; chord timeout: resolve a partial incantation that has gone quiet
    (when (and (pending app) (>= (- (now-ms app) (last-emit app)) *chord-ms*))
      (flush-buffer :game)
      (setf (pending app) nil)))
  ;; decay shake
  (setf (shake app) (* (shake app) 0.86d0))
  ;; cull old effects
  (setf (effects app)
        (remove-if (lambda (e) (> (- (now-ms app) (getf e :born)) 600)) (effects app))))

;;; ============================================================
;;; Gesture -> game (discrete + live + multitouch + modifier)
;;; ============================================================

(defun zone-of (app x y)
  "Coarse screen zone (no precise taps; zones at most)."
  (let ((w (game-w app)) (h (game-h app)))
    (cond ((and (< x (* 0.28 w)) (> y (* 0.72 h))) :bottom-left)  ; reserved global
          ((< y (* 0.33 h)) :top)
          ((> y (* 0.67 h)) :bottom)
          (t :mid))))

(defun install-game-rules (app)
  (clear-rules :game)
  (dolist (card *spellbook*)
    (register-rule (gcard-id card) :game (gcard-pattern card)
                   (let ((c card)) (lambda (&rest gs) (apply #'cast-card app c gs)))
                   :priority (length (gcard-pattern card)))))

(defun game-handle-tokens (app tokens)
  "Route a freshly-emitted token list: multitouch & modifiers act directly,
   drawn glyphs feed the sigil language."
  (when (game-over app)
    ;; a big circle restarts
    (when (find :circle tokens :key #'gesture-kind) (reset-game app))
    (return-from game-handle-tokens))
  (dolist (g tokens)
    (case (gesture-kind g)
      (:expand (setf (amplify-until app) (+ (now-ms app) 2600))
               (show-banner app '(240 220 120) 500))
      (:shrink (when (>= (now-ms app) (surge-ready app))
                 (setf (energy app) (min *max-energy* (+ (energy app) 3))
                       (surge-ready app) (+ (now-ms app) 5000))
                 (show-banner app '(120 230 240) 500)))
      (:pan (incf (book-scroll app)
                  (if (member (gesture-direction g) '(:w :nw :sw)) -60d0 60d0)))
      (:modifier (when (eq (zone-of app (first (modifier-position g))
                                    (second (modifier-position g))) :bottom-left)
                   (setf (guard-until app) (+ (now-ms app) 1500))
                   (show-banner app '(150 200 255) 400)))
      (otherwise (feed-gesture g :game))))
  ;; reflect the live incantation buffer for display
  (setf (pending app) (mapcar #'gesture-kind *buffer*)
        (last-emit app) (now-ms app)))

(defun game-handle-live (app event)
  "Live channel: 2-finger scroll/pinch.  Returns T to consume the stroke."
  (case (first event)
    (:scroll (incf (book-scroll app) (third event)) nil)  ; dx
    (:pinch  (when (> (second event) 1.0d0)                ; spread = charge a little
               (when (>= (now-ms app) (surge-ready app))
                 nil))
             nil)
    (:drag nil)
    (t nil)))

;;; ============================================================
;;; Rendering: cards drawn AS their sigils, no fonts
;;; ============================================================

(defun rfill (rend x y w h r g b &optional (a 255))
  (sdl2:set-render-draw-color rend r g b a)
  (sdl2:render-fill-rect rend (sdl2:make-rect (round x) (round y) (round w) (round h))))

(defun rrect (rend x y w h r g b)
  (sdl2:set-render-draw-color rend r g b 255)
  (sdl2:render-draw-rect rend (sdl2:make-rect (round x) (round y) (round w) (round h))))

(defun gline (rend x1 y1 x2 y2 r g b)
  (sdl2:set-render-draw-color rend r g b 255)
  (sdl2:render-draw-line rend (round x1) (round y1) (round x2) (round y2)))

(defun garc (rend cx cy rad a0 a1 r g b)
  (let ((n 18) (px nil) (py nil))
    (dotimes (i (1+ n))
      (let* ((a (+ a0 (* (- a1 a0) (/ i n))))
             (x (+ cx (* rad (cos a)))) (y (+ cy (* rad (sin a)))))
        (when px (gline rend px py x y r g b))
        (setf px x py y)))))

(defun draw-glyph (rend cx cy s kind rr gg bb)
  "Draw a small icon for a gesture KIND centered at (cx,cy), half-size S."
  (case kind
    (:line (gline rend (- cx s) cy (+ cx s) cy rr gg bb)
           (gline rend (+ cx s) cy (+ cx (* s 0.4)) (- cy (* s 0.4)) rr gg bb)
           (gline rend (+ cx s) cy (+ cx (* s 0.4)) (+ cy (* s 0.4)) rr gg bb))
    (:corner (garc rend (- cx (* s 0.2)) (+ cy (* s 0.5)) (* s 1.1) (* -0.5 pi) 0d0 rr gg bb))
    (:circle (draw-circle-outline rend (round cx) (round cy) (round s) rr gg bb))
    (:half-scratch (gline rend (- cx s) (- cy s) cx (+ cy s) rr gg bb)
                   (gline rend cx (+ cy s) (+ cx s) (- cy s) rr gg bb))
    (:scratch (gline rend (- cx s) (+ cy s) cx (- cy s) rr gg bb)
              (gline rend cx (- cy s) (- cx (* s 0.3)) (- cy (* s 0.3)) rr gg bb)
              (gline rend cx (- cy s) (+ cx (* s 0.3)) (- cy (* s 0.3)) rr gg bb)
              (gline rend (- cx s) (+ cy s) (- cx (* s 0.3)) (+ cy (* s 0.3)) rr gg bb)
              (gline rend (- cx s) (+ cy s) (+ cx (* s 0.3)) (+ cy (* s 0.3)) rr gg bb))
    (:dot (fill-circle rend (round cx) (round cy) (round (* s 0.4)) rr gg bb))
    (t (draw-circle-outline rend (round cx) (round cy) (round (* s 0.6)) rr gg bb))))

(defun draw-bar (rend x y w h frac r g b)
  (rfill rend x y w h 30 30 40)
  (rfill rend x y (* w (max 0d0 (min 1d0 frac))) h r g b)
  (rrect rend x y w h 90 90 110))

(defun draw-pips (rend x y n filled r g b)
  (dotimes (i n)
    (let ((cx (+ x (* i 16))))
      (if (< i filled)
          (fill-circle rend (round cx) (round y) 5 r g b)
          (draw-circle-outline rend (round cx) (round y) 5 70 70 90)))))

(defun render-game (rend app)
  (let* ((w (game-w app)) (h (game-h app))
         (sx (round (- (random (1+ (round (shake app)))) (/ (shake app) 2))))
         (sy (round (- (random (1+ (round (shake app)))) (/ (shake app) 2))))
         (t0 (now-ms app)))
    (flet ((ox (x) (+ x sx)) (oy (y) (+ y sy)))
      ;; background flash
      (let ((fl (game-flash app)))
        (if (and fl (< t0 (fourth fl)))
            (sdl2:set-render-draw-color rend (first fl) (second fl) (third fl) 255)
            (sdl2:set-render-draw-color rend 14 14 22 255))
        (sdl2:render-clear rend))
      ;; --- Jester (top) ---
      (let ((jcx (ox (round (* 0.5 w)))))
        (fill-circle rend jcx (oy 60) 34 60 30 70)
        (draw-circle-outline rend jcx (oy 60) 34 200 140 220)
        (fill-circle rend (- jcx 12) (oy 54) 5 240 240 255)
        (fill-circle rend (+ jcx 12) (oy 54) 5 240 240 255)
        (garc rend jcx (oy 74) 12 0.15d0 (- pi 0.15d0) 240 200 220))
      (draw-bar rend (ox 40) (oy 18) (- w 80) 14 (/ (jester-hp app) (float *max-hp*)) 220 70 70)
      ;; --- Jester telegraphed attack ---
      (let ((a (jester-attack app)))
        (when a
          (let* ((frac (max 0d0 (/ (- (getf a :deadline) t0)
                                   (float (- (getf a :deadline) (getf a :born))))))
                 (col (getf a :color)))
            (draw-circle-outline rend (ox (round (* 0.5 w))) (oy 150) (round (+ 22 (* 40 frac)))
                                 (first col) (second col) (third col))
            (draw-glyph rend (ox (round (* 0.5 w))) (oy 150) 18 :half-scratch
                        (first col) (second col) (third col))
            (draw-bar rend (ox (round (- (* 0.5 w) 90))) (oy 188) 180 8 frac
                      (first col) (second col) (third col)))))
      ;; --- in-progress incantation (the live buffer) ---
      (loop for k in (pending app) for i from 0
            do (draw-glyph rend (ox (+ 60 (* i 44))) (oy (round (* 0.5 h))) 14 k 240 230 120))
      ;; --- floating ring effects ---
      (dolist (e (effects app))
        (let* ((age (/ (- t0 (getf e :born)) 600d0))
               (col (getf e :color))
               (rad (round (+ (getf e :r0) (* age 60)))))
          (draw-circle-outline rend (ox (round (getf e :x))) (oy (round (getf e :y))) rad
                               (first col) (second col) (third col))))
      ;; --- live finger trails (the sigil being drawn) ---
      (when (session app)
        (maphash (lambda (f st) (declare (ignore f))
                   (loop for (p q) on (stroke-points st) while q
                         do (gline rend (ox (round (point-x p))) (oy (round (point-y p)))
                                   (ox (round (point-x q))) (oy (round (point-y q)))
                                   250 250 210)))
                 (active-strokes (session app))))
      ;; --- Player (bottom) ---
      (draw-bar rend (ox 40) (oy (- h 30)) (- w 80) 14 (/ (player-hp app) (float *max-hp*)) 90 200 110)
      (when (> (shield app) 0)
        (draw-bar rend (ox 40) (oy (- h 46)) (* (- w 80) (/ (shield app) 12.0)) 8 1d0 80 165 235))
      (draw-pips rend (ox 48) (oy (- h 62)) *max-energy* (energy app) 240 220 120)
      (when (amplified-p app)
        (draw-glyph rend (ox (- w 60)) (oy (- h 62)) 12 :line 240 220 120))
      ;; --- spellbook ---
      (let* ((cw 110) (ch 80) (gap 14)
             (total (* (length *spellbook*) (+ cw gap)))
             (x0 (+ (ox (round (/ (- w total) 2))) (round (book-scroll app)))))
        (loop for card in *spellbook* for i from 0
              for cx = (+ x0 (* i (+ cw gap)))
              for cy = (oy (- h 160))
              for ready = (cooldown-ready-p app card)
              for affordable = (>= (energy app) (gcard-cost card))
              do (destructuring-bind (r g b) (gcard-color card)
                   (rfill rend cx cy cw ch (if affordable 26 20) (if affordable 26 20) 34)
                   (rrect rend cx cy cw ch r g b)
                   (draw-glyph rend (+ cx (/ cw 2)) (+ cy 30) 18
                               (car (last (gcard-pattern card))) r g b)
                   ;; multi-gesture sigils: show the leading glyph small
                   (when (> (length (gcard-pattern card)) 1)
                     (draw-glyph rend (+ cx 22) (+ cy 18) 8 (first (gcard-pattern card)) r g b))
                   (draw-pips rend (+ cx 12) (+ cy ch -14) (gcard-cost card) (gcard-cost card) 200 200 120)
                   (unless ready
                     (let ((frac (min 1d0 (/ (- (gethash (gcard-id card) (cooldowns app) 0) t0)
                                             (float (gcard-cooldown card))))))
                       (rfill rend cx cy cw (* ch (max 0d0 frac)) 10 10 16 160))))))
      ;; --- guard zone hint (bottom-left reserved) ---
      (when (< t0 (guard-until app))
        (rrect rend (ox 6) (oy (- h 110)) 70 70 150 200 255))
      ;; --- banner / game over ---
      (let ((b (banner app)))
        (when (and b (< t0 (second b)))
          (destructuring-bind (r g b2) (first b)
            (rfill rend (ox (round (- (* 0.5 w) 4))) (oy (round (* 0.45 h))) 8 8 r g b2))))
      (when (game-over app)
        (let ((win (eq (game-over app) :win)))
          (rfill rend 0 (round (* 0.4 h)) w (round (* 0.2 h))
                 (if win 20 40) (if win 50 16) (if win 28 20) 220)
          (draw-glyph rend (round (* 0.5 w)) (round (* 0.5 h)) 30
                      (if win :circle :scratch)
                      (if win 120 240) (if win 240 90) (if win 150 90)))))))

;;; ============================================================
;;; Session wiring
;;; ============================================================

(defun make-game-session (app)
  (make-input-session
   :on-emit (lambda (tokens) (game-handle-tokens app tokens))
   :on-live (lambda (event) (game-handle-live app event))))

;;; ============================================================
;;; Entry points
;;; ============================================================

(defun start-touchpad-game (&key (width 900) (height 620)
                                 (device nil) (grab nil) (use-water t) (invert-y nil))
  "Play JESTURE: Sigil Duel on a laptop touchpad.  ESC quits."
  (let ((path (resolve-device device))
        (app (make-instance 'game-app :width width :height height)))
    (format t "~&JESTURE: Sigil Duel - using ~A~@[ (GRAB)~]~%" path grab)
    (format t "~&Draw a card's sigil to cast it. Scratch reflects the Jester. ~
               2-finger spread = AMPLIFY, pinch = SURGE. Hold bottom-left = GUARD.~%")
    (set-context :game)
    (install-game-rules app)
    (reset-buffer)
    (sdl2:with-init (:everything)
      (sdl2:with-window (win :title "JESTURE: Sigil Duel" :w width :h height :flags '(:shown))
        (sdl2:with-renderer (rend win :flags '(:accelerated :presentvsync))
          (setf (session app) (make-game-session app))
          (reset-game app)
          (let* ((water (and use-water (make-water-surface :dest-w width :dest-h height)))
                 (source (make-touchpad-source path (session app) width height
                                               :grab grab :water water :invert-y invert-y)))
            (setf (game-water app) water)
            (unwind-protect
                 (handler-case
                     (sdl2:with-event-loop (:method :poll)
                       (:quit () t)
                       (:keydown (:keysym k)
                        (when (sdl2:scancode= (sdl2:scancode-value k) :scancode-escape)
                          (sdl2:push-event :quit))
                        (when (sdl2:scancode= (sdl2:scancode-value k) :scancode-r)
                          (reset-game app)))
                       (:idle ()
                        (sdl2:delay 14)
                        (handler-case
                            (progn
                              (pump-touchpad source)
                              (maybe-emit (session app) (sdl2:get-ticks))
                              (game-tick app)
                              (render-game rend app)
                              (sdl2:render-present rend))
                          (error (e) (format *error-output* "~&idle: ~A~%" e)))))
                   (error (e) (format *error-output* "~&loop: ~A~%" e)))
              (when water (destroy-water-surface water))
              (close-touchpad source))))))))

(defun start-game (&key (width 900) (height 620))
  "Mouse/finger-fallback JESTURE (no real touchpad needed).  Multitouch and
   modifier features are unavailable via a mouse; sigil casting works.  ESC quits."
  (let ((app (make-instance 'game-app :width width :height height)))
    (set-context :game)
    (install-game-rules app)
    (reset-buffer)
    (sdl2:with-init (:everything)
      (sdl2:with-window (win :title "JESTURE: Sigil Duel (mouse)" :w width :h height :flags '(:shown))
        (sdl2:with-renderer (rend win :flags '(:accelerated :presentvsync))
          (setf (session app) (make-game-session app))
          (reset-game app)
          (sdl2:with-event-loop (:method :poll)
            (:quit () t)
            (:keydown (:keysym k)
             (when (sdl2:scancode= (sdl2:scancode-value k) :scancode-escape)
               (sdl2:push-event :quit))
             (when (sdl2:scancode= (sdl2:scancode-value k) :scancode-r) (reset-game app)))
            (:mousebuttondown (:button b :x x :y y :timestamp ts)
             (when (= b 1) (handle-down (session app) :mouse x y (* ts 1000))))
            (:mousemotion (:x x :y y :state st :timestamp ts)
             (when (logbitp 0 st) (handle-move (session app) :mouse x y (* ts 1000))))
            (:mousebuttonup (:button b :x x :y y :timestamp ts)
             (when (= b 1) (handle-up (session app) :mouse x y (* ts 1000))))
            (:idle ()
             (maybe-emit (session app) (sdl2:get-ticks))
             (game-tick app)
             (render-game rend app)
             (sdl2:render-present rend))))))))
