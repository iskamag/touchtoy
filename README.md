# touchtoy

Gesture language interpreter from [`pre-spec.txt`](pre-spec.txt). Input via evdev
directly from `/dev/input/eventN`, or mouse fallback. Gestures are CLOS objects
fed into a rule matcher.

## Run

```lisp
(asdf:load-system :touchtoy)

(touchtoy:start-touchpad-monitor)               ; terminal gesture printer
(touchtoy:start-touchpad-canvas)                ; swap-on-scratch demo + water ripples
(touchtoy:start-touchpad-monitor :grab t)       ; exclusive grab
(touchtoy:start-touchpad-canvas :use-water nil) ; no ripples

(touchtoy:start-monitor)                        ; mouse fallback
(touchtoy:start-canvas)
```

ESC quits. Need `input` group for `/dev/input/eventN` access.

## Tests

```lisp
(asdf:load-system :touchtoy)
(load "tests/test-classifier.lisp")
(touchtoy-tests:run-tests)
```

## Gesture types

CLOS classes: `dot`, `line`, `corner`, `circle`, `scratch`, `half-scratch`,
`expand`, `shrink`, `modifier`. Protocol: `gesture-kind`, `gesture-direction`,
`gesture-from`, `gesture-to`, `gesture-bbox`, `gesture-inner`.

Stationary fingers produce `modifier` tokens carrying screen position —
second hand as spatial context.

## Rules

```lisp
(defrule name context pattern lambda-list &body body)
```

Pattern items: `:keyword` (exact match), `(var keyword)` (typed bind), `var` (bind any).

```lisp
(defrule swap :canvas ((a :tap-object) (b :tap-object) :scratch) (ga gb gs)
  (declare (ignore gs))
  (rotatef (tt-object-x (cdr ga)) (tt-object-x (cdr gb))))
```

Rules tried longest-pattern-first. Buffer held while prefix of some rule exists.

## Architecture

```
src/stroke.lisp     — geometry, classifier, gesture classes, protocol
src/language.lisp   — rule registry, pattern matcher, buffer
src/input.lisp      — finger tracking, modifier detection, emit
src/evdev.lisp      — raw evdev / CFFI
src/water.lisp      — ripple simulation
src/ui.lisp         — drawing helpers, gesture->string
apps/monitor.lisp   — mouse debug app
apps/canvas.lisp    — mouse swap demo
apps/touchpad.lisp  — touchpad-driven versions
```
