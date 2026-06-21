# touchtoy

A toy implementation of the gesture language.

Single-stroke primitives (`dot`, `line`, `corner`, `circle`, `scratch`) are
recognized from **raw touchpad input via evdev** (or mouse-drag as a
fallback) and fed into a small rule matcher that apps extend with their own
grammar. Three example apps are included.

The point is not to be a finished product; it is a sketch of the
*architecture* for the spec — input → stroke → gesture token → rule match →
action — with a real input backend that bypasses the desktop compositor
entirely.

## Running

```lisp
(asdf:load-system :touchtoy)
```

### Pick an app

```lisp
;; Touchpad-driven (reads /dev/input/eventN directly):
* (touchtoy:start-touchpad-monitor)            ; minimal — just prints gestures
* (touchtoy:start-touchpad-canvas)             ; swap-on-scratch demo
* (touchtoy:start-touchpad-monitor :grab t)    ; ALSO grabs (see "Grab safety" below)
* (touchtoy:start-touchpad-canvas :device "/dev/input/event6")  ; explicit device
* (touchtoy:start-touchpad-canvas :use-water nil)               ; turn off ripples

;; Mouse-drag fallback (useful on machines without a Linux touchpad):
* (touchtoy:start-monitor)
* (touchtoy:start-canvas)
```

ESC quits any window. The touchpad-driven apps print the device they're
using and its X/Y range on startup.

### Grab safety

**By default the touchpad apps do NOT grab the device** — the touchpad keeps
moving your cursor while you test, and the gesture events are read in
parallel. This is safe: a crash leaves nothing in a bad state.

If you want KWin/Plasma gestures to NOT fire (so you can test 3-finger
movements, etc.), pass `:grab t`. Then the device is `EVIOCGRAB`'d: only our
process sees events, the cursor stops moving, and Plasma's shortcuts cannot
fire for the duration.

**If something goes wrong while grabbed**, the app's `unwind-protect`
releases the grab on any normal error or ESC. If the SBCL process is killed
(e.g. `kill -9` from another terminal), the kernel closes the fd and the
grab is released automatically when the last reference goes away.

If the touchpad ever feels "stuck" after a misbehaving run:

```sh
# 1. Kill any lingering SBCL processes that might be holding the device:
$ pkill -f "sbcl.*touchtoy"
# 2. If still stuck, reattach the driver:
$ sudo modprobe -r i2c_hid_acpi && sudo modprobe i2c_hid_acpi
# 3. Or just reboot.
```

### Permissions

You need read access to `/dev/input/eventN`. Check:

```sh
$ groups | tr ' ' '\n' | grep input    # is 'input' in your groups?
$ ls -l /dev/input/event6              # group should be 'input' and rw-
```

If not, add yourself to the `input` group:
```sh
$ sudo usermod -aG input $USER
# log out and back in
```

## The compositor question — actually solved

You asked about Wayland compositors being uncooperative (Plasma's 3-finger
swipe grabbing desktop switch).

The touchpad-driven apps read `/dev/input/eventN` **directly via evdev**, not
through `libinput` or `wl_touch`. With `:grab t` the device is
`EVIOCGRAB`'d, which means:

- The kernel queues touch events **only for us**.
- `libinput` / KWin / Plasma **never see them** — their global gestures
  cannot fire.
- We get raw multitouch frames (Type-B protocol: per-slot tracking IDs,
  positions).
- ESC or window-close → close-device releases the grab.

With the default `:grab nil`, both sides see events — useful if you want to
keep using the touchpad as a pointer while testing gesture detection.

## Extending the language

```lisp
(defrule name context pattern lambda-list &body body)
```

`pattern` is a list of pattern items, one per gesture in the sequence:

| pattern item     | meaning                                    |
|------------------|--------------------------------------------|
| `:keyword`       | exact gesture type, no binding             |
| `(var keyword)`  | type-matched, binds `var` to the gesture   |
| `var`            | matches any gesture, binds                 |

The lambda-list receives **one positional arg per pattern position** (so the
arg count must equal the pattern length; use `(declare (ignore ...))` for
don't-care positions):

```lisp
(defrule swap :touchpad
    ((a :tap-object) (b :tap-object) :scratch)
    (ga gb gs)
  (declare (ignore gs))
  (rotatef (tt-object-x (cdr ga)) (tt-object-x (cdr gb))))
```

Rules are tried longest-pattern-first within a context. The buffer is kept as
long as it's still a *prefix* of some rule's pattern — that's what gives you
the emacs-style sequencing from the spec.

