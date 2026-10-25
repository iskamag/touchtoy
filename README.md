# touchtoy

A gesture language and a live Morphic environment on Common Lisp. Touches become
CLOS gesture objects; sequences feed contextual rules. Morphs compose through
`owner` / `submorphs`, and the tools inspect and change those same running objects.

The classifier is described in [gesture math](docs/gesture-math.md). The Morphic
[design note](morphic/DESIGN.md) records the intended system and unfinished work.

## Run the Morphic world

Start SBCL with enough dynamic space for Trial (`sbcl --dynamic-space-size 4096`),
load Quicklisp, then from this checkout:

```lisp
(asdf:load-asd (truename "touchtoy.asd"))
(asdf:load-asd (truename "morphic/touchtoy-morphic.asd"))
(asdf:load-system :touchtoy-morphic)
(morph:launch)                       ; touchpad, with mouse fallback
;; or (morph:launch-mouse)           ; never opens/grabs the touchpad
```

Rendering uses VSync with a 60 FPS pacing fallback. Trial launch arguments can
override `:target-framerate`. Touchpad access requires access to `/dev/input/eventN`.

- Hold two contacts on the modifier edge and flick with a canvas contact; release
  to focus the window in that direction. A flick with no movement cancels; moving
  the modifier hand to the system corner makes focus walk that way, easing the
  camera. Mouse fallback: **Alt + release**.
- Two canvas contacts in that mode pan and pinch-zoom; three use a larger scale.
  **Alt + wheel** is the mouse zoom fallback.
- The system corner's circle/half-scratch opens source on the focused object;
  the object corner opens its inspector. **F1 / F2 / F3** provide keyboard
  access to source, inspector, and methods.
- The canvas grammar belongs to the focused morph's `gesture-context`, inherited
  through its owners. Tool controls use their own grammar. Ordinary canvas dots
  and scratches have no shell selection or deletion meaning.

Panning uses DriftWM’s 80 ms velocity window and speed-dependent drag.
Adjust drift from 0 (off) to 1 (longest glide) on the live world:

```lisp
(setf (morph:world-pan-momentum morph:*world*) 0.5d0) ; default; larger = longer glide
(setf (morph:world-pan-momentum morph:*world*) nil)    ; disable (zero also works)
```

New touches, loss of window focus, and holding still before release stop momentum.

## Work on live objects

Focus one of the sample shapes and press **F1**. The source surface retains its
receiver even when focus changes. For example:

```lisp
(setf (rect-w (bounds *receiver*)) 300)
```

**Do it** evaluates the selection, or the current line when there is no selection.
**Print it** inserts the printed result; **Inspect it** opens the returned object.
Source remains in the morph after evaluation. **Record** exposes all returned
values, output, the receiver, and any condition as live objects.

Tools show a gesture guide instead of button bars. Focus a tool by flicking
toward it, then draw on the canvas: arrows below mean directional strokes; `○→`
means a circle followed promptly by a rightward stroke. Commands act on the
focused tool, without pointing at a control. Focus its source region to use the
source grammar.

| Focus | Strokes | Circle followed by a stroke |
|-------|---------|-----------------------------|
| Source | → Do it · ↑ Inspect it · ↓ Print it | → Accept/store (where supported) · ↑ receiver · ↓ evaluation record |
| Inspector | ↑/↓ choose field · → follow · ← back | → edit field · ↓ store · ↑ methods |
| Method list | ↑/↓ choose method · → read source | → accept replacement · ↑ receiver |

`○←` closes the containing tool in every tool context. Field and method selection
crosses pages automatically. Rows also accept optional taps across their full
width and are 48 world units high.

Text uses proportional Adwaita Sans, including source. Carets, selections and
tap placement use the same glyph metrics as rendering. The keyboard editing
fallback supports multiline text, arrows, Home/End, Shift-selection, Ctrl-A,
Backspace/Delete, and Enter for a newline. Ctrl-D/P/I invoke Do/Print/Inspect;
Ctrl-S accepts edited methods or stores edited fields.

**F2** inspects the focused morph. Select a field and **Follow** to explore the
referenced object; **Back** returns to the original object. Cons cells, arrays,
hash tables, structures, conditions and CLOS slots are inspectable. **Edit**
binds the current field value as `*value*`; **Store** evaluates the source and
writes its result into the live field. Source in the inspector binds `*receiver*`
to the inspected object. Field values refresh four times per second.

**Methods** / **F3** lists methods on the object's class and superclasses. Select
a method, edit its defining form, and **Accept** (Ctrl-S) to replace it in the
running Lisp. Existing instances immediately use the replacement. On SBCL,
source is recovered from checkout files; generated methods may have no editable
source. Accepted source is retained in memory. These operations do not save an
image or rewrite source files automatically.

The inspector, source editor, results, guides and method browser are themselves
morphs. You can focus and inspect them too.

## Gesture library and tests

The standalone tools remain available through `touchtoy:start-monitor`,
`start-canvas`, `start-touchpad-monitor` and `start-touchpad-canvas`.
`active-captures` exposes current strokes for live interaction; the resolution
callback delivers completed groups once, preserving classifier order. Completed
history remains available to recording tools.

```sh
scripts/test             # classifier, calibration, runtime, headless Morphic
scripts/test --core      # classifier, calibration, runtime (no Morphic/Trial)
scripts/test --morphic   # headless Morphic checks only
scripts/test-gui         # isolated Xvfb, one CPU, 10 FPS, 30-second deadline
```

The classifier suite includes the calibration check: it replays the captures in
`meow.txt` through the same session pipeline the world uses and compares the
result to the ground-truth labels in `reality-log.txt`. Four captures the
classifier does not decode yet are recorded as skips (their ground truth and
current label both appear in the skip reason) rather than as passes; they turn
into real passes as soon as the classifier catches up.

The GUI check exercises source gestures, proportional text, adding a composed morph during
rendering, inspecting its bounds, and replacing a method on an existing object.
Set `TOUCHTOY_SMOKE_IMAGE=/tmp/touchtoy.png` to capture its final view.
The shared font atlas is bundled; [font notes](morphic/fonts/README.md) describe
coverage, licensing and its optional offline rebuild.

Still unfinished: the full Squeak TableLayout port, richer text input and editing,
interactive debugger/restarts, image-level persistence, and the glass rendering
pipeline. The current tool placement is explicit; it is not the specified full
TableLayout implementation.
