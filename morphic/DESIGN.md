# touchtoy-morphic — design note

Working document for the *shape* of the system. Synthesizes what's
written in `pre-spec.txt`, `docs/gesture-math.md`, `reality-log.txt`
(the captured gesture vocabulary), and the conversation so far. Where
the source material is silent or ambiguous, the open question is
called out explicitly as **[Q]** — those are decisions for the human,
not things to guess.

---


## Current implementation and clarification (2026-09-09)

The listener follows the object-centered Pharo workflow: retained source,
selection-based Do/Print/Inspect, a bound receiver, navigable object references,
and editable methods that change existing instances. See the object inspection
workflow in [Pharo 9 by Example](https://books.pharo.org/pharo-by-example9/pdf/2022-03-26-index.pdf).
The older single-line
listener description below is superseded. The inspector and source tools are
ordinary compositions in the same morph tree. `gesture-context` is inherited
through ownership; no application registration or lifecycle container is needed.

The current shell uses `defmode` and device summaries, separate corner grammars,
directional focus (below), live pan/pinch, and modifier-release ownership of
captures. Tool grammar is local to the tools. VSync and a 60 FPS pacing fallback
are the normal rendering policy; automated rendering tests run at 10 FPS.

Tool actions use focused, contextual gesture productions with visible guides,
without button bars. Source uses directional Do/Inspect/Print strokes; inspector
and method lists use directional navigation. Circle sequences expose secondary
actions. These rules belong only to tool contexts, leaving ordinary canvas
grammars free. List rows also offer broad, optional tap targets.

Text currently uses proportional Adwaita Sans from one shared, offline-generated
coverage atlas. Source caret, selection and hit-testing use its glyph advances
and kerning. This replaces the ASCII debug font; full shaping and MSDF remain
future work.

The full TableLayout port in Appendix A remains unfinished. Tool placement is
currently explicit, and must not be mistaken for that port. Live source and
object references are retained in memory; image persistence and debugger/restart
interaction remain open implementation work. The rejected application's snapshot
scheme and touch overlay are not part of this implementation. The visual response
in Phase 2 / Appendix B remains a design direction, not permission to repeat that
overlay. Glass rendering is also unfinished.

## 1. What this is for

A **gesture-driven morphic system**: design apps, prototype game UIs,
and explore live running Lisp — all by composing visual objects
(*morphs*) and manipulating them through a sequenced gesture language
on a touchpad (mouse fallback).

The inspirations, kept distinct so we don't muddy them:
- **Morphic (Squeak/Pharo)** — composable morphs with bounds +
  submorphs + owner; direct manipulation; tools-are-morphs. Layout =
  Squeak's `TableLayout` family (h/v resizing, cell spacing) — *not*
  CSS, *not* a cascade. (Squeak layouts chosen over CSS in design
  review.)
- **Modern CSS *visual quality*** — the thing to aspire to is the
  *look*: gradients, layered SDF shapes, smooth type, depth. NOT the
  cascade, NOT the box model as spec'd, NOT text-as-source. We borrow
  the aesthetic ambition, not the document format.
- **HTML/CSS's three-layer separation** — structure / presentation /
  behavior is a useful seam even if our layers differ: a morph tree
  (structure), its visual properties (presentation), and the gesture
  grammar that drives it (behavior).

## 2. The gesture language (the interaction core)

This is the spec's heart (`pre-spec.txt` §22–49) and the thing the
current code most under-uses. Key properties:

- It is a **language**, not a mapping. Gestures *sequence* (like emacs
  keybinds), and the meaning of a sequence is **non-hierarchical /
  contextual**: *tap-x tap-y scratch* = swap x and y. The grammar has
  syntax, not just per-gesture dispatch.
- **Tokens** (from `reality-log.txt`, confirmed by the classifier):
  `dot`, `line` (4 cardinals), `corner` (4 diagonals / quarter-arcs),
  `circle` (cw/ccw), `scratch`, `half-scratch`, `expand`, `shrink`,
  `modifier` (a held finger carrying position+zone).
- **Single sigils fire instantly; combos chain if the next gesture
  arrives within ~0.5 s**, else the partial incantation resolves
  alone. (README.) The touchtoy rule engine already implements this:
  `defrule`, longest-pattern-first, prefix-hold + chord timeout.
- **Modifiers** (the second hand) carry a screen **zone**; the same
  gesture means different things depending on where the modifier
  finger sits.

So the morphic side shouldn't dispatch one-gesture-at-a-time. It
should **feed the rule engine** and let productions bind multiple
gestures + targets.

## 3. Corners, zones, and the gesture FSM  [decided]

Fixed, handedness-aware zones determined by finger placement on the
physical touchpad edge/corner.  The system is a **finite state machine**
driven by finger count + zone, evaluated every tick from live captures
(`active-captures`, the liveness channel).

### Zone layout (screen-proportional, mirrored for lefties)

- **Left edge** (narrow band, ~12 % of width from the left): modifier
  entry zone.  Mirrored to right edge for lefties.
- **System corner = bottom-left** (SW zone, within the left-edge band):
  world-level commands.
- **Object corner = top-left** (NW zone, within the left-edge band):
  commands on the *focused* morph.
- **Canvas = everywhere else** — fully the application's (see §4).

### State table

| State | Edge F | Canvas F | Behaviour |
|-------|--------|----------|-----------|
| **Normal** | 0 | 1 | Sigils → rule engine (`:morphic` context). No shell interception. |
| **Normal** | 0 | 2+ | Classify via multi-finger classifier (expand/shrink/nil) → rule engine. No built-in shell behaviour. |
| **Corner-system** | 1 at SW | 0 | Commands scoped to the world. 1F `circle half-scratch` = listener/dismiss. |
| **Corner-object** | 1 at NW | 0 | Commands scoped to the focused morph. 1F `circle half-scratch` = inspect. |
| **Canvas** | 2 on left edge | 0 | Mode entry. No canvas action; awaiting primary hand. |
| **Focus** | 2 on left edge | +1 | Directional focus: flick the canvas finger; the window in that direction previews; release commits. Live highlight. |
| **Movement** | 2 on left edge | +2 | Camera **pan only** (centroid delta); live per-frame, no zoom. |
| **Macro** | 2 on left edge | +3 | Camera pan **and zoom** (centroid delta + finger spread), larger scale. |

### Transitions

- **Normal → Canvas:** 2F land on left edge.
- **Canvas → Focus / Movement / Macro:** add 1 / 2 / 3 canvas fingers.
- **Canvas → Normal:** lift both edge fingers.
- Within Canvas, add/lift canvas fingers to swap Focus ↔ Movement ↔
  Macro.
- **Cat (stub):** edge fingers lift while canvas finger(s) still held →
  commit the current directional preview → transition to Normal.
- **Corner-system / Corner-object:** 1F in SW or NW zone (checked
  *before* the edge band — corners are a subset of the left edge).
- **Keyboard fallback:** holding Alt (or a configurable modifier key)
  synthesises the 2-edge-finger state, entering Canvas mode, so every
  mouse/1F gesture is interpreted as if edge modifiers are active.

### Focus model

**Directional focus.** The laptop touchpad has no cursor: absolute
pointing ("aim at the object under the finger") is impossible, because a
relative device cannot place a visible pointer and a release takes the
contact away exactly when the commit happens. Selection is therefore
*directional*, not positional — a flick with the modifier held, the way
a radial/console menu works.

While Focus is active (the modifier hand holds two contacts; one canvas
finger is the stick):

- **Every candidate window shows its halo; the focused one glows.** The
  halo is a hollow **rim** (four edge bars plus a small inspect grip and a
  dismiss grip), so it frames a window without covering its centre.
- The **anchor** is the centre of the last committed window. When there
  is no window focus (or the last focus was a tool/child), the anchor is
  the **centre of the screen**.
- The canvas finger's **deflection from the anchor** picks the
  candidate whose centre lies closest in that direction. The anchor is
  fixed for the whole gesture; moving the finger only **previews**
  (moves the glow) and never walks focus. Release commits the glowing
  window.
- A **dot** (deflection below the deadzone) means **keep the current
  focus** — it never clears it. The flick direction is measured from the
  finger's own press point, independent of the anchor, so a stationary
  finger is always a dot.
- **Cat transition:** if the modifier contacts lift while the canvas
  finger is still down, the preview is committed at that instant.
- **Closing a window** re-homes focus: to the most recently focused
  window still open (a focus history), else to the window nearest where
  the closed one was. Focus is never left dangling on nothing while a
  window remains.
- **Walk:** moving the modifier contact(s) into the **bottom-left
  (system) corner** switches focus from preview to a continuous **walk
  in the flick direction** (repeatedly advancing to the next candidate
  that way), with the camera **easing** to follow the focused window.
  This is the "focus walks with the camera" mode; it is a
  modifier-zone sub-behaviour of Focus, not a separate state.

Candidate windows are a designated class (currently `tool-morph`, plus
any morph that opts in as a window), not every hittable morph, so
decorative shapes and child rows are never focus targets. `*selected*`
remains the *committed* focus; the preview is a separate, non-committed
highlight that the renderer draws.

The older "release-aim" wording above (aim with the finger, select the
morph *under* it) was wrong for this device and is withdrawn: there is
no cursor to aim with. The `dot→focus`, `line→move`, `scratch→dismiss`
mapping is likewise withdrawn — selection is the directional flick and
the edge-switch, which live outside the canvas-primitive vocabulary.

## 4. Shell vs. application — the gesture-language boundary  [decided]

This is the central correction. The gesture primitives
(`dot`/`line`/`corner`/`circle`/`scratch`/`half-scratch`/`expand`/
`shrink`, single or sequenced) are the **application's** vocabulary —
the input language that apps built *in* this system program against.
The shell must not consume them.

**The shell owns the corners + the edge-switch gesture, and nothing
on the canvas.** Every canvas gesture is dispatched whole to the
focused app/morph; the shell never inspects or intercepts a canvas
gesture. Apps are built *on* the gesture language; the shell is built
*around* the corners.

So a canvas `dot` is not "the shell selects a morph" — it's whatever
the focused app says a `dot` means. The shell's selection/focus
mechanism is the *directional flick* (§3) and the edge-switch, which
live outside the canvas-primitive vocabulary. The earlier table that
mapped `dot→focus`, `line→move`, `scratch→dismiss`, etc. was wrong:
it hogged the app's primitives on shell housekeeping. **Withdrawn
and removed.** The `dispatch-from-gestures` handler no longer contains
inline `case` dispatch on canvas primitives — all canvas gestures
route to the rule engine under the `:morphic` context.


## 5. Morphs & layout (the visual layer)

- **Morph = CLOS node** (bounds + owner + submorphs + transform), as
  today. Rendered via Trial on the SDF-shader path.
- **Layout = Squeak `TableLayout`, not cut down.** Full model:
  `hResizing`/`vResizing` (`#rigid`/`#shrinkWrap`/`#spaceFill`),
  proportional sizing, `cell-spacing`/insets, list direction
  (`#topToBottom`/`#leftToRight`/...), wrap. Port it properly; don't
  trim. The current `column-layout`/`row-layout` become the trivial
  special cases of one `table-layout`.
- **Visual quality = the modern-CSS aesthetic ambition** (the *look*,
  not the cascade). Concretely: gradient fills (linear/radial), drop
  shadows (an SDF distance-based glow), stroke + fill, opacity,
  rounded corners (have), smooth type (coverage atlas now → MSDF later). All
  morph *style* slots.
- **Inspector / listener / halo** — built from morphs (the squeaky
  rule), opened via the system/object corners. Inspector explores live fields; listener retains editable source and
  evaluates selections in an object context. Both expose their own morphs.

## 6. Spatial model + multitasking  [decided in direction, details open]

**No workspaces. No desktop metaphor.** Cut-2 assumes a **plane with a
user-controlled camera** (pan/zoom). The fixed 960×600 frame goes away.

**Multitasking model — open question, two candidates:**
- **Spatial:** many apps laid out across the plane; navigate between
  them by flying the camera. "Multitask prefix" = 3-finger pan/zoom;
  release to 1 finger to dive back in and select a window. (User
  suggestion.)
- **Niri-style:** a scrollable spatial strip of full-screen-ish panes
  you move between horizontally. (User suggestion.)

Both are *spatial* (not desktop-WM) and both need a real camera. Cut-2
builds the plane + camera, defers the multitasking policy. **[Q-MULTI]**
remains open.

**3D exploration is deferred** (a separate stage, not cut-2). The
camera model still has Z: zoom is camera height above the plane, so
location is naturally `(vec3 x y z)`. No quaternion for cut-2. The
`sdflisp` expression tree is preserved as a stub. **[Q-3D]** tracks
when 3D exploration begins.

## 7. Cut-2 scope  [decided]

**A correct, cool-looking shell.** The user builds the demo app on top.
Prioritised by functional impact:

### Phase 1 — Gesture FSM + dispatch (core correction)

- **Gesture FSM (§3)** implemented in `world.lisp`. Mode slot
  (`:normal` / `:canvas` / `:focus` / `:movement` / `:macro` /
  `:corner-system` / `:corner-object`) driven by finger count + zone
  from `active-captures` every tick.
- **Live panning** in Movement/Macro modes: centroid delta from active
  captures drives `camera-x`/`camera-y` per-frame (not resolved
  gesture).
- **Edge/corner zone detection** — narrow left edge band (~12 % width),
  bottom-left and top-left corners, mirrored for lefties.
- **Directional focus model** — 1 canvas finger in Focus mode flicks a
  direction from the focused window's centre (or the screen centre); the
  candidate that way previews with a live glow, and release commits. A
  dot cancels; the system corner makes focus walk with the camera.
- **Dispatch boundary (§4)** enforced — `dispatch-from-gestures` routes
  canvas sigils to the rule engine only; no inline shell interception.
  Corner gestures route to shell productions via `defrule`.
- **Keyboard fallback** — Alt key synthesises the 2-edge-finger state
  (Canvas mode) for mouse-path development.
- **Cat transition** — edge fingers lift while canvas still held:
  commits the current directional preview and transitions to Normal.
- **Close re-homes focus** — closing a window focuses the last-focused
  window still open, else the nearest window.
- **Quit** — Esc, or Ctrl-Q, exits the application.

### Phase 2 — River + touch response

- **Ground texture** — `texture.png` as a fullscreen quad behind the
  curl-noise river. The water composites over a lakebed.
- **Touch response** — touch positions passed as shader uniforms;
   ripple rings and contact glow in the fragment shader.
- **Contact glow** — soft cyan pooling under held fingers (§B).

### Phase 3 — Polish (design cut-2 items, deferred)

- **Squeak `TableLayout`** — full port per Appendix A.
- **Glass floor** — dual-Kawase blur, Fresnel edge highlight, drop
  shadow per Appendix B.
- **Inspector / listener / transcript** wired from corners via the new
  layout.

### Deferred past cut-2

Demo app (user builds), multitasking policy (Q-MULTI), 3D
exploration (Q-3D), MSDF text.

## 8. Open questions

### Decided

- **[Q1] decided:** fixed corners, mirrored for lefties.
- **[Q2] decided:** release-to-focus; gesture FSM (§3).
- **[Q3] decided:** the shell owns corners only; canvas is the app's.
  Inline dispatch withdrawn; all canvas sigils route to rule engine.
- **[Q4] decided:** drop the `expand`/`shrink` = create/delete
  inference.
- **[Q5] decided:** full Squeak `TableLayout` — deferred to cut-2
  Phase 3, not blocked.
- **[Q6] decided:** no workspaces or desktop metaphor. Plane + camera.
  3D exploration is a separate stage (Q-3D).

### Open

- **[Q-MULTI] open:** spatial-fly vs Niri-strip for multitasking.
  Camera + plane enable either. Deferred past cut-2.
- **[Q-3D] open:** when to begin 3D exploration. The sdflisp stub is
  preserved. Camera model already has Z; no quaternion until needed.
- **[Q-RIVER] open:** final approach for touch-reactive water. Current
  plan: texture ground + shader-based ripples. Depth map and parallax
  effects are aspirational.

---

## Appendix A — Squeak `TableLayout` port spec (faithful)

Source: Pharo 13 `src/Morphic-Base/TableLayout.class.st` (lineal Squeak
descendant; *not* Bloc/BlLayout). Two objects per container: a stateless
**`layout-policy`** (the algorithm) + a per-morph **`table-layout-properties`**
(the parameters). Two generic entry points on the policy:

- `layout (policy morph new-bounds)` — **arrange pass**. `new-bounds` is the
  *interior* rect (already inset by border + `layout-inset`).
- `min-extent (policy morph new-bounds)` — **measure pass**, returns the
  children's minimum extent (cached; flushed on `layout-changed`).

**Parameters** (exact defaults, on `table-layout-properties`):
`cell-spacing :none`, `list-spacing :none`, `wrap-direction :none`,
`cell-positioning :center`, `list-centering :top-left`,
`wrap-centering :top-left`, `list-direction :top-to-bottom`,
`reverse-table-cells nil`, `rubber-band-cells nil`, `layout-inset 0`,
`cell-inset 0`, `min-cell-size 0`, `max-cell-size most-positive-fixnum`.
Per-**child** (not on the table): `h-resizing`/`v-resizing`
(`:rigid`/:shrink-wrap`/:space-fill` — *no* `:space-fill-sticky`, doesn't
exist), `space-fill-weight` (default 1), `disable-table-layout`.

**Symbols:** `list-direction` `:top-to-bottom :bottom-to-top :left-to-right
:right-to-left`; `wrap-direction` same + `:none`; `*-centering` `:top-left
:bottom-right :center :justified`; `cell-spacing` `:none :local-rect
:local-square :global-rect :global-square`; `list-spacing` `:none :equal`.

**Algorithm (general 4-step path):** (1) measure each child's min-extent into
`layout-cell`s (a singly-linked list, `cell-size` = point with **x=primary,
y=secondary**, transposed when the list is vertical — load-bearing); (2) pack
into rows honouring `wrap-direction` + `cell-spacing` + `cell-inset`; (3)
distribute spare space — `:space-fill` children absorb it (proportional to
`space-fill-weight`), else `*-centering` decides; `:shrink-wrap` containers
shrink unless they have fillers (or `rubber-band-cells`); (4) place via
`layout-in-bounds (child rect)`, walking an anchor with `extra-space` carrying
insets + centering offsets. Float-accumulate, truncate, integer-`//` for
halves — replicate exactly or cells drift. **Gotchas:** fillers override
centering; `layout-inset` (harness) ≠ `cell-inset` (policy); `:right-to-left`
walks from the right edge but does *not* reverse input order (`reverse-table-cells`
does); caching needs `layout-changed` on any property mutation.

Canonical source: <https://github.com/pharo-project/pharo/blob/Pharo13/src/Morphic-Base/TableLayout.class.st>
Squeak wiki: <https://wiki.squeak.org/squeak/2340>

## Appendix B — visual direction: river-on-glass (PixelSense coffee-table)

**Mood:** the original Surface/PixelSense coffee-table (2007–2011) "Attract"
app — water that is *alive when idle and physically responsive when touched*.
Dark, low-key, diffuse-glow; deep blue/indigo with cyan pooling at contacts;
soft bloom; morphs as *things on a shared horizontal surface* with diffuse
halos, not windows with hard borders. (Not the later flat app-grid Surface.)

**The bottom of the lake — ground texture:** a fullscreen quad behind the
water, using `texture.png` as the lakebed.  The water shader composites over
it; the ground is visible through the curl-noise caustic field.  The effect
should read as *water over a textured floor*.

**Water layer — "Stream at dusk":** vertical gradient
`#08111c → #0f2030 → #1a2f44` + a **single-pass curl-noise-advection caustic
streak** field, ~0.02–0.05 UV/s drift, brightest ~5 % of pixels tinted
`#3d7a8c → #4fd6c4`. Composited *over* the ground texture with a mix factor,
so the ground shows through dimly. Cost ~1–2 ms, no ping-pong. Optionally
add a flowing-particles layer (≈4–8 k additive sprites, bioluminescent
`#4fd6c4`, ~2–4 ms) for richness.

**Touch response — contact glow + ripple rings via shader uniforms:**
touch positions are passed as a ring buffer of active contacts.  The
fragment shader renders:

- **Contact pooling** — a soft cyan glow at each held finger position,
  following the finger while down (the "cyan pooling at contacts" from
  the spec). Decays ~0.3 s after lift.
- **Ripple rings** — concentric rings radiating from each contact.
  Amplitude proportional to movement speed. Expand and fade over ~1 s.
  Implemented as a SDF ring field in the fragment shader, summed over
  contacts.
- **Inter-ring interference** — rings from multiple fingers cross and
  add (the SDF field sums naturally).

Cost target: ~1–3 ms for touch response on top of the base shader.

**Future: depth map + parallax (aspirational, not spec'd):** the ground
texture could sit on a depth map so camera movement produces a parallax
shift, making the scene feel volumetric.  This is a later enhancement,
not cut-2.

**Legibility over a moving background — the glass floor (do not skimp):**
behind every morph, **downsample 2× + dual-Kawase blur** the live background,
composite at ~70–85 % opacity + ~15 % saturation, then a translucent fill
`rgba(255,255,255,0.06–0.10)`, a 1 px Fresnel edge highlight
`rgba(184,222,235,0.40)`, a soft ~12–20 px drop shadow, and a `#4fd6c4`
additive contact-glow halo on focus/active. Text is SDF `#eaf4f8` with a
1–2 px dark shadow, contrast-checked against the *blurred* floor (never the
raw stream). Re-blur at 15–30 Hz for static morphs; full-rate only when
moving.

**Performance:** curl-noise water + ground texture + touch ripples + SDF
morphs fits ~60 fps; the glass blur is the most expensive part — downsample
before blurring, dual-Kawase not Gaussian, cache static regions.

## Appendix C — plane + camera model

- **World = a plane.** Morphs live at 2D world coords. The camera is an
  independent user-controlled thing. The fixed 960x600 frame goes away.
- **Camera = position (vec3) + orientation (implicit).** Location has x, y
  for pan and z for zoom (height above the plane). No quaternion for cut-2;
  the camera looks straight down -Z at the Z=0 plane. Pan moves xy, zoom
  changes z. Hit-testing and rendering convert screen to world via camera
  inverse.
- **Gesture coords flow screen → world → zone → target.** Zones (corners
  and edges) are defined in normalized screen space (they are about the
  physical device). A contact arrives in screen px, classified as zone,
  then if canvas projected to world coords for targeting.
- **Liveness channel:** `active-captures` streams raw finger positions
  every frame. The tick handler uses centroid delta for camera control in
  Movement/Macro modes and distance ratio for pinch-zoom. All live, not
  gesture-resolved.

---

## 9. Refactored gesture-language runtime (code as of `morphic-next`)

### 9.1 Base library (`src/`, package `:touchtoy`)

**`math.lisp`** — `tt:df` (double-float coercion), `tt:centroid-xy` (centroid
of `(x y)` pairs). Previously duplicated in `input.lisp`, `world.lisp`, and
`math.lisp`; now a single shared source.

**`context.lisp`** — A `context` CLOS class with `name`, `parent`, and a
rules slot. `defcontext` declares a context keyword with optional parent and
docstring. The rule engine (`language.lisp`) keys its `*rules*` hash-table
on context objects, and `find-matching-rule` / `buffer-can-extend-p` walk the
context's parent lineage so child contexts (e.g. `:morphic`, parent `:global`)
inherit parent rules. `set-context` and `resolve-context` accept either a
context object or a keyword.

**`zones.lisp`** — `zone-layout` class with edge/corner geometry; generic
`classify-zone` returns `:corner-system`, `:corner-object`, `:edge`, or
`:canvas`. Two presets: `laptop-layout` (left-edge band, SW=system, NW=object)
and `desktop-layout` (right-edge). Mirror support flips the user's left/right.
Other devices (tablet, Steam Deck) would define new layouts or override
`summarize` on their device-model.

**`modes.lisp`** — Declarative modal FSM. A `mode` CLOS class with generic
hooks `mode-active-p` (guard), `mode-enter`, `mode-exit`, `mode-live`.
`defmode` macro registers a mode instance. `update-modes` evaluates guards
in priority order, runs enter/exit on transitions. `run-mode-live` invokes
the active mode's per-tick hook. A `live-summary` CLOS class carries the
two-axis state the FSM reasons over: (1) the modifier's structured
description (hand/position/zone), (2) the canvas-finger count. Modifiers
are device-agnostic `(kind . anchor)` descriptors (e.g. `(:screen . :corner-sw)`,
`(:morph . <obj>)`, `(:button . :grip-l)`), not pre-flattened keywords.

**`device.lisp`** — `device-model` CLOS class with `zone-layout` and
generics `summarize` (returns `live-summary`) and `build-modes`. The
`summarize` method translates raw `active-captures` into structured
modifier descriptors. A `laptop-device` concrete subclass ships.

### 9.2 Morphic layer (`morphic/`, package `:touchtoy-morphic`)

**`world.lisp`** — The FSM is no longer a hardcoded `case` in the tick
method. `install-laptop-modes` registers 7 `tt:defmode` declarations:
`corner-system`, `corner-object`, `focus`, `movement`, `macro`, `canvas`,
`normal`. Each tick calls `classify-fingers` → `build-summary` →
`tt:update-modes` + `tt:run-mode-live`. The device model (`laptop-device`)
controls zone detection via its `zone-layout`. Directional focus begins on
entry to Focus and ends (commit or cancel) on exit; the camera/centroid
tracking lives in the mode `:live` hooks. `dispatch-from-gestures` routes
resolved sigils to the rule engine except in live modes
(focus/movement/macro/canvas) where they are consumed by the shell.

**`listener.lisp`** — Three harnesses (`eval-in-world`, `eval-listener`,
`eval-code-morph`) collapsed into one `eval-forms` helper with keyword
configuration for prefix, fill colors, and extra special-variable bindings.

**`layouts.lisp`** — `background-morph` and `gl-background-morph` coexist:
the GL variant aliases `fill` → `trial:color` so the same `(fill m)` accessor
works on both.

**`canvas.lisp`** — Removed dead `sd2-rounded-box` and `sd2-ellipse` (unused;
3D `sdf.lisp` has the math).

### 9.3 Protocols, not apps

The pre-spec: *"the meaning of the gesture sequence does not have to be
defined hierarchically ... it is more helpful to call this a language, than
a mapping."* The refactor respects this by keeping the rule engine as the
sole interaction model: the FSM only selects *which context* is active (the
modifier-position context), never consumes the gesture grammar itself.
The `apps/` directory contains SDL2-based reference implementations of the
capture/classify loop; they are not the applications users build in this
system. The morphic surface is the intended host for user apps, and its
gesture boundary (§4) ensures the shell never squats on the canvas language.

---

*This document is meant to be edited. Mark decisions as **[decided]**
when we close a question.*
