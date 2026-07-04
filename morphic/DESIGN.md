# touchtoy-morphic — design note

Working document for the *shape* of the system. Synthesizes what's
written in `pre-spec.txt`, `docs/gesture-math.md`, `reality-log.txt`
(the captured gesture vocabulary), and the conversation so far. Where
the source material is silent or ambiguous, the open question is
called out explicitly as **[Q]** — those are decisions for the human,
not things to guess.

---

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

## 3. Corners, zones, and focus  [decided]

Fixed, handedness-aware, **not** modifier-position:

- **System corner = bottom-left.** Global commands: open/focus the
  listener, dismiss, reset. Addresses the world, never a morph.
- **Object/inspect corner = top-left.** Per-object commands scoped to
  the *focused* morph: inspect, edit style, etc.
- **Switch gesture = two fingers on the left edge.** Cycles focus.
  Mirrored to the **right edge for lefties.**
- **Canvas = everywhere else.** Fully the *application's* (see §4).

**Focus = release-aim.** The primary hand aims at an object and
*releases* to focus it. The second finger of the primary hand can
select an object to move around, so move doesn't conflict with the
aim-and-release gesture. At most one morph is focused at a time; the
focused morph gets the halo and is the target of object-corner
commands.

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
mechanism is the *release-aim* gesture (§3) and the edge-switch, which
live outside the canvas-primitive vocabulary. The earlier table that
mapped `dot→focus`, `line→move`, `scratch→dismiss`, etc. was wrong:
it hogged the app's primitives on shell housekeeping. **Withdrawn.**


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
  rounded corners (have), smooth type (ASCII now → MSDF later). All
  morph *style* slots.
- **Inspector / listener / halo** — built from morphs (the squeaky
  rule), opened via the system/object corners. Inspector = a
  table-layout of slot editors; listener = a transcript + a
  single-line key-driven input for cut 1.

## 6. Spatial model + multitasking  [decided in direction, details open]

**No workspaces. No desktop metaphor.** Cut-2 assumes a **plane with a
user-controlled camera** (pan/zoom), designed so "a camera through a
space" generalizes to **3D** later (where the `sdf.lisp` field becomes
the renderer, not a stub). The fixed 960×600 frame goes away.

**Multitasking model — open question, two candidates:**
- **Spatial:** many apps laid out across the plane; navigate between
  them by flying the camera. "Multitask prefix" = 3-finger pan/zoom;
  release to 1 finger to dive back in and select a window. (User
  suggestion.)
- **Niri-style:** a scrollable spatial strip of full-screen-ish panes
  you move between horizontally. (User suggestion.)

Both are *spatial* (not desktop-WM) and both need a real camera. Cut-2
doesn't have to pick the final multitasking model, but the camera +
plane must be in place so either can be layered on. **[Q-MULTI]**
remains open; cut-2 builds the plane + camera, defers the
multitasking policy.

**3D forward-compat** is a standing constraint on the abstractions:
the coordinate/camera/morph model should not bake in 2D-only
assumptions it'll have to shed. (Doesn't mean build 3D now — means
don't preclude it.)

## 7. Cut-2 scope  [decided]

**Make a cool-looking, empty-but-correct shell.** The user builds the
demo app on top. Specifically:

- The plane + a pannable/zoomable camera (replacing the fixed frame).
- Corner zoning (system bottom-left, object/inspect top-left,
  edge-switch, mirrored for lefties) — recognized but not yet
  command-complete.
- The release-aim focus model + second-finger select-to-move.
- The shell/app dispatch boundary: canvas gestures route to the
  focused app/morph, the shell never touches them.
- A real Squeak `TableLayout`.
- **Visual quality befitting a PixelSense / coffee-table aesthetic**:
  a river-like animated background, layered SDF shapes, the modern-CSS
  *look*. The shell should be striking to look at, not 1995-flat.
- Inspector / listener / transcript compose via the new layout, opened
  from the corners.

Not in cut-2: the demo app (user's), the multitasking policy, 3D
rendering, MSDF text.

## 8. Open questions

- **[Q1] decided:** fixed corners, mirrored for lefties.
- **[Q2] decided:** release-to-focus; second-finger select-to-move.
- **[Q3] decided:** the shell owns corners only; the canvas is the
  app's. (Old production table withdrawn.)
- **[Q4] decided:** drop the `expand`/`shrink` = create/delete
  inference.
- **[Q5] decided:** full Squeak `TableLayout`, don't cut corners.
- **[Q6] decided:** no workspaces/desktop metaphor; plane + camera,
  3D-forward-compat.
- **[Q-MULTI] open:** spatial-fly vs Niri-strip for multitasking.
  Deferred past cut-2 (camera + plane enable either).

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

**Recommended default background — "Stream at dusk":** vertical gradient
`#08111c → #0f2030 → #1a2f44` + a **single-pass curl-noise-advection caustic
streak** field, ~0.02–0.05 UV/s drift, brightest ~5 % of pixels tinted
`#3d7a8c → #4fd6c4`. Cost ~1–2 ms, no ping-pong. Optionally add a flowing-
particles layer (≈4–8 k additive sprites, bioluminescent `#4fd6c4`, ~2–4 ms)
for richness; reserve the expensive shallow-water ripple sim (~6–15 ms) for
touch/attract *response*, not the always-on base.

**Legibility over a moving background — the glass floor (do not skimp):**
behind every morph, **downsample 2× + dual-Kawase blur** the live background,
composite at ~70–85 % opacity + ~15 % saturation, then a translucent fill
`rgba(255,255,255,0.06–0.10)`, a 1 px Fresnel edge highlight
`rgba(184,222,235,0.40)`, a soft ~12–20 px drop shadow, and a `#4fd6c4`
additive contact-glow halo on focus/active. Text is SDF `#eaf4f8` with a
1–2 px dark shadow, contrast-checked against the *blurred* floor (never the
raw stream). Re-blur at 15–30 Hz for static morphs; full-rate only when
moving.

**Performance:** curl-noise background + dual-Kawase glass + SDF morphs fits
~60 fps; the blur is the most expensive part — downsample before blurring,
dual-Kawase not Gaussian, cache static regions.

## Appendix C — plane + camera model (3D-forward-compat)

Constraint: the model must generalize to *a camera moving through a space*,
so 3D (SDF-field rendering) is a later swap, not a rewrite. Rules cut-2
follows:

- **World = a plane (not a viewport).** Morphs live at 2D world coords; the
  camera is an independent, user-controlled thing. The fixed 960×600 frame
  goes away.
- **Camera = position + zoom (2D now) = the 2D slice of a 3D camera later.**
  Model it as `(location vec3) (orientation quat) (scale/zoom)` even in 2D —
  with `location.z` and `orientation` fixed for now (camera looks straight
  down -z at the z=0 plane, the `2d-camera` convention). Pan = move `xy`;
  zoom = adjust an effective `z`/fov. Adding 3D later = unlocking the frozen
  axes, not changing the camera abstraction.
- **Morphs stay 2D primitives for now** (SDF-on-a-quad), but their bounds +
  transform live in *world* space, not screen space. Hit-testing/gesture
  targeting converts screen→world via the camera inverse (this is the new
  bit vs. the current fixed-frame code, where screen ≡ world).
- **Gesture coordinates flow screen → world → zone → target.** Zones (the
  corners/edges) are defined in *normalised screen space* (they're about the
  physical device, not the world), so: a contact arrives in screen px →
  classified as zone (system/object/canvas/edge) → if canvas, projected to
  world coords for targeting; if a corner/edge, dispatched to the shell.
- **Pinch = zoom, drag (canvas, >1 finger or chord) = pan** — the liveness
  channel the spec already streams (`:pinch`, `:drag`). The 3-finger
  multitask-prefix (Q-MULTI) layers on top of this same camera.
- **Don't bake 2D-only assumptions:** no "screen width" field on morphs; the
  camera owns projection; transforms are full affine (already the case via
  `gl-morph`). A 3D morph later is a different *renderer* for the same
  world-space transform + camera.

---

*This document is meant to be edited. Mark decisions as **[decided]**
when we close a question.*
