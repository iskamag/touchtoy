# Jesture — the gesture math

This document is the *specification of record* for how raw touch strokes become
gesture tokens. The old classifier (`src/stroke.lisp`, pre-rewrite) was a pile of
heuristics with brittle thresholds; several of them were mathematically wrong.
This file states the corrected model, and `src/stroke.lisp` / `src/input.lisp`
implement exactly what is written here. If code and this file disagree, the file
is the bug report.

The vocabulary (from `pre-spec.txt`):

| token          | shape                                  | parameters             |
|----------------|----------------------------------------|------------------------|
| `dot`          | a tap — stationary, brief              | position               |
| `line`         | a straight stroke                      | 8-way direction        |
| `corner`       | a **quarter circle** arc (~90°)        | chord dir + cw/ccw     |
| `circle`       | a closed loop (~360°)                  | cw/ccw                 |
| `scratch`      | a gesture **retraced** backwards       | inner shape            |
| `half-scratch` | a gesture **mirrored** (the arrow / ♈) | inner shape            |
| `expand`       | multitouch spread                      | finger count, centroid |
| `shrink`       | multitouch pinch                       | finger count, centroid |
| `pan`          | multitouch translate (swipe)           | direction, count       |
| `modifier`     | a **held** finger as spatial context   | position / zone        |

There is deliberately **no rotate/twist token**: a two-contact rotation is not a
motion a human hand makes naturally on a flat surface (you'd need most of a hand).
What feels like rotation is really a held `modifier` plus one or more `corner`s.
The multitouch math below still *measures* rotation, but only to reject an
orbiting pair from being misread as a pinch.

A single stroke can contain **several** tokens (the path has more than one
vertex). The classifier returns a *list*.

---

## 0. Notation

A stroke is a time-ordered list of samples `P_0 … P_m`, each `(x, y, t)`. Screen
`y` grows downward. We work on a **resampled, smoothed** copy:

- **Arc length** `L = Σ |P_{i+1} − P_i|`.
- **Resample** to `N` points equally spaced *by arc length* (default `N = 64`).
  This removes speed dependence: fast and slow versions of the same shape become
  the same point set.
- **Smooth** with a light 3-tap filter to kill touchpad jitter.
- **Scale** `S = bbox diagonal` (used to make every distance threshold relative,
  not absolute pixels — the one real source of "the length changed the answer").

Tangent angle at step `i`: `θ_i = atan2(y_{i+1}−y_i, x_{i+1}−x_i)`.
Turning at `i`: `Δ_i = wrap(θ_{i+1} − θ_i) ∈ (−π, π]` where `wrap(a)=atan2(sin a,cos a)`.

Two global curvature measures:

- **Signed turning** `Θ = Σ Δ_i` — net rotation (sign = orientation).
- **Gross turning** `G = Σ |Δ_i|` — total bending, ignoring sign.

`Θ ≈ G` means the path always curves the same way (a clean arc). `G ≫ |Θ|`
means it wiggles (an S, or a sharp there-and-back).

**Straightness** `σ = |P_0 − P_{N-1}| / L ∈ [0,1]`. `σ ≈ 1` ⇒ straight line.

---

## 1. Primitive (single-segment) classification

Given one segment, in this order:

1. **Dot** — `S < dotₛ` **and** `L < dotₗ`. A tap. (Absolute px here is fine; a
   tap is defined by being small on the device.)

2. **Line** — `σ > 0.88` (equivalently `G < 0.25π`). Direction =
   `snap8(angle(P_{N-1} − P_0))` into `{E,NE,N,NW,W,SW,S,SE}`.

3. **Corner** (quarter circle) — `0.30π ≤ |Θ| ≤ 0.85π` **and** `|Θ|/G > 0.80`
   (turning is monotone — a real arc, not an S). Parameters: `cw/ccw = sign(Θ)`,
   and chord direction `snap8(chord)` (which diagonal the arc bulges toward).
   *A straight diagonal drag is a `line` (NE/SE/…), **not** a corner.* This is the
   single biggest semantic fix: a corner is an **arc**, per the spec
   ("quarter-circle, aka corner"). The old code called any diagonal line a corner.

4. **Circle** — `|Θ| ≥ 1.4π` **and** `|Θ|/G > 0.70`. `cw/ccw = sign(Θ)`.

5. **Fallback → line.** Everything left over (notably a ~180° half-circle arc,
   `|Θ| ≈ π`, which sits in the gap between corner-max `0.85π` and circle-min
   `1.4π`) is reported as a line in its chord direction. The spec only blesses
   90° and 360° arcs; a half-circle has no token, so it degrades to its dominant
   straight intent.

---

## 2. Vertices — splitting one stroke into segments

A scratch, a half-scratch, an arrow, or several glyphs drawn in one stroke all
share one feature: **the path has one or more sharp corners** — points where the
tangent turns a lot over a *short* arc length. A smooth primitive (line, arc,
circle) does not: its turning is either ~0 or spread evenly.

So a **vertex** is a *localised* concentration of turning. For each `k` define the
windowed turning over a small window `w = N/12`:

```
τ_k = Σ_{j=k−w/2}^{k+w/2} Δ_j
```

`k*` is a vertex iff:

- `|τ_{k*}|` is a local maximum, and
- `|τ_{k*}| ≥ θ_vertex` (≈ `0.40π`) — the turn is sharp, and
- **localisation** `|τ_{k*}| / G > λ` (≈ `0.55`) — most of the stroke's *total*
  bending happens inside this one window.

The localisation test is what separates a sharp vertex from a circle. A full
circle has `τ_k ≈ 2π·w/N ≈ 0.5π` in *every* window — it would trip the magnitude
test — but its `|τ_k|/G ≈ w/N ≈ 0.08`, far below `λ`. A genuine cusp packs nearly
all of `G` into one window, so `|τ_k|/G → 1`.

**Two smoothings, one resampling.** Turning math wants the path *heavily*
smoothed (jitter inflates `G` badly on a 64-point resample of a small shape);
cusp detection wants it *lightly* smoothed (heavy smoothing rounds a sharp vertex
until it disappears). Since smoothing preserves point count and order, both
smoothings share indices: vertices are found on a light (1-pass) copy, while `Θ`,
`G` and primitive classification use a heavy (3-pass) copy. This is what lets a
wide-opening arrow (a *shallow* cusp) still be found without splitting a genuine
smooth corner.

Collect **all** vertices (non-maximal-suppressed so two cusps near each other
don't both fire). They split the stroke into segments `[0..k₁], [k₁..k₂], …`.

- **0 vertices** ⇒ one primitive (Section 1).
- **≥1 vertex** ⇒ a compound stroke (Section 3). With ≥2 vertices you get
  **several tokens from one stroke** — the thing the old code could not do.

---

## 3. Scratch vs half-scratch — the corrected discriminator

Take two adjacent segments `A` (before a vertex) and `B` (after it). The spec:

- **scratch** = "do the gesture, then repeat it *backwards*" → `B` **retraces** `A`.
- **half-scratch** = the arrow / the Aries ♈ → `B` is the **mirror** of `A`.

The old code decided this from `end_distance / max_travel`: *how far back along the
stroke you came*. That is exactly why **the length of the return stroke changed the
result** — a short retrace looked like a half-scratch. Wrong axis entirely.

The correct, length-invariant quantity is the **opening angle** between the two
arms at the vertex. Let `pivot` be the vertex point, and

```
vA = P_start − pivot      (vector from the cusp back along arm A)
vB = P_end   − pivot      (vector from the cusp out along arm B)
φ  = angle(vA, vB) ∈ [0, π]
```

`φ` depends only on the *directions* of the arms, never their lengths. Then:

- **`φ < φ_fold` (≈ `0.30π`)** → the arms lie on top of each other → **retrace** →
  **scratch**. Cross-check: reverse `B`, resample both arms to `M` points from the
  pivot outward, require mean `|A_i − B_i| / S < ε_overlap`. (A short return still
  overlaps the *start* of `A`, so the overlap test is computed over the shorter
  arm's length — length-invariant.)

- **`φ ≥ φ_fold`** → the arms diverge symmetrically → **mirror** →
  **half-scratch**. Cross-check: `B` reflected across the bisector of `(vA, vB)`
  matches `A` (the fold-across-the-bisector symmetry). For two straight arms this
  is automatic; for arcs (the Aries) it confirms the ram-horn symmetry.

The **inner shape** of the scratch / half-scratch is the primitive classification
of arm `A` (Section 1): a line gives `line-scratch` / the arrow (`line-half-scratch`);
a quarter-arc gives `corner-scratch` / the Aries (`corner-half-scratch`). Arm `A`
is re-resampled before this (it is only half a stroke, so proportionally
under-sampled), and the **cusp neighbourhood is trimmed off its tail**: heavy
smoothing bleeds the return across the sharp reversal into A's end, which would
otherwise inflate A's curvature and turn a corner-scratch's inner into a line.

Why this is robust:

- Invariant to how far back you came (uses arm *direction*, not return length).
- Invariant to speed and size (resampled, scaled by `S`).
- A line-scratch needs the return collinear (`φ≈0`) — but **does not** need it
  perfect: anything inside `φ_fold` folds. The old "needs a perfect line backwards"
  failure is gone.
- A 90° arrow (`φ ≈ 0.5π`) and a corner half-scratch are no longer mistaken for a
  circle, because the vertex split happens *before* any whole-stroke turning is
  accumulated.

### 3.1 The circle special cases

Retracing or mirroring a **circle** is degenerate, and the spec says so:

- A scratch of a circle (circle, then the same circle backwards) overlaps itself —
  it is *still just a circle*. We emit `circle`.
- A "half-scratch of a circle" is defined by the spec not as another circle but as
  a **chord through the circle** — the German Pluto glyph ⯖: a loop with a stroke
  crossing it. Detection: a `circle` primitive whose stroke also contains a
  low-curvature run (a near-straight segment) passing within the circle's interior.
  We emit `circle-half-scratch` carrying the chord direction. (Niche; the common
  line/corner cases above are the load-bearing ones.)

### 3.2 Robustness envelope (measured)

The point of the opening-angle discriminator is to survive *imperfect* input.
Measured over randomised instances with arcing arms, inconsistent arm lengths,
and ~1.5px jitter (`tests/test-classifier.lisp`, seeded):

- **scratch** (imperfect retrace: return angle off antiparallel by ±20°, return
  length 0.55–1.25× the forward, both arms bowed): **~100%**.
- **half-scratch / arrow** with opening **60–100°**: **~99%**.

The boundaries are genuinely fuzzy, by design, not by bug:

- opening **< ~55°** → the return is nearly antiparallel; the gesture *is*
  approaching a retrace, so it reads as a `scratch` (or, if the arms don't
  overlap, two `line`s). A narrow V and a sloppy scratch are the same picture.
- opening **> ~105°** → a very shallow V is indistinguishable from a single
  smooth `corner`, so it reads as one. A human can't reliably tell them apart
  either.

So the reliable arrow is a 60–100° wedge, which is also the comfortable range to
actually draw. Inside the band the classifier does not care about arm length,
arm curvature, or which way the wedge points.

---

## 4. Multitouch — translate / scale / rotate decomposition

The old multitouch test compared the **mean pairwise distance** of the fingers at
the start vs the end and called it expand/shrink. That is wrong because a
multitouch **swipe** (all fingers translating together) and a multitouch **circle**
(all fingers orbiting) can change pairwise distance too, so they fire false
expand/shrink. Pinch must be *isolated* from translation and rotation.

Given `n` concurrent finger strokes, sample each at start and end (ideally over
time). Let the centroid be `C(t) = (1/n) Σ pos_i(t)` and the radial vectors
`r_i(t) = pos_i(t) − C(t)`. Define, between start `0` and end `1`:

- **Translation** `T = |C(1) − C(0)|` — how far the whole hand moved.
- **Scale** `ρ = mean_i |r_i(1)| / mean_i |r_i(0)|`; base radius `R = mean_i |r_i(0)|`.
  Scale *displacement* `= R·|ρ − 1|`.
- **Rotation** `Φ = mean_i wrap(angle r_i(1) − angle r_i(0))`; rotation *arc*
  `= R·|Φ|`.

This is a least-squares similarity decomposition: any rigid-plus-scale finger
motion is uniquely `translation ⊕ scale ⊕ rotation`. Classify by the **dominant**
component (all three now in comparable length units):

```
translate = T
scale     = R·|ρ − 1|
rotate    = R·|Φ|
```

- `scale` dominant and `≥ pinch_min` → **expand** (`ρ>1`) or **shrink** (`ρ<1`).
- `translate` dominant and `≥ pan_min` → **pan**, direction `snap8(C(1)−C(0))`.
- `rotate` dominant → **no token** (returns NIL; the caller handles the fingers
  individually as modifier + corners — there is no `twist`, see §0).

Because expand/shrink now require scale to *beat* translation **and** rotation, a
pure swipe (`ρ≈1`, big `T`) is a `pan`, and a two-finger orbit (`R·|Φ|` big,
`ρ≈1`) is rejected — neither can masquerade as a pinch. That is the corrected
expand/shrink math.

---

## 5. Tap vs modifier — corrected

The old rule: *any* finger that barely moves is a `modifier`. So every tap became a
modifier and the language never saw a `dot`. A press has **two** stationary cases,
separated by **duration** and **concurrency**, not by displacement alone:

- **dot / tap** — stationary, **brief** (`Δt < tap_max`, ≈ 250 ms), and resolves on
  its own. An *action* token.
- **modifier** — stationary, **held** (`Δt ≥ tap_max`) **or** still down while a
  *different* finger draws a stroke. A *context* token (the second hand). Carries
  its screen position / zone.

Concretely a contact is a `modifier` iff `displacement < dotₛ` **and**
(`duration ≥ tap_max` **or** it overlaps in time with another finger's moving
stroke). Otherwise a small brief contact is a `dot`. This needs per-stroke
timestamps, which the input layer now records (`stroke-start`, `stroke-end`).

---

## 6. Liveness — streaming, not just on-lift

The old engine emitted tokens only when **all** fingers lifted, so nothing could be
dragged or scrolled live. Liveness is a second, *provisional* channel that runs
during a stroke, alongside the final classification on lift:

- **drag** — once a single finger has moved past `dotₛ` and keeps moving, the input
  layer streams `(:drag finger dx dy x y)` every move. The app can bind this to
  move an object or scroll, and ignore the eventual `line` token. Whether a move is
  "a drag" or "a gesture" is the app's choice (e.g. drags that start on a grabbable
  object are live; the rest classify on lift).
- **live pinch / pan** — with two fingers down, the same similarity decomposition of
  Section 4 is run *incrementally* and streamed as `(:live-pinch ρ)` /
  `(:live-pan dx dy)`, so zoom and scroll feel continuous instead of firing once.

The discrete gesture language (Sections 1–4) is unchanged; liveness is additive.
On lift, a stroke that was consumed as a live drag is suppressed from the discrete
stream so it is not *also* fired as a `line`.

---

## 7. Tuning constants (all in `src/stroke.lisp`)

| symbol            | meaning                                  | default  |
|-------------------|------------------------------------------|----------|
| `*resample-n*`    | resample count                           | 64       |
| `dotₛ,dotₗ`       | dot max bbox / max length (px)           | 38 / 90  |
| line `σ`          | straightness for a line                  | 0.88     |
| corner band       | `|Θ|` for a quarter circle               | 0.30–0.85π |
| corner/circle mono| `|Θ|/G` — arc not an S                   | 0.62 / 0.58 |
| circle min        | `|Θ|` for a loop                         | 1.25π    |
| `*smooth-passes*` | heavy-smoothing passes for turning math  | 3        |
| `*tangent-stride*`| centered-difference half-width (denoise) | 3        |
| `θ_vertex`        | min windowed turn for a cusp             | 0.30π    |
| peak ratio        | cusp must beat this × mean windowed turn | 1.9      |
| `φ_fold`          | arm angle: scratch ↔ half-scratch        | 0.30π    |
| `ε_overlap`       | retrace overlap residual (/`S`)          | 0.22     |
| `pinch / pan`     | multitouch minimums (px)                 | 26 / 40  |
| `tap_max`         | dot ↔ modifier duration (ms)             | 250      |

Thresholds are expressed against `S` (stroke scale) wherever a length is compared,
so the same gesture small or large, fast or slow, classifies identically — the
property the old absolute-pixel thresholds lacked.
