# Jesture — the gesture math

This document is the *specification of record* for how raw touch strokes become
gesture tokens. `src/stroke.lisp` / `src/input.lisp` implement exactly what is
written here. If code and this file disagree, the file is the bug report.

The vocabulary (from `pre-spec.txt`):

| token          | shape                                  | parameters             |
|----------------|----------------------------------------|------------------------|
| `dot`          | a tap — stationary, brief              | position               |
| `line`         | a straight stroke, **4 cardinals**     | `{N, E, S, W}`         |
| `corner`      | a **4 diagonals** stroke / quarter arc| chord dir + cw/ccw     |
| `circle`       | a closed loop (~360°), any shape       | cw/ccw                 |
| `scratch`      | a gesture **retraced** backwards       | inner shape            |
| `half-scratch` | a gesture **mirrored** (the arrow / ♈) | inner shape + dir      |
| `expand`       | multitouch spread                      | finger count, centroid |
| `shrink`       | multitouch pinch                       | finger count, centroid |
| `modifier`     | a **held** finger as spatial context    | position / zone        |

### The line / corner split

The spec partitions the eight compass directions across two tokens: **`line` is
the 4 cardinals** (N/E/S/W) and **`corner` is the 4 diagonals** (NE/NW/SE/SW).
So a straight diagonal drag is a `corner`, *not* a `line` — a corner is "the
diagonal token", whether it is drawn as a straight diagonal or as a quarter-circle
arc (a quarter arc's chord is always diagonal). This is why the inner of a
symmetric arrow (a V whose arms are diagonal) is a `corner`: divergent mirror arms
are necessarily diagonal.

### No pan, no twist

There are only two multitouch *tokens*, `expand` and `shrink`. A multitouch swipe
(all fingers translating together) is **not** a special token — it is just each
finger drawing its own single-finger gesture at the same time, optionally against
a held `modifier`. `classify-multitouch` returns `NIL` for anything that is not a
radial pinch, and the input layer then classifies every moving finger on its own
(see §4). There is deliberately no `pan` or `twist` token, and rotation is never
measured: a held-finger orbit is a `modifier` plus one or more `corner`s, which is
what the per-finger fall-through already produces.

A single stroke can contain **several** tokens (the path has more than one
vertex). The classifier returns a *list*.

---

## 0. Notation

A stroke is a time-ordered list of samples `P_0 … P_m`, each `(x, y, t)`. Screen
`y` grows downward. We work on a **resampled, smoothed** copy:

- **Arc length** `L = Σ |P_{i+1} − P_i|`.
- **Resample** to `N` points equally spaced *by arc length* (default `N = 64`).
- **Smooth** with a light 3-tap filter to kill touchpad jitter.
- **Scale** `S = bbox diagonal` (length thresholds are relative to `S`).

Tangent angle at step `i`: `θ_i = atan2(y_{i+1}−y_i, x_{i+1}−x_i)`.
Turning at `i`: `Δ_i = wrap(θ_{i+1} − θ_i) ∈ (−π, π]`.

**Straightness** `σ = |P_0 − P_{N-1}| / L ∈ [0,1]`. `σ ≈ 0` ⇒ a closed curve
(starts and ends near the same point); `σ ≈ 1` ⇒ a line.

---

## 1. Loop detection — by orbit, not by tangent turning

A `circle` is **any closed loop**: a circle, an oval, a blobby loop, even one
that does not quite close. The question is shape-invariant: *does the path orbit
its centroid?* For each sample take the angle `φ_i = atan2(P_i.y − C_y, P_i.x − C_x)`
about the centroid `C`, and accumulate, over the lightly-smoothed points:

- **Signed sweep** `Φ = Σ wrap(φ_{i+1} − φ_i)` — net angular travel (sign = orientation).
- **Gross sweep** `G_φ = Σ |wrap(φ_{i+1} − φ_i)|` — total bending ignoring sign.
- **Radius ratio** `r_min / r_mean` — does the path hug the centre, or cross it?

These are coarse, position-based quantities, so a few pixels of jitter barely
move them. The old classifier summed wrapped *tangent* deltas (`|Θ| ≥ 1.25π`,
`|Θ|/G > 0.58`) and so implicitly demanded a round, smoothly-closed loop: an oval
split at its closure point, or a jittery loop whose monotone ratio collapsed,
read as a `corner` or a `scratch`. Real touchpad circles are ovals, they don't
close, and they are messy — that detector was broken on exactly the input it
needed to handle.

`LOOP-ORBIT-P` (a closed loop drawn once around) requires all of:

1. **`r_min / r_mean ≥ *circle-min-radius-ratio*`** (≈ 0.25) — the path hugs the
   centre. A line/corner crosses its centroid (`ratio → 0`); a loop does not.
2. **`|Φ| ≥ *circle-min-sweep*`** (≈ 1.4π) — drawn once, one way. A bowed
   scratch's out-and-back arms cancel to `Φ ≈ 0` even though their gross travel
   is ~2π, so this is what keeps a lens-shaped retrace out while letting a 3/4
   circle (≈ 1.5π) in. A half-circle at exactly π stays out.
3. **`σ < *loop-max-straightness*`** (≈ 0.45) — closure. A loop begins and ends
   near the same point; an open V / arrow does not, however wide its opening.

and `CIRCLE-ORBIT-P` (a genuine circle / oval) adds:

4. **interior peak ratio `max|τ_k| / mean|τ_k| < *circle-max-cusp-ratio*`**
   (≈ 7), where `τ_k` is the windowed turning of §2 over the *interior* (the
   closure kink at the stroke's very ends is excluded).  This is what tells a
   genuine oval from an arrow: a smooth loop spreads its turning evenly (a circle
   ≈ 1, a flat oval's pointy tips push it to ~5), while a cusp is a sharp *spike*
   — an arrow vertex ~10+, a scratch reversal higher.  Unlike an absolute-turn
   threshold it is shape-invariant, so a very flat oval's high tip curvature does
   not read as a cusp. (Measured: ovals ≤ ~5, arrow vertices ≥ ~10.)

A `circle`'s orientation is `sign(Φ)`.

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
- `|τ_{k*}| ≥ θ_vertex` (≈ `0.30π`) — the turn is sharp, and
- **peak** `|τ_{k*}| ≥ *vertex-peak-ratio* · mean(|τ|)` (≈ `1.9 ×`) — the cusp
  spikes far above the stroke's average windowed turning.

The peak test (not `|τ|/G`) is what distinguishes a sharp vertex from a smooth
circle: a circle's windowed turning is uniform (`peak ≈ mean`), while a cusp
spikes above it. Unlike `|τ|/G`, the peak test still fires when the arms
themselves are curved (a scratch of an arc).

**Two smoothings, one resampling.** Turning math wants the path *heavily*
smoothed; cusp detection wants it *lightly* smoothed. Both share indices:
vertices are found on a light (1-pass) copy, while loop/primitive math uses a
heavy (3-pass) copy.

Collect **all** vertices (non-maximal-suppressed). They split the stroke into
segments `[0..k₁], [k₁..k₂], …`.

- **0 vertices** ⇒ one primitive (§3).
- **≥1 vertex** ⇒ a compound stroke (§4).

---

## 3. Primitive (single-segment) classification

Given one segment, in this order:

1. **Dot** — `S < dotₛ` **and** `L < dotₗ`. A tap. (Absolute px is fine; a tap is
   defined by being small on the device.)

2. **Circle** — `LOOP-ORBIT-P` (§1). Any closed loop.

3. **Line or corner** — snap the chord direction `snap8(angle(P_{N-1} − P_0))`:
   - a **cardinal** (`N/E/S/W`) → **`line`** with that direction;
   - a **diagonal** (`NE/NW/SE/SW`) → **`corner`** with that chord direction,
     and `cw/ccw = sign(Θ)` when the corner actually curves (a quarter-arc), `nil`
     for a straight diagonal.

A half-circle arc (`|Φ| ≈ π`) sits below the loop threshold and degrades to its
chord direction (a line/corner by the snap above). The spec only blesses 90° and
360° arcs; a half-circle has no token of its own.

---

## 4. Scratch vs half-scratch — the corrected discriminator

Take two adjacent segments `A` (before a vertex) and `B` (after it). The spec:

- **scratch** = "do the gesture, then repeat it *backwards*" → `B` **retraces** `A`.
- **half-scratch** = the arrow / the Aries ♈ → `B` is the **mirror** of `A`.

The correct, length-invariant quantity is the **opening angle** between the two
arms at the vertex. Let `pivot` be the vertex, and

```
vA = P_start − pivot      (vector from the cusp back along arm A)
vB = P_end   − pivot      (vector from the cusp out along arm B)
φ  = angle(vA, vB) ∈ [0, π]
```

`φ` depends only on *directions*, never lengths. Then:

- **`φ < φ_fold` (≈ `0.15π`)** → arms collinear → **retrace** → **scratch**.
  Cross-check: reverse `B`, resample both arms from the pivot outward, require
  mean `|A_i − B_i| / S < ε_overlap`. (A short return still overlaps the *start*
  of `A`, so the overlap is measured on the shorter arm — length-invariant.)

- **`φ ≥ φ_fold`** → arms diverge symmetrically → **mirror** → **half-scratch**.
  Cross-check: `B` reflected across the bisector of `(vA, vB)` matches `A`.

The **inner shape** is the §3 primitive classification of arm `A`, re-resampled
(arm A is only half a stroke) with the cusp neighbourhood trimmed off its tail.

### 4.1 The circle special cases

Retracing or mirroring a **circle** is degenerate, and the spec says so:

- A scratch of a circle (circle, then the same circle backwards) overlaps itself —
  it is *still just a circle*. The whole-stroke loop check (§1) catches it: a
  loop drawn forwards then backwards still orbits (its signed sweep is ~0, so it
  does **not** read as a circle; it falls to the vertex path and is read as a
  `scratch` whose inner is a `circle`).

- A "half-scratch of a circle" is defined by the spec not as another circle but
  as a **chord through the circle** — the German Pluto glyph ⯖: a loop with a
  stroke crossing it. Detection (§5): a `circle` whose stroke also contains a
  straight **chord transversal** crossing the loop's interior. We emit
  `circle-half-scratch` carrying the chord direction.

---

## 5. The Pluto glyph (circle-half-scratch)

A loop with a chord crossing its interior, drawn as one stroke. Detected on the
**whole stroke**, before vertex splitting (an oval's closure point would
otherwise masquerade as a cusp and shatter the loop into bogus segments).

A Pluto is recognised by:

1. enough total angular travel to contain a loop (`G_φ ≥ *circle-min-sweep*`);
2. a genuine **chord transversal** — the longest straight run (`σ > 0.85` over
   the run) whose **endpoints both lie on the loop boundary** (`r ≥ 0.6·r_mean`)
   and which **dips into the interior** (`min r along the run < 0.5·r_mean`). A
   scratch's cusp arm can never be a transversal: one of its ends sits at the
   cusp, near the centre, not on the boundary;
3. removing the chord leaves a real loop behind (`LOOP-ORBIT-P` on the remainder).

This runs *before* the plain circle check: an off-centre chord does not pull the
whole-stroke radius ratio below the loop threshold, so a Pluto would otherwise be
swallowed by the circle check. When it fires we emit a single `half-scratch`
whose inner is a `circle` and whose direction is the chord's.

---

## 6. Multitouch — pinch isolation (expand / shrink only)

Given `n` concurrent finger strokes, sample each at start and end. Let the
centroid be `C(t) = (1/n) Σ pos_i(t)` and the radial vectors `r_i(t) = pos_i(t) − C(t)`.
Define, between start `0` and end `1`:

- **Translation** `T = |C(1) − C(0)|` — how far the whole hand moved.
- **Scale** `ρ = mean_i |r_i(1)| / mean_i |r_i(0)|`; base radius `R = mean_i |r_i(0)|`.
  Scale *displacement* `= R·|ρ − 1|`.

A pinch must be the one thing this function claims it is — radial spread /
convergence that **beats translation**:

```
scale-disp ≥ *pinch-min*  AND  scale-disp > T
  → expand (ρ > 1) / shrink (ρ < 1)
otherwise
  → NIL   (the caller classifies each finger on its own)
```

There is no rotation component. A twist (radius constant, `ρ ≈ 1`, `T ≈ 0`) can
never beat translation, so it falls through to per-finger classification, where
each finger is a quarter-arc `corner` — the spec's model of "rotation". A swipe
(`ρ ≈ 1`, large `T`) likewise falls through, where each finger is a `line`.

---

## 7. Tap vs modifier — corrected

A press has **two** stationary cases, separated by **duration** and
**concurrency**, not by displacement alone:

- **dot / tap** — stationary, **brief** (`Δt < tap_max`, ≈ 250 ms), resolves on
  its own. An *action* token.
- **modifier** — stationary, **held** (`Δt ≥ tap_max`) **or** still down while a
  *different* finger draws a stroke. A *context* token (the second hand). Carries
  its screen position / zone.

Concretely a contact is a `modifier` iff `displacement < dotₛ` **and**
(`duration ≥ tap_max` **or** it overlaps in time with another finger's moving
stroke). Otherwise a small brief contact is a `dot`. This needs per-stroke
timestamps, which the input layer records (`stroke-start`, `stroke-end`).

---

## 8. Liveness — streaming, not just on-lift

The engine emits tokens only when fingers lift, so nothing can be dragged or
scrolled live from the *discrete* channel. Liveness is a second, *provisional*
channel that runs during a stroke:

- **drag** — once a single finger has moved past `dotₛ` and keeps moving, the
  input layer streams `(:drag finger dx dy x y)` every move. A swipe / scroll is
  a *live drag*, not a discrete `pan` token (there is none).
- **live pinch** — with two fingers down, the §6 scale decomposition is run
  *incrementally* and streamed as `(:pinch ρ cx cy)`, so zoom feels continuous.

The discrete gesture language (§1–5) is unchanged; liveness is additive. On lift,
a stroke consumed as a live drag is suppressed from the discrete stream.

---

## 9. Tuning constants (all in `src/stroke.lisp`)

| symbol                       | meaning                                     | default  |
|------------------------------|---------------------------------------------|----------|
| `*resample-n*`               | resample count                              | 64       |
| `dotₛ , dotₗ`               | dot max bbox / max length (px)              | 38 / 30  |
| `*circle-min-sweep*`         | min **signed** centroid sweep for a loop    | 1.4π     |
| `*circle-min-radius-ratio*`  | min min/mean radius about centroid          | 0.25     |
| `*circle-max-cusp-ratio*`    | max interior peak ratio (max/mean τ) in a loop| 7.0      |
| `*loop-max-straightness*`    | max `|start−end|/L` for a closed loop       | 0.45     |
| `*vertex-turning*`           | min windowed turn for a cusp                | 0.30π    |
| `*vertex-peak-ratio*`        | cusp must beat this × mean windowed turn     | 1.9      |
| `*vertex-window-frac*`       | window fraction (`w = N/12`)                | 1/12     |
| `*fold-angle*`               | arm angle: scratch ↔ half-scratch           | 0.15π    |
| `ε_overlap` / `ε_mirror`     | retrace / mirror residual (`/S`)           | 0.22 / 0.30 |
| `*smooth-passes*`            | heavy-smoothing passes for turning math     | 3        |
| `*pinch-min*`                | min scale displacement `R·|ρ−1|` (px)       | 26       |
| `tap_max`                    | dot ↔ modifier duration (µs)               | 250000   |

Lengths are expressed against `S` (stroke scale) wherever a length is compared,
so the same gesture small or large, fast or slow, classifies identically.
