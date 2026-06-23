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

## 1. Momentum analysis — compound stroke detection

Each resampled point carries a timestamp `t_i`. The **inter-point delta**
`δ_i = t_{i+1} − t_i` reveals the finger's speed: a **pause** (δ ≫ median)
means the finger decelerated — either a braking reversal (scratch) or a change
of intent between separate gestures.

`src/stroke.lisp` defines `analyze-momentum` which classifies each point
into momentum events based on raw dt / median-dt ratios (not smoothed
velocity, because smoothing washes out brief pauses at turnarounds):

- **dt-median** = median of all `δ_i`.
- **`:stop`** — any `δ_i > 30 × dt-median` (compound junction, finger lifted).
- **`:brake`** — any `δ_i > 5 × dt-median` (intentional reversal / scratch turnaround).
- **`:glide`** — `δ_i` consistently near the median (continuous sweep).
- **`:unknown`** — no timestamps available (synthetic data, geometry decides).

`:stop` events gate whole-stroke checks (Pluto, circle-orbit) — a compound
stroke has enough sweep and straight runs to fool those detectors, but the
pause proves it's multiple gestures. `:stop` events are also added as
timing vertices for compound splits.

---

## 2. Loop detection — by orbit, not by tangent turning

A `circle` is **any closed loop**: a circle, an oval, a blobby loop, even one
that does not quite close. The question is shape-invariant: *does the path orbit
its centroid?* For each sample take the angle `φ_i = atan2(P_i.y − C_y, P_i.x − C_x)`
about the centroid `C`, and accumulate, over the lightly-smoothed points:

- **Signed sweep** `Φ = Σ wrap(φ_{i+1} − φ_i)` — net angular travel (sign = orientation).
- **Gross sweep** `G_φ = Σ |wrap(φ_{i+1} − φ_i)|` — total bending ignoring sign.
- **Radius ratio** `r_min / r_mean` — does the path hug the centre, or cross it?

`LOOP-ORBIT-P` (a closed loop drawn once around) requires all of:

1. **`r_min / r_mean ≥ *circle-min-radius-ratio*`** (≈ 0.25) — the path hugs the
   centre. A line/corner crosses its centroid (`ratio → 0`); a loop does not.
2. **`|Φ| ≥ *circle-min-sweep*`** (≈ 1.4π) — drawn once, one way.
3. **`σ < *loop-max-straightness*`** (≈ 0.45) — closure. A loop begins and ends
   near the same point; an open V / arrow does not.

and `CIRCLE-ORBIT-P` (a genuine circle / oval) adds:

4. **interior peak ratio `max|τ_k| / mean|τ_k| < *circle-max-cusp-ratio*`**
   (≈ 7), where `τ_k` is the windowed turning of §3.  This is what tells a
   genuine oval from an arrow: a smooth loop spreads its turning evenly, while
   a cusp is a sharp *spike*.

A `circle`'s orientation is `sign(Φ)`.

---

## 3. Vertices — splitting one stroke into segments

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

**Two smoothings, one resampling.** Turning math wants the path *heavily*
smoothed; cusp detection wants it *lightly* smoothed. Both share indices:
vertices are found on a light (1-pass) copy, while loop/primitive math uses a
heavy (3-pass) copy.

**Timing refinement.** When timestamps are available, each geometric vertex is
shifted to the position of maximum `δ_i` within ±3 positions. The geometric
vertex is often 1–2 positions off from the actual timing pause.

**Backward elimination.** After splitting and classifying, if extra vertices
produce spurious tokens, each vertex is tried for removal. If removing a vertex
reduces the token count, it was spurious (e.g. a corner's bend detected as a
junction). Ties are broken by preferring splits where the first segment has
higher straightness (more LINE-like = cleaner primitive).

Collect **all** vertices (non-maximal-suppressed). They split the stroke into
segments `[0..k₁], [k₁..k₂], …`.

- **0 vertices** ⇒ one primitive (§4).
- **≥1 vertex** ⇒ a compound stroke (§5).

---

## 4. Primitive (single-segment) classification

Given one segment, in this order:

1. **Dot** — `S < dotₛ` **and** `L < dotₗ`. A tap. (Absolute px is fine; a tap is
   defined by being small on the device.)

2. **Circle** — `CIRCLE-ORBIT-P` (§2). Any closed loop. Uses a lightly-smoothed
   copy for cusp detection (cusps are flattened by heavy smoothing).

3. **Line or corner** — snap the chord direction `snap8(angle(P_{N-1} − P_0))`:
   - a **cardinal** (`N/E/S/W`) → **`line`** with that direction;
   - a **diagonal** (`NE/NW/SE/SW`) → **`corner`** with that chord direction,
     and `cw/ccw = sign(Θ)` when the corner actually curves (a quarter-arc), `nil`
     for a straight diagonal.

A half-circle arc (`|Φ| ≈ π`) sits below the loop threshold and degrades to its
chord direction (a line/corner by the snap above).

---

## 5. Scratch vs half-scratch — rewrite rules

A scratch is not a *shape* — it is a **rewrite rule** on adjacent tokens. The
classifier first classifies all segments as primitives (§4), then scans for
adjacent pairs that can be **coalesced** into a compound gesture.

### The rewrite

Given two adjacent segments `A` (before a vertex) and `B` (after it):

- **scratch** = `B` **retraces** `A` → arms collinear + overlapping.
- **half-scratch** = `B` is the **mirror** of `A` → arms diverge symmetrically.

The **opening angle** `φ` between the two arms at the vertex determines which:

```
vA = P_start − pivot      (vector from the cusp back along arm A)
vB = P_end   − pivot      (vector from the cusp out along arm B)
φ  = angle(vA, vB) ∈ [0, π]
```

- **`φ < φ_fold` (≈ `0.15π`)** → arms collinear → **retrace** → **scratch**.
  Cross-check: reverse `B`, resample both arms from the pivot outward, require
  mean `|A_i − B_i| / S < ε_overlap`.

- **`φ ≥ φ_fold`** → arms diverge symmetrically → **mirror** → **half-scratch**.
  Cross-check: `B` reflected across the bisector of `(vA, vB)` matches `A`.
  When timing is known, mirror also requires overlap (diverging + no overlap =
  two separate gestures, not a continuous cursive motion).

### Momentum and the scratch / half-scratch distinction

The momentum event at the vertex (derived from `analyze-momentum`)
determines how the two arms interact:

- **`:brake`** — dt > 5× median → intentional reversal → **scratch**
- **`:glide`** — dt near median → continuous sweep → **half-scratch**
- **`:unknown`** — no timing data → geometry alone decides
- **`:stop`** — dt > 30× median → the pair may still form a compound
  (a pause with a bona-fide retrace/mirror is still a compound — `:stop`
  only gates whole-stroke detectors, not the rewrite rules)

When `momentum = :glide` and arms diverge with no overlap, the pair is
classified as **two separate gestures** (cursive crossing, not a mirrored pair).

### Backward absorption

When a scratch is found at segments `(i, i+1)`, the rewrite also tries
extending arm A backward to absorb segment `i-1`. If the combined arm still
forms the same scratch/half-scratch, the previous segment is absorbed (it was
split by a false geometric vertex, e.g. a corner's bend).

### The inner shape

The **inner shape** is the §4 primitive classification of arm `A`, re-resampled
(arm A is only half a stroke) with the cusp neighbourhood trimmed off its tail.

---

## 6. The Pluto glyph (circle-half-scratch)

A loop with a chord crossing its interior, drawn as one stroke. Detected on the
**whole stroke**, before vertex splitting.

A Pluto is recognised by:

1. enough total angular travel to contain a loop (`G_φ ≥ *circle-min-sweep*`);
2. a genuine **chord transversal** — the longest straight run (`σ > 0.88` over
   the run) whose **endpoints both lie on the loop boundary** (`r ≥ 0.6·r_mean`)
   and which **dips into the interior** (`min r along the run < 0.5·r_mean`);
3. removing the chord leaves a real loop behind (`LOOP-ORBIT-P` on the remainder).

**Timing gate.** The Pluto check is **skipped** when the stroke has `:stop`
events (§1) or a sharp reversal (windowed turning > 0.9π): a LINE+CIRCLE
compound has enough sweep and a straight enough LINE segment to fool the
chord detector, but the 30× pause proves it's two separate gestures.

This runs *before* the plain circle check. When it fires we emit a single
`half-scratch` whose inner is a `circle` and whose direction is the chord's.

---

## 7. Multitouch — pinch isolation (expand / shrink only)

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

## 8. Tap vs modifier — corrected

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

## 9. Liveness — streaming, not just on-lift

The engine emits tokens only when fingers lift, so nothing can be dragged or
scrolled live from the *discrete* channel. Liveness is a second, *provisional*
channel that runs during a stroke:

- **drag** — once a single finger has moved past `dotₛ` and keeps moving, the
  input layer streams `(:drag finger dx dy x y)` every move. A swipe / scroll is
  a *live drag*, not a discrete `pan` token (there is none).
- **live pinch** — with two fingers down, the §7 scale decomposition is run
  *incrementally* and streamed as `(:pinch ρ cx cy)`, so zoom feels continuous.

The discrete gesture language (§1–6) is unchanged; liveness is additive. On lift,
a stroke consumed as a live drag is suppressed from the discrete stream.

---

## 10. Tuning constants (all in `src/stroke.lisp`)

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
| (momentum) stop threshold    | dt > 30× median → compound junction         | 30×      |
| (momentum) brake threshold   | dt > 5× median → scratch reversal           | 5×       |
| (momentum) glide threshold   | dt < 1.5× median → continuous sweep         | 1.5×     |

Lengths are expressed against `S` (stroke scale) wherever a length is compared,
so the same gesture small or large, fast or slow, classifies identically.
