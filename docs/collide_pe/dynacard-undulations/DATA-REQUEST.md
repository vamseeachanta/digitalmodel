# Data request — Collide "Dynamometer Discussions" well

What we would need to take this from *"why the undulations?"* (answered) to a
full pump diagnosis. Ordered by how much each item actually changes the answer,
not by how easy it is to ask for.

Everything already posted in the thread is listed at the bottom under
[Already have](#already-have) — no need to resend those.

---

## Data gap matrix

Each gap matches the numbered request below. In a private working copy,
enter each confirmed value and mark `[x]` in the same row. A blank means
unknown. Keep well records and raw files private. Use the
[roadmap](#analysis-roadmap) to decide what can be reported.

| Gap | Evidence needed | Have | Value | What it establishes |
|---|---|---|---|---|
| G1 | Rod tally or last workover ticket (reopened) | [ ] | | Check the weight of the installed string against the measured loads. |
| G2 | Load-cell make, model, last calibration and zeroing conditions | [ ] | | Distinguish a zero offset from a scale error. |
| G3 | Hours pumped on the production day | [ ] | | Separate downtime from a shortfall during pumping. |
| G4 | Tubing inside diameter, anchor status and bottom-section inclination | [ ] | | Account for tubing movement and use rod clearance and inclination to check for buckling. |
| G5 | Fluid level with depth reference | [ ] | | Set net lift and check the peak load against the static load. |
| G6 | Oil gravity and formation volume factor | [ ] | | Compare production and displacement at the same fluid conditions. |
| G7 | Fluid viscosity or bottomhole temperature | [ ] | | Estimate damping along the rod string. |
| G8 | Pumping unit designation | [ ] | | Identify the gearbox rating. |
| G9 | Unit geometry, counterbalance moment and structural imbalance | [ ] | | Calculate net crank torque. |
| G10 | Motor nameplate | [ ] | | Check power demand against the drive rating. |
| G11 | Raw load and position samples with timestamps | [ ] | | Measure peak spacing directly. |
| G12 | Controller downhole card for the same stroke | [ ] | | Cross-check the calculated pump card. |
| G13 | Consecutive strokes and a repeat card on another date | [ ] | | Separate variation between strokes from change over time. |

## What the current card shows

The table uses the reported string and the recorded load scale. Recheck
string properties against G1 and absolute loads against G1 and G2 before
using them for a diagnosis.

| Result | Value |
|---|---|
| Rod-string natural frequency `No` | 58.3 SPM |
| Load-peak interval `dt = 60/No'` | 1.03 s |
| `N/No'` | 0.110 |
| Predicted undulations per half-stroke | 4.56 (4 clear humps observed) |
| String spring rate `Kr` | 271.7 lb/in |
| `Skr` | 11,141 lb |
| Rod weight in air `Wr` | 6,863 lb |
| PPRL / MPRL | 12,438 / 9,274 lb |
| Card area | 5,829 ft-lb/stroke |
| Polished-rod power | 1.13 hp |

**The undulations are normal.** At `N/No' = 0.11` a 4,200 ft string will always
ring roughly four times per half-stroke; the absence of undulations is what
would be surprising.

---

## Tier 1 — blocking. Without these, no diagnosis is defensible.

### 1. Rod string, as actually run — reopened

> "4200' of 3/4" steel rods" — Reed, Collide thread, 27 July 2026

That answer does not fit the card. The measured minimum polished-rod load
(9,274 lb) is 2,411 lb heavier than 4,200 ft of 3/4 in rod weighs in air
(6,863 lb at 1.634 lb/ft). Friction acts upward on the downstroke, so it lowers
polished-rod load and widens a card; it cannot lift the whole card.

Two hard limits apply to any string: MPRL must not exceed the rod weight in
air `Wr`, and PPRL must not fall below the static upstroke load `Wrf + Fo`
(`Wrf = Wr (1 - 0.128 x 0.85)`, `Fo = 2,096 lb` as computed in `analyze2.py`).
That `Fo` assumes the fluid level is at the pump (net lift 4,300 ft), which is
the largest `Fo` the well can have; the fluid level is still unknown (item 5).
For a single-diameter 4,200 ft string (API rod weights including couplings),
with the fluid level at the pump:

| Rod | `Wr` (lb) | MPRL − `Wr` (lb) | `Wrf + Fo` (lb) | PPRL − (`Wrf + Fo`) (lb) | Verdict |
|---|---:|---:|---:|---:|---|
| 3/4 in | 6,863 | +2,411 | 8,212 | +4,226 | MPRL impossible |
| **7/8 in** | 9,341 | −67 | 10,420 | +2,018 | **Both limits met** |
| 1 in | 12,197 | −2,923 | 12,965 | −527 | PPRL impossible if the fluid level is at the pump; met if it is shallower than about 3,130 ft below surface (item 5) |

7/8 in is the only size that meets both limits with the fluid level at the pump.
A shallower fluid level lowers `Fo`: across the 3,000–4,300 ft range in the
note under item 7, 7/8 in meets both limits at every level, 3/4 in fails the
MPRL limit at every level (that limit does not depend on `Fo`), and 1 in also
meets both limits if the fluid level is shallower than about 3,130 ft. So two
causes stay open, and neither should be put to the operator as fact until one
is confirmed:

1. **The string is heavier than recorded** — for example 7/8 in rod, 1 in rod
   if the fluid level is high, or heavier top joints that never reached the
   paperwork. Ask for the rod tally or the last workover ticket.
2. **A load-cell zero or scale offset** (item 2).

### 2. Load-cell make, model, and last calibration date

Check whether the cell was zeroed with the rods hanging or unloaded. A
constant zero offset cancels in load differences. A scale error changes
those differences too, so check the calibration before relying on card
area or power. The timing of the peaks is independent of either correction.

### 3. Runtime — hours per day the unit actually pumped

Was the unit running 24 h, or cycling on a pump-off controller / timer?

*Why it matters more than it looks:* a unit on a 50% duty cycle produces half
the fluid with a perfectly healthy pump. That is indistinguishable from 50%
fillage if you only look at daily volume. Any efficiency number we quote
without runtime is not a measurement, it's an assumption — so we report it as
undetermined rather than guess.

---

## Tier 2 — unlocks the calculated downhole card

This is the piece both commenters in the thread asked for, and the only way to
separate pump-off from gas interference from a worn pump.

### 4. Tubing ID, anchor status and bottom-section inclination

Give the tubing inside diameter in inches and say whether the tubing is
**anchored**. Nominal size (2-3/8 in, 2-7/8 in …) alone cannot establish
the clearance between the rod and the tubing.
Unanchored tubing breathes with the rod string and changes both the card shape
and the effective plunger stroke.

For the buckling check, give the inclination of the bottom rod section in
degrees from vertical. If the angle varies, send a directional survey with
measured depths in feet and inclinations in degrees covering the full
section down to the pump.

### 5. Fluid level above the pump

From an acoustic shot if one exists. We currently assume the pump is submerged
to its setting depth, which is the pessimistic bound.

### 6. Oil gravity (°API) and formation volume factor `Bo`

Needed to convert surface barrels to reservoir barrels before any efficiency
claim.

### 7. Produced-fluid viscosity, or bottomhole temperature

Sets rod-string damping, which controls how much of the ringing survives down
to the pump.

> **Note on precision:** items 5 and 6 matter less than they appear. Sweeping
> specific gravity 0.80–0.90 and fluid level 3,000–4,300 ft moves theoretical
> displacement only from **38.3 to 41.7 bfpd** — about ±4%. Reasonable
> estimates are fine; we do not need exact numbers. Runtime (item 3) swings the
> answer far harder than either.

---

## Tier 3 — unlocks the gearbox / torque / power checks

### 8. Pumping unit API designation

The full nameplate, e.g. `C-228D-200-74`. The `C-66` mentioned in the thread is
an **Arrow Engine natural-gas engine** — the prime mover — not a pumping-unit
or gearbox rating, so it doesn't give us a torque limit.

### 9. Unit geometry dimensions and counterbalance

The API 11E dimension sheet for that unit (`A`, `C`, `I`, `K`, `P`, crank
radius, phase angle), plus counterbalance moment and structural imbalance.
Without these the torque calculation cannot run at all.

### 10. Motor nameplate

Horsepower, voltage, NEMA class — for the electrical/power side.

---

## Tier 4 — better data beats more data

### 11. The raw card file, not a screenshot

A `.dyn` export or a timestamped CSV of load and position, straight from the
controller.

*Why this is worth more than several items above:* time read off a
position-axis card is inherently uncertain, because polished-rod velocity goes
to zero at both stroke ends. The same ±1.5 in digitizing error costs:

| Peak position | Rod velocity | Time uncertainty |
|---:|---:|---:|
| 7.5 in | 10.62 in/s | ±0.14 s |
| 23.5 in | 13.59 in/s | ±0.11 s |
| 35.0 in | 9.71 in/s | ±0.15 s |

With uncertainties that size, the apparent peak-to-peak spacings of 1.24 s and
0.95 s are **not distinguishable from each other**, and both are consistent
with the predicted 1.03 s. A raw time-series file removes this entirely.

### 12. A downhole card from the controller, if it can produce one

Lets us check our calculated card against the controller's, which is the
fastest possible validation of both.

### 13. Several consecutive strokes, and a card from a different day

The posted card shows overlaid strokes ("Display all"). Stroke-to-stroke
variability distinguishes a steady condition from an intermittent one, and a
second date shows whether anything is trending.

---

## Already have

From the thread, no need to resend:

- Surface stroke 41 in · pump setting depth 4,300 ft · 6.4 SPM
- 1-1/4 in top-hold-down insert pump
- Tubing pressure building to 150 psi (Baird valve setpoint) · casing 25 psi
- Production 23 bbl oil, 0 water, previous day
- The surface card itself (digitized to ±40 lb / ±0.3 in)

---

## Analysis roadmap

Each stage builds on the previous one. Request G11 early if available so
the timing check can use measured timestamps.

| Stage | Additional gaps to resolve | Deliverable |
|---|---|---|
| A | G1–G3 | Check card consistency, reconcile the load datum and compare production with hours pumped. |
| B | G4–G7 | Calculate the downhole card and fillage. Compare the geometric evidence for pump-off, gas interference and wear. |
| C | G8–G10 | Compare torque with the gearbox rating and check counterbalance, power demand and rod loading. Use G4 to screen for sinusoidal and helical buckling. If inclination is unknown or any part of the bottom rod section is vertical, report both verdicts as undetermined. |
| D | G11–G13 | Compare the calculated card with the controller card, measure variation across strokes and look for trends across dates. |

Stage A remains open until the tally and calibration reconcile the loads
and runtime is known. At stage B, report possible causes as hypotheses.
Withhold classifier confidence until validation against labelled field cards.

---

## Beyond this well — building a calibration set

*This section is general. Forward it to anyone it might suit.*

### Where the work actually stands

The physics is done. Surface-to-downhole card conversion reproduces reference
cards to within about 1% (median 0.9% normalised RMSE, correlation 1.000
across five validation wells), including deviated hole.

The **diagnostic layer is not**. Pattern recognition is currently calibrated on
synthetically generated cards, meaning it recognises shapes a computer drew
rather than shapes a well made. On a real field card it returns answers that
do not survive scrutiny — including a rod-parting call, at full confidence, on
a well that produced 23 barrels the day before.

That is a data problem, not an algorithm problem, and it is stated here rather
than papered over.

### What is actually valuable

A dynamometer card on its own contributes almost nothing to calibration. What
makes one valuable is **knowing how it turned out**. The outcome is the label,
and without labels more cards teach a classifier nothing.

In rough order of usefulness:

| Value | What | Why |
|---|---|---|
| Highest | Card + what was found on the pull | The workover or pulling report is the important half |
| Highest | Before/after pair on one well | Same string, known change — the cleanest possible signal |
| High | Confirmed **healthy** cards | Harder to come by than sick ones, and the baseline everything is measured against |
| Useful | Raw `.dyn` or timestamped CSV | Removes the timing uncertainty that screenshots carry |
| Useful | Repeat cards over months | Shows what a condition looks like developing, not just arrived |

Minimum context to make a card usable: rod string, pump size and setting
depth, stroke, SPM, and roughly what the well makes.

### The trade, plainly

**You send data. We do the analysis and send it back** — your wells, worked
properly, at no charge. That part starts immediately, not in three months.

**This is an open source effort, not a product built toward a licence fee.**
The code is already public. Check the arithmetic, hand it to your own
engineer, or ignore us entirely and still use it. There is nothing to get
locked into, and nothing that can be taken away later.

**Early contributors are supported for life.** As stated — not an introductory
rate that changes once the thing works. The people who contribute cards while
the diagnostics are still rough are the reason it becomes trustworthy at all,
and that earns permanent standing.

**It does not stop at dynacards.** Rod string design, unit sizing, gas
interference, production troubleshooting — anything across your operations.
Better to be useful broadly than narrowly correct about one card.

Alongside that:

- A diagnostics package: surface card in, downhole card and a ranked list of
  likely conditions out, with a **measured** accuracy figure behind it rather
  than a marketing one
- Your own wells run through it first
- Well identifiers kept out of anything public — the existing validation set is
  anonymised the same way

Target is roughly three months from a workable set of labelled cards.

### The honest caveat, kept in view

Until a real-card accuracy number exists, any diagnosis from this system
should be read as a hypothesis to check against the well, not a finding. The
calculated downhole card and the geometric measurements are trustworthy today;
the *labels* placed on them are not yet.
