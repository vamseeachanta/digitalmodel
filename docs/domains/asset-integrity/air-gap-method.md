# Supplied-data air-gap arithmetic

## Summary

The API calculates geometric clearance and compares it with a supplied minimum.
It reports the first sampled breach of that minimum. It does not establish a
complete fixed-platform assessment or select design-basis criteria.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| Initial | 2026-10-28 | Define supplied-data subtraction and sampled comparisons with independent arithmetic checks. |
| 2 | 2026-12-24 | Add the supplied-coefficient wave-in-deck silhouette screen (#3443). |
| 3 | 2026-12-27 | Add the remediation option screen: required deck raise over supplied samples (#3443). |

## API and datum contract

`digitalmodel.asset_integrity.air_gap` supplies immutable typed records.
`Elevation(value_m, datum)` describes an elevation positive upward, in metres.
`AirGapBasis(deck_underside, still_water, crest_height_m, required_clearance_m)`
holds the fixed basis. Both elevations require exactly matching, nonblank datum
labels; no datum conversion or label normalization is performed. Matching labels
are a caller assertion, not independent evidence of survey compatibility.
Crest height is measured upward from the supplied still-water elevation.

`calculate_air_gap(basis, subsidence_m)` uses supplied downward deck movement:

```text
clearance = deck underside - subsidence - still water - crest height
margin = clearance - required clearance
meets_required_clearance = clearance >= required clearance
```

All quantities are in metres. Subsidence, crest height and required clearance
must be nonnegative; elevations may be negative. Missing, nonnumeric and
nonfinite quantities are rejected, including nonfinite derived results.
Equality meets the supplied minimum. Translating both elevations by the same
offset leaves the subtraction unchanged in exact arithmetic; results use binary
floating-point arithmetic and carry its rounding limits.

`evaluate_sampled_air_gap(basis, samples)` accepts a nonempty sequence of
`SubsidenceSample(date_label, subsidence_m)` records. Each annual date label is
an integer paired with its value. Labels must strictly increase; duplicates and
unordered inputs raise `ValueError`. Inputs are never sorted. Subsidence values
need not increase. The result contains ordered `samples` and
`first_sampled_breach`, the first supplied label with clearance below the minimum,
or `None` if no supplied sample breaches it.

## Independent synthetic hand calculation

The example is defined solely for subtraction checks: deck underside D = 10 m,
still water W = 2 m, crest C = 3 m and required clearance = 1 m, with one
shared synthetic datum. The table evaluates D - S - W - C and then subtracts
the supplied minimum; none of these numbers is an environmental or code criterion.

| Annual label | Supplied S (m) | Clearance calculation (m) | Margin calculation (m) | Meets supplied minimum |
| --- | --- | --- | --- | --- |
| 2000 | 0 | 10 - 0 - 2 - 3 = 5 | 5 - 1 = 4 | Yes |
| 2001 | 2 | 10 - 2 - 2 - 3 = 3 | 3 - 1 = 2 | Yes |
| 2002 | 4 | 10 - 4 - 2 - 3 = 1 | 1 - 1 = 0 | Yes |
| 2003 | 5 | 10 - 5 - 2 - 3 = 0 | 0 - 1 = -1 | No |

The first sampled breach is labelled 2003. A continuous crossing date is not
inferred. The tests assert these independently written values and use synthetic
offsets and boundary probes solely to check input and coordinate contracts.

## Supplied-data limitations

Deck elevation, still water, crest height, subsidence and minimum clearance
require an independently established basis. Labels identify samples only: no
calendar-year duration convention, interpolation, forecast rate or subsidence
model is introduced. No uncertainty allowance is inferred. A result above the
supplied minimum establishes only this geometric comparison.

Environmental selection, code criteria, remediation advice and economic
decisions remain outside this API; the remediation screen below reports
geometry only. The capability status
(engine, Not Evaluated) is unchanged; revision 2 adds the wave-in-deck screen to
the offering-catalog notes. Issue #3443 remains open for those
independently sourced parts and broader platform qualification.

## Wave-in-deck silhouette screen

`screen_wave_in_deck(basis, subsidence_m, silhouette)` estimates the drag load
on a rectangular deck silhouette when the crest rises above the lowered deck
underside. `DeckSilhouette(height_m, width_m, drag_coefficient, velocity_m_s,
water_density_kg_m3)` carries every coefficient; the engine selects none.

```text
h = min(max(0, (W + C) - (D - S)), silhouette height)
A = h * silhouette width
F = 0.5 * rho * Cd * V^2 * A          (N; reported in kN)
force elevation = D - S + h / 2      (None when h = 0)
```

V is the speed the caller applies to the silhouette, with any wave-kinematics
or current-blockage factors already included. The force elevation is the
centroid of the wetted rectangle under uniform loading. The first moment
about the underside divided by the area gives (width × h² / 2) / (width × h)
= h / 2 for h > 0. See OpenStax, *University Physics*, volume 1,
[§6.4](https://openstax.org/books/university-physics-volume-1/pages/6-4-drag-force-and-terminal-speed)
for quadratic drag and
[§9.6](https://openstax.org/books/university-physics-volume-1/pages/9-6-center-of-mass)
for the first moment of a uniform distribution.

The screen validates the supplied minimum but does not compute a clearance
margin. It takes exact differences of the supplied binary values before
rounding the depth. This preserves small movements at a large common datum.
Exact contact gives h = 0 and no force elevation. Rounded inputs can leave a
tiny overlap (2.8e-17 m for D = 0.3, W = 0.1, C = 0.2, S = 0).
Height, width, Cd and rho must be positive. V may be zero. A dry deck or zero
speed gives zero force. The screen rejects overflow, including overflow of
the force in newtons, and positive areas or loads that round to zero.

The result carries `screening_only=True`. Screening result. Verify with a
qualified engineer before use. Conformance with API RP 2A-WSD is **not
established**. The edition, commentary reference C17.6.2 and coefficient
and factor values have not been verified against an official copy.
The caller supplies Cd and any kinematics and blockage adjustments.

Hand check (synthetic): D = 10, W = 2, C = 3, S = 7, silhouette 5 m high and
30 m wide, Cd = 2.0, V = 4 m/s, rho = 1025 kg/m3.

| Quantity | Calculation | Value |
| --- | --- | --- |
| Inundation h | (2 + 3) - (10 - 7) = 2, below the 5 m cap | 2 m |
| Area A | 2 x 30 | 60 m2 |
| Force F | 0.5 x 1025 x 2.0 x 4^2 x 60 / 1000 | 984.0 kN |
| Force elevation | 3 + 2 / 2 | 4 m |

With a 1.5 m silhouette the cap governs: A = 45 m2, F = 738.0 kN at 3.75 m.
Remediation options (living with the load, raising the topside, decommissioning)
remain outside this API.

## Remediation option screen

`screen_remediation_options(basis, samples, through_label, lift_capacity_m=None)`
screens three options over the supplied samples up to `through_label`, the last
annual label of the target life. A supplied sample must carry that label; no
subsidence rate is fitted and no sample is extrapolated. Raising the deck
underside by L adds L to every sampled clearance, so:

```text
required lift = max(0, max over samples of (required clearance - clearance))
```

The governing label is the sample with the largest shortfall, which need not be
the last one when supplied subsidence values decrease.

| Option | Decided by the screen | Not established by the screen |
| --- | --- | --- |
| `continue` | True when every sample meets the supplied minimum, else False | Wave-in-deck and platform assessment, manning or shut-in limits |
| `raise_topside` | Required lift; True or False against a supplied jacking capacity (equality meets it) | Structural, jacking and lift feasibility; None when no capacity is supplied |
| `decommission` | Nothing (None) | Timing and cost |

`decision` reads "not established": the choice between the options is economic
and operational. With the example above (shortfall = S - 4 m) and a further
sample 2004 with S = 6.5 m, the screen through 2002 needs no lift, through 2003
needs 5 - 4 = 1 m (governing 2003) and through 2004 needs 6.5 - 4 = 2.5 m
(governing 2004). A supplied capacity of 2.0 m is short of 2.5 m; 2.5 m meets
it. `tests/asset_integrity/test_remediation_screen.py` asserts these values and
re-runs the sampled check on the raised deck.
