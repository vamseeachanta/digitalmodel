# Nozzle weld fatigue at two inspection extents

**Design life and inspection credit are not established.** At the same
193.403 MPa range, the assumed factors give 8,786 and 52,510 cycles.
Changing inspection coverage alone leaves the calculated life unchanged.
Screening result. Verify with a qualified engineer before use.

## Basis

The [public nozzle study](../asset-integrity/calculix-nozzle-vessel.md#pressure-cycling-at-the-junction)
cycles pressure from 0 to 2 MPa and back with proportional cap loads.
Use the larger linearised membrane plus bending face value on the junction
line at 0.3125 mm mesh spacing. The unloaded tensor is zero. The full range
is 193.403 MPa, equivalent to 96.7015 MPa amplitude. The model omits the
weld profile. Exclude the singular edge peak and apply the notch factor once.

Assume an as-welded full penetration groove weld and ultrasonic examination
over the stated fraction of weld length. Each K is an **independent assumed
input** selected to check the ratios in [#5621](https://github.com/vamseeachanta/digitalmodel/issues/5621).
The pairing with coverage is arbitrary. The reference is ASME BPVC VIII-2
(2021), §5.5.3, Tables 5.11 and 5.12, assumed from the issue and
[library edition](../../../src/digitalmodel/fatigue/sn_library.py).
The table pages, quality levels and Annex 3-F curve fit are unverified.
The seven unconfirmed library rows remain disabled.

## Hand check

Use an assumed single-slope smooth-bar model in MPa with full range
S = K × 193.403 and N = 10¹³ / (S³ × √S). At K = 1 the denominator is
7,234,185.14 × 13.906941 ≈ 100,605,384, giving N₀ = 99,398.26 cycles.
Divide N₀ by K³ × √K, or 11.3137085 and 1.8929292 respectively.

| Examined | Assumed K | S (MPa) | N (cycles) | N₀/N |
|---:|---:|---:|---:|---:|
| 10% | 2.0 | 386.8060 | 8,785.65 | 11.3 |
| 100% | 1.2 | 232.0836 | 52,510.29 | 1.9 |

Table 1. Assumed nozzle cases. Ratios agree with the public issue to one
decimal place. No published ASME life for this synthetic example was verified.

## Reproduce

Run `python -m pytest tests/fatigue/test_weld_fsrf.py -k nozzle_sheet`.
The test reads the saved mesh row and checks each life within 0.005 cycles.
For a project calculation, record the edition, table and page in
`factor_basis` and independently check the curve and stress convention.
