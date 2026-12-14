# Roll damping check for #4671

The zero-speed appendage sum and the eddy term on the same amplitude
basis agree with an independent in-house calculation within 1%. The
reference leaves skin friction blank. A three-term comparison therefore
needs a separate friction estimate.

The synthetic 80 m barge has 12 m beam, 4 m draft and KG of 3.5 m.
It rolls through a 6° amplitude with an 8 s period. The 21 stations are
4 m apart. From each end, the first two are parabolic, the third is a
rounded rectangle of 8 m beam and the rest have full beam.

| Term in N m s/rad | Reference | Test result |
|---|---:|---:|
| Eddy, reference convention | 146,780.56 | 146,780.20 |
| Two bilge keels, rudder, skeg and two fins | 422,835.42 | 422,835.42 |
| Reference subtotal | 569,615.98 | 569,615.62 |
| Skin friction, Chakrabarti (2001), eqs. 8–10 | 53,492.58 | 53,492.58 |
| Subtotal plus estimated friction | 623,108.55 | 623,108.19 |

## Why the eddy results differ

Lloyd (1998), §12.3, Fig. 12.3 gives the Z1 and Z2 curves for sectional
drag. The test interpolates the rounded curves and integrates the output
of `drag_route_eddy_damping`. The reference uses amplitude squared where
the module uses amplitude once. At 6°, the module returns 1,401,647.66
N m s/rad. Multiplying by the amplitude in radians gives the first row.
Only the test makes this conversion.

The separate Ikeda pressure model in `eddy_damping_sections` gives
4,883,760 N m s/rad with the same station weights, a parabolic area
coefficient of 2/3, and radii of 0.70, 0.25 and 0.40 m respectively.
It uses a different pressure fit. The 1% agreement does not extend to it.

## Coverage

- `diffraction.roll_damping` converts a supplied total to and from percent
  critical. The reference assumes a gyration radius of 0.34 times draft
  and zero added inertia. On that basis the subtotal is 5.8515% of critical.
- `roll_damping_components` supplies quadratic linearisation. The test
  supplies the Z1/Z2 lookup and appendage geometry. The module has a
  dedicated bilge-keel model including hull pressure, but no separate
  rudder, skeg or fin models. This check uses drag alone for all four
  types (Lloyd, §12.5.1). It excludes forward-speed appendage lift.
- The friction check uses the module's turbulent wetted-area estimate.
  Lloyd's local surface integral (§12.4) remains unverified.
