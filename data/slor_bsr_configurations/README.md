# Static SLOR and buoyancy-supported riser examples

All six 2,200 m cases exceed the **assumed** 1,250 kN axial limit per steel
catenary riser (SCR). The nominal case exceeds it by 55.720 kN. Removing one
SCR reduces the total suspended load but leaves the individual SCR check
governing. The other 16 cases meet the stated static limits.

The five input rows reproduce public, generic examples. All dimensions,
loads and limits are **assumed**. [Sources](sources.yml) pins the two
revisions. The comparisons below use published repository results.
Independent field or solver validation is **not established**. No design
standard supplies these limits. The force and buoyancy balances follow
OpenStax, *University Physics Volume 1* (2016), §§12.1 and 14.4.

## Single-line offset riser (SLOR)

Two depths × two flooding states give four cases. The 1,500 m example
uses a pinned base and a vertical can with eight equal compartments.
The upright gooseneck depth is 1,500 − 1,360 = 140 m. With a 10 m host
hang-off, the jumper rises 130 m over a 250 m span.

- The gross displacement is π × 2.3² × 20 m³. For f flooded compartments
  the net lift is [1,025 × π × 2.3² × 20 × (1 − f/8) − 90,000] × 9.80665 N.
- For arc length 340 m, b = √(340² − 130²)/2. Substituting a = 104.39782444 m
  gives 2a asinh(b/a) = 250 m. The downward load at the can is
  300 × [340 − 130 × √(1 + (a/b)²)]/2 = 27,586.205 N.
- Subtract that load and 930 × 1,360 = 1,264,800 N from the lift.
  Base tension is 1,166.043 kN intact and 748.415 kN with one compartment
  flooded, matching [revision 1, Table A](../../docs/domains/risers/worked-configurations/free-standing-riser-worked-configurations.md)
  within 0.5 N. The flooded tension factor is 0.591726 against an assumed
  minimum of 0.20. Inclination uses the upright loads without feedback.

## Buoyancy-supported riser (BSR)

Three depths × intact or one SCR removed × uplift factors 0.9, 1 and 1.1
give 18 cases. The host stays fixed. All jumpers remain attached. The
tether rotates about its foundation and touchdown moves to maintain SCR
departure. The load case gives the applied net uplift after scaling.

At 1,500 m and nominal uplift, the tether reaction magnitude from the
horizontal and vertical components is √(148.172² + 5,289.955²) = 5,292.03 kN.
At 2,200 m, the 1,950 m tether has a nominal horizontal offset of −70.48245 m
towards the SCRs. The height h = √(1,950² − 70.48245²) gives axial tension
600h/(1 − sin 6°) = 1,305.720 kN. Utilisation is 1.045. These agree with
[Tables 1 and 3](../../docs/domains/risers/worked-configurations/bsr-worked-configurations.md)
to the printed precision. The tests also resolve both tether components.

The YAML carries equivalent submerged weights. Line stiffness, buoy inertia,
soil, foundation capacity, installation loads, dynamics and fatigue are
**not established**. These rows lack the inputs for a modular solver model.

## Reproduce

From the repository root in the test environment, omit `--check` to rebuild
the catalogue and register. The last command emits one YAML document per case.

```sh
export PYTHONPATH=src
python -m scripts.riser_capability.build_slor_bsr_catalogue --check
python scripts/riser_capability/build_database_register.py --check
python -m pytest tests/riser_capability/test_slor_bsr_cases_7295.py -q
python -m digitalmodel.riser_database.slor_bsr_cases
```
