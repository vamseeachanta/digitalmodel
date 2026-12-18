# Import riser

## Notepad

**Design question.** For flow from a supply pipeline up to the host,
where does the internal pressure fall furthest below the surrounding
water pressure during drawdown? Track wall thickness, bending and
effective tension at the same locations.

**Starting point.** Reuse the [steel catenary geometry](steel-catenary.md)
and [steel load-case screen](../../../../src/digitalmodel/subsea/riser/riser_case_screening.py).
The latter cites API STD 2RD and DNV-ST-F201. The [contents schema](../../../../src/digitalmodel/solvers/orcaflex/modular_generator/schema/riser.py)
records density and gauge pressure.

**Gap.** Those inputs alone cannot reconstruct the changing pressure
profile between the supply and receiving ends during restart.

## Next three steps

1. Define supply and receiver elevations, pressures and flow direction. Compare the no-flow case with the [export baseline](export.md) at identical boundary conditions.
2. Supply drawdown and restart histories. Check pressure signs and pair each station with simultaneous tension and bending.
3. Benchmark the minimum collapse margin against a separate section calculation. Publish the controlling depth and time.

[All riser road maps](README.md)
