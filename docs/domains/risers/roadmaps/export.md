# Export riser

## Notepad

**Design question.** For flow from the host to a receiving pipeline,
which combination of internal pressure, temperature, contents weight
and host offset governs at the hang-off or touchdown?

**Starting point.** Use a steel catenary for the first example.
The [worked wall study](../worked-configurations/code-check-scr-1000m.md)
applies depth-dependent pressures. The [load-case screen](../../../../src/digitalmodel/subsea/riser/riser_case_screening.py)
cites API STD 2RD and DNV-ST-F201 for steel risers.

**Gap.** The [line builder](../../../../src/digitalmodel/solvers/orcaflex/modular_generator/builders/riser_lines_builder.py)
writes uniform contents and gauge pressure, omits the reference elevation
and rejects nonzero flow. The static example supplies no export transient.

## Next three steps

1. Define top and receiving-end pressures on a common datum. Check the zero-flow profile against hydrostatic head.
2. Supply flowing, shut-in and depressurised profiles. Match each to its temperature, weight and offset loads.
3. Verify the governing station by hand and publish burst, collapse and combined utilisation along the line.

[All riser road maps](README.md)
