# Hybrid riser tower

## Notepad

**Design question.** How much net uplift keeps the bundle in tension
under unequal jumper pulls? Track tower inclination, base reactions,
individual line loads and clearance between jumpers.

**Starting point.** There is a [high-tower jumper example](../../orcaflex/library/model_library/a03_jumper_to_high_tower/spec.yml)
and a [buoy builder](../../../../src/digitalmodel/solvers/orcaflex/modular_generator/builders/riser_buoys_builder.py).
The [jumper bending helper](../../../../src/digitalmodel/subsea/connectors/bending_analysis.py)
cites API 17R and DNV-ST-F101 for component calculations.

**Gap.** These pieces supply geometry and local checks. A coupled balance
for the can, bundle and jumpers and a tower-specific acceptance basis are missing.

## Next three steps

1. Assemble a generic bundle and balance net uplift against wet weight and base tension with no jumper pull.
2. Apply unequal jumper loads and current. Check the resulting base forces and moments by hand.
3. Compare inclination and minimum jumper clearance with a full line model. Publish the effects of reduced uplift.

[All riser road maps](README.md)
