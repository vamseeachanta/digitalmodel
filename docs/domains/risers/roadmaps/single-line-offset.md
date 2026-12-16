# Single-line offset riser (SLOR)

## Notepad

**Design question.** How far does the buoyed top of a single vertical
riser move under jumper pull and current? Check uplift, base bending,
jumper bend radius and clearance to adjacent lines.

**Starting point.** The [buoy builder](../../../../src/digitalmodel/solvers/orcaflex/modular_generator/builders/riser_buoys_builder.py)
can represent the can. The [clearance calculation](../../../../src/digitalmodel/subsea/riser/trajectory_clearance.py)
measures gaps between supplied paths. The [jumper helper](../../../../src/digitalmodel/subsea/connectors/bending_analysis.py)
cites API 17J and API 17B for flexible bends.

**Gap.** There is no worked SLOR equilibrium case or SLOR-specific code
check. Clearance needs the displaced positions of both lines.

## Next three steps

1. Define a single stem, base restraint, buoyancy can and jumper. Check vertical equilibrium with no lateral load.
2. Increase jumper pull at fixed uplift. Compare top offset and base reaction with an independent beam calculation.
3. Add a neighbouring line and sweep current direction. Publish minimum surface gap and base loads versus offset.

[All riser road maps](README.md)
