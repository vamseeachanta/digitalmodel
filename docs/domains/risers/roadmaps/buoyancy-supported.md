# Buoyancy-supported riser

## Notepad

**Design question.** How do the riser and jumper share the buoy's net
uplift with the tethers? Track buoy depth, rotation, tether slack and
the clearance below the jumper.

**Starting point.** The [two-tether example](../../orcaflex/examples/modular/typed/riser_buoy_supported/spec.yml)
includes hand checks for uplift and submerged weight. The [link builder](../../../../src/digitalmodel/solvers/orcaflex/modular_generator/builders/riser_links_builder.py)
writes tethers. The [steel line screen](../../../../src/digitalmodel/subsea/riser/riser_case_screening.py)
cites API STD 2RD and DNV-ST-F201.

**Gap.** Generating the example leaves buoy equilibrium, tether load
sharing and system acceptance criteria to be verified.

## Next three steps

1. Balance the isolated buoy with identical vertical tethers and verify equal load sharing.
2. Add the steel catenary and flexible jumper. Check force and moment balance at the displaced buoy.
3. Vary offset and uplift. Compare predicted slack onset with an independent model and publish tether load curves.

[All riser road maps](README.md)
