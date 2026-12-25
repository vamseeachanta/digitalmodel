# Umbilical inputs

Cited umbilical line types and the configurations that use them (#7296). Load
them with `digitalmodel.subsea.umbilicals.umbilical_catalogue.load_umbilicals`;
write a configuration as a solver-neutral case spec with `base_case_spec` and
expand it with `expand_matrix`.

| Line type | Role | OD (m) | Mass in air (kg/m) | EI (kN m^2) | EA (MN) | MBR (m) |
|---|---|---|---|---|---|---|
| `a03-umbilical` | bare umbilical | 0.263 | 110.640 | 30.000 | 35.000 | not established |
| `a04-umbilical` | bare umbilical | 0.248 | 110.707 | 45.759 | 357.120 | 3.300 |
| `a04-umbilical-buoyancy` | buoyancy section | 0.585 | 209.304 | 45.759 | 357.120 | 3.300 |
| `c03-umbilical` | bare umbilical | 0.248 | 159.200 | 64.900 | 217.000 | 3.300 |
| `c03-umbilical-buoyancy` | buoyancy section | 0.804 | 364.000 | 64.900 | 217.000 | 3.300 |

Table 1. Line types in `data.json`, rounded here; `data.json` holds the
source values converted to SI. MBR is the minimum bend radius stated in the
source line type. Torsional stiffness is held for A03 only (80 kN m^2); the A04
and C03 line types set GJ = 0, which leaves torsion out of the model, so it is
recorded as not established.

| Configuration | Shape | Water depth (m) | End A | End B | Sections (m) |
|---|---|---|---|---|---|
| `a03-control-n` | jumper | 1350 | FPSO | Top Can | 3 + 7 + 250 + 10 |
| `a04-umb` | lazy wave | 200 | Turret | Anchored | 95 + 65 (buoyancy) + 100 |
| `c03-umb-1` | lazy wave | 80 | Turret buoy | Anchored | 97.5 + 65.7 (buoyancy) + 10 (buoyancy) + 3.1 + 36.2 |

Table 2. Configurations in `data.json`. The shape follows the source line's
section order: a buoyancy section between two bare sections is a lazy wave.

All rows come from the public Orcina A03, A04 and C03 example models
(`sources.yml`). They are equivalent line properties used in example models,
not manufacturer product data. The buoyancy sections smear the buoyancy
modules over the section length.

Not established: cross-section build-up (steel tubes, hoses, electrical and
fibre elements), allowable tension and stress, bend stiffener geometry,
buoyancy module size and spacing, the A03 minimum bend radius, seabed data,
and a solver writer. Study axes passed to the generator are the caller's and
are recorded in each case's `parameters`.
