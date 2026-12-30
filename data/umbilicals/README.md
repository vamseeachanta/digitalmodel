# Umbilical inputs

Cited umbilical line types and the configurations that use them (#7296). Load
them with `digitalmodel.subsea.umbilicals.umbilical_catalogue.load_umbilicals`;
write a configuration as a solver-neutral case spec with `base_case_spec` and
expand it with `expand_matrix`. A sea water density axis is carried into each
case's line type masses and arch buoy; axes on those derived values, the
sections or the total length, and two axes where one path lies inside the
other (`environment` and `environment.seawater_density_kg_per_m3`), are
refused. `load_case_specs` puts the environmental load
cases of `digitalmodel.data_systems.environmental_load_cases.generate_cases`
into one configuration, with the caller's wave theory and current profile;
vessel motion at the host end is not established.

| Line type | Role | OD (m) | Mass in air (kg/m) | EI (kN m^2) | EA (MN) | MBR (m) |
|---|---|---|---|---|---|---|
| `a03-umbilical` | bare umbilical | 0.263 | 110.640 | 30.000 | 35.000 | not established |
| `a04-umbilical` | bare umbilical | 0.248 | 110.707 | 45.759 | 357.120 | 3.300 |
| `a04-umbilical-buoyancy` | buoyancy section | 0.585 | 209.304 | 45.759 | 357.120 | 3.300 |
| `c03-umbilical` | bare umbilical | 0.248 | 159.200 | 64.900 | 217.000 | 3.300 |
| `c03-umbilical-buoyancy` | buoyancy section | 0.804 | 364.000 | 64.900 | 217.000 | 3.300 |
| `a02-umbilical` | bare umbilical | 0.254 | 116.129 | 49.161 | 365.760 | not established |

Table 1. Line types in `data.json`, rounded here; `data.json` holds the
source values converted to SI. MBR is the minimum bend radius stated in the
source line type. The line setting `IncludeTorsion` controls whether OrcaFlex
uses the line type's torsional stiffness GJ. A03, A04 and C03 all disable
torsion in `07_lines.yml`. A03 specifies 80 kN m^2 in `05_line_types.yml`.
The catalogue records a zero GJ as stiffness not established. The A02 line
type states no minimum bend radius.

| Configuration | Shape | Water depth (m) | End A | End B | Sections (m) |
|---|---|---|---|---|---|
| `a03-control-n` | jumper | 1350 | FPSO | Top Can | 3 + 7 + 250 + 10 |
| `a04-umb` | lazy wave | 200 | Turret | Anchored | 95 + 65 (buoyancy) + 100 |
| `c03-umb-1` | lazy wave | 80 | Turret buoy | Anchored | 97.5 + 65.7 (buoyancy) + 10 (buoyancy) + 3.1 + 36.2 |
| `a02-umb-upper` | steep S, upper line | 100 | FPSO | Arch (6D buoy) | 5 + 120 + 12 |
| `a02-umb-lower` | steep S, lower line | 100 | Arch (6D buoy) | Anchored | 8 + 32 + 5 |
| `a02-pliant-s-umb-upper` | pliant S, upper line | 100 | FPSO | Arch (6D buoy) | 5 + 118 + 12 |
| `a02-pliant-s-umb-lower` | pliant S, lower line | 100 | Arch (6D buoy) | Anchored | 9 + 95 |

Table 2. Configurations in `data.json`. The lazy-wave labels are catalogue
assumptions. Lazy and steep waves can share the same section order. The
distinction is not established here without the solved touchdown geometry.
The two A02 rows are one steep-S umbilical: the upper line runs from the host
to the mid-water arch buoy and the lower line from the arch to the seabed.
Each A02 row holds the buoy as `arch_buoy` (6D lumped buoy `Arch`, 99 te,
147 m^3, free), the line end on it and that end's position in the buoy frame;
case specs add the net buoyancy, 51,675 kg at 1025 kg/m^3. The buoy also holds
its `hydrodynamics` (height 2.8 m, drag areas 26, 13 and 62 m^2 with drag
coefficients 1.2, 1.1 and 0.9, added mass coefficients 0.7, 0.3 and 2.6,
moments of inertia and hydrodynamic inertia, buoy frame), two 32 m seabed
`tethers`, four 7.38 m `bridles` from (+-4, +-3, -5.4) m on the buoy to the
tethers' free ends, and their `tether_line_type` (the model's 2" chain:
OD 0.0945 m, 54.75 kg/m, EA 252.5e6 N; case specs add 47.561 kg/m submerged).
Tether and bridle breaking load and the anchor type are not established. The two `a02-pliant-s` rows
are the umbilical of the A02 Pliant S example, which uses the same `Umb` line
type (`a02-umbilical`, field-by-field equal). Its lower line is held down near
the anchor by the link `Umb tether` (2.2 m, 545e6 N, on the line 55.4166666666668 m
from End B, anchored at (141.3592373, 18.75400319, 4) m), held as the row's
`tether`. Its arch buoy, tethers and bridles equal those of A02 Steep S
(the tethers are named `Tether East` and `Tether West`).

Each A02 row also holds `end_connections`: End A and End B as the example's
`07_lines.yml` gives them, with the connected object, `position_frame`
(`vessel` or `buoy` axes; `seabed` is global x and y with the height above the
seabed), azimuth, declination, gamma and the end bending stiffness in N m/rad.
The source's `Infinity` (a fixed end, at every Arch end and at the anchors) is
held as the string `infinite`; the FPSO ends are pinned (0). The upper rows
hold the `host`: the FPSO initial position (35, 0, 0) m and orientation
(0, 0, 180) deg from `06_vessels.yml`. The steep-S `Umb upper` hangs off the
FPSO at azimuth 190 deg and declination 170 deg; its `Umb lower` is anchored
5 m above the seabed. How a solver writer emits the infinite end stiffness is
not established.

All rows come from the public Orcina A02, A03, A04 and C03 example models
(`sources.yml`). They are equivalent line properties used in example models,
not manufacturer product data. The buoyancy sections smear the buoyancy
modules over the section length.

Not established: cross-section build-up (steel tubes, hoses, electrical and
fibre elements), allowable tension and stress, bend stiffener geometry,
buoyancy module size and spacing, the A03 minimum bend radius, seabed data,
and a solver writer. Study axes passed to the generator are the caller's and
are recorded in each case's `parameters`.
