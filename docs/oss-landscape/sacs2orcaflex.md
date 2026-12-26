# Open-source scout: SACS2OrcaFlex and Moses2OrcaFlex (#6070)

Scout of 23 Dec 2026. Pinned commits:

- SACS2OrcaFlex: `2978783be1e4c50c101373e78445f5b17ffc8d6c`;
- Moses2OrcaFlex: `8b2d7396c9f5afa587a7621c4ae5bc7a0869d036`.

## Answer

**Recommendation: learn from SACS2OrcaFlex; do not adopt it as an adapter
now.** In the matched case, 25 checks pass, none fail and two are
unsupported. Structural mass and vertical loads agree within tolerance.
Two inputs are not carried, and both are reported as unsupported, not as
passes:

- the horizontal wind load;
- the LDOPT water depth.

The tool is not yet something to depend on:

- it is a single interactive script, not a package;
- it has no tests;
- its first commit is dated 23 Dec 2026, the scout date;
- horizontal joint loads are dropped without a note in its report;
- it reads the PGRUP density from columns 73-78 of the 73-80 field;
- it writes a fixed water depth of 100 m;
- where Bentley defines a blank UNIF intensity as zero (a ramp), the
  converter copies the other intensity.

The optional matched-case test stays, so a re-run of the converter is
checked whenever `SACS2ORCAFLEX_SCRIPT` is set.

**Moses2OrcaFlex: coverage only.** It ships no MOSES output example, and no
public MOSES listing with a redistribution licence was found. The coverage
summary is below.

### Matched case: tripod

The input is an MIT tripod from `Asikraam/ocean-engineering-toolkit`,
rewritten in Bentley SACS fixed columns (metric kN units, with header
lines): 6 joints, 9 members and 1 plate. It is checked by
`tests/orcaflex/test_sacs_matched_case.py`, and the reader by
`tests/orcaflex/test_sacs_input.py`.

| Quantity | sacinp (digitalmodel reader) | Converted .yml | PyNite base reaction |
|----------|------------------------------|----------------|----------------------|
| Member mass | 199.8828 t | 199.8828 t | n/a |
| Plate mass | 10.7713 t | 10.7713 t | n/a |
| Self-weight | 2065.811 kN | 2065.811 kN | 2065.811 kN |
| Topside load, case 1 | 1500.000 kN | 1500.000 kN | 1500.000 kN |
| Anode load, case 2 | 12.123 kN | 12.123 kN | 12.123 kN |
| Wind load, case 3 (+X) | 120.000 kN | **not converted (unsupported)** | 120.000 kN; overturning moment 1440.000 kN m |
| Water depth | 45 m | **100 m (unsupported)** | n/a |

Of the 27 checks, 25 pass, 0 fail and 2 are unsupported. The checks cover:

- units (OrcaFlex SI against sacinp `MN`);
- the reference buoy's fixity and attitude, and the parent connections;
- counts;
- line end positions in global axes, within 0.001 m;
- line lengths, within 0.0001 m;
- the offset member and the bounding box;
- pipe OD, ID, density and E within a relative 1e-6, and Poisson ratio
  within 0.00005 of E/(2G) − 1 (the converter writes four decimals);
- each line's section line types against its member's GRUP;
- line mass and each plate buoy’s mass and centroid;
- the total vertical load and each load buoy's mass and global position;
- water depth and horizontal loads (the two unsupported checks).

Agreement is within these tolerances; it is not exact. The largest line
length error is 0.000004 m. The structural weight is 2065.81070808 kN
from the deck plate and tubes. It is 2065.81069765 kN from the YAML,
whose line lengths are rounded to 5 decimals; this excludes the 0.001 t
reference buoy. The difference is 0.00001043 kN.

## SACS2OrcaFlex

**Licence and upkeep:**

- MIT licence; version 1.0.0 (`__version__` in the script); 7 commits, all
  on 23 Dec 2026, the scout date; one author.
- No tests, no open issues, no packaging (no setup.py or pyproject).
- Python 3.8 or newer; PyYAML is its only dependency.
- It writes OrcaFlex 11.0d text data.

**Cards read:**

| Card | Read | Dropped or approximated |
|------|------|-------------------------|
| JOINT | id, X Y Z in m plus cm fractions | second JOINT card (springs) ignored |
| GRUP | OD, WT, E, G, density, segment length | segmented groups split by length; header line skipped |
| SECT | TUB, CON, WF (dims or properties) | CON becomes a uniform tube of mean OD; other shapes become a 20 cm tube placeholder unless section_overrides.csv is given; IPE/HEA/HEB names come from a built-in table |
| MEMBER | joints, group, roll | releases and code-check data dropped; roll written only with `--roll` |
| MEMBER OFFSETS | MEMBER1 global, MEMBER2 local | none |
| PGRUP / PLATE | thickness, density, 3-4 joints | PGRUP density read from columns 73-78 of the 73-80 field; plate offsets and stiffener weight dropped |
| LDOPT | vertical axis (+Z, +Y), steel density | other vertical axes are not rotated; mudline and water depth not read (template WaterDepth 100 m) |
| LOADCN / LOAD | vertical GLOB joint, CONC and UNIF loads | LCOMB factors not applied; LOCL/PROJ axes reported; horizontal joint and member loads dropped (horizontal joint loads with no report entry); a blank UNIF intensity copies the other one, where Bentley makes it zero (a ramp) |

Units are read as metric (m, cm, kN), or as English units converted to
metric. The English path is not checked against a real model, according to
its README.

**Model form.** Every member becomes an OrcaFlex line. Both ends of every
line connect to one fixed 6D buoy named COG; lines do not share joints.
Plates and vertical loads become 6D buoys with the same weight and
position. The result is a mass and geometry model, for example for lift or
installation set-up. It is not a structural load path: a statics run gives
end reactions on the COG buoy, not member forces.

**Compared with digitalmodel's builders.** `orcaflex/model_builder.py` and
`solvers/orcaflex` build risers, moorings, vessels and buoys, and have no
SACS reader. The new `orcaflex/sacs_input.py` reads the same cards for
tubular frames in Bentley's columns. It refuses the following:

- units other than metric kN;
- supports other than `FIXED`, `PINNED` or six 0/1 digits;
- member releases;
- `LCFAC` load case factors (it reads `LOADCN` factors);
- unknown cards. The new
`orcaflex/sacs_frame_analysis.py` gives a member-level load path in PyNite.

The converter's useful extras are:

- I-beam equivalent cylinders;
- plate 6D buoys with slab inertia;
- the weight report layout.

## Moses2OrcaFlex

**Licence and upkeep:**

- MIT licence; version 1.0.0; 4 commits on 26 Aug 2026; one author.
- No tests, no open issues, no packaging.
- Standard library only.

**Coverage.** It reads four MOSES listings by fixed file name:

| MOSES file | Contents | OrcaFlex import file |
|------------|----------|----------------------|
| `out00001.txt` | displacement RAOs | `DISP_RAO_<draught>_OrcaFlex.txt` |
| `out00002.txt` | load RAOs | `LOAD_RAO_<draught>_OrcaFlex.txt` |
| `out00003.txt` | mean drift forces | `QTF_<draught>_OrcaFlex.txt` |
| `ppo00001.txt` | added mass and damping | `ADDED_MASS_DAMP_<draught>_OrcaFlex.txt` |

Rows are matched by regular expression per heading. Tables split across
pages are merged.

Limits:

- no forward speed;
- units are fixed at m and te-force;
- the RAO origin is not carried over;
- the added-mass scaling factor (displacement) has to be supplied, and the
  preset table in the script holds a project value.

## Security review

Both scripts were read in full before any run. A search of the pinned
SACS2OrcaFlex script for the following imports and calls finds none. It
imports only the standard library and PyYAML. Neither script has any of the
following:

- network access;
- subprocess calls;
- `eval` or `exec`;
- dynamic imports.

File writes are limited to:

- SACS2OrcaFlex: the output .yml, its `_report.txt`, and a timestamped
  backup of an existing .yml not written by the script;
- Moses2OrcaFlex: its four output files in the input folder.

Both carry a base64-encoded credit banner. In SACS2OrcaFlex the banner is
also a SHA-256 tamper check: a changed banner stops the script. The banner
decodes to a plain text box with the author name and date. It is printed,
never executed.

Without an input path, SACS2OrcaFlex converts every SACS-like file in its own
folder and in the current folder. Its matched-case test passes an explicit
path.

## Verification limits

The following were checked on 23 Dec 2026:

- The upstream tripod copy is byte-identical to the file at commit
  `3d45623e`.
- The upstream licence is MIT, Copyright (c) 2026 Aswal Ikraam Aritonang.
  Its notice ships as `LICENSE.upstream` beside the copied example.
- The pinned converter run reproduces `tripod_test.yml` byte for byte.
- Both pins are the head commits of their repositories. The GitHub API
  gives the commit counts and dates; both repositories have no open issues.

The following were not run:

- an OrcaFlex 11.0d import or statics run, which needs a licensed machine;
- SACS itself.

The Bentley column numbers come from the SACS v26 input reference pages
for these cards: OPTIONS, LDOPT, GRUP, MEMBER, MEMBER OFFSETS, PGRUP, PLATE,
LOAD JOIN, LOAD UNIF, and LOADCN in both its SACS IV and Seastate forms. The JOINT fixity columns 55-60 and the `FIXED` and `PINNED`
keywords come from the SACS model components page.

### Independent calculation

The equilibrium, centroid and tube calculations follow
[Engineering Statics](https://engineeringstatics.org/), chapters 4, 7 and 10.
Integrating a linearly varying intensity over length L gives force
L(w1 + w2)/2 and first moment L²(w1 + 2w2)/6 about the start. The
first moment remains relevant when the force cancels.

An independent cubic beam stiffness calculation with the same stiff
offset links gives 0.140434 m wind sway. The repository's PyNiteFEA
2.0.2 reproduces the four cases at the recorded precision. A frame with
no free joint reports null for maximum free-joint displacement.

Independent confirmation of the Bentley field conventions and Orcina
connection rules is not established. The vendor manuals were unavailable
for this check. Assumptions include 7.85 t/m³ for blank steel density,
a zero factor suppressing the load, and UNIF distances measured from the
offset end. The tripod specifies density, uses blank factors and loads
a brace without offsets.

## Continual improvement

- Report the converter's PGRUP density, water depth and blank UNIF
  intensity findings upstream, with the matched case as the reproduction.
- Add a second matched case that exercises CONC loads, SECT sections and
  segmented groups.
- Run the converted tripod through licensed OrcaFlex statics and record the
  COG buoy reactions against the load buoy weights.
