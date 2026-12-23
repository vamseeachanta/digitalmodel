# Open-source scout: SACS2OrcaFlex and Moses2OrcaFlex (#6070)

Scout of 23 Dec 2026. Pinned commits:

- SACS2OrcaFlex: `2978783be1e4c50c101373e78445f5b17ffc8d6c`;
- Moses2OrcaFlex: `8b2d7396c9f5afa587a7621c4ae5bc7a0869d036`.

## Answer

**Recommendation: learn from SACS2OrcaFlex; do not adopt it as an adapter
now.** The matched case passes. Its structural-mass and vertical-load
conversion is exact, but the tool is not yet something to depend on:

- it is a single interactive script, not a package;
- it has no tests;
- it is one day old;
- horizontal loads are dropped without a note.

The optional matched-case test stays, so a re-run of the converter is
checked whenever `SACS2ORCAFLEX_SCRIPT` is set.

**Moses2OrcaFlex: coverage only.** It ships no MOSES output example, and no
public MOSES listing with a redistribution licence was found. The coverage
summary is below.

### Matched case: tripod

The input is an MIT tripod from `Asikraam/ocean-engineering-toolkit`,
rewritten in SACS columns: 6 joints, 9 members and 1 plate. It is checked
by `tests/orcaflex/test_sacs_matched_case.py`.

| Quantity | sacinp (digitalmodel reader) | Converted .yml | PyNite base reaction |
|----------|------------------------------|----------------|----------------------|
| Member mass | 199.8828 t | 199.8828 t | n/a |
| Plate mass | 10.7713 t | 10.7713 t | n/a |
| Self-weight | 2065.811 kN | 2065.811 kN | 2065.811 kN |
| Topside load, case 1 | 1500.000 kN | 1500.000 kN | 1500.000 kN |
| Anode load, case 2 | 12.123 kN | 12.123 kN | 12.123 kN |
| Wind load, case 3 (+X) | 120.000 kN | **not converted** | 120.000 kN; overturning moment 1440.000 kN m |

18 of 18 data checks pass, covering:

- counts;
- line end positions, within 0.001 m;
- line lengths, within 0.0001 m;
- the offset member;
- section OD, ID, density and E, within a relative 1e-6;
- line and plate masses;
- load weights and their centre.

The horizontal-load gap is recorded as a known gap, not as a pass.

## SACS2OrcaFlex

**Licence and upkeep:**

- MIT licence; version 1.0.0; first commit 23 Dec 2026; 7 commits, all on
  that day; one author.
- No tests, no open issues, no packaging (no setup.py or pyproject).
- Python 3.8 or newer; PyYAML is its only dependency.
- It writes OrcaFlex 11.0d text data.

**Cards read:**

| Card | Read | Dropped or approximated |
|------|------|-------------------------|
| JOINT | id, X Y Z in m plus cm fractions | second JOINT card (springs) ignored |
| GRUP | OD, WT, E, G, density, segment length | segmented groups split by length |
| SECT | TUB, CON, WF (dims or properties) | CON becomes a uniform tube of mean OD; other shapes become a 20 cm tube placeholder unless section_overrides.csv is given; IPE/HEA/HEB names come from a built-in table |
| MEMBER | joints, group, roll | releases and code-check data dropped; roll written only with `--roll` |
| MEMBER OFFSETS | MEMBER1 global, MEMBER2 local | none |
| PGRUP / PLATE | thickness, density, 3-4 joints | plate offsets and stiffener weight dropped |
| LDOPT | vertical axis (+Z, +Y), steel density | other vertical axes are not rotated |
| LOADCN / LOAD | vertical GLOB joint, CONC and UNIF loads | LCOMB factors not applied; LOCL/PROJ axes reported; horizontal joint and member loads dropped (horizontal joint loads with no report entry) |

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
tubular frames and refuses the cards it does not support. The new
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

Both scripts were read in full before any run. Neither has any of the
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
