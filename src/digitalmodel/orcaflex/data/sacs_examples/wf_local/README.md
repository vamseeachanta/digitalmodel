# Wide flanges with local end offsets (#6154)

Both SACS2OrcaFlex outputs place the ends of 101-102 at (0.04, 0.22, 0.05)
and (2.90, 3.70, −0.05) m. Use the General case to check the two bending
stiffnesses separately. The equivalent pipe preserves only their geometric
mean to diameter rounding.

`sacinp.wf_local` is a synthetic digitalmodel deck (MIT), metric kN,
+Z vertical, zero roll, no applied loads. The two YAML files are unedited
OrcaFlex 11.0d text output from
[SACS2OrcaFlex 1.0.0](https://github.com/Maurina98/SACS2OrcaFlex/tree/2978783be1e4c50c101373e78445f5b17ffc8d6c)
(MIT, see `LICENSE.upstream`). The references below identify that revision's
functions and the relevant Bentley SACS v26 input cards. Vendor agreement
with the converter's WF fields and local-axis convention is **assumed**.
SACS and OrcaFlex import, statics and structural adequacy are **not established**.
Both lines attach to a fixed COG buoy. They do not share a structural joint.

## Local offsets by hand

For SACS v26 MEMBER column 7 and MEMBER OFFSETS columns 36–71, the
[converter's decode_offsets](https://github.com/Maurina98/SACS2OrcaFlex/blob/2978783be1e4c50c101373e78445f5b17ffc8d6c/SACS2OrcaFlex.py#L740-L763)
uses flag 2 and six centimetre fields. The 3–4–5 chord from 101 to 102
has unit axes x = (0.6, 0.8, 0), y = (−0.8, 0.6, 0), z = (0, 0, 1).

- A moves by 20x + 10y + 5z = (4, 22, 5) cm.
- B moves by −30x − 10y − 5z = (−10, −30, −5) cm from (3, 4, 0) m.
- The new length is √(4.5² + 0.2² + 0.1²) = 4.50555213 m.
  The azimuth is atan2(3.48, 2.86) = 50.58530° and the declination
  is acos(−0.10 / 4.50555213) = 91.27177°.
- The other member runs from 102 to 103, vertically up 4 m without offsets.

## Sections by hand

SACS v26 SECT WF and GRUP are interpreted as in
[_parse_section](https://github.com/Maurina98/SACS2OrcaFlex/blob/2978783be1e4c50c101373e78445f5b17ffc8d6c/SACS2OrcaFlex.py#L384-L411)
and [non_tubular_properties](https://github.com/Maurina98/SACS2OrcaFlex/blob/2978783be1e4c50c101373e78445f5b17ffc8d6c/SACS2OrcaFlex.py#L668-L689).
GRUP columns 31–40 give E = 200 GPa and G = 77.34 GPa, and columns
71–76 give 7.85 t/m³. These are assumed inputs. E/(2G) − 1 rounds to
0.2930, chosen to match the General template's fixed Poisson ratio.
This example cannot verify transfer of a different ratio in General mode.

**DIM** uses only dimensions in columns 50–71. In cm the flange width is
12, flange thickness 1.500, overall depth 24 and web thickness 1.000.
The clear web height is 21 and each flange centre is 11.25 from mid-depth.
Summing three rectangles by the parallel-axis theorem gives

- A = 2 × 12 × 1.5 + 21 = 57 cm².
- Iy = 2 × (12 × 1.5³ / 12 + 18 × 11.25²) + 21³ / 12 = 5334.75 cm⁴.
- Iz = (2 × 1.5 × 12³ + 21) / 12 = 433.75 cm⁴.
- J ≈ (2 × 12 × 1.5³ + 21) / 3 = 34 cm⁴, the assumed thin-strip
  approximation in `wide_flange_properties`.

**PRP** supplies A, J, Iy and Iz in columns 19–48. The values come from the
public [IPE200 example in LIBRARY_SECTIONS](https://github.com/Maurina98/SACS2OrcaFlex/blob/2978783be1e4c50c101373e78445f5b17ffc8d6c/SACS2OrcaFlex.py#L625).
The name `USER` prevents a library lookup. Its assumed nominal dimensions
alone would give 2 × 10 × 0.85 + 18.3 × 0.56 = 27.248 cm².
The explicit 28.5 cm² gives EA = 200,000,000 × 0.00285 = 570,000 kN.
This checks property precedence. Independent mill data are not established.

| Group | t/m | EA (kN) | EIx (kN m²) | EIy (kN m²) | GJ (kN m²) |
|---|---:|---:|---:|---:|---:|
| DIM | 0.044745 | 1,140,000 | 10,669.5 | 867.5 | 26.2956 |
| PRP | 0.0223725 | 570,000 | 3,886 | 284 | 5.398332 |

General mode uses EIx = E × Iy and EIy = E × Iz. Each cm⁴ contributes
2 kN m² in bending and 0.7734 kN m² in torsion, following
[build_general_line_type](https://github.com/Maurina98/SACS2OrcaFlex/blob/2978783be1e4c50c101373e78445f5b17ffc8d6c/SACS2OrcaFlex.py#L1040-L1064).

For [equivalent_cylinder](https://github.com/Maurina98/SACS2OrcaFlex/blob/2978783be1e4c50c101373e78445f5b17ffc8d6c/SACS2OrcaFlex.py#L726-L737),
I = √(Iy Iz). Dividing the annular inertia by area gives
(OD² + ID²) / 16 = I / A. The difference OD² − ID² = 4A / π.
Solving both equations gives OD/ID of 0.158046/0.133120 m for DIM and
0.128681/0.113710 m for PRP at six decimals.

Steel mass by hand is 0.044745 × √20.30 + 0.0223725 × 4 = 0.2910909301 t,
excluding the 0.001 t COG buoy. The tests allow half a final digit on
length (0.000005 m) and diameter (0.0000005 m). Using the written lengths
and mass per metre gives 0.29109083475 t for General. Using the written
annuli and density gives 0.291097215921 t for pipe, 6.29 g above the hand
value. Each reconstructed total is checked within 1e−12 t of its own
rounded-field reference.

## Rebuild and check

Set `SACS2ORCAFLEX_SCRIPT` to the absolute path of `SACS2OrcaFlex.py` at the
pinned commit. Keep both the script and deck directories free of
`section_overrides.csv`. From the repository root run

```sh
export SACS2ORCAFLEX_SCRIPT
case_dir=src/digitalmodel/orcaflex/data/sacs_examples/wf_local
output=$(mktemp -d)
for mode in general pipe; do
    (cd "$case_dir" && python "$SACS2ORCAFLEX_SCRIPT" sacinp.wf_local \
        --section-mode "$mode" -o "$output/wf_local_$mode.yml") || exit 1
    cp "$output/wf_local_$mode.yml" "$case_dir/"
done
python -m pytest tests/orcaflex/test_sacs_wf_local.py
```

Without the environment variable only the two byte-for-byte replay tests
skip. The offline tests pin the fixed columns, compare each named line and
section, and check the hand results. `sacs_input.py` reads the SECT WF and
named GRUP cards of this deck (#6154 item 2), with the DIM and PRP values
above. It also reads the MEMBER2 local offsets of 101-102 and places the ends
at (0.04, 0.22, 0.05) and (2.90, 3.70, −0.05) m, as in "Local offsets by
hand". It takes the axes above for a non-vertical member with zero roll and
refuses flag 2 on a vertical member or with a roll angle.

The General conversion is the registry entry `sacs-wf-local` in
`structural_model_registry.yml`: 21 matched-case checks pass, none fail. The
check compares EA, mass per metre, GJ and the Poisson ratio of each WF line
type one to one, and EIx, EIy as a sorted pair with E Iy, E Iz, because the
axis assignment is not established. The pipe conversion also passes 21 of 21
checks. Each WF line type is compared with the annulus of equal A and
sqrt(Iy Iz) above: OD and ID within half a final digit (0.0000005 m), density,
E and the Poisson ratio one to one. Because OD and ID are written to six
decimals, area may differ from A by pi / 2 (OD + ID) x 0.0000005 m: relative
4.01e-5 for DIM (0.00570011 against 0.0057 m2) and 6.68e-5 for PRP
(0.00285008 against 0.00285 m2). The member-mass check takes the larger bound,
6.68e-5, against the 2.16e-5 (6.29 g) found.
