# PyNite matched cases (pilot P15)

Desk batch c157, 23 Dec 2026. Follows the FEA and structural scout report
(`docs/oss-landscape/fea-structural.md`, #5776) and its PyNite pilot.
Test module: `tests/structural/test_pynite_matched_cases.py` (skips when
PyNite is not installed). Upstream tracking issue: #4180.

## Answer

**24 of 25 matched cases agree. digitalmodel has no error in any case.**
The one disagreement is a PyNite defect: with NumPy `int32` inputs, PyNite
multiplies section and material values in 32-bit integers, the products
overflow, and it returns wrong deflections and twists with only a
`RuntimeWarning`. digitalmodel casts inputs to float and returns the
closed-form values.

**Recommendation: adopt for one part.** PyNite is recommended as the optional
solver for the frame and truss geometry that digitalmodel refuses (inclined
members, 3D frames, pin-jointed trusses), and as an independent cross-check.
The closed-form beam, continuous-beam, portal and beam-on-supports code
should stay as the primary path. Reasons:

1. On every case that both codes can represent, digitalmodel already equals
   the closed form to 2.1e-10 relative or better (Table 1), so PyNite adds no
   accuracy there. The exception is the rounded 0.00406 plate coefficient,
   which is a stated input, not an error.
2. PyNite covers geometry the in-house code does not: the in-house FE
   builder refuses any member not along +x, and digitalmodel has no truss
   solver. PyNite reproduces the method-of-joints truss and the inclined
   cantilever to 1e-9 relative (Table 2).
3. **PyNiteFEA cannot be added as an optional extra today.** Every PyNiteFEA
   release since 2.1.0 (Jan 2026) declares `numpy>=2.4.0`, and digitalmodel
   declares `numpy>=1.24.0,<2.0.0`, so a resolver refuses the combination.
   The matched cases ran with PyNiteFEA 3.3.0 installed without its
   dependency metadata (`--no-deps`) beside numpy 1.26.4, and also under numpy
   2.5.3. That is not a supported install. The extra has to wait for the
   numpy 2 migration already named in `pyproject.toml` for metocean-stats.
4. An adapter must cast every input to `float` before it reaches PyNite
   (Table 3).

## 1. Method

Every case is computed three ways: a closed-form textbook value, the
digitalmodel function, and PyNite 3.3.0 on the same input. Where the two codes
differ, the closed form decides which is right. Units are consistent force and
length (for example kN and m) unless a column states otherwise. Beam data:
L = 8, EI = 20000, point load P = 16, uniform load w = 6, couple M0 = 40.

Sign convention (that of `structural_analysis.beam_cases`): deflection
positive down, slope positive clockwise, moment sagging positive, reaction
positive up, couple clockwise positive. PyNite values are converted from its
global Y-up, counterclockwise convention in the test module.

digitalmodel functions under test:

- `structural_analysis.beam_cases`: `beam_case`, `continuous_beam`,
  `portal_frame`.
- `structural.beam_on_supports.solve_beam_on_supports` (2-node FE beam on
  point supports).
- `structural.fe.von_mises_workflow.router` (in-house FE beam; displacement
  positive up, peak bending stress).
- `structural.plate_capacity.elastic_bending.square_bending`.

PyNite frame members carry A = 1e9 with E = 1 so that axial shortening, which
the in-house models omit, does not enter; that is the source of the 1e-5
portal residual.

## 2. Results

| Case | Quantities compared | digitalmodel max rel. diff | PyNite max rel. diff | Verdict |
|---|---|---:|---:|---|
| simple, central point | R left/right, M mid, v mid, end slopes | 0 | 4.4e-16 | agree |
| simple, uniform | R left/right, M mid, v mid, end slopes | 0 | 0 | agree |
| simple, midspan couple | R left/right, M mid, v mid, end slopes | 1.6e-16 | 0 | agree |
| simple, end couple | R left/right, M mid, v mid, end slopes | 1.6e-16 | 0 | agree |
| fixed-fixed, central point | R, M end, M mid, v mid, end slopes | 4.1e-16 | 0 | agree |
| fixed-fixed, uniform | R, M end, M mid, v mid, end slopes | 0 | 0 | agree |
| fixed-fixed, midspan couple | R, M end, M mid, v mid, slope mid | 1.8e-16 | 0 | agree |
| cantilever, tip point | R, M root, v tip, slope tip | 0 | 8.9e-16 | agree |
| cantilever, uniform | R, M root, v tip, slope tip | 0 | 5.9e-16 | agree |
| cantilever, tip couple | R, M root, v tip, slope tip | 0 | 0 | agree |
| propped, uniform | R left/right, M fixed end, slope at prop | 0 | 0 | agree |
| propped, central point | R left/right, M fixed end, M mid, slope at prop | 1.4e-16 | 0 | agree |
| beam on supports, simple uniform | R, v mid, M max | 2.6e-11 | 0 | agree |
| three-span, `continuous_beam` | M1, M2, R0 to R3 | 1.2e-16 | 1.5e-15 | agree |
| three-span, beam on supports | R0 to R3 | 2.1e-10 | 1.2e-16 | agree |
| FE beam, cantilever tip load | w tip, peak bending stress | 2.6e-15 | 1.6e-16 | agree |
| FE beam, fixed-fixed central load | w mid, peak bending stress | 4.7e-16 | 1.4e-16 | agree |
| FE beam, cantilever tip moment | w tip, peak bending stress | 6.0e-15 | 2.5e-16 | agree |
| portal, uniform (Griffel case 73) | H, knee M, column sway | 0 | 4.6e-06 | agree |
| portal, quarter-span point (case 72) | H, R, both knee M, M at load, sway from each column | 4.8e-15 | 1.2e-05 | agree |
| square plate, simply supported | w centre | 5.9e-04 | 1.8e-04 | agree |
| zero length | refusal | `ValueError` at input | error at solve ("Unstable node(s)") | agree |
| zero load | all outputs | 0 | 0 | agree |
| NumPy `int64` inputs | v mid, tip twist | 0 | 0 | agree |
| NumPy `int32` inputs | v mid, tip twist | 0 | wrong (Table 3) | **PyNite wrong** |

Table 1. Matched cases: 96 quantities in 21 numeric cases plus 4 input cases.
Relative difference is |value − closed form| / |closed form|; for a zero
closed form the absolute difference is below 1e-14. The full per-quantity
table prints with `python tests/structural/test_pynite_matched_cases.py`.

Closed forms: AISC (1989), Manual of Steel Construction, ASD 9th ed., Beam
Diagrams and Formulas, cases 1, 7, 12, 13, 15, 16, 22 and 24; the couple cases
by superposition of the same diagrams; three-moment equation (Clapeyron 1857)
with M1 = −584/19 and M2 = −158/19; Griffel (1970), Beam Formulas, cases 72-73,
H = 3 P a b / (2 h L (2k + 3)) and H = w L² / (4 h (2k + 3)) with
k = (I_beam / I_column)(h / L) = 1; portal sway = P a b (b − a) h / (12 EI L).
Plate: a = 1000 mm, t = 10.000 mm, E = 200000 MPa, ν = 0.3, q = 0.01 MPa,
Navier series 0.0040624 q a⁴ / D = 2.2181 mm (Timoshenko and
Woinowsky-Krieger 1959, Table 8). `square_bending` uses the rounded 0.00406,
2.2168 mm, which is the 5.9e-04 difference; PyNite MITC4 on an 8 × 8 mesh
gives 2.2177 mm.

Two definitions differ but neither is an error. `beam_cases.Beam.end_moments`
excludes an applied end couple (its docstring says so), while PyNite's
member moment at the end includes it; the test module pins both. Zero length
is refused by digitalmodel at input (`Span`, `Strip`, and the FE builder's
+x check); PyNite accepts the coincident nodes and fails only at solve with a
generic instability message printed to the console.

| Case | Quantity | Closed form | PyNite |
|---|---|---:|---:|
| truss A(0,0) pin, B(8,0) roller, C(4,3), 10 down at C | N AB | 6.667 tension | 6.667 tension |
| same | N AC | 8.333 compression | 8.333 compression |
| same, EA = 1e5 | v C | 1.050e-3 | 1.050e-3 |
| inclined cantilever (0,0) to (4,3), EI = 2000, EA = 1e4, 10 down | v tip | 0.135133 | 0.135133 |

Table 2. Cases with no digitalmodel equivalent; PyNite against the closed
form only (method of joints; unit-load virtual work; v = P L³ cos²α / (3 EI)
+ P L sin²α / EA). digitalmodel has no truss solver, and
`structural/fe/model_builder.py` refuses the inclined member (#3324); no
in-house value is invented for either.

| Input type | Closed form v mid (mm) | PyNite v mid (mm) | Closed form twist (rad) | PyNite twist (rad) |
|---|---:|---:|---:|---:|
| float / `int64` (numpy 1.26 and 2.5) | 2.1333 | 2.1333 | 0.10390 | 0.10390 |
| `int32`, numpy 1.26.4 | 2.1333 | −463014 | 0.10390 | −25.856 |
| `int32`, numpy 2.5.3 | 2.1333 | −2156712 (tip 278287 up) | 0.10390 | −25.856 |

Table 3. Cantilever in N and mm, every input given as the stated type: E =
200000 MPa, G = 77000 MPa, Iz = 2e9 mm⁴, J = 1e6 mm⁴, L = 8000 mm, tip load
16000 N, tip torque 1e6 N mm. E·Iz and G·J exceed 2³¹ − 1. digitalmodel
`beam_case` and `solve_beam_on_supports` with the same `int32` inputs return
the closed form.

## 3. Risks and what is not established

- **Dependency conflict.** `numpy>=2.4.0` in every 2026 PyNiteFEA release
  blocks an optional extra until digitalmodel moves to numpy 2. The test module
  therefore skips in CI and runs only in an environment built by hand:

  ```bash
  uv venv --python 3.12 .venv-p15
  VIRTUAL_ENV=.venv-p15 uv pip install --no-sources -e '.[test]'
  VIRTUAL_ENV=.venv-p15 uv pip install --no-deps PyNiteFEA==3.3.0 prettytable wcwidth
  .venv-p15/bin/python -m pytest tests/structural/test_pynite_matched_cases.py
  ```

- **Integer inputs.** Any adapter has to cast inputs to float; Table 3 shows
  the silent failure otherwise. This is a PyNite behaviour, so no
  digitalmodel issue is opened for it.
- **Speed.** The scout pilot measured PyNite at about 100 times the in-house
  closed-form run time for the portal (2.82 ms against 0.02 ms). Not
  re-measured here.
- **Maintainer.** Single principal maintainer, as the scout report records.
- **Not established:** P-delta, 3D frames with out-of-plane loading, and
  CalculiX B31/B32 comparison of the inclined member. No closed form or
  second solver was run for those in this pass; `ccx` is not installed in this
  sandbox.

No existing engineering number changes. This work adds a test module, this
report and a changelog fragment.
