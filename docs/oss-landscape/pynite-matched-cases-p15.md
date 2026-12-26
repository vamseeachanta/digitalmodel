# PyNite matched cases (pilot P15)

Desk batch c157, 23 Dec 2026. Independent rerun, 26 Dec 2026. Follows the FEA and structural scout report
(`docs/oss-landscape/fea-structural.md`, #5776) and its PyNite pilot.
Test module: `tests/structural/test_pynite_matched_cases.py` (skips when
PyNite is not installed). Upstream tracking issue: #4180.

## Answer

**24 of 25 matched cases agree.** The in-house results meet the stated
tolerances. Raw PyNite fails the `int32` case in both 3.3.0 and 2.0.2.
Each matched case gives both codes the same geometry, restraint, load and
bending stiffness for the quantities compared. In the portals PyNite also
carries a finite axial stiffness (EA = 1e9) that the in-house frame omits;
it moves the sways by at most 1.2e-05 relative. The one disagreement is a
PyNite defect: for a cantilever (L = 8000 mm, 16000 N tip load,
EI = 4e14 N mm²) given as NumPy `int32` E, Iz, length and load, PyNite multiplies E·Iz in 32-bit integers,
the product overflows, and it returns a midspan deflection of −463014 mm
(64-bit `j*E` promotion: numpy 1.x on Linux and macOS) or −2156712 mm
(32-bit promotion: numpy 2 on every platform, numpy 1.x on Windows) against
2.1333 mm, with only a `RuntimeWarning`. digitalmodel, given the same span and load as `int32` and
EI formed in floating point, returns 2.1333 mm. digitalmodel takes EI as one
number, which cannot be an `int32` (4e14 > 2³¹ − 1); if a caller forms it as
an `int32` product, it wraps before either code sees it (771696 mm, Table 3).
The beam function does not compute tip twist. Only PyNite is checked for twist.

**Keep the optional PyNite frame solver and the in-house beam methods.**
The `pynite` extra now pins PyNiteFEA 2.0.2 (#6806). The frame adapter
converts inputs to float before analysis. Use it for inclined members and
3D frames. The truss example uses PyNite member releases directly.
Keep the closed-form beam, continuous-beam, portal and beam-on-supports
methods as the primary path.

1. On every case that both codes can represent, digitalmodel already equals
   the closed form to 2.1e-10 relative or better (Table 1), so PyNite adds no
   accuracy there. The exception is the rounded 0.00406 plate coefficient,
   which is a stated input, not an error.
2. The in-house FE beam builder requires members along +x. PyNite
   reproduces the method-of-joints truss and the inclined cantilever
   to 1e-9 relative (Table 2).
3. PyPI lists `numpy` without a version constraint for 2.0.2 and
   `numpy>=2.4.0` for releases from 2.1.0 through 3.3.0. The project
   requires `numpy>=1.24.0,<2.0.0`. The matched tests also passed with
   2.0.2 and NumPy 1.26.4, including the expected raw integer failure.
   Installing 3.3.0 with NumPy 1.26.4 bypasses the solver's dependency
   check. The comparison was repeated with 3.3.0 and NumPy 2.5.5.

## 1. Method

The 21 numerical cases compare a closed-form textbook value, the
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

The portal members use A = 1e9 with E = 1. Finite axial shortening
accounts for the small difference from the inextensible frame.

## 2. Results

| Case | Quantities compared | digitalmodel max rel. diff | PyNite max rel. diff | Verdict |
|---|---|---:|---:|---|
| simple, central point | R left/right, M mid, v mid, end slopes | 0 | 4.4e-16 | agree |
| simple, uniform | R left/right, M mid, v mid, end slopes | 0 | 0 | agree |
| simple, midspan couple | R left/right, M mid, v mid, end slopes | 1.6e-16 | 0 | agree |
| simple, end couple | R left/right, M mid, v mid, end slopes | 1.6e-16 | 7.1e-16 | agree |
| fixed-fixed, central point | R, M end, M mid, v mid, end slopes | 4.1e-16 | 0 | agree |
| fixed-fixed, uniform | R, M end, M mid, v mid, end slopes | 0 | 0 | agree |
| fixed-fixed, midspan couple | R, M end, M mid, v mid, slope mid | 1.8e-16 | 0 | agree |
| cantilever, tip point | R, M root, v tip, slope tip | 0 | 1.8e-15 | agree |
| cantilever, uniform | R, M root, v tip, slope tip | 0 | 5.9e-16 | agree |
| cantilever, tip couple | R, M root, v tip, slope tip | 0 | 0 | agree |
| propped, uniform | R left/right, M fixed end, slope at prop | 0 | 0 | agree |
| propped, central point | R left/right, M fixed end, M mid, slope at prop | 1.4e-16 | 0 | agree |
| beam on supports, simple uniform | R, v mid, M max | 2.6e-11 | 0 | agree |
| three-span, `continuous_beam` | M1, M2, R0 to R3 | 1.2e-16 | 1.5e-15 | agree |
| three-span, beam on supports | R0 to R3 | 2.1e-10 | 1.2e-16 | agree |
| FE beam, cantilever tip load | signed w tip, peak \|stress\| | 2.6e-15 | 1.6e-16 | agree |
| FE beam, fixed-fixed central load | signed w mid, peak \|stress\| | 4.1e-16 | 1.4e-16 | agree |
| FE beam, cantilever tip moment | signed w tip, peak \|stress\| | 3.8e-15 | 2.5e-16 | agree |
| portal, uniform (Griffel case 73) | H, knee M, column sway | 0 | 4.6e-06 | agree |
| portal, quarter-span point (case 72) | H, R, both knee M, M at load, sway from each column | 4.8e-15 | 1.2e-05 | agree |
| square plate, simply supported | signed w centre | 5.8e-04 | 1.6e-04 | agree |
| zero length | refusal | `ValueError` at input | error at solve ("Unstable node(s)") | agree |
| zero load, cantilever | R, M root, v tip, slope tip | 0 | 0 | agree |
| NumPy `int64` (and float) inputs, cantilever | v at L/2, v tip | 0 | 2.1e-16 | agree |
| NumPy `int32` inputs, cantilever | v at L/2, v tip | 0 | wrong (Table 3) | **PyNite wrong** |

Table 1. Matched cases: 96 quantities in 21 numeric cases plus 4 input
cases, 25 in all; each gives both codes the same input for the quantities
compared. Residuals are from the Linux rerun with PyNiteFEA 3.3.0 and
NumPy 1.26.4. Roundoff varies with the numerical libraries. Relative difference is
|value − closed form| / |closed form|; for a zero closed form the absolute
difference is below 1e-14. Translations are signed: the FE beam rows compare
the in-house solver's nodal translation (global +y, captured from the
router's own solve, since the router reports only the largest absolute
displacement) with PyNite's translation at the same station (nodal DY for
the cantilevers, the member deflection at x = 4 m for the fixed-fixed beam); the plate row compares both
codes in the load direction. Stresses are peak magnitudes on both sides.
PyNite's steel section uses the in-house area, 0.02 m². The full
per-quantity table prints with
`python tests/structural/test_pynite_matched_cases.py`. The pytest items group
differently: the 12 beam cases are one parametrised test, the two three-span
rows one test, and the input cases are split into matched tests and
digitalmodel-only probes (zero load on `beam_on_supports` and the FE router;
`int32` simple span and `beam_on_supports`; the caller-wrapped EI), which
are not counted as matched cases.

Closed forms: standard Euler-Bernoulli formulas for the simple, fixed,
propped and cantilever beams, each written out in the test module; the couple
cases by superposition of the same formulas; three-moment equation
(Clapeyron 1857) with M1 = −584/19 and M2 = −158/19; pinned-portal thrust
H = 3 P a b / (2 h L (2k + 3)) and H = w L² / (4 h (2k + 3)) with
k = (I_beam / I_column)(h / L) = 1, the cases that
`beam_cases.portal_frame` cites as Griffel (1970), Beam Formulas, cases
72-73; portal sway = P a b (b − a) h / (12 EI L).
Plate: a = 1000 mm, t = 10.000 mm, E = 200000 MPa, ν = 0.3, q = 0.01 MPa,
D = 18315018 N mm, q a⁴ / D = 546 mm. The Navier double series, summed in the
test over odd m, n up to 1199, gives α = 0.0040623527 and w = 2.21804 mm.
`square_bending` uses the three-figure 0.00406, 2.21676 mm, which is the
5.8e-04 difference; PyNite's `Quad` element (DKMQ in PyNiteFEA 3.3.0,
`Quad3D.B_b` calls `A_Delta_inv_DKMQ`) on an 8 × 8 mesh gives 2.21768 mm,
1.6e-04 below the series. The test allows 0.1 %.

Two definitions differ but neither is an error. `beam_cases.Beam.end_moments`
excludes an applied end couple (its docstring says so), while PyNite's
member moment at the end includes it; the test module pins both. Zero length
is refused by digitalmodel at input (`Span`, `Strip`, and the FE router,
whose +x check refuses an element between coincident nodes; all three are
tested); PyNite accepts the coincident nodes and fails only at solve with a
generic instability message printed to the console.

| Case | Quantity | Closed form | PyNite |
|---|---|---:|---:|
| truss A(0,0) pin, B(8,0) roller, C(4,3), 10 down at C | N AB | 6.667 tension | 6.667 tension |
| same | N AC | 8.333 compression | 8.333 compression |
| same, EA = 1e5 | v C | 1.050e-3 | 1.050e-3 |
| inclined cantilever (0,0) to (4,3), EI = 2000, EA = 1e4, 10 down | v tip | 0.135133 | 0.135133 |

Table 2. The truss uses the method of joints and unit-load virtual work.
The inclined member gives v = P L³ cos²α / (3 EI) + P L sin²α / EA. The in-house beam builder in
`structural/fe/model_builder.py` refuses the inclined member (#3324).

| Inputs | v at L/2 (mm) | v tip (mm) | tip twist (rad), PyNite only |
|---|---:|---:|---:|
| closed form | 2.1333 | 6.8267 | 0.10390 |
| digitalmodel, `int32` L, P, x; EI = 4e14 formed in float | 2.1333 | 6.8267 | not computed |
| digitalmodel, caller's `int32` product EI = 1105788928 | 771696.3986 | 2469428.475 | not computed |
| PyNite, float or `int64` (numpy 1.26 and 2.5) | 2.1333 | 6.8267 | 0.10390 |
| PyNite, `int32`, 64-bit `j*E` (run: numpy 1.26.4, Linux) | −463014.426 | 6.8267 | −25.85555 |
| PyNite, `int32`, 32-bit `j*E` (run: numpy 2.5.5, Linux; numpy 1.x on Windows by arithmetic) | −2156711.854 | −278286.880 | −25.85555 |

Table 3. One cantilever, downward deflection positive: L = 8000 mm, tip load
16000 N, E = 200000 MPa, Iz = 2e9 mm⁴, EI = 4e14 N mm² (above 2³¹ − 1);
PyNite also carries G = 77000 MPa, J = 1e6 mm⁴ and a 1e6 N mm tip torque.
Closed forms: P x²(3L − x)/(6EI) = 2.1333 mm at x = 4000, P L³/(3EI) =
6.8267 mm, T L/(GJ) = 8e9/7.7e10 = 0.10390 rad. In 32 bits E·Iz wraps to
4e14 − 93132·2³² = 1,105,788,928 and G·J to 7.7e10 − 18·2³² = −309,411,328,
so the twist is 8e9/−309411328 = −25.85555 rad. The row depends on one
promotion, the width of `2 * np.int32(E)`, not on the numpy version. Where it
is 64-bit (numpy 1.x where the C `long` is 8 bytes: Linux, macOS) the
stiffness terms `j*E*Iz` and the segment terms 6B and 2B are widened, so the
tip translation is right and only the segment stiffness E·Iz used for the
midspan deflection is wrong. Where it is 32-bit (numpy 2, NEP 50; numpy 1.x
on Windows, where `long` is 4 bytes) every product wraps (K2, K4, K6, K12 =
−2083389440, 128188416, −1955201024, 384565248; 6B = K6, 2B = K2). The
Windows prediction follows from the promotion width. The rerun used Linux. The test module
re-derives both rows from PyNite's own formulas (`int32_overflow_repro`),
selects the row by the measured promotion width and requires PyNite to
match it, to be finite and to raise a `RuntimeWarning` about overflow; the
same model converted to float matches theory. The arithmetic and both rows
are tested without PyNite in `tests/structural/test_pynite_int32_arithmetic.py`,
which runs in CI. The caller row
is 5.12e15/(6 × 1105788928) and 8.192e15/(3 × 1105788928): the bits are lost
before either code is called.

## 3. Risks and what is not established

- **Reproduction.** Run the paired tests with the repository extra from
  the project root. Without PyNite only the arithmetic module runs.

  ```bash
  uv run --frozen --extra test --extra pynite python -m pytest \
    tests/structural/test_pynite_int32_arithmetic.py \
    tests/structural/test_pynite_matched_cases.py
  ```

  To reproduce Table 1 with 3.3.0, use an isolated environment with the
  project test dependencies and NumPy 1.26.4. This combination is unsupported.

  ```bash
  uv pip install --no-deps PyNiteFEA==3.3.0 prettytable wcwidth
  python tests/structural/test_pynite_matched_cases.py
  ```

- **Integer inputs.** Any adapter has to cast inputs to float before any
  product is formed. Table 3 shows the error despite the overflow warning.
- **Speed.** The scout pilot measured PyNite at about 140 times the in-house
  closed-form run time for the portal (2.82 ms against 0.02 ms).
  Not re-measured here.
- **Maintainer.** Single principal maintainer, as the scout report records.
- **Not established:** P-delta, 3D frames with out-of-plane loading, and
  CalculiX B31/B32 comparison of the inclined member. No closed form or
  second solver was run for those in this pass; `ccx` is not installed in this
  sandbox.
- **Independent checks.** SymPy 1.14.0 `physics.continuum_mechanics.Beam`
  reproduced the 12 beam cases. Integrating curvature and matching support
  rotations gave the two three-span moments. Horizontal compatibility gave
  portal thrusts of 7.2 and 2.7. A separate Lévy single series gave
  α = 0.004062352661. The arithmetic follows PyNiteFEA 3.3.0
  `Member3D._ke_unc`, `Member3D._segment_member` and `BeamSegZ.deflection`.
  The NumPy 2 promotion rule is described in NEP 50.
- **Citations.** The source names come from
  `structural_analysis/beam_cases.py`, whose header names AISC (1989) case 1
  and Griffel (1970) cases 1-14 and 71-73, and whose `portal_frame` docstring
  names Griffel cases 72-73. Earlier drafts gave further AISC case numbers
  and a Timoshenko table and attributed them to the scout report; the scout
  contains neither, so they are removed. Verification against the printed books and
  the original Clapeyron paper is not established. The plate value is the Navier series summed in
  the test, not a table value. The scout's Table 5 labels the same PyNite
  element MITC4; it is DKMQ (see the plate note above). The scout is outside
  this change and is left as published.

The comparison adds two test modules, this report and a changelog fragment.
