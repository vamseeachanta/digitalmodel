# VIV: how far the screening methods lie apart

The worked cross-flow case fails F105 onset avoidance (utilisation 1.107) and
passes the C205-based onset boundary (0.923). This is a comparison of existing
implementations, not a complete code check or a fatigue-life assessment.
No existing engineering number was changed.

## Inventory on the task baseline

| Module | What it already holds | Comparison treatment |
|---|---|---|
| `viv_screening/workflow.py` | Current-envelope screening, shared C205 bands, CF response estimate, optional F105 IL response and long-riser modal power-in screening | Same shared band; no independent additional code |
| `orcaflex/viv_screening_workflow.py` (`viv_parametric_screening`) | Analytical beam frequencies, reduced velocity, finite lock-in bands and simplified response; no OrcFxAPI required | Same C205-based boundary |
| `subsea/viv_analysis` | Frequency, current-profile and multi-mode screens; `DesignCode` label does not select a different band | Do not count labels as different implementations |
| `subsea/pipeline/free_span` | F105 frequency, seabed added mass, IL/CF onset, piecewise response and fatigue | Run existing onset functions |
| `infrastructure/base_solvers/viv` | Modal-result readers, Shear7 model-file generation, result and fatigue/histogram processing | No independent offline Shear7 onset solver found |

Table: methods present before registration. The comparison adds adapters, not a new VIV model.

The response alternatives are material: `estimate_response_amplitude` uses a
parabolic CF curve over Vr 4–8 and exponential stability attenuation; those
endpoints are explicitly inherited model values, not verified standard limits.
`SpanVIVAmplitude` has IL and CF piecewise curves. `in_line_f105.InLineResponse`
implements F105 IL response with frequency, stability, turbulence and flow-angle
factors, and a separate CF-response warning interval. Long-riser mode ranking
does not implement a SHEAR7/VIVANA coupled response solver. These outputs answer
different questions from onset avoidance and are listed as excluded, not averaged.

## Inputs and scope

`code_sensitivity("viv_screening", inputs, code)` accepts either registered label:
`DNV-RP-F105 (2006), free-span onset` or
`DNV-RP-C205 (2010), submerged onset boundary`.
`direction` is `in_line` or `cross_flow`. All exposed physical inputs and F105
factors are required. The example declares them in
[`examples/code_sensitivity/viv_spread.py`](../../../examples/code_sensitivity/viv_spread.py).

Both rows use the same F105 first-mode frequency and effective mass: a straight,
pinned span, no axial force or sag, uniform current, structural damping only,
no waves, and hydrodynamic diameter equal to pipe OD. This isolates the onset
criteria; it is not a general riser comparison. Other supports, tension, modal
competition, coatings, seabed soil compliance and hydrodynamic damping require
a separate case/model. The common gap-dependent added mass is retained even
though C205's fixed onset boundary has no proximity correction.

The quantity is U/U_onset. PASS means strictly below onset; equality fails with
the repository's relative comparison tolerance of 1e-9. Above the upper edge of
a finite lock-in band, this onset metric still fails: it does not reproduce the
original finite-band membership verdict. A pass establishes neither fatigue
acceptance nor freedom from higher-mode VIV.

## Worked case and independent arithmetic

Illustrative uniform steel pipe: OD 0.5 m, wall 50.000 mm, bore 0.4 m, span 20 m,
E 200 GPa, steel density 7800 kg/m3, contents and water each 1000 kg/m3, gap
0.5 m, structural damping 0.015, current 3.5 m/s. F105 factors: gamma_on_IL=1.1,
gamma_on_CF=1.2 and gamma_k=1.15 (February 2006, Table 2-2).

Hand working, also pinned in `tests/code_sensitivity/test_viv_codes.py`:

- I = pi(0.5^4 - 0.4^4)/64 = 0.001811324514 m4; EI = 362264902.867 N m2.
- At e/D=1, Ca=1 (F105 2006, 6.9.1). Effective mass is
  pi/4[7800(0.25-0.16)+1000(0.16)+1000(0.25)] = 278 pi = 873.362758 kg/m.
- Exact pinned-beam f1 = pi/(2L^2) sqrt(EI/m) = 2.529156372 Hz.
  The existing F105 implementation uses C1=9.87 (Table 6-1) rather than pi^2,
  yielding 2.529257747 Hz, about 0.004% higher. That number is preserved for both rows.
- Vr = U/(f1 D) = 2.767610382. Mass ratio m*=4.448 gives
  Ks=pi^2 m* zeta=0.658500006 (C205 2010, 9.1.8; F105 2006, 4.1.8).
  F105 Ksd=Ks/1.15=0.572608701.
- F105 IL onset = (0.6+Ksd)/1.1=1.066007910 (4.3.5, Fig. 4-2);
  CF onset = 3/1.2=2.5 (existing 4.4.6 implementation, proximity factor 1).
  C205 CF boundary=3 (2010, 9.1.7). Its implementation's IL boundary=1;
  a supporting IL clause is **not established**.

| Direction / method | Onset Vr | Onset current (m/s) | U/U_onset | Ratio to chosen F105 | Below onset? |
|---|---:|---:|---:|---:|---|
| IL / F105 | 1.066008 | 1.348104 | 2.596238 | 1.000000 | No |
| IL / C205-based | 1.000000 | 1.264629 | 2.767610 | 1.066008 | No |
| CF / F105 | 2.500000 | 3.161572 | 1.107044 | 1.000000 | No |
| CF / C205-based | 3.000000 | 3.793887 | 0.922537 | 0.833333 | Yes |

Table: one span and current, evaluated separately in each direction. Lower onset
current means greater onset utilisation. No code is selected by this table.

## Why the spread occurs

**Physics.** Stability changes the F105 IL onset; seabed proximity changes CF
onset. Added mass changes both frequency and stability; damping changes stability
and response amplitude. Mode shape, support stiffness, tension and participating
mode affect frequency, curvature and stress. Here these modal and mass effects
are held common, so they cannot explain a difference between rows. Response
models may legitimately give a wide spread because their amplitude curves,
excitation bands and modal energy assumptions differ. That spread needs a
physical explanation and validation against the intended regime, not an arbitrary
requirement that all results agree.

**Convention.** F105 divides onset and stability by safety factors; the C205-based
boundary is unfactored. In this far-bed CF example the entire 1.2 utilisation
spread comes from gamma_on_CF. Setting it to 1 makes CF values coincide.
For IL, stability raises the unfactored threshold while gamma_on_IL reduces it;
this case gives a larger C205-based utilisation. The runner exposes both effects.

## Report and remaining evidence

Following the lifting pattern, run `python examples/code_sensitivity/viv_spread.py`
from the repository root to regenerate the [CF HTML example](code-spread-example.html)
with the existing #5645 report builder. References cover only this test case,
not a standard-size catalogue or a validated design range. Sign-off stays blank.
The IL calculation is reproduced by changing `direction` in the example.
The HTML is an example only; its print pagination has not been verified.

Clause labels above describe the existing sources; no licensed text is reproduced
and no new edition equivalence is asserted. The IL C205 clause, full F105 edition
verification, response-model validation and an independent Shear7 solution remain
not established. Other teams' wall/burst and S-N runners are unchanged.
