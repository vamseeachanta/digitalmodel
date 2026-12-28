# Pipeline collapse analysis

The collapse routine solves the physical root of the existing interaction
equation. Both external-collapse and combined-loading results now expose
`standard_compliance: NOT_EVALUATED` and list the unqualified parts of the design
basis. Combined loading accepts explicit elastic properties. Its `pass` flag
tests UF <= 1 for the external-overpressure screen. Check the wall and axial
limits separately before relying on the result.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 0 | 2026-10-21 | Document explicit collapse inputs, assessment limits and an independent arithmetic example to distinguish numerical results from design qualification. |
| 1 | 2026-12-22 | #5792: `pp` uses f_y = (SMYS - f_y,temp) alpha_U and alpha_fab (DNV-OS-F101, October 2013, Eqs. 5.4 and 5.12, corrected in revision 2: p_p is Eq. 5.13); the external check drops gamma_inc and uses the other-limit-states gamma_SC row (Eq. 5.10). The worked example sets SMYS = 350/0.96 so f_y stays 350 MPa. |
| 2 | 2026-12-24 | Follow-up to #6541: `pp` and alpha_fab cite Eq. 5.13 (Eq. 5.12 is `pel`); the DNV-OS-F101 clause, equation and table numbers on this page are checked against the official October 2013 PDF. Table 5-5 rows are forming routes: HFW takes the ERW row (0.93) and SAWL the row of its forming route (UO or TRB 0.93, UOE 0.85), by Sec. 7 A401; SAWH is not named. No computed value changes. |

## Method and sources

The public [EPRG paper, Deeper, Longer and Thicker: Challenges for the Design of
Subsea Pipelines (2022)](https://www.eprg.net/docs/EPRG_Position_Paper_2022.pdf#page=7),
section 3.1, equation (3), gives the interaction model:

```text
(pc - pel) (pc² - pp²) = pc pel pp f0 D/t
```

The component definitions retained from `dnv_collapse_pressure` are:

```text
pel = 2 E (t/D)³ / (1 - nu²)
pp  = 2 f_y alpha_fab t/D,   f_y = (SMYS - f_y,temp) alpha_U,  alpha_U = 0.96
```

`fy` is taken as the characteristic yield strength of the DNV-OS-F101 (October
2013) model, Sec. 5 C302, Eq. 5.4, with the material strength factor 0.96
(Table 5-4); `pel` is Eq. 5.12 and `pp` is Eq. 5.13 (Sec. 5 D402, cubic
Eq. 5.11, criterion D401 Eq. 5.10). The temperature derating defaults to zero
and alpha_fab to 1 (#5792); Table 5-5 gives the maximum alpha_fab by forming
route (seamless 1.00; UO, TRB and ERW 0.93; UOE 0.85). HFW pipe is
electric-resistance welded (Sec. 7 A401) and takes the ERW row; SAWL pipe takes
the row of its forming route. For SAWH, which the table does not name, the user
supplies and documents the value. alpha_fab is used as supplied. Before #5792
`pp` used SMYS. These DNV-OS-F101 clause, equation and table numbers are checked against the
official October 2013 PDF (rules.dnv.com). Zero elevation correction remains
assumed. `dnv_external_collapse_check` raises an
ovality below 0.005 to 0.005, and the sizing workflow checks collapse on the
minimum wall t1 = t(1 − f) − c.

The existing implementation cites TU Delft, *Local Buckling and Collapse of Thick
Walled pipe* (2016), equations (3.9) and (3.10), for these definitions. The
[institutional copy](https://repository.tudelft.nl/file/File_09e16762-ff32-49eb-bff8-85cffa889063)
could not be opened during this change (request timed out). The component model
is retained, rather than independently requalified. No fabrication or strength
reduction coefficient is selected from an unavailable source.

For positive component pressures and positive ovality, the physical root lies
between zero and the smaller component pressure. Dividing the factored equation
by `pc` shows that its left side decreases strictly on this interval, so the root
is unique there. Bisection uses this bracket. At zero ovality the first positive
root is `min(pel, pp)`, including coincident components. The earlier numerical
correction and its independent root regressions are already in the codebase.

## Input basis

Pressures and elastic modulus use MPa; diameter and thickness use metres.
The routine uses outside diameter and the thickness supplied by the caller.
It does not select a design thickness from corrosion or fabrication allowances.
Ovality is `(Dmax - Dmin)/D`, expressed as a fraction.

The legacy defaults for ovality, elastic properties and water properties are
**assumed, based on previous experience**. They are not qualified design inputs.
Supply measured or justified values explicitly. A `PipeMaterial` strength alone
does not establish temperature derating or fabrication qualification.

`dnv_external_collapse_check` already accepts `E` and `nu`.
`dnv_combined_loading_check` now accepts the same keyword-only arguments, passing
them to the collapse solver. Existing calls retain their numerical defaults.
Both result dictionaries retain existing keys and add:

| Key | Meaning |
| --- | --- |
| `standard_compliance` | Always `NOT_EVALUATED`; a numerical pass cannot establish complete standard compliance. |
| `not_evaluated` | Lists `fabrication_factor`, `strength_derating`, `ovality_and_thickness_basis`, and `design_criterion_and_factors`. |

These statuses apply to passing and failing screens, including explicit inputs.
They also travel with the external-collapse dictionary returned by the sizing
workflow. No downstream design-factor qualification is implied.

## Worked example

The inputs below are synthetic, chosen to permit an exact hand calculation.
They are not properties of a standard material grade or an engineering acceptance
case. The tensile strength is unused by the collapse model.

| Input | Value | Basis |
| --- | --- | --- |
| Outside diameter | 1.0 m | Synthetic geometry |
| Thickness | 0.05 m | Synthetic geometry |
| Yield strength (SMYS) | 350/0.96 = 364.583 MPa | Synthetic material; f_y = 350.0 MPa |
| Tensile strength | 400.0 MPa | Synthetic material; unused here |
| Elastic modulus | 144000.0 MPa | Chosen for exact component arithmetic |
| Poisson ratio | 0.0 | Chosen for exact component arithmetic |
| Ovality | 0.005 | Explicit synthetic input |
| Internal pressure | 0.0 MPa | Synthetic demand |
| External pressure | 14.0 MPa | Synthetic demand |
| Moment and effective tension | 0.0 | Synthetic demand |

Using the equations above, `pel = 36.0 MPa` and `pp = 35.0 MPa`.
At `pc = 28.0 MPa`, the interaction residual is exactly zero:

```text
(28 - 36) (28² - 35²) = 3528
28 × 36 × 35 × 0.005 / 0.05 = 3528
```

The root lies below both component pressures. With no moment or effective
tension, the combined-loading screen reduces to the factored pressure term of
the external-overpressure form (DNV-OS-F101, October 2013, Sec. 5 D607, Eq. 5.28):
`UF = (1.15 × 1.14 × (14 - 0)/28)² = 0.4297` (#6368; the legacy screen gave
`abs((0 - 14)/28) = 0.5`). This arithmetic passes the unity comparison;
standard compliance remains `NOT_EVALUATED`.

Run the executable example with the repository source available:

```bash
PYTHONPATH=src python examples/pipeline_collapse.py
```

Expected principal outputs are `28.0 MPa`, utilization `0.4297`, and
`NOT_EVALUATED`. The example also prints each outstanding qualification item.
`test_dnv_collapse_basis.py` executes the same example and compares it against
the independent hand calculation written in the test docstring.

The earlier issue regression uses a second synthetic geometry and brackets its
root by independent decimal substitution in `test_dnv_collapse_root.py`.
That case returns **36.3 MPa** with f_y = 0.96 SMYS (#5792). The historical
result before the root-selection fix was **161.5 MPa**, an overstatement by a
factor of **4.4** against 36.3 MPa. (Against the 37.4 MPa that the root fix gave
with f_y = SMYS, before #5792, the factor was 4.3.) These displayed values are
rounded to one decimal place; the regression tests use the unrounded
calculation bounds.

## Way forward and limits

Before design use, establish the intended standard edition, geometry and
minimum-ovality basis, temperature-adjusted strength, fabrication coefficient,
applicability range, and load/resistance factors from qualified inputs and
accessible authoritative sources. Check external pressure and combined loading
against the applicable criteria. Until then, complete compliance with
DNV-ST-F101, *Submarine pipeline systems* (2021), **System collapse** and
**Local buckling**, remains `NOT_EVALUATED`. No licensed clause text or table
values are reproduced here.
