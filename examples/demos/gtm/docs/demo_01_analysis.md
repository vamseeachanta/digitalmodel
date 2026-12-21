# Demo 01: DNV-RP-F105 free span screening

> Source: `examples/demos/gtm/demo_01_dnv_freespan_viv.py`
> Span limits: `digitalmodel.subsea.pipeline.free_span.SpanAllowableLength`
> Catalogs: `data/pipelines.json`, `data/rigid_jumpers.json`
> Standard: DNV-RP-F105, Free Spanning Pipelines, February 2006

## 1. Summary

The demo checks 680 free spans against the in-line and cross-flow fatigue screens of DNV-RP-F105
(February 2006), Sec. 2.3.3 and 2.3.4. A span passes only when it is within both limits. The
allowable span is the smaller limit, rounded down to 0.01 m.

The 8 inch pipeline at 1.0 m/s and e/D = 1.0 has an allowable span of 7.96 m with its 3 mm coating.

The screens are calibrated to a fatigue life above 50 years (Sec. 2.3.1). They are not a strength
check: the ULS criterion of Sec. 2.5 is required in every case and is not evaluated here. A violated
screen means that the fatigue analysis named in the clause is required.

## Revision history

| Revision | Date | Change and reason |
|---|---|---|
| 1 | 2026-12-05 | The coefficient, exposed diameter and support descriptions are corrected to match the resolved case contract. |
| 2 | 2026-12-19 | The limit is the Sec. 2.3 limit of `SpanAllowableLength` (#5242). Earlier revisions reported the span at cross-flow onset without safety factors (15.9 m for the case above) and counted in-line VIV as acceptable. |
| 3 | 2026-12-19 | The added mass near the seabed is that of Sec. 6.9.1 (#5245). At e/D = 0.5 the coefficient goes from 1.188 to 1.137, so the limits there are up to 0.7 % longer. Two of the 680 verdicts go from `FAIL_CF` to `FAIL_IL`, a 20 m span of the 16 inch pipeline at 1.0 m/s and of the jumper at 0.4 m/s; none changes between pass and fail. The other gap ratios do not change. |

## 2. Calculation

| Step | Basis |
|---|---|
| Mass per length | steel + coating + contents + added mass on the diameter with coating |
| Added mass coefficient | 1.0 for e/D of 0.8 and above, higher near the seabed: 1.137 at e/D = 0.5 (Sec. 6.9.1) |
| Natural frequency | f_n = C_n/(2π) √(EI/m)/L²; C_n = π² pinned, 22.373 fixed; EI of the steel section |
| In-line limit | f_n/γ_IL > U/(V_R,onset,IL D) (1 − (L/D)/250), Sec. 2.3.3 |
| Cross-flow limit | f_n/γ_CF > U/(V_R,onset,CF D), Sec. 2.3.4 |
| D | outer diameter including coating, as Sec. 2.3.3 defines it |
| Screening factors | γ_IL = γ_CF = 1.4, Table 2-1 |
| In-line onset | 1.0/γ_on,IL with γ_on,IL = 1.1 (Sec. 4.3.5, lowest value; Table 2-2) |
| Cross-flow onset | 3.0 ψ/γ_on,CF with γ_on,CF = 1.2 (Sec. 4.4.4; Table 2-2) |
| Seabed proximity | ψ = (4 + 1.25 e/D)/5 for e/D < 0.8, else 1 (Sec. 4.4.6) |

Table 1. Calculation steps and their clauses.

The clauses use the 100 year current. The current of a case stands for that value.

| Status | Meaning |
|---|---|
| `PASS` | the span is within both limits |
| `FAIL_IL` | the in-line screen is violated: in-line VIV fatigue analysis required (Sec. 2.3.3) |
| `FAIL_CF` | the cross-flow screen is violated: in-line and cross-flow fatigue analysis required (Sec. 2.3.4) |

Table 2. Screening status.

## 3. Cases

| Member | OD (m) | Wall (mm) | Coating (mm) | Spans (m) | e/D |
|---|---|---|---|---|---|
| 8 inch pipeline | 0.2191 | 8.180 | 3.000 | 10 to 80, step 10 | 0.5, 1, 2, 5 |
| 12 inch pipeline | 0.3239 | 9.530 | 4.000 | 10 to 80, step 10 | 0.5, 1, 2, 5 |
| 16 inch pipeline | 0.4064 | 9.530 | 5.000 | 10 to 80, step 10 | 0.5, 1, 2, 5 |
| 8 inch jumper | 0.2191 | 18.260 | 3.000 | 5 to 40, step 5 | 0.5, 1, 2, 5, mid-water |

Table 3. Members. The currents are 0.2 to 1.0 m/s in steps of 0.2 m/s; the contents are 800 kg/m³.

Without current no screen applies: the limits are empty and the status of the limit is `no_current`.
A limit that a screen does not give is also empty.

## 4. Not included

| Item | Effect |
|---|---|
| ULS criterion, Sec. 2.5 | strength is not established |
| Waves, Sec. 2.3.6 | fatigue from direct wave action is not established |
| Effective axial force | taken as zero; compression would shorten the limits |
| Soil stiffness and multiple spans | pinned or fixed ends only |
| Fatigue damage, S-N curve | no fatigue life is calculated |
| A jumper's bends | the jumper is a straight beam |

Table 4. Limits of the demo.
