# Lifting Lug / Padeye Strength Screening

Screens a circular **padeye (lifting lug)** under a sling load against three governing failure modes, using AISC allowable-stress design:

- **Pin-hole bearing**: `σ_b = P / (d_pin · t)` ≤ `0.90·Fy`
- **Net-section tension** uses `σ_t = P / A_eff` ≤ `0.45·Fy`. For each plate, AISC ASD (1989) D3 gives `A_eff,i = 2·t_i·min(R_i − r, 4·t_i, 1.6·r)`. Add the plate contributions.
- **Shear tear-out** to the loaded edge: `τ = P / (2·t·(R − r))` ≤ `0.40·Fy`

where `t` = main-plate thickness + 2·cheek-plate thickness (total thickness at the hole), `R` = padeye outer radius (hole centre to loaded edge), `r` = hole radius, and `P = static_load · DAF · skew_factor · consequence_factor` is the factored sling load.

The workflow reports each check's demand, allowable, and utilisation, names the governing check, and emits a top-level `screening_status` (pass/fail). The example drives an S355 padeye to a shear-tear-out-governed failure (utilisation ≈ 1.51). Bearing (1.25) and net tension (1.47) also fail.

The example specifies two-leg rigging without a spreader. Its SKL of 1.10 follows DNVGL-ST-E273, *2.7-3 Portable offshore units*, Edition April 2016, §3.5.5 (Lift points – in-plane loads), pp. 34–35; §3.5.4 addresses sling-length inaccuracies. The clause specifies minimum SKL of 1.10 for two/three legs and 1.33 for four matched legs (EN 13414-1 tolerances). The supplied 420 kN is already the most-loaded leg's static tension at the extreme CoG, including the sling-angle effect. SKL covers tolerance effects separately. `skew_load_factor` is required. When `num_slings` is supplied, the workflow
checks the shared minimum and calculates load with the greater of the entered
factor and that minimum. A below-minimum factor fails the screen even if all
strength checks pass. The summary records the entered and governing factors,
minimum, source and `skew_load_factor_below_minimum` flag. Supplied leg counts
are limited to integers 1–4; omit the count only when an independently assessed
explicit factor is supplied. The workflow takes the most-loaded leg tension
as input and does not solve rigging statics. [DNV rules and standards](https://www.dnv.com/rules-standards/).

The cited POU clause assumes no spreader bars and a sling angle at least 30 degrees from vertical; §1.4.3 normally limits MGW to 100 t. Rigging outside clause scope requires an independently justified explicit factor. The `SlingConfig` screen enforces these limits, rejects a below-minimum input with `pass: false`, and reports the governing minimum separately from the entered factor. Marine-operation lifts require an explicit SKL assessed against DNV-ST-N001, *Marine operations and marine warranty*, Section 16, using the governing project edition.

`consequence_factor` is required. DNVGL-ST-N001 (June 2016) Table 16-5 gives 1.30 for lift points and their attachments. Without it the example lug would show 1.16 in place of 1.51.

Run the supplied S355 case with `uv run python -m digitalmodel examples/workflows/lifting-lug-design/input.yml`.

## Other codes

`design.standard` selects the check. The result names the code run, lists every load factor with its source, and lists what was not checked.

| `design.standard` | Load inputs | Extra lug input | Factors applied by the code |
|---|---|---|---|
| `AISC ASD` | `static_load_kN`, `dynamic_amplification_factor`, `skew_load_factor`, `consequence_factor` | — | None; all are inputs |
| `DNVGL-ST-N001` | `static_load_kN` at this padeye, `static_hook_load_t`, `location`, `skew_load_factor` | `padeye_use`: `single_lift`, `multiple_lifts` or `pin_rotates` | Table 16-1 dynamic factor, 1.30 consequence, 1.3 load |
| `DNV 2.7-3` | `gross_mass_t`, `operational_class`; with 2 to 4 slings also `num_slings`, `skew_load_factor`, `most_loaded_share`, `sling_angle_deg` | — | Table 3-4 design factor; 1.4 for one lift point, 1.2 otherwise |

Cheek plates need `cheek_plate_radius_mm` in the two DNV checks. The AISC check counts each cheek plate over that radius in the net-section and tear-out areas; without it, it counts them at `outer_radius_mm` and adds a warning. Neither DNV check covers out-of-plane load, cheek-plate welds or combined stress below the hole, which both codes require.

### 50 t offshore comparison

**Both AISC cases fail in net tension.** One padeye carries the full 50 t.
The 40.000 mm plate has a 100 mm radius, a 60 mm hole, a 58 mm pin and a yield
strength of 345 MPa. The static load is 50 × 9.81 = 490.5 kN. Applying the
dynamic, skew and consequence factors gives the AISC design load in kN
`P = 490.5 × (1 + √2/4) × 1.0 × consequence_factor`.

[AISC ASD (1989) D3.2](https://www.aisc.org/globalassets/aisc/manual/15th-ed-ref-list/specification-for-structural-steel-buildings-allowable-stress-design-and-plastic-design.pdf#page=31)
limits each ligament to min(100 − 30, 4 × 40, 0.8 × 60) = 48 mm. The effective
area is 2 × 48 × 40 = 3,840 mm². Using the unrounded loads, `1,000 P / 3,840`
gives 172.895 MPa at 1.0 and 224.764 MPa at 1.30. Both exceed the D3.1
allowable stress of 0.45 × 345 = 155.25 MPa.

| Check | Design load (kN) | Governing utilisation |
|---|---|---|
| AISC ASD, consequence factor 1.0 | 664 | 1.114 (net tension) FAIL |
| AISC ASD, consequence factor 1.30 | 863 | 1.448 (net tension) FAIL |
| DNVGL-ST-N001, single lift | 1,122 | 1.14 (tear-out) |
| DNV 2.7-3, class R45 | 1,373 | 2.83 (bearing) |

Reproduce the four 50 t checks with `python -m pytest tests/lifting_lug/test_code_checks.py::test_reference_case`.

References: AISC ASD (1989) D3 for net tension (0.45·Fy); DNVGL-ST-N001 (June 2016) 16.2, 16.8 and Appendix P.2; DNV 2.7-3 (May 2011) 3.4.3, 3.5 and Appendix A.

The sling tension screen also requires an independently supplied extreme-CoG
`most_loaded_share` or supported 2/3-leg CoG statics before an unqualified pass.
Without either, `load_share_assumed` is true and `pass` is false. The explicit
`allow_equal_load_share: true` input accepts the equal-share assumption and is
preserved on serialization; it cannot bypass the SKL minimum. This follows the
§3.5.5 distinction between extreme-CoG PL and tolerance-only SKL.

## Continual improvement

Generate the comparison table from the reference cases so changes to any of the three standards carry through to the worked example.
