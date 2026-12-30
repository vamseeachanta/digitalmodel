# Concrete weight coats for on-bottom stability

The assumed H2 example falls **2,553.98 N/m short on clay**. Its sand margin
of +39.02 N/m leaves stability unconfirmed. The loads are assumed and
supplier qualification of both coating examples is **not established**.
Screening result. Verify with a qualified engineer before use.

Use `expand_cases(assumed_weight_coat_ids=["h2", "h3"], ...)` in
`digitalmodel.subsea.on_bottom_stability.stability_cases`. Omit
`coating_thicknesses_m`, `coating_density_kgm3` and `friction_coefficients`.
Each ID selects a complete combination. The generator keeps the original
layers and citation in `material.weight_coat`. It uses the combined radial
thickness and volume-weighted density for the single-annulus weight calculation.
The concrete outer surface sets the friction basis.

## Worked checks

The [public lookup examples](../../docs/lookup/submerged_weight/README.md#hand-calculations)
at revision 91af31cb8 give independent hand checks to 0.01 N/m. All example
inputs are assumed. For each layer starting at diameter D with radial
thickness t, mass per metre is πt(D + t)ρ. Subtract displaced water at
the final diameter and multiply the net mass by 9.81 m/s². Steel and water
densities are 7,850 and 1,025 kg/m³.

- H2 uses an empty 0.3239 m OD pipe with a 12.700 mm wall and 50.000 mm
  concrete at 3,400 kg/m³. The outer diameter is 0.4239 m.
  (97.468176 + 199.689054 − 144.657375) × 9.81 = **1,496.02 N/m**.
- H3 uses a 0.762 m OD pipe with a 20.000 mm wall and contents at 625 kg/m³.
  A 5.000 mm corrosion coating at 900 kg/m³ moves the start of the
  100.000 mm concrete layer at 2,250 kg/m³ to 0.772 m OD. The final OD
  is 0.972 m. (365.976695 + 10.843207 + 616.380479 + 255.884685 −
  760.582409) × 9.81 = **4,792.21 N/m**.

For H2, assume horizontal and lift peaks of 500 and 200 N/m with zero
passive resistance. With these assumptions, the
[DNV-RP-F109 (October 2010) PDF](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/RP-F109.pdf)
gives a normal-class lateral requirement of 1.41 × (500/0.6 + 200) =
1,457 N/m on sand and 1.50 × (500/0.2 + 200) = 4,050 N/m on clay.
These govern over the respective uplift requirements of 282 and 300 N/m.
The clauses were checked against that PDF on 26 December 2026:

- Sec. 3.4.6, p. 14: concrete-coated friction coefficients of 0.6 on sand
  and 0.2 on clay.
- Sec. 3.6.2, p. 17: Eqs. (3.38)–(3.39).
- Sec. 3.6.3, p. 17: Table 3-6 normal-class safety factors of 1.41 for
  sand and rock and 1.50 for clay.

Table 3-6 covers winter storms in the Gulf of Mexico and the Southern
Ocean, so the choice of region is also assumed.

Run `python -m pytest tests/subsea/on_bottom_stability/test_weight_coats_7297.py`
for both checks and the eight cases from two catalogue sections, two
weight coats and two soils. Every case stays incomplete. A failed check
returns `is_stable: false` and an otherwise positive screen returns
`is_stable: null` for these assumed coatings.
