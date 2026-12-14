# Naval architecture verification for #4677

All three synthetic cases pass. The stability case checks five drafts, including a switch from passenger heel to weather as the controlling limit. The inclining case reduces ideal readings using the existing hydrostatics and tank calculations. The general experiment fit is tracked in #4667. The tonnage case uses US Standard Regulatory Measurement under 46 CFR Part 69, Subpart C, and gives 23.74 unrounded gross register tons.

## Open defect in the non-sailing weather check

The non-sailing weather check in `vessel_stability_screening` uses the full deck-edge immersion angle when supplied by the workflow. For a low-freeboard hull this can understate required GM and overstate permissible KG. See #4677 and [US Coast Guard, 46 CFR §170.170(a)(1)](https://www.law.cornell.edu/cfr/text/46/170.170).

Reproduce with a vertical-sided powered vessel of beam 10 m, freeboard 1 m and displacement 1,600 t. Use a 360 m² wind profile, a 6.5 m lever and pressure of 0.036 + (40/1309)² t/m². Pass the full deck-edge angle of atan(0.2) in degrees to `weather_criterion_cfr_170_170` with the default 14° cap. The resulting required GM is 0.270078 m. The half-freeboard angle is atan(0.1), giving 0.540156 m. A vessel with 0.4 m of available GM would incorrectly pass.

Accept an independent weather angle for non-sailing vessels in both the direct and maximum-KG checks. Retain full immersion for sailing vessels under §170.170(a)(2) and keep the lifting limit independent. Cover both cases in the workflow. The #4677 verification supplies the half-freeboard cap explicitly.
