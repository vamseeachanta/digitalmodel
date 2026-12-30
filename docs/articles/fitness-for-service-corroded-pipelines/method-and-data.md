# Method and data

**Escalate scan A for engineering review.** The remaining strength factor (RSF) is 0.9343 against a limit of 0.90 for the observed 72 mm of loss. The full defect length is not established. Missing readings in column 59 prevent acceptance at the current rating.

Article: "Fitness for service of corroded pipelines: strength and remaining useful life (RUL)", The Deckhand Chronicles, revision 14 of 23 Nov 2026. This page holds in full what Appendix A of the article summarises.

## Measured scan, the main example

Data. An ultrasonic C-scan of a steel riser section, anonymized and published in the digitalmodel library [9]: about 540 mm [21 in] outside diameter and about 22 mm [0.9 in] nominal wall, both rounded here, grade X80; the exact nominal dimensions are set in the script. The asset, its owner, its location and the inspection are not named. The scan file covers about 2 m, rounded, at a 4 mm axial pitch by 64 circumferential positions, with about 9 % of positions not measured, rounded. Measured values are unmodified apart from rounding to 0.001 mm. The exact counts and reading range are in `data/measured-grid-results.json`.

The current `scripts/ffs/c3_measured_grid_assessment.py` prepares the scan as follows.

- Defect patch: the run of axial rows around the thinnest reading that hold a reading with more than 10 % loss (the flaw threshold of the local-loss engine), plus one row each side; columns from the first to the last column with such a reading in that run. Result: 20 by 7 cells, about 80 mm long and 160 mm wide, all rounded; the rows and columns of the scan file are in the results file.
- Readings above the nominal wall are taken as nominal, with no loss and no credit for the extra wall: 8 cells.
- For strength calculations, the 21 unmeasured cells take the thinnest reading in their respective patch rows. Filling them with nominal wall instead gives the same results for this patch. Only measured cells count toward sampling sufficiency and length confirmation.
- The 64 positions are taken as equally spaced round the full circumference. The scan file carries no spacing record; the spacing enters only the axial-stress check.
- Six rows elsewhere in the scan hold readings with more than 10 % loss, the thinnest about 17 mm, rounded (22.7 % loss). They are separate from the assessed patch and are not assessed here.
- The loss run spans the first to the last window row holding a reading below 90 % of nominal wall (20.0025 mm). Each end needs its own evidence: in each column the first measured reading must lie in a row before the run and the last in a row after it. A reading inside the run, or at the other end, does not confirm a blank end cell. An entirely blank column or end row also leaves the length unconfirmed.

Scan A uses zero-based rows 239–258 and columns 57–63. Rows 240–257 contain loss above 10 %, giving 18 rows × 4 mm = 72 mm for the strength calculation. Column 59 has no readings in rows 237–255. Its first reading in the window is 19.854 mm at row 256, below the cutoff and inside the loss run; even without that reading, its next readings (rows 257–258) lie at the far end and cannot confirm the first end. The previous reading, 21.232 mm at row 236, lies outside the window. The calculation keeps the observed length and flags `DEFECT_LENGTH_UNCONFIRMED`. The gap could conceal a longer defect.

Assumptions for this assessment. A riser is not a pipeline; the tube is rated as a pipeline would be, so that measured readings run through the same steps as the synthetic grid. Design pressure 16.55 MPa [2,400 psi], about half the ASME B31.8 rating before loss, as for the synthetic grid; ASME B31.8 design factor 0.72 (Location Class 1, Division 2); axial stress 68.95 MPa [10,000 psi] and allowable remaining strength factor 0.90, as for the synthetic grid; specified minimum yield strength 551.6 MPa [80,000 psi] and tensile strength 624.7 MPa [90,600 psi] for X80. Corrosion rate 0.253 mm/year, the rate the inspection records give this scan; the records do not state how the rate was derived. The same records give this scan a much shorter life against the wall needed to resist collapse under external pressure. Collapse, fatigue and the other riser load cases are not covered by this assessment.

Method. The patch is passed to the same function, `evaluate_section` in `scripts/reporting/build_pipeline_ffs_report.py`, that rates the synthetic Section A. It is rated by the simplified local metal-loss relation of API 579-1/ASME FFS-1, Parts 2 and 5 [6], from the ASME B31.8 rating before loss [7]. The burst pressures come from the five methods of References 1 to 5, with the allowable factors stated in "Five methods give four different pressures". The thinnest reading, about 15 mm (rounded), is above the 11.245 mm wall that ASME B31.8 needs at the design pressure, so life is projected at a constant thinning rate to that wall at the thinnest reading, with flaw length and material held fixed.

Screening results for the observed length, to 4 significant figures. The calculated local-loss rating is 32.71 MPa [4,744 psi], 197.6 % of the design pressure. Allowable and failure pressures, in MPa: B31G 34.52 and 47.98; Modified B31G 35.12 and 48.81; RSTRENG 35.13 and 48.83; RSTRENG-2D 35.13 and 48.83; DNV-RP-F101 33.68 and 51.98. Life 14.94 years at 0.253 mm/year, 29.88 years at half the rate and 7.469 years at double the rate. The measured profile meets the sampling criterion. The length flag still requires escalation for all five pressure methods. These pressures and life estimates are conditional on the observed length. Screening result. Verify with a qualified engineer before use.

## Synthetic grid, Section A, the comparison

Unchanged from revision 5. Section A is rated by the simplified local metal-loss relation of API 579-1/ASME FFS-1, Parts 2 and 5 [6], from the ASME B31.8 rating before loss [7]. The burst pressures come from the five methods of References 1 to 5. Life is projected at a constant thinning rate to the wall at which the reduced rating falls to the design pressure. Its readings are a worked example set up for the assessment, not measured data.

## Editions and evaluation levels

The editions are those the library cites; the linked publisher pages may show later editions. The evaluation level of each method is the one the library implements, listed below. This assessment does not compare these levels with those of ASME B31G-2012, the edition the library cites.

- B31G and Modified B31G [1, 2]: Level 1 evaluation.
- RSTRENG [3]: Level 2 effective-area evaluation.
- RSTRENG-2D [4]: Level 2 effective-area evaluation; the implementation projects each axial row to its greatest depth.

## Data sets and code

Public data set, measured scan: anonymized riser ultrasonic scan in digitalmodel, published by AceEngineer, MIT licence, measured readings, retrieved 20 Nov 2026, repinned 23 Nov 2026 to commit 193bfe3086f67a49ce163fa05324308a35f0cff0. <https://github.com/vamseeachanta/digitalmodel/tree/193bfe3086f67a49ce163fa05324308a35f0cff0/tests/asset_integrity/test_data/real_inspection>

Public data set, synthetic grid: the AceEngineer corroded-pipeline worked example in digitalmodel, published by AceEngineer, MIT licence, worked-example readings, retrieved 12 Nov 2026, repinned 23 Nov 2026 to commit 193bfe3086f67a49ce163fa05324308a35f0cff0. <https://github.com/vamseeachanta/digitalmodel/tree/193bfe3086f67a49ce163fa05324308a35f0cff0/examples/workflows/pipeline-ffs-assessment>

Use the assessment script and report builder from the same revision of the [public code repository](https://github.com/vamseeachanta/digitalmodel) as this page. The earlier data commit reproduces the historical calculation but predates the length check.

## References

1. B31G method: ASME B31G, *Manual for Determining the Remaining Strength of Corroded Pipelines*, 2012 as implemented; current edition 2023. <https://www.asme.org/codes-standards/find-codes-standards/b31g-manual-determining-remaining-strength-corroded-pipelines>
2. Modified B31G method: ASME B31G, *Manual for Determining the Remaining Strength of Corroded Pipelines*, 2012 as implemented; current edition 2023. <https://www.asme.org/codes-standards/find-codes-standards/b31g-manual-determining-remaining-strength-corroded-pipelines>
3. RSTRENG method: ASME B31G, *Manual for Determining the Remaining Strength of Corroded Pipelines*, 2012 as implemented; current edition 2023. <https://www.asme.org/codes-standards/find-codes-standards/b31g-manual-determining-remaining-strength-corroded-pipelines>
4. RSTRENG-2D method: ASME B31G, *Manual for Determining the Remaining Strength of Corroded Pipelines*, 2012 as implemented; current edition 2023. <https://www.asme.org/codes-standards/find-codes-standards/b31g-manual-determining-remaining-strength-corroded-pipelines>
5. DNV-RP-F101, *Corroded Pipelines*, Part B. The [October 2010 edition](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/RP-F101.pdf), §7.2, defines the total usage factor F = F₁ × F₂. The modelling factor F₁ is 0.9. The operational factor F₂ normally equals the design factor, here 0.72, giving 0.9 × 0.72 = 0.648. For internal pressure alone, §8.2 Step 2 applies F to the failure pressure from Step 1 to obtain the safe working pressure Psw = F × Pf. The [January 2015 edition](https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2015-01/RP-F101.pdf), the capacity reference for this example, gives the same factors in §4.2 and the same pressure conversion in §4.3.2 Step 2.
6. API 579-1/ASME FFS-1, *Fitness-For-Service*, 2021; Part 2, *Fitness-For-Service Engineering Assessment Procedure*; Part 5, *Assessment of Local Metal Loss*. The local-loss relation is simplified. 2021 is the current edition. <https://www.asme.org/codes-standards/find-codes-standards/fitness-for-service>
7. ASME B31.8, *Gas Transmission and Distribution Piping Systems*, 2022 as implemented, 841, *Steel Pipe*; current edition 2025. <https://www.asme.org/codes-standards/find-codes-standards/b31-8-gas-transmission-distribution-piping-systems>
8. AceEngineer, pipeline fitness-for-service assessment, study page, October 2026. <https://vamseeachanta.github.io/digitalmodel/ffs/pipeline-ffs-assessment.html>
9. AceEngineer, anonymized riser ultrasonic scans and inspection records, digitalmodel test data. <https://github.com/vamseeachanta/digitalmodel/tree/193bfe3086f67a49ce163fa05324308a35f0cff0/tests/asset_integrity/test_data/real_inspection>

## Continual improvement

Repeat inspection across the gap in column 59 would establish how far the loss extends and allow the pressure and life estimates to be reassessed.
