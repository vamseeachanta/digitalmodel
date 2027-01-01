# Sources for the marine cases

Values only are used from each source. A coefficient or rule backed by one source is marked "assumed" in `cases.py`. Closed forms (statics, spring work, catenary, dispersion, box hydrostatics, Froude-Krylov force) need no source beyond the derivation in each case note.

| Key | Source | Used for |
|---|---|---|
| S1 | ShibataFenderTeam, Design Manual 2026, p. 20 (coefficients), p. 21 (approach speed), p. 22 (energy equation), <https://www.shibata-fender.team/files/content/Downloads/Protected%20PDF/SFT%20Design%20Manual%20A4%20English%202026%20Protected.pdf> | E = 0.5 M V² Cm Ce Cc Cs, Cs ≤ 1, Cc = 1 |
| S2 | Civil Engineering and Development Department, Hong Kong, Port Works Design Manual Part 2, Appendix A, <https://www.cedd.gov.hk/filemanager/eng/content_98/p2_app_a_109_120.pdf> | same equation; worked example A.2, 940 t at 0.3 m/s gives 37.7 kNm |
| S3 | DNV-RP-H103, April 2011, 7.2.6.3-7.2.6.4 and Table 7-1, <https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2011-04/RP-H103.pdf> | wave drift (1/8) ρ g R² B Hs²; reflection coefficients 1.00, 0.97, 0.88, 0.67, 0.55, 0.45 |
| S4 | Baas (2017), MSc thesis, TU Delft, Table 2.2, <https://repository.tudelft.nl/file/File_88cb7830-4eb9-4243-877b-9b6b734f0bf1> | same reflection coefficients and drift form |
| S5 | DNV-OS-H202, October 2015, 4.2.6.1 and 4.2.9.3, <https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2015-10/OS-H202.pdf> | towline MBL 3.0 BP to 40 t, (220 − BP) BP/60 to 100 t, 2.0 BP above, 2.0 BP benign; bridle leg 1.25 F below 160 t, F + 40 t above. Sole source for the 40 t and 100 t breakpoints, the 2.0 plateau above 100 t and the bridle leg: assumed |
| S6 | MDPI J. Mar. Sci. Eng. 13(10), 1906 (2025), Eq. (6) and text, citing DNV-ST-N001 (2023), <https://www.mdpi.com/2077-1312/13/10/1906> | benign factor 2.0, maximum factor 3.0 and the (220 − BP)/60 interpolation only. It gives no breakpoints and no plateau: at 150 t the equation alone gives (220 − 150) × 150 / 60 = 175 t, where S5's plateau gives 300 t |
| S7 | DNV-RP-C205, October 2010 and April 2014, 6.7.1.5 and 5.2.1, <https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2010-10/RP-C205.pdf> | CDS 0.65 / (29 + 4 log10 Δ)/20 / 1.05, Re > 10⁶; air 1.226 kg/m³ |
| S8 | DNV-RP-F109, October 2010, 3.6.2 Eqs. (3.38)-(3.39), <https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2010-10/RP-F109.pdf> | absolute lateral and vertical stability |
| S9 | Technical Toolboxes help, DNV-RP-F109 absolute stability, <https://help.technicaltoolboxes.com/?p=15405> | same two checks |
| S10 | J. Sci. Eng. Res. 4(8) (2017) 318-329, citing API 650 (2007), <https://jsaer.com/download/vol-4-iss-8-2017/JSAER2017-04-08-318-329.pdf> | Tc = 1.8 Ks √D, Ks = 0.578/√tanh(3.68 H/D) |
| S11 | OEIS A259616, <https://oeis.org/A259616> | first zero of J1′, 1.8411837813 |
| S12 | SciPy `scipy.special.jnp_zeros(1, 1)` = 1.8411837813406595 | same zero, computed |
| S13 | DNV-OS-C301, April 2011, Ch. 2 Sec. 1 B101, <https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2011-04/Os-C301.pdf> | wind force 0.5 Cs Ch ρ V² A, ρ = 1.222 kg/m³ |
| S14 | US Army Corps of Engineers, EM 1110-2-1100, Coastal Engineering Manual, Part II-1, Example Problem II-1-1 | T = 10 s: d = 200 m gives L = 156 m; d = 3 m gives L = 53.2 m |

## Independent review

The numerical checks used SciPy's standard gravity and first zero of J1′ (S12), a separate dispersion solver and box hydrostatics. The two 10 s wavelengths were 156.078 m and 53.146 m. The berthing example gave 37.69353 kJ. These agree with the rounded examples within their stated tolerances.

Independent confirmation of the source passages is **not established**. The linked publications and the USACE manual were inaccessible during review. The edition and clause references above, the PIANC attribution and the Faltinsen and SNAME chapter references remain unverified in this review.

## Notes

- DNV texts are the legacy editions on DNV's own rules server. Later editions were not checked: DNV-RP-F109 (2021), DNV-RP-C205 (2025), DNV-ST-N001 (2023, whose Table 11-18 the tool cites) and API 650 (14th edition).
- No public copy of Noble Denton 0030/ND Table 13-1 or of API 650 Annex E was read. File-sharing copies of standards were not used.
- The USACE server refused the request for S14; its values were read from a public-domain reproduction of the manual.
- Air density: S13 gives 1.222 kg/m³ and S7 gives 1.226. The module uses 1.22. Cases with wind use 1.222 and a 0.5 % tolerance.
