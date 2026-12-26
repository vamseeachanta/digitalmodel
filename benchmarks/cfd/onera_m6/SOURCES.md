# Sources and reuse terms

All inputs are public. Retrieval date: 23 Dec 2026. SHA-256 of each
downloaded file is in [`sources.sha256`](sources.sha256).

| Item | Source page | Terms | Used for | Committed here |
|---|---|---|---|---|
| Case definition (Case 2308, M 0.84, alpha 3.06 deg, Re 14.6 M on the root chord, T 540 R, sharp trailing edge, reference area 1.15315084119231 and MAC 0.801672958512342 with root chord = 1) | NASA Langley Turbulence Modeling Resource (TMR), "3D ONERA M6 Wing Validation", `turbmodels.larc.nasa.gov/onerawingnumerics_val.html` | NASA content, generally not subject to copyright in the United States; acknowledge NASA as the source ([NASA images and media usage guidelines](https://www.nasa.gov/nasa-brand-center/images-and-media/)) | Flow conditions, reference quantities | `case_template/flowConditions` (values only) |
| Experimental Cp, seven stations (eta 0.20, 0.44, 0.65, 0.80, 0.90, 0.96, 0.99), Test 2308 | TMR `Onerawingnumerics_val/case_2308.dat`; originally Schmitt, V. and Charpin, F., "Pressure Distributions on the ONERA-M6-Wing at Transonic Mach Numbers", AGARD AR-138, May 1979 (NATO publication, public release) | As above; the measured values are cited and attributed to Schmitt and Charpin (1979) | Cp RMS and shock position | `data/tmr_case_2308_experiment_cp.dat` (22.7 kB, unchanged) |
| NASA code forces (CFL3D, FUN3D, USM3D; SA-neg; grid families to 363 M cells) | TMR `Onerawingnumerics_val/SA/combined_forces_pitchmom_maxmut.dat`; results reported in AIAA Paper 2018-1102 | As above | CL, CD reference and band | `data/tmr_sa_neg_forces_case_2308.dat` (4.1 kB, unchanged) |
| Grid generator `hcf_wing_v5p0.f90` (wing_release_072319) and its ONERA M6 sharp-TE section | TMR `onerawingnumerics_grids.html`; AIAA Paper 2018-1101 | NASA release on the TMR site | Mesh family | Not committed. `scripts/make_grid.sh` downloads nothing; fetch the release from the TMR page |
| CAD, sharp TE (`AileM6_with_sharp_TE.stp`) | TMR `onerawingnumerics_val.html` | As above | Geometry check only (rounded tip semispan, root chord) | Not committed |
| Cross-check of data and geometry notes (section coordinates, Test 2308 Tecplot file) | NPARC Alliance Validation Archive, `www.grc.nasa.gov/WWW/wind/valid/m6wing/m6wing.html` | NASA web policies (as above) | The `.ex` files there store -Cp; the Tecplot file stores Cp. Station 6 is listed at eta 0.95 there and 0.96 on TMR (TMR: confirmed by later ONERA measurements) | Not committed |

**Access note.** On 23 Dec 2026 the TMR site served a TLS certificate that does
not name `turbmodels.larc.nasa.gov` (curl error 60). No certificate check was
bypassed. All TMR files were taken from Internet Archive captures of the same
URLs (June to November 2025); the NPARC page was fetched directly. The public [TMR case page](https://tmbwg.github.io/turbmodels/onerawingnumerics_val.html)
confirms the case conditions and station 6 at 0.96 span. Both committed datasets match
the [TMR repository](https://github.com/TMBWG/turbmodels/tree/main/Onerawingnumerics_val).
The [grid page](https://tmbwg.github.io/turbmodels/onerawingnumerics_grids.html) now links
a ZIP release. The recorded tarball hash does not apply to that archive.

No SU2 files were used: SU2 was not installed. The only software built for
this case was the NASA grid generator, compiled with gfortran (GNU Fortran).
