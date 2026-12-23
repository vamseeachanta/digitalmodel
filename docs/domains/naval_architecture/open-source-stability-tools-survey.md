# Open-Source Ship and Barge Hydrostatics and Intact Stability Tools Survey and Text Format Proposal

**Answer (2026-12-22).** Among the surveyed OSI-licensed open-source programs (Section 1.2), none covers complete ship and barge intact stability (upright hydrostatics, free-trim cross curves and GZ curves, critical-point downflooding, large-angle tank free surface, U.S.-flag and IMO criteria, and maximum allowable VCG curves) with published validation. The recommended pilot extends `digitalmodel.naval_architecture` (MIT)—which already computes closed-mesh free-trim `KN` cross curves, tank free-surface moments, and IMO Part A 2.2/2.3 criteria—with intact critical-point downflooding, 46 CFR 170.173(b)–(c) and 174.185 evaluators, coupled large-angle tank free surface, and a tool-neutral plain-text run/print-file interface (`.srf`/`.spf`). **NavalToolbox** (AGPL-3.0, external subprocess only) serves as the independent open-source cross-check, with **DAVE** (mixed-licence: MPL-2.0 Python layer over a commercial closed-source calculation core) noted only as an optional non-OSI comparison alongside a commercial parity run on a synthetic 100 m × 20 m × 8 m public box-barge benchmark. Pilot decision date: **2027-02-15**.

- **Tool gap:** Among the surveyed OSI-licensed tools, **NavalToolbox** (Rust/Python, AGPL-3.0, Alpha) comes closest to full intact stability, but does not ship pre-validated U.S. Coast Guard 46 CFR 170/174 rule packs or an automated `MAXVCG` curve generator; **Capytaine** (Apache-2.0) is upright-only, **meshmagick** (GPL-3.0) solves single-point equilibrium only, **FREE!ship Plus in Lazarus** (GPL-3.0) is a GUI Pascal desktop program without a Python API, and **FreeCAD Ship** (LGPL-2.1) requires FreeCAD and omits automated downflooding and `MAXVCG`. **DAVE** wraps a commercial closed-source calculation core (`EquilibriumCore`) behind an MPL-2.0 Python interface and is therefore classified as a mixed-licence comparison option rather than an OSI-licensed solver.
- **Regulatory sensitivity:** Narrow integration windows—chiefly `Area(30° to min(40°, phi_f)) >= 0.030 m·rad` under IMO 2008 IS Code Part A 2.2.1, and separately `>= 5.6 ft·deg` (U.S. customary) or `>= 1.72 m·deg` (metric) under 46 CFR § 170.173(b)(6)/(c)(4)—make allowable `KG` highly sensitive to downflooding angle `phi_f`. On the 100 m × 20 m × 8 m box barge at 4.000 m draft under IMO Part A 2.2, Part A 2.2.3 (`phi_max >= 25°`) caps effective `KG` at `8.892708 m` down to `phi_f = 33°`, while `Area(30°–phi_f) >= 0.030 m·rad` governs at `32°` (`8.533817 m`) and `31°` (`6.890908 m`); the governing drops are therefore **0.359 m** (`33°` to `32°`) and **1.643 m** (`32°` to `31°`).
- **Format proposal:** Section 4 specifies a tool-neutral plain-text run file (`.srf`) and block-delimited fixed-column ASCII print file (`.spf`), illustrated by a reproducible synthetic box-barge benchmark (`8,200.0 t` at `4.000 m` draft, `KM_T = 10.333 m`, `KG_solid = 5.502 m`, `KG_fluid = 5.835 m`, `GM_fluid = 4.498 m`, `phi_f = 34.99°`) whose `KN` cross curves are cross-checked against `heeled_hydrostatics.py`; end-to-end `.srf`-to-`.spf` CLI execution awaits the Section 3 pilot implementation.

---

## 1. Open-Source Tools Survey

### 1.1 Commercial Reference Points (Not Candidates)

Commercial stability suites define the functional baseline and provide the parity reference in Section 4.4, but are excluded as open-source candidates:

- **GHS (General HydroStatics, Creative Systems):** Plain-text run files (`.rf`) and ASCII print files (`.PF`), free-trim GZ/KN, critical points, tanks with real-time free-surface shift, regulatory criteria, and `MAXVCG`.
- **Auto Hydro (Autoship Systems):** Hydrostatics, free-trim intact/damage stability, tanks, critical points, and statutory criteria.
- **Maxsurf Stability (Bentley Systems):** NURBS-surface hydrostatics, KN/GZ, equilibrium with free trim, tank free surface, IMO/46 CFR criteria, and limiting `KG`.
- **NAPA (NAPA Oy):** Full naval-architecture geometry, hydrostatics, intact/damage stability, probabilistic damage, and class-approved stability booklets.
- **Orca3D (Orca3D LLC):** Rhino plugin for hydrostatics, intact stability, and weight tracking.

### 1.2 Open-Source Candidates

Every candidate below carries an OSI-approved licence. Facts were verified against primary project repositories, PyPI metadata, and documentation as of December 2026; any attribute not confirmed from primary sources is marked **unconfirmed**.

| Candidate & Primary Source | OSI Licence | Language / API | Last Release or Commit | Inputs / Outputs | Published Validation | Free Trim | Critical Points | Criteria Checking | Tanks & Free Surface | Max VCG |
|---|---|---|---|---|---|---|---|---|---|---|
| **FREE!ship** (v2.6, [SourceForge](https://sourceforge.net/projects/freeship/)) | GPL-2.0 | Delphi / Pascal (GUI desktop) | 2016-01-31 (inactive) | `.fbm` subdivision surface, offsets, DXF/IGES; GUI text hydrostatics & KN | None found | No (fixed trim in v2.6) | No | No | No | No |
| **FREE!ship Plus in Lazarus** ([markmal/freeship-plus-in-lazarus](https://github.com/markmal/freeship-plus-in-lazarus)) | GPL-3.0-or-later | Free Pascal / Lazarus (GUI desktop, Win/Linux) | v5.3.x (early 2025; later commits unconfirmed) | `.fbm`/`.ftm`, offsets, DXF/IGES/STL; GUI hydrostatics, KN/GZ tables, text exports | None found | Partial (Plus routines; large-heel accuracy unconfirmed) | Openings in dialogs; full automation unconfirmed | Basic dialog checks; IMO 2.3 & 46 CFR unconfirmed | Compartments/tanks in Plus; large-heel shift unconfirmed | Unconfirmed |
| **Capytaine** ([capytaine/capytaine](https://github.com/capytaine/capytaine)) | Apache-2.0 (from v3.0) | Python + Fortran (native package) | v3.1.0 (2026-11-30) | Panel meshes (GDF, NEMOH, HAMS, STL, VTK); `xarray.Dataset` upright hydrostatics, 6×6 stiffness, BEM | BEM validated vs WAMIT, NEMOH, HAMS, AQWA, OrcaWave; exact upright stiffness; no GZ | No (upright linearized only) | No | No | No | No |
| **meshmagick** ([LHEEA/meshmagick](https://github.com/LHEEA/meshmagick)) | GPL-3.0 | Python (CLI + `meshmagick.hydrostatics`) | Docs v1.0.5 / v3.x; last push 2025-01-28 (newer unconfirmed) | Panel meshes (GDF, NEMOH, HydroStar, STL, VTK, OBJ); hydrostatic report, stiffness, clipped meshes | None published | Single equilibrium (`full_equilibrium`); no KN/GZ sweep | No | No | No | No |
| **NavalToolbox** ([NavalToolbox/navaltoolbox-lib](https://github.com/NavalToolbox/navaltoolbox-lib)) | AGPL-3.0-or-later | Rust + Python bindings (PyO3) | v0.10.0 (2026-11-21, Alpha) | STL/VTK hulls, DXF/VTK silhouettes, JSON/CSV loads & tanks; hydrostatics, KN/GZ, sounding tables, JSON/CSV/plots | Project states GZ error < 3.5 cm on DTMB 5415 (~3,436 tri); independent peer report unconfirmed | Yes (automatic trim optimization per heel) | Yes (submerged opening detection) | Yes (Rhai scripting sandbox; 46 CFR rule packs unconfirmed) | Yes (fill levels, CG, sounding tables, FSM) | Scriptable loop; built-in `MAXVCG` unconfirmed |
| **FreeCAD Ship Workbench** ([FreeCAD/freecad.ship](https://github.com/FreeCAD/freecad.ship)) | LGPL-2.1-or-later | Python (FreeCAD addon) | No tagged releases; last push 2025-07-04 (newer unconfirmed) | FreeCAD solids (STEP/IGES/BREP); GUI plots & spreadsheets for hydrostatics, sink/trim, tanks, GZ to 180° | Tutorial examples (Series 60); formal benchmark unconfirmed | Upright sink/trim (`Ship_SinkAndTrim`); coupled free-trim GZ unconfirmed | No automated detection | Manual tutorial comparison vs IMO 2.2; no automated 46 CFR/IMO 2.3 | Yes (3D tank solids recalculate CG per roll angle) | No |
| **Vessel.js** ([shiplab/vesseljs](https://github.com/shiplab/vesseljs)) | MIT | JavaScript (browser / Node.js) | Legacy/teaching (2017–2025; exact last commit unconfirmed) | JSON ship/hull specs; conceptual upright hydrostatics & basic stability | Academic conceptual-design papers; large-angle GZ benchmark unconfirmed | No / unconfirmed | No | No | No | No |
| **In-repo baseline (`digitalmodel.naval_architecture`)** | MIT | Python + NumPy/SciPy | Active (`main`, Dec 2026) | Closed `TriMesh` (STL/OBJ/3DM/parametric); `HydrostaticTable`, free-trim `KNTable`, `TankTable`, `GZCurve`, criteria verdicts | Committed unit tests (`test_heeled_hydrostatics.py`: 20 × 10 × 6 m box on 5° grid within `1e-8 m`, Wigley hull, KCS workshop hull); direct 100 × 20 × 8 m survey check (`<= 1.8e-15 m` KN error at 4.000 m draft, 5° grid) | Yes (`heeled_hydrostatics.float_at` & `cross_curves`) | Damaged only (`compartment_flooding.DownfloodingPoint`); intact wiring pending | IMO 2.2, IMO 2.3, 46 CFR 170.170, crane heel; 46 CFR 170.173 & 174.185 pending | Yes (`tank_capacity.free_surface_moment_at_heel`); coupling to `RA`/`MAXVCG` pending | Constant-FSC `max_kg_screening`; coupled free-trim/critical-point `MAXVCG` pending |

*Table 1. Verified OSI-licensed open-source hydrostatics and intact stability candidates compared against the in-repo baseline (verified December 2026).*

**Mixed-licence comparison option (outside OSI Table 1): DAVE.** Following the [RubendeBruin/DAVE](https://github.com/RubendeBruin/DAVE) repository README to the publisher's introduction ([open-ocean.org/DAVE/introduction.html](https://open-ocean.org/DAVE/introduction.html)), DAVE separates its **MPL-2.0** Python framework from its **commercial, closed-source calculation core** (`EquilibriumCore`). Free educational, non-commercial, or evaluation use does not establish an OSI-licensed open-source solver, and no separate OSI-licensed equilibrium solver grant is identified. DAVE provides 6-DOF static equilibrium on closed STL/OBJ buoyancy and tank meshes, opening/deck-edge monitoring, documented IMO 2008 IS Code reporting ([usedave.nl/vessels/stability_imo_reporting.html](https://usedave.nl/vessels/stability_imo_reporting.html)), and documented DNV rigging checks ([usedave.nl/rigging/rigging_analysis_DNV.html](https://usedave.nl/rigging/rigging_analysis_DNV.html)); full DNV-ST-N001 / DNV-ST-0119 intact-stability rule implementations, 46 CFR rule packs, built-in `MAXVCG`, and formal commercial-parity papers are **unconfirmed**. DAVE is therefore classified as a **mixed-licence comparison option**, while **NavalToolbox** remains the independent open-source comparison.

**Excluded unconfirmed-licence scripts.** Ad-hoc standalone Python GZ repositories (for example `Marijnpf/StabilityCurve`, a `trimesh`/NumPy fixed-trim script) are classified outside Table 1 because public OSI licensing is **not established**: inspection of the `Marijnpf/StabilityCurve` repository file list, `README`, and `stability_curve.py` shows no `LICENSE` file and no explicit MIT or other OSI grant.

### 1.3 Key Licensing and Engineering Observations

1. **Permissive Python ecosystem gap.** Among the surveyed Python libraries, no maintained MIT, Apache-2.0, or BSD library outside this repository computes free-trim large-angle GZ curves with tanks, critical points, and statutory criteria. General mesh libraries (`trimesh`, `meshio`) handle geometry I/O only.
2. **Copyleft and mixed-licence boundaries.** **NavalToolbox** (AGPL-3.0-or-later) is the most complete standalone OSI-licensed Rust/Python GZ engine. Because AGPL-3.0 section 13 carries source-disclosure obligations for modified versions accessed by remote network users (exact legal scope for a specific integration is unverified), this pilot treats subprocess-only CLI cross-checking as a conservative project choice. **meshmagick** (GPL-3.0) and **FREE!ship Plus in Lazarus** (GPL-3.0) carry similar import restrictions and should only be invoked as external programs if used. **DAVE** is **mixed-licence**—its Python layer is MPL-2.0, but its `EquilibriumCore` calculation engine is commercial and closed-source (free only for evaluation/non-commercial use)—so it does not close the OSI-licensed solver gap and is treated strictly as an optional non-OSI comparison where its licence terms permit.
3. **Validation deficit.** Except for Capytaine (upright stiffness and BEM only) and `digitalmodel`'s closed-form box/Wigley/KCS unit tests, published quantitative comparisons against commercial stability solvers are absent or limited to a single unreferenced hull metric (NavalToolbox on DTMB 5415). Independent parity testing on a hand-checkable benchmark is therefore mandatory before consultancy use.

---

## 2. Intact Stability Criteria (U.S.-Flag and IMO 2008 IS Code)

Every 46 CFR numeric threshold and applicability rule below was cross-checked against its primary legal text (**eCFR Title 46**) plus named secondary sources (**Cornell LII** and **U.S. GovInfo**) for 46 CFR §§ 170.160–170.165, 170.170, 170.173, 174.020, 174.180, and 174.185. IMO 2008 IS Code Part A 2.2 and 2.3 thresholds and formulas were verified directly against the official primary **IMO Resolution MSC.267(85)** publication (independent secondary verification of MSC.1/Circ.1200 model-test procedures is **not established** here).

### 2.1 U.S.-Flag Criteria (46 CFR)

#### 46 CFR § 170.170 — Weather Criteria

**Subpart E applicability (§§ 170.160–170.165).** Branch on international certificates first under **§ 170.165(a)–(b)**: (1) under **§ 170.165(a)**, each vessel issued an **International Load Line Certificate**, **SOLAS Passenger Ship Safety Certificate**, **SOLAS Cargo Ship Safety Construction Certificate**, or **High-Speed Craft Safety Certificate** **must** comply with the **Introduction** and **Part A** of the 2008 IS Code unless otherwise permitted—this requirement is mandatory, not elective; (2) under **§ 170.165(b)**, only a vessel **outside § 170.165(a)** may elect compliance with the applicable 2008 IS Code criteria as an alternative to §§ 170.170 and 170.173; and (3) under **§ 170.160(d)**, a vessel that complies with § 170.165 (mandatorily under (a) or electively under (b)) need not comply with §§ 170.170 and 170.173—paragraph (d) excuses the two domestic checks after § 170.165 compliance and does **not** give a § 170.165(a) certificate holder the converse option to substitute §§ 170.170/170.173 for the 2008 IS Code. For vessels outside § 170.165(a) that have not elected § 170.165(b), Subpart E domestic criteria apply unless exempted or excluded under **§ 170.160**: a deck cargo barge complying with **§ 174.020** (and specified small/inland tank vessels or open sailing school vessels) is exempt unless the Officer in Charge, Marine Inspection (**OCMI**) questions its stability, and Table 151.05 tank barges, MODUs, and vessels undergoing a Part 178 Subpart C simplified stability proof test are excluded.

*Mandatory § 170.165(a) failure missed by domestic-only screening:* Consider an ordinary flush-deck, mechanically powered `120 m` cargo ship carrying an **International Load Line Certificate** with no permitted exception, in exposed service (`L = 120 m`, `A = 1,000 m²`, `H = 5 m`, `W = 12,000 t`, `T = 14°`). Table 2 gives `P = 0.055 + (120 / 1,309)² = 0.063404 t/m²` (`0.063403945 t/m²`), domestic `GM_req = P * A * H / (W * tan(14°)) = 0.105958 m`, and `GM_req * sin(14°) = 0.025634 m`. Actual fluid `GM = 0.140 m` and free-trim `GZ(14°) = 0.040 m` clear both domestic comparisons (`0.140 >= 0.105958 m`; `0.040 > 0.025634 m`), yet treating § 170.165 as elective misses the mandatory **IMO Res. MSC.267(85) Part A 1.1.1 and 2.2.4** (`GM_0 >= 0.150 m`) **failure by `0.010 m`**.

For each vessel covered by Subpart E outside § 170.165(a) that has not elected § 170.165(b), **§ 170.170(a)** requires an initial metacentric height `GM` in each condition of loading and operation meeting:

$$\mathrm{GM} \ge \frac{P \cdot A \cdot H}{W \cdot \tan(T)}$$

where `A` is projected lateral area above the waterline (`ft²` or `m²`), `H` is vertical distance from the centroid of `A` to the center of underwater lateral area or approximately half-draft (`ft` or `m`), `W` is displacement (`long tons` or `metric tons`), `L` is length between perpendiculars (`ft` or `m`), and `T` is the lesser of `14°` or the heel angle at which one-half of the freeboard to the deck edge is immersed (for sailing vessels, `14°` or deck edge).

Paragraph **(d)** restricts **applicability** of the GM-only weather check in § 170.170; it neither waives paragraph (a) nor makes additional calculations optional. Under **§ 170.170(d)**, the criterion in paragraph (a) alone is generally limited to flush-deck, mechanically powered vessels of ordinary proportions and form for which the free-trim righting arm `GZ(T)` is not less than `GM_req * sin(T)` (where `GM_req` is the minimum metacentric height from paragraph (a)). On other types of vessels, **§ 170.170(d)** states that the Coast Guard Marine Safety Center **requires calculations in addition to those in paragraph (a)**—not as optional checks and not as substitutes—and specifically directs that on a mechanically powered vessel under `328 ft (100 m)` in length, other than a tugboat or towboat, the requirements in **§ 170.173** are applied in addition to paragraph (a):
- *Failing `GM` is not cured by `GZ(T)`:* with `GM_req = 1.00 m`, actual `GM = 0.90 m`, `T = 14°`, and free-trim `GZ(14°) = 0.25 m >= 1.00 * sin(14°) = 0.241922 m`, the loading condition still **fails** § 170.170(a).
- *Passing `GM` alone does not pass when paragraph (d) triggers additional calculations:* for an unusual-form, mechanically powered `80 m` non-tug/non-tow vessel on an exposed route subject to Subpart E (outside **§ 170.165(a)** and not having elected **§ 170.165(b)**), `GM_req = 1.00 m`, actual `GM = 1.10 m`, `T = 14°`, and free-trim `GZ(14°) = 0.20 m`, paragraph (a) `GM` passes (`1.10 >= 1.00 m`), but `GZ(14°) = 0.20 m < 1.00 * sin(14°) = 0.241922 m`. Applying **§ 170.173** as directed by § 170.170(d), if `phi_max = 32°` (selecting § 170.173(b)) and `Area(30°–40°) = 0.020 m·rad` (`3.760 ft·deg < 5.6 ft·deg`; `1.146 m·deg < 1.72 m·deg`), **§ 170.173(b)(6) fails** on either unit basis.

| Service Route | Wind Pressure `P` (Imperial, `long tons/ft²`, `L` in `ft`) | Wind Pressure `P` (Metric, `metric tons/m²`, `L` in `m`) | Sources |
|---|---|---|---|
| Ocean, Great Lakes winter, or exposed waters | `0.005 + (L / 14,200)²` | `0.055 + (L / 1,309)²` | eCFR § 170.170; Cornell LII; GovInfo |
| Great Lakes summer or partially protected waters | `0.0033 + (L / 14,200)²` | `0.036 + (L / 1,309)²` | eCFR § 170.170; Cornell LII; GovInfo |
| Protected waters | `0.0025 + (L / 14,200)²` | `0.028 + (L / 1,309)²` | eCFR § 170.170; Cornell LII; GovInfo |

*Table 2. Wind pressure `P` expressions in 46 CFR § 170.170 (all values confirmed by eCFR, Cornell LII, and U.S. GovInfo).*

#### 46 CFR § 170.173(b), (c), and (e) — Vessels of Unusual Proportion and Form

Under **§ 170.173(a)**, these criteria apply **if required by the Coast Guard Marine Safety Center** (including when directed by § 170.170(d)) to each mechanically powered vessel with **load-line length `L_LL < 328 ft (100 m)`**, excluding tugboats and towboats. Paragraph **(b)** applies when maximum righting arm occurs at `phi_max > 30°` (and either (b) or (c) may be used when `phi_max <= 30°`); paragraph **(c)** applies only when `phi_max <= 30°`. Under **§ 170.173(d)**, the righting arm at each angle of heel **must** be calculated with **free trim** (vessel permitted to trim free until trimming moment is zero). Under **§ 170.173(e)**, for vessels described in § 170.170(d) as having unusual proportion and form, compliance with § 170.173(a)–(d) **or** route-specific alternative criteria is required: **(e)(1) partially protected routes** (positive `GZ` to `>= 35°`, no downflooding to `>= 20°`, and `Area(0° to min(phi_max, phi_f, 40°)) >= 15 ft·deg`) and **(e)(2) protected routes** (positive `GZ` to `>= 25°`, no downflooding to `>= 15°`, and `Area(0° to min(phi_max, phi_f, 40°)) >= 10 ft·deg`). The route options in **§ 170.173(e)** are alternatives to **§ 170.173(a)–(d)** only; they do **not** waive the baseline **§ 170.170(a)** `GM` requirement.

**Unit basis for verdicts.** Exact conversion factors are `1 ft·deg = 0.3048 * pi / 180 = 0.00531976356 m·rad` and `1 m·deg = pi / 180 = 0.01745329252 m·rad` (`1 m·rad = 57.295780 m·deg`). The U.S. customary (`ft·deg`) and CFR metric (`m·deg`) thresholds in § 170.173 convert to distinct SI values and differ from IMO's `0.055 / 0.090 / 0.030 m·rad` limits: in § 170.173(b)(6) and (c)(4), `5.6 ft·deg = 0.029790676 m·rad` whereas `1.72 m·deg = 0.030019663 m·rad`. A computed area of `0.030010 m·rad` passes IMO's `0.030 m·rad` and the `5.6 ft·deg` basis, but equals only `1.719446 m·deg` and **fails** the CFR metric threshold of `1.72 m·deg`. Stability evaluators must therefore test each criterion in its stated regulatory unit basis (`ft·deg` or `m·deg` for 46 CFR; `m·rad` for IMO 2008 IS Code) and treat converted SI values in Table 3 as display only.

| Clause | Parameter | Required Limit (U.S. Customary) | Required Limit (Metric in CFR) | Display-Only SI Conversion (from U.S. / from CFR Metric) | Narrow Window? |
|---|---|---|---|---|---|
| § 170.173(b)(1) | Initial metacentric height `GM` | `>= 0.49 ft` | `>= 0.15 m` | `0.1494 m / 0.1500 m` (display only) | No |
| § 170.173(b)(2) | Righting arm `GZ` at `phi >= 30°` | `>= 0.66 ft` | `>= 0.20 m` | `0.2012 m / 0.2000 m` (display only) | No |
| § 170.173(b)(3) | Angle of maximum `GZ` (`phi_max`) | `>= 25°` | `>= 25°` | `>= 25°` | No |
| § 170.173(b)(4) | Area `0°` to `30°` | `>= 10.3 ft·deg` | `>= 3.15 m·deg` | `0.054794 / 0.054978 m·rad` (display only) | No |
| § 170.173(b)(5) | Area `0°` to `min(40°, phi_f)` | `>= 16.9 ft·deg` | `>= 5.15 m·deg` | `0.089904 / 0.089884 m·rad` (display only) | Moderate when `phi_f < 40°` |
| § 170.173(b)(6) | Area `30°` to `min(40°, phi_f)` | `>= 5.6 ft·deg` | `>= 1.72 m·deg` | `0.029791 / 0.030020 m·rad` (display only) | **Yes (`phi_f - 30°`)** |
| § 170.173(c)(1) | Initial metacentric height `GM` | `>= 0.49 ft` | `>= 0.15 m` | `0.1494 m / 0.1500 m` (display only) | No |
| § 170.173(c)(2) | Angle of maximum `GZ` (`Y = phi_max`) | `>= 15°` | `>= 15°` | `>= 15°` | No |
| § 170.173(c)(3) | Area `0°` to `min(40°, phi_f)` | `>= 16.9 ft·deg` | `>= 5.15 m·deg` | `0.089904 / 0.089884 m·rad` (display only) | Moderate when `phi_f < 40°` |
| § 170.173(c)(4) | Area `30°` to `min(40°, phi_f)` | `>= 5.6 ft·deg` | `>= 1.72 m·deg` | `0.029791 / 0.030020 m·rad` (display only) | **Yes (`phi_f - 30°`)** |
| § 170.173(c)(5) | Area `0°` to `Y` (`Y <= 30°`, in deg) | `>= 10.3 + 0.187*(30 - Y) ft·deg` | `>= 3.15 + 0.057*(30 - Y) m·deg` | `0.054794 + 0.00099480*(30 - Y) / 0.054978 + 0.00099484*(30 - Y) m·rad` (display only) | Increases sharply as `Y -> 15°` |

*Table 3. Numeric limits for 46 CFR § 170.173(b) and (c) (confirmed by eCFR, Cornell LII, and GovInfo; evaluate compliance on the stated U.S. customary or CFR metric basis, keeping IMO `m·rad` limits separate).*

#### 46 CFR §§ 174.180 and 174.185 — Intact Stability of Offshore Supply Vessels (OSVs)

**Subpart G applicability (§ 174.180).** 46 CFR Part 174 Subpart G (§ 174.185) applies to OSVs **except**: (1) **liftboats** inspected under 46 CFR Subchapter L; and (2) **OSVs of at least `6,000 GT ITC`** (or **at least `500 GRT` if GT ITC is not assigned**), as defined in 46 CFR § 125.160. Consequently, an OSV of **exactly `6,000 GT ITC`** is **excluded** from Subpart G; coverage extends only to non-liftboat OSVs strictly `< 6,000 GT ITC` (or `< 500 GRT` when GT ITC is not assigned).

Under **§ 174.185(a)**, each covered OSV must satisfy § 170.170 AND either § 170.173 or paragraphs (b)–(e) below. Under **§ 174.185(f)–(g)**, free trim or fixed trim (kept consistent across all loading conditions) is permitted **only for the calculations in § 174.185(b) and (d)**. A covered OSV electing § 170.173(b) or (c) under § 174.185(a) **must** compute righting arms with **free trim** at each heel angle under **§ 170.173(d)**.

| Clause | Parameter | Required Limit (Stated Unit Basis) | Narrow Window? |
|---|---|---|---|
| § 174.185(b) | Area `0°` to `min(phi_max, phi_f, 40°)` | `>= 0.08 m·rad` (metric) or `>= 15 ft·deg` (`0.079796 m·rad` display only) | **Yes when `phi_f` approaches `20°`** |
| § 174.185(c) | Downflooding angle `phi_f` | `>= 20°` | Direct hard cutoff |
| § 174.185(d) | Range of positive `GZ` | Positive to `>= 40°` | No |
| § 174.185(e) | Minimum freeboard at stern | Lesser of Subchapter E freeboard or Table 174.185 | Geometry/trim check |

*Table 4. Intact stability criteria in 46 CFR § 174.185(b)–(e) for OSVs covered by § 174.180 (confirmed by eCFR, Cornell LII, and GovInfo).*

Table 174.185 minimum stern freeboard by LBP (eCFR and Cornell LII):

| LBP, `m (ft)` | Stern Freeboard, `mm (in)` | Verification Note |
|---|---|---|
| `< 20 (65)` | `300 (12)` | Confirmed (eCFR, Cornell LII) |
| `20 (65)` to `< 30 (100)` | `380 (15)` | Confirmed (eCFR, Cornell LII) |
| `30 (100)` to `< 40 (130)` | `400 (18)` | Confirmed in eCFR & Cornell LII (`18 in = 457.2 mm`; table prints both `400 mm` and `18 in` with no precedence rule—retain both and flag conflicts) |
| `40 (130)` to `< 50 (155)` | `500 (20)` | Confirmed (eCFR, Cornell LII) |
| `50 (155)` to `< 60 (190)` | `560 (22)` | Confirmed (eCFR, Cornell LII) |
| `60 (190)` to `< 70 (230)` | `610 (24)` | Confirmed (eCFR, Cornell LII) |
| `>= 70 (230)` | `660 (26)` | Confirmed (eCFR, Cornell LII) |

*Table 5. Minimal freeboard at the stern from 46 CFR Table 174.185.*

**Dual-unit discrepancy in Table 174.185 (`30–40 m` LBP row).** Table 174.185 prints both `400 mm` and `18 in` (`457.2 mm`) and specifies no precedence rule between the metric and customary entries. For a covered `35 m` LBP OSV with Subchapter E freeboard `600 mm` and stern freeboard `420 mm`, Table 174.185 controls (`420 mm < 600 mm`): evaluating against `400 mm` passes by `20.0 mm`, whereas evaluating against `18 in` (`457.2 mm`; `420 / 25.4 = 16.535 in`) **fails** by `37.2 mm` (`1.465 in`). Precedence between `400 mm` and `18 in` is **not established** in § 174.185; automated evaluators must retain both figures and flag any conflicting `400–457.2 mm` outcome for Coast Guard Marine Safety Center / OCMI resolution rather than emitting a universal pass.

### 2.2 IMO 2008 IS Code (Resolution MSC.267(85))

#### Part A, Section 2.2 — Criteria Regarding Righting Lever Curve Properties

| Clause | Parameter | Required Limit (`m·rad` / SI Basis) | Narrow Window? |
|---|---|---|---|
| Part A 2.2.1 | Area `0°` to `30°` | `>= 0.055 m·rad` | No |
| Part A 2.2.1 | Area `0°` to `min(40°, phi_f)` | `>= 0.090 m·rad` | Moderate when `phi_f < 40°` |
| Part A 2.2.1 | Area `30°` to `min(40°, phi_f)` | `>= 0.030 m·rad` | **Yes (`phi_f - 30°`)** |
| Part A 2.2.2 | Righting lever `GZ` at `phi >= 30°` | `>= 0.20 m` | No |
| Part A 2.2.3 | Angle of maximum `GZ` (`phi_max`) | `>= 25°` (default minimum; Administration-approved equivalent allowed where impracticable) | No |
| Part A 2.2.4 | Initial metacentric height `GM_0` | `>= 0.15 m` | No |

*Table 6. IMO 2008 IS Code Part A 2.2 intact criteria (verified against IMO Res. MSC.267(85); kept distinct from 46 CFR § 170.173 `ft·deg`/`m·deg` limits).*

#### Part A, Section 2.3 — Severe Wind and Rolling Criterion (Weather Criterion)

The vessel is heeled by steady beam wind lever `lw1` to static equilibrium `phi_0`, rolled windward by `phi_1`, and struck by gust lever `lw2 = 1.5 * lw1`:

| Clause | Parameter / Expression | Limit or Formula | Narrow Window? |
|---|---|---|---|
| Part A 2.3.1.2 | Steady wind heel angle `phi_0` | `<= min(16°, 0.80 * phi_deck_edge)` | Direct limit |
| Part A 2.3.1.4 & Figure 2.3.1 | Gust energy balance (`b >= a`) and angle bounds | Area `b` (first `lw2` intercept to `phi_2 = min(50°, phi_f, phi_c)`) `>=` Area `a` (`phi_0 - phi_1` to first `lw2` intercept); angles defined in Figure 2.3.1 | **Yes when `phi_f` approaches `phi_0` or first `lw2` intercept** |
| Part A 2.3.2 | Steady and gust wind heeling levers `lw1`, `lw2` | `lw1 = P * A * Z / (1000 * g * Delta)` [m], with `P = 504 N/m²`, `g = 9.81 m/s²`; gust lever `lw2 = 1.5 * lw1` | — |
| Part A 2.3.3 | Alternative steady wind heeling lever `lw1` | Permits Administration-accepted alternative means (e.g., wind-tunnel tests on a representative model) for determining `lw1` **only**, using a uniform full-scale wind velocity of `26 m/s` (reducible for restricted service subject to Administration approval); `lw2` remains `1.5 * lw1` per Part A 2.3.2 | — |
| Part A 2.3.4 | Windward roll angle `phi_1` [deg] | `109 * k * X1 * X2 * sqrt(r * s)`, where `r = 0.73 + 0.6 * (OG / d)`, `OG = KG - d`, `T = 2 * C * B / sqrt(GM)`, `C = 0.373 + 0.023*(B/d) - 0.043*(L_wl/100)`; `X1`, `X2`, `k`, `s` from Tables 2.3.4-1 to 2.3.4-4 (`k = 0.7` sharp bilge) | — |
| Part A 2.3.5 | Empirical data-range limits for 2.3.4 | Formula derived for ships with `B/d < 3.5`, `-0.3 <= (KG/d - 1) <= 0.5`, and `T < 20 s`; outside these limits, model tests (MSC.1/Circ.1200) or approved alternatives apply | — |

*Table 7. IMO 2008 IS Code Part A 2.3 weather criterion limits and formulas (verified against IMO Res. MSC.267(85)).*

**Gust multiplier invariance under Part A 2.3.2–2.3.3.** Alternative tests accepted under Part A 2.3.3 apply strictly to the steady lever `lw1` (tested at uniform `26 m/s` full scale, subject to approved restricted-service reduction), not independently to `lw2`. For an accepted `lw1 = 0.20 m`, Part A 2.3.2 requires `lw2 = 1.5 * 0.20 = 0.30 m`; substituting a separate `0.25 m` test lever on a smooth single-peaked `GZ` curve reaching `0.28 m` would fabricate two gust intercepts (`0.25 < 0.28`) where the required `0.30 m` gust lever has none (`0.30 > 0.28`).

**Applicability flag for the Section 4.3 box barge.** At `4.000 m` draft, the `100 m × 20 m × 8 m` box barge has `B/d = 20 / 4 = 5.0`, which exceeds the Part A 2.3.5 empirical limit (`B/d < 3.5`). Applying the Section 2.3.4 roll-angle formula to this hull without alternative assessment is therefore outside the code's empirical basis.

### 2.3 Narrow-Angle-Window Sensitivity to Downflooding Angle

Three criteria contain narrow integration windows bounded above by the downflooding angle `phi_f`:

1. **Righting-energy area between `30°` and `min(40°, phi_f)`**: `>= 0.030 m·rad` in IMO 2008 IS Code Part A 2.2.1, and separately `>= 5.6 ft·deg` (U.S. customary) or `>= 1.72 m·deg` (metric) in 46 CFR § 170.173(b)(6)/(c)(4). Because the lower bound is fixed at `30°`, the integration width is `phi_f - 30°`. As `phi_f` approaches `30°`, the mean `GZ` needed across the shrinking window diverges inversely with `(phi_f - 30°)`, driving allowable `KG` sharply downward and collapsing to no feasible `KG` for `phi_f <= 30°`.
2. **OSV area to downflooding**: `Area(0° to min(phi_max, phi_f, 40°)) >= 0.08 m·rad` (metric) or `>= 15 ft·deg` (`0.079796 m·rad` display only) in 46 CFR § 174.185(b). On wide, shallow-freeboard OSVs and deck barges where `phi_f` lies between `20°` and `min(phi_max, 40°)`, losing `1°–2°` near peak `GZ` removes the highest-lever strip of the integral.
3. **Weather criterion area `b`** (`first lw2 intercept` to `phi_2 = min(50°, phi_f, phi_c)`) in IMO Part A 2.3.1.4 and Figure 2.3.1. Reducing `phi_f` shrinks the restoring energy `b` without changing the windward capsizing energy `a`.

Table 8 quantifies this effect on the Section 4.3 box barge (100 m × 20 m × 8 m, `T = 4.000 m`, `Delta = 8,200.0 t`) evaluated with exact analytical `KN` integration and continuous peak refinement against IMO Part A 2.2 (`MAXVCG` denotes effective fluid `KG`, i.e. `KG_solid + FSC <= MAXVCG`):

| Downflooding Angle `phi_f` (`deg`) | Window Width `min(40°, phi_f) - 30°` (`deg`) | `KG` Limit from `A(30–phi_f) >= 0.030` (`m`) | Governing IMO 2.2 `MAXVCG` (`m`) | Governing Criterion | `MAXVCG` Drop per `-1°` in `phi_f` (`m/deg`) |
|---|---|---|---|---|---|
| `40.00` | `10.00` | `9.274881` | `8.892708` | `phi_max >= 25°` | — |
| `37.00` | `7.00` | `9.367202` | `8.892708` | `phi_max >= 25°` | `0.000` |
| `34.99` | `4.99` | `9.329804` | `8.892708` | `phi_max >= 25°` | `0.000` |
| `33.00` | `3.00` | `9.029422` | `8.892708` | `phi_max >= 25°` | `0.000` |
| `32.00` | `2.00` | `8.533817` | `8.533817` | `Area 30–phi_f` | **`0.359`** |
| `31.00` | `1.00` | `6.890908` | `6.890908` | `Area 30–phi_f` | **`1.643`** |
| `<= 30.00` | `0.00` | No solution | No solution | `Area 30–phi_f` | Diverges |

*Table 8. Sensitivity of IMO 2008 IS Code Part A 2.2 effective `MAXVCG` to downflooding angle `phi_f` on the 100 m × 20 m × 8 m box barge at 4.000 m draft. Verdicts retain full double precision; only the `Governing IMO 2.2 MAXVCG` column is truncated downward at 6 decimal places so every listed governing value satisfies all six Part A 2.2 rules (the continuous `phi_max >= 25°` cap equals `(KN(25.001°) - KN(24.999°)) / (sin 25.001° - sin 24.999°) = 8.892708 m`). The `KG Limit from A(30–phi_f) >= 0.030` column uses standard 6-decimal rounding, and its `34.99` row evaluates the exact vent immersion angle `arctan(4.9 / 7.0) = 34.99202°` (`9.329804 m`; evaluating at exactly `34.99°` gives `9.329685 m`).*

**Engineering implication.** Any stability tool intended for `MAXVCG` work must compute `phi_f` directly from the true free-trim waterplane (not fixed trim) and refine both `phi_f` and the continuous `GZ` peak `phi_max` between heel samples rather than relying on coarse `5°` or `10°` heel tables. However, locating `phi_f` to `<= 0.05°` does **not** by itself eliminate `MAXVCG` error in ultra-narrow windows: at `T = 4.000 m`, evaluating `(integral of KN from 30° to phi_f in rad - 0.030) / (cos 30° - cos phi_f)` gives `6.890908 m` at `phi_f = 31.00°` versus `7.050851 m` at `phi_f = 31.05°`—a **`+0.160 m`** shift (local slope `~3.20 m/deg`) that exceeds a `0.050 m` tolerance by more than three times. Solvers must therefore root-find `phi_f` to tighter tolerance (e.g., `<= 0.01°` or solver tolerance) and check convergence of the `MAXVCG` limit itself directly.

---

## 3. Pilot Recommendation

**Recommended architecture:** Pilot an in-house extension of `digitalmodel.naval_architecture` (MIT) as the primary stability engine, paired with **NavalToolbox** (external subprocess only, AGPL-3.0) as the independent open-source mesh/GZ cross-check (with mixed-licence **DAVE** noted only as an optional non-OSI comparison where evaluation terms permit) and one licensed commercial run for parity qualification.

**Rationale.** Unlike starting from a bare mesh library, `digitalmodel.naval_architecture` already contains validated closed-mesh plane clipping with free-trim equilibrium (`heeled_hydrostatics.py`, verified in `tests/naval_architecture/test_heeled_hydrostatics.py` on a `20 m × 10 m × 6 m` box barge across `0°–90°` on a `5°` grid within `1e-8 m`, plus Wigley and KCS hulls, and cross-checked directly on the `100 m × 20 m × 8 m` box mesh at `4.000 m` draft within `1.8e-15 m` on a `5°` grid), tank geometry capacity and large-angle free-surface shifts (`tank_capacity.py`), opening-immersion root finding (`compartment_flooding.py`), IMO Part A 2.2 and 46 CFR 170.170 checks (`vessel_stability_screening.py`), and IMO Part A 2.3 (`imo_weather_criterion.py`). Closing the remaining four intact-stability seams in-repo avoids AGPL-3.0 network-service restrictions, avoids FreeCAD/Pascal desktop coupling, and gives direct control over traceable regulatory citations and machine-parseable ASCII output.

| Pilot Dimension | Specification |
|---|---|
| **Footprint** | Pure Python + NumPy/SciPy inside `src/digitalmodel/naval_architecture/` (zero new core dependencies); ~600–900 LOC across 4 additions: (1) intact `DownfloodingPoint` tracking in `heeled_hydrostatics.float_at`, (2) 46 CFR 170.173(b)–(c) and 174.185 criteria modules, (3) coupled large-angle tank free-surface shift in `RA`/`MAXVCG` sweeps, and (4) `.srf` parser + `.spf` formatter CLI. External `navaltoolbox` cross-check stays isolated in `scripts/oss_pilots/` and is never added to `pyproject.toml`. |
| **Expected Advantage** | Complete MIT-licensed intact stability stack usable in reports, articles, and public MCP tools; deterministic version-controlled `.srf` decks and diffable `.spf` reports; free-trim downflooding root-finding, continuous `phi_max` peak refinement, and direct `MAXVCG` convergence checks to bound narrow-window `KG` sensitivity; eliminates commercial licence dependency for screening and sensitivity studies. |
| **Main Risks & Mitigations** | 1. *Non-watertight client meshes fail closed `TriMesh` checks* → enforce upfront mesh-closure preflight (`mesh_validation.py`) and document Rhino/gmsh export tolerances. 2. *Trim/heel convergence near deck-edge immersion or steep bow flare* → bracket trim roots and refine heel grid near `phi_f` and `phi_max`. 3. *AGPL-3.0 leakage if NavalToolbox is imported* → enforce subprocess-only cross-check isolation in CI. 4. *Regulatory misinterpretation* → pin every threshold to cited eCFR/IMO clauses and dual-source tests; keep PE-stamped commercial software as final submittal authority until parity passes. |
| **Effort** | **2 to 3 engineer-weeks:** Week 1 — intact critical points, 46 CFR 170.173/174.185 rules, coupled large-angle tank FSM; Week 2 — `.srf` parser, `.spf` writer, `MAXVCG` draft sweep; Week 3 — external NavalToolbox open-source cross-check (plus optional mixed-licence DAVE comparison if evaluation terms permit), commercial box-barge parity run (Section 4.4), and Wigley/KCS curved-hull check. |
| **Decision Date** | **2027-02-15** (55 days, ~8 weeks from 2026-12-22). Go/no-go gate: all Section 4.4 box-barge parity tolerances met (evaluated in the primary tolerance units at full precision), curved-hull free-trim `KN` verified against an independent solver within `<= 0.010 m`, and zero failing CI contracts. |

*Table 9. Pilot scope, risks, effort, and decision gate for the intact stability stack.*

---

## 4. Tool-Neutral Plain-Text Format Proposal

The format separates a declarative/imperative **Stability Run File** (`.srf`) from a block-structured, fixed-column **Stability Print File** (`.spf`). The workflow mirrors the clarity and batch auditability of GHS run/print workflows without adopting proprietary syntax or copying licensed text.

### 4.1 Input Run File Grammar (`.srf`)

Rules:
- Plain UTF-8 ASCII text, line-oriented, `#` starts a comment, blank lines ignored.
- Canonical ship frame declared in `UNITS` and `HULL`: `x` positive forward from AP (`0` at AP), `y` positive to port (`-` starboard), `z` positive upward from baseline (`0` at keel `K`). Heel is positive starboard down; trim is reported positive by the stern (bow up).
- Section directives: `HEADER`, `UNITS`, `HULL`, `TANK`, `CRITPT`, `WEIGHT`, `CRITERIA`, and `RUN <HYDRO|KN|RA|MAXVCG>`. Every physical quantity carries explicit units in its block or header.

### 4.2 Native ASCII Output Grammar (`.spf`)

Rules:
- One delimited block per run: `=== BEGIN BLOCK <TYPE> <ID> ===` through `=== END BLOCK <TYPE> <ID> ===`.
- Key-value metadata header (`KEY: VALUE [UNIT]`) precedes each table so a parser reads provenance (engine version, hull SHA-256 digest, density, axis convention, trim mode) without guessing.
- Fixed-width columns with a column-name row, an explicit unit row, and a dashed separator (`---`). No merged cells, no footnoted superscripts inside numeric cells, and explicit status tokens (`PASS`, `FAIL`, `NOT_EVALUATED`, `NO_SOLUTION`).

### 4.3 Worked Example: Public Box Barge (100 m × 20 m × 8 m, 4.000 m Draft)

#### Hand-Checkable Upright Hydrostatics (`rho = 1.025 t/m³`)

| Quantity | Formula | Exact Hand Value | `heeled_hydrostatics.py` Value |
|---|---|---|---|
| Displaced volume `V` | `L * B * T = 100 * 20 * 4` | `8,000.00 m³` | `8,000.00 m³` |
| Displacement `Delta` | `rho * V = 1.025 * 8,000` | `8,200.00 t` | `8,200.00 t` |
| Waterplane area `A_WP` | `L * B = 100 * 20` | `2,000.00 m²` | `2,000.00 m²` |
| Tonnes per cm `TPC` | `rho * A_WP / 100` | `20.500 t/cm` | `20.500 t/cm` |
| Center of buoyancy `KB` | `T / 2` | `2.000 m` | `2.000 m` |
| Transverse inertia `I_T` / `BM_T` | `(L * B³ / 12) / V = B² / (12 * T)` | `8.333 m` | `8.333 m` |
| Transverse metacenter `KM_T` | `KB + BM_T = 2.000 + 8.333` | `10.333 m` | `10.333 m` |
| Longitudinal `BM_L` / `KM_L` | `L² / (12 * T)` / `KB + BM_L` | `208.333 m` / `210.333 m` | `208.333 m` / `210.333 m` |
| `LCB`, `LCF` (fwd of AP) | `L / 2` | `50.000 m`, `50.000 m` | `50.000 m`, `50.000 m` |
| `MCT 1 cm` (using `BM_L`) | `Delta * BM_L / (100 * L)` | `170.833 t·m/cm` | `170.833 t·m/cm` |
| Deck-edge immersion `phi_de` | `arctan((D - T) / (B / 2)) = arctan(0.4)` | `21.80°` | `21.80°` |

*Table 10. Closed-form upright hydrostatics for the 100 m × 20 m × 8 m box barge at 4.000 m draft (`rho = 1.025 t/m³`), cross-checked against `digitalmodel.naval_architecture.heeled_hydrostatics`.*

For the loading condition below (`LC_DESIGN_T4`), lightship (`4,200.0 t` at `VCG = 4.200 m`, moment `17,640.00 t·m`), deck cargo (`3,344.0 t` at `VCG = 8.020 m`, moment `26,818.88 t·m`), and two symmetric slack rectangular ballast tanks (`l = 16.0 m`, `b = 10.0 m`, `h = 8.0 m`, each filled to `2.000 m` holding `16 × 10 × 2 × 1.025 = 328.0 t` at `VCG = 1.000 m`, combined `656.0 t` and `656.00 t·m`) sum to `Delta = 8,200.0 t`, total vertical moment `45,114.88 t·m`, `LCG = 50.000 m`, `TCG = 0.000 m`, and `KG_solid = 45,114.88 / 8,200.0 = 5.501815 m` (`5.502 m`). Each slack tank has transverse `i_t = 16 × 10³ / 12 = 1,333.333 m⁴`, giving total `FSM = 2 × 1.025 × 1,333.333 = 2,733.33 t·m`, `FSC = 2,733.333 / 8,200.0 = 0.333333 m` (`0.333 m`), `KG_fluid = 5.835148 m` (`5.835 m`), and `GM_T,fluid = 10.333333 - 5.835148 = 4.498185 m` (`4.498 m`). A starboard deck vent `VENT_STBD` at `(x = 50.0, y = -7.0, z = 8.9 m)` immerses at exact angle `phi_f = arctan((8.9 - 4.0) / 7.0) = 34.99202°` (`34.99°`).

**Mesh cross-check scope.** The repository's committed unit test (`tests/naval_architecture/test_heeled_hydrostatics.py`) verifies `heeled_hydrostatics.cross_curves` on a `20 m × 10 m × 6 m` box barge (`T = 1.5, 3.0, 4.5 m`, `5°` grid across `0°–90°`) against an independent 2-D clipped-section reference to `1e-8 m`. Running `heeled_hydrostatics.cross_curves` directly on the `100 m × 20 m × 8 m` survey mesh (`box_mesh(100.0, 20.0, 8.0)`, `rho = 1.025 t/m³`) matches the exact 2-D clipped-section `KN` within `1.8e-15 m` at `T = 4.000 m` across `0°–90°` on a `5°` grid (`2.7e-15 m` on a `1°` grid; `9.6e-12 m` worst-case across `T = 2–6 m` on the `5°` grid). Because the `.srf` parser and `.spf` formatter CLI are planned Section 3 pilot deliverables, the `.spf` blocks below were generated by independent analytical/quadrature calculation from the `.srf` deck and cross-checked against `heeled_hydrostatics.py` for `H1` and `KN`.

#### Minimal Input Run File (`box_barge_100x20x8.srf`)

```text
# Stability Run File (.srf) — Public Box Barge Benchmark
HEADER
  CASE_ID     BOX_BARGE_100X20X8_T4
  TITLE       Public 100m x 20m x 8m box barge intact stability check
  AUTHOR_REF  PUBLIC_BENCHMARK
END

UNITS
  LENGTH      m
  MASS        t
  DENSITY     t/m3
  ANGLE       deg
  AREA_GZ     m-rad
  AXES        x_fwd_ap  y_port  z_up_bl
  HEEL_SIGN   stbd_pos
  TRIM_SIGN   stern_pos
END

HULL
  ID          MAIN_HULL
  SOURCE      parametric:box  L=100.0  B=20.0  D=8.0
  WATER_RHO   1.025
  LPP         100.0
  X_AP        0.0
END

TANK  WB_PORT
  GEOMETRY    box  x=42.0..58.0  y=0.0..10.0  z=0.0..8.0
  FLUID_RHO   1.025
  PERM        1.000
  SOUNDING    2.000
  FSM_MODE    max_inertia
END

TANK  WB_STBD
  GEOMETRY    box  x=42.0..58.0  y=-10.0..0.0  z=0.0..8.0
  FLUID_RHO   1.025
  PERM        1.000
  SOUNDING    2.000
  FSM_MODE    max_inertia
END

CRITPT  VENT_STBD
  KIND        downflooding
  XYZ         50.000  -7.000  8.900
END

WEIGHT  LC_DESIGN_T4
  ITEM  LIGHTSHIP   mass=4200.0  lcg=50.000  tcg=0.000  vcg=4.200
  ITEM  DECK_CARGO  mass=3344.0  lcg=50.000  tcg=0.000  vcg=8.020
  INCLUDE_TANKS     WB_PORT  WB_STBD
END

CRITERIA  IMO_IS_2008_A22
  STANDARD    IMO_IS_2008  MSC.267(85)
  RULE  GM0         >= 0.150  m      CLAUSE="Part A 2.2.4"
  RULE  AREA_0_30   >= 0.055  m-rad  CLAUSE="Part A 2.2.1"
  RULE  AREA_0_40F  >= 0.090  m-rad  CLAUSE="Part A 2.2.1"
  RULE  AREA_30_40F >= 0.030  m-rad  CLAUSE="Part A 2.2.1"
  RULE  GZ_GE_30    >= 0.200  m      CLAUSE="Part A 2.2.2"
  RULE  PHI_MAX     >= 25.00  deg    CLAUSE="Part A 2.2.3"
END

RUN HYDRO  H1
  DRAFTS      2.000  3.000  4.000  5.000  6.000
  TRIM        0.000
END

RUN RA  R1
  LOADING     LC_DESIGN_T4
  TRIM_MODE   free
  HEELS       0  5  10  15  20  25  30  35  40  50  60  70
  CHECK       IMO_IS_2008_A22
END

RUN MAXVCG  M1
  DRAFTS      2.000  3.000  4.000  5.000  6.000
  TRIM_MODE   free
  LCG_MODE    level_keel
  VCG_BASIS   effective_fluid
  CHECK       IMO_IS_2008_A22
END
```

#### Native ASCII Output File (`box_barge_100x20x8.spf`)

```text
=== BEGIN BLOCK HYDRO H1 ===
CASE_ID: BOX_BARGE_100X20X8_T4
ENGINE: digitalmodel.naval_architecture (reference analytic/mesh)
WATER_RHO: 1.025 t/m3
TRIM: 0.000 deg
AXES: x_fwd_ap y_port z_up_bl

  Draft     Disp    Volume     Aw    KB     BM_T    KM_T     BM_L    LCB    LCF     TPC      MCT
      m        t        m3     m2     m        m       m        m      m      m    t/cm   t*m/cm
------------------------------------------------------------------------------------------------
  2.000   4100.0    4000.0 2000.0 1.000   16.667  17.667  416.667 50.000 50.000  20.500  170.833
  3.000   6150.0    6000.0 2000.0 1.500   11.111  12.611  277.778 50.000 50.000  20.500  170.833
  4.000   8200.0    8000.0 2000.0 2.000    8.333  10.333  208.333 50.000 50.000  20.500  170.833
  5.000  10250.0   10000.0 2000.0 2.500    6.667   9.167  166.667 50.000 50.000  20.500  170.833
  6.000  12300.0   12000.0 2000.0 3.000    5.556   8.556  138.889 50.000 50.000  20.500  170.833
=== END BLOCK HYDRO H1 ===

=== BEGIN BLOCK RA R1 ===
CASE_ID: BOX_BARGE_100X20X8_T4
LOADING: LC_DESIGN_T4
DISPLACEMENT: 8200.0 t
DRAFT_MS: 4.000 m
TRIM_MODE: free
LCG: 50.000 m
TCG: 0.000 m
KG_SOLID: 5.502 m
FSM_TOTAL: 2733.33 t*m
FSC: 0.333 m
KG_FLUID: 5.835 m
GM_FLUID: 4.498 m
DECK_EDGE_IMMERSION: 21.80 deg
DOWNFLOODING_POINT: VENT_STBD
DOWNFLOODING_ANGLE: 34.99 deg
GZ_MAX: 2.259 m
PHI_MAX: 29.49 deg
AVS: 67.46 deg

   Heel  Draft_MS    Trim      KN      GZ      Area   CritClr
    deg         m     deg       m       m     m-rad         m
-------------------------------------------------------------
    0.0     4.000   0.000   0.000   0.000    0.0000     4.900
    5.0     4.000   0.000   0.903   0.395    0.0172     4.271
   10.0     4.000   0.000   1.817   0.804    0.0693     3.610
   15.0     4.000   0.000   2.752   1.242    0.1583     2.921
   20.0     4.000   0.000   3.723   1.727    0.2874     2.210
   25.0     4.000   0.000   4.627   2.161    0.4594     1.483
   30.0     4.000   0.000   5.175   2.258    0.6541     0.744
   35.0     4.000   0.000   5.508   2.161    0.8480    -0.001
   40.0     4.000   0.000   5.703   1.952    1.0280    -0.746
   50.0     4.000   0.000   5.815   1.345    1.3185    -2.213
   60.0     4.000   0.000   5.653   0.600    1.4895    -3.612
   70.0     4.000   0.000   5.274  -0.209    1.5242    -4.902

CRITERIA_SET: IMO_IS_2008_A22
  Rule           Clause        Computed     Limit    Unit    Margin  Status
  -------------------------------------------------------------------------
  GM0            Part A 2.2.4     4.498     0.150    m       +4.348  PASS
  AREA_0_30      Part A 2.2.1    0.6541    0.0550    m-rad  +0.5991  PASS
  AREA_0_40F     Part A 2.2.1    0.8477    0.0900    m-rad  +0.7577  PASS
  AREA_30_40F    Part A 2.2.1    0.1935    0.0300    m-rad  +0.1635  PASS
  GZ_GE_30       Part A 2.2.2     2.258     0.200    m       +2.058  PASS
  PHI_MAX        Part A 2.2.3     29.49     25.00    deg      +4.49  PASS
OVERALL_STATUS: PASS
=== END BLOCK RA R1 ===

=== BEGIN BLOCK MAXVCG M1 ===
CASE_ID: BOX_BARGE_100X20X8_T4
CRITERIA_SET: IMO_IS_2008_A22
TRIM_MODE: free
LCG_MODE: level_keel
VCG_BASIS: effective_fluid_kg
VERDICT_PRECISION: full_float64 (displayed MAXVCG truncated downward)
DOWNFLOODING_POINT: VENT_STBD

  Draft     Disp    KM_T   Phi_f    MAXVCG  Governing       Status
      m        t       m     deg         m  -               -
-----------------------------------------------------------------------
  2.000   4100.0  17.667   67.80  6.347520  PHI_MAX         PASS
  3.000   6150.0  12.611   47.44  8.822095  PHI_MAX         PASS
  4.000   8200.0  10.333   34.99  8.892708  PHI_MAX         PASS
  5.000  10250.0   9.167   27.28       N/A  AREA_30_40F     NO_SOLUTION
  6.000  12300.0   8.556   20.57       N/A  AREA_30_40F     NO_SOLUTION
=== END BLOCK MAXVCG M1 ===
```

Note that `MCT 1 cm` in `HYDRO` uses `BM_L` (`Delta * BM_L / (100 * L)`) because `KG` is unknown in a bare hydrostatic table, consistent with `heeled_hydrostatics.py`; for `LC_DESIGN_T4` (`KG_solid = 5.502 m`), `GM_L,solid = 204.832 m` gives `167.962 t·m/cm` (`1.68 %` lower; including longitudinal tank `FSC_L = 0.853 m` gives `167.262 t·m/cm`, `2.09 %` lower; at a nominal `KG = 6.000 m`, `GM_L = 204.333 m` gives `167.553 t·m/cm`, `1.92 %` lower). In `R1`, full-precision computed values are `KG_solid = 5.501815 m`, `KG_fluid = 5.835148 m`, `GM_fluid = 4.498185 m`, `GZ(30°) = 2.257852 m`, `GZ_max = 2.258846 m` at `29.49355°`, `AVS = 67.45544°`, `Area(0–30°) = 0.654137 m·rad`, `Area(0–phi_f) = 0.847664 m·rad`, and `Area(30°–phi_f) = 0.193527 m·rad`. In `M1`, effective `MAXVCG` values are governed at `2.000 m`, `3.000 m`, and `4.000 m` by Part A 2.2.3 (`phi_max >= 25.00°`) and are truncated downward to 6 decimal places so every printed value satisfies `phi_max >= 25.00°` at full precision (rounding up at 3 decimals, e.g., `8.893 m` at `4.000 m` draft, drops `phi_max` to `24.9997°`). At `T = 5.000 m` and `6.000 m`, `VENT_STBD` submerges below `30°`, leaving an empty `[30°, phi_f]` interval and producing `NO_SOLUTION` rather than a silent fallback.

### 4.4 Commercial Parity Test Plan

Before releasing the pilot engine for consultancy screening, run the identical synthetic public box-barge benchmark in one licensed commercial program (GHS, Auto Hydro, Maxsurf Stability, NAPA, or Orca3D) and in the pilot engine across three sub-cases. **Synthetic rule-test scope:** this `100 m × 20 m × 8 m` box barge is used as a synthetic solver and rule-engine benchmark; statutory applicability of 46 CFR § 170.173 (which requires Marine Safety Center invocation and mechanically powered `L_LL < 100 m`), 46 CFR § 174.185 (OSVs), and IMO Part A 2.3.4 (`B/d = 5.0 > 3.5` at `4.000 m` draft, outside Part A 2.3.5) is **not established** for this hull.

1. **Case P1 (Level-keel baseline):** `100 m × 20 m × 8 m`, `T = 4.000 m`, `Delta = 8,200.0 t`, `LCG = 50.000 m`, `LC_DESIGN_T4` weights (`KG_solid = 5.501815 m`, `FSM = 2,733.33 t·m` in constant-FSM mode, `KG_fluid = 5.835148 m`), `VENT_STBD` at `(50.0, -7.0, 8.9 m)`. Exercises upright hydrostatics, `KN`/`GZ` across deck-edge immersion (`21.80°`), critical-point downflooding (`34.99°`), synthetic rule-engine evaluations of IMO Part A 2.2, 46 CFR § 170.173(b) (evaluated on both `ft·deg` and `m·deg` bases), and 46 CFR § 174.185(b)–(d), plus `MAXVCG` at `T = 2, 3, 4, 5, 6 m`.
2. **Case P2 (Free-trim eccentric loading):** Same barge at `Delta = 8,200.0 t` with `LCG = 48.000 m` (2.0 m aft of midship, inducing initial trim by the stern and coupled trim-with-heel shift) and `VENT_AFT` at `(5.0, -7.0, 8.9 m)`. Exercises free-trim equilibrium, aft-opening downflooding sensitivity, and trim reporting.
3. **Case P3 (Large-angle tank free-surface shift):** Same barge as Case P1 with the two ballast tanks (`WB_PORT`, `WB_STBD`) switched from constant `FSM` to real-time liquid-centroid shift at every heel angle (`0°–60°`). Exercises large-angle tank free-surface agreement against commercial tank modeling.

| Quantity | Comparison Scope | Parity Tolerance (Pilot vs Commercial) | Notes |
|---|---|---|---|
| Displaced volume `V`, displacement `Delta` | P1, P2 (`T = 2–6 m`) | `<= max(0.05 %, 0.5 m³ or 0.5 t)` | Pilot benchmark tolerance (local canary uses `0.1 %` with `0.1 m³` / `0.1 t` floors) |
| Waterplane area `A_WP`, `TPC` | P1, P2 | `<= 0.1 %` | — |
| `KB`, `BM_T`, `KM_T`, `LCB`, `LCF` | P1, P2 | `<= 0.005 m` | Exact closed form available for P1 |
| `BM_L`, `KM_L`, `MCT 1 cm` | P1, P2 | `<= max(0.2 %, 0.05 m or 0.2 t·m/cm)` | Confirm whether commercial `MCT` uses `BM_L` or `GM_L` |
| Cross curves `KN` (`0°–90°`) and `GZ` (`0°–70°`) | P1, P2, P3 | `<= 0.005 m` (P1/P2); `<= 0.010 m` (P3 tank shift) | Includes post-deck-edge immersion (`phi > 21.80°`) |
| Free trim angle at heel | P2 (`0°–60°`) | `<= 0.05°` | Verifies longitudinal moment balance |
| Righting-energy areas (`0–30°`, `0–phi_f`, `30–phi_f`) | P1, P2, P3 | `<= 0.001 m·rad` (compare in `m·rad` at full precision; display-only equivalents: approx. `0.057296 m·deg` / `0.187978 ft·deg`) | Verify trapezoidal vs Simpson rule difference; display-only conversions are not separate pass/fail limits |
| Downflooding angle `phi_f` | P1, P2 | `<= 0.05°` (`<= 0.01°` in narrow window `30° < phi_f < 33°`) | Tighter bound required where `|d(MAXVCG)/d(phi_f)|` is steep |
| `MAXVCG` (normal window, `phi_f >= 33°`) | P1, P2 | `<= 0.010 m` | Verify continuous `phi_max` peak refinement at full precision |
| `MAXVCG` (narrow window, `30° < phi_f < 33°`) | P1, P2 | `<= 0.050 m` at matched `phi_f` + direct `MAXVCG` convergence check | At `31°`, a `+0.05°` shift in `phi_f` raises `MAXVCG` by `0.160 m`; audit `phi_f` delta and `MAXVCG` convergence separately |

*Table 11. Commercial parity tolerances for the public 100 m × 20 m × 8 m box barge benchmark. Evaluate every area parity check in `m·rad` at full precision (`0.001 m·rad ≈ 0.057295780 m·deg ≈ 0.187978279 ft·deg`, display only); for example, an absolute area difference of `0.001005 m·rad` (`0.057582 m·deg` / `0.188918 ft·deg`) fails the `<= 0.001 m·rad` limit.*

**Evidence handling.** Commercial program native printouts remain in private execution storage per repository policy (`docs/domains/ghs/neutral-hydrostatics-canary.md`). Only normalized numeric comparison tables, solver version strings, and pass/fail verdicts for the public box barge are committed to this repository.

---

## 5. Continual Improvement

- **Quarterly tool watch:** Re-check release dates, licences, and published benchmarks for NavalToolbox, Capytaine, FreeCAD Ship, emerging Python hydrostatics libraries, and licensing terms of mixed-licence tools such as DAVE before extending or replacing any pilot component.
- **Benchmark progression:** Once the box barge passes Table 11 parity, add a curved-hull benchmark (Wigley parabolic hull or KCS workshop hull, already present in `src/digitalmodel/naval_architecture/`) and a barge with asymmetric deck superstructure to stress curved-waterplane clipping and free-trim convergence.
- **Regulatory register maintenance:** Track eCFR updates to 46 CFR Parts 170 and 174 and IMO MSC amendments to the 2008 IS Code; keep every threshold bound to its clause and edition in automated regression tests.
- **Schema evolution:** Version the `.srf` and `.spf` headers (`FORMAT_VERSION: 1.0`) when adding damaged-stability (`DAMAGE`) or wind-heeling (`WIND`) blocks, and keep round-trip parser tests in `tests/naval_architecture/`.

---

## Sources

- **FREE!ship (v2.6):** https://sourceforge.net/projects/freeship/
- **FREE!ship Plus in Lazarus:** https://github.com/markmal/freeship-plus-in-lazarus
- **Capytaine:** https://github.com/capytaine/capytaine ; https://capytaine.org/stable/validation.html ; https://capytaine.org/stable/user_manual/hydrostatics.html
- **meshmagick:** https://github.com/LHEEA/meshmagick ; https://lheea.github.io/meshmagick/
- **NavalToolbox:** https://github.com/NavalToolbox/navaltoolbox-lib ; https://pypi.org/project/navaltoolbox/ ; https://navaltoolbox.github.io/navaltoolbox-lib/
- **DAVE (mixed-licence comparison option):** https://github.com/RubendeBruin/DAVE ; https://open-ocean.org/DAVE/introduction.html ; https://usedave.nl/vessels/stability_imo_reporting.html ; https://usedave.nl/rigging/rigging_analysis_DNV.html
- **FreeCAD Ship Workbench:** https://github.com/FreeCAD/freecad.ship
- **Vessel.js:** https://github.com/shiplab/vesseljs
- **46 CFR §§ 170.160–170.165 (Subpart E applicability & mandatory/elective 2008 IS Code compliance) and § 174.020 (Deck cargo barge alternate criteria):** https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-170/subpart-E ; https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-170/subpart-E/section-170.165 ; https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-174/subpart-B/section-174.020 ; https://www.law.cornell.edu/cfr/text/46/170.160
- **46 CFR § 170.170 (Weather criteria):** https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-170/subpart-E/section-170.170 ; https://www.law.cornell.edu/cfr/text/46/170.170 ; https://www.govinfo.gov/
- **46 CFR § 170.173 (Criterion for vessels of unusual proportion and form):** https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-170/subpart-E/section-170.173 ; https://www.law.cornell.edu/cfr/text/46/170.173 ; https://www.govinfo.gov/
- **46 CFR §§ 174.180 and 174.185 (OSV applicability and intact stability):** https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-174/subpart-G/section-174.180 ; https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-174/subpart-G/section-174.185 ; https://www.law.cornell.edu/cfr/text/46/174.185 ; https://www.govinfo.gov/
- **IMO 2008 IS Code (Resolution MSC.267(85), Part A 1.1.1, 2.2, and 2.3, Figure 2.3.1):** https://wwwcdn.imo.org/localresources/en/KnowledgeCentre/IndexofIMOResolutions/MSCResolutions/MSC.267%2885%29.pdf
- **Unconfirmed-licence script checked and excluded from OSI table:** https://github.com/Marijnpf/StabilityCurve
- **In-repo references:** `docs/research/open-naval-architecture-tools-2026-12.md`, `docs/domains/ghs/neutral-hydrostatics-canary.md`, `src/digitalmodel/naval_architecture/heeled_hydrostatics.py`, `tests/naval_architecture/test_heeled_hydrostatics.py`, `src/digitalmodel/naval_architecture/vessel_stability_screening.py`, `src/digitalmodel/naval_architecture/imo_weather_criterion.py`, `src/digitalmodel/naval_architecture/tank_capacity.py`, `src/digitalmodel/naval_architecture/compartment_flooding.py`
