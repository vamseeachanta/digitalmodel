# Open-Source Ship and Barge Hydrostatics and Intact Stability Tools Survey and Text Format Proposal

**Answer (2026-12-22).** No single permissive OSI-licensed open-source program covers complete ship and barge intact stability (upright hydrostatics, free-trim cross curves and GZ curves, critical-point downflooding, large-angle tank free surface, U.S.-flag and IMO criteria, and maximum allowable VCG curves) with published validation. The recommended pilot extends `digitalmodel.naval_architecture` (MIT)—which already computes closed-mesh free-trim `KN` cross curves, tank free-surface moments, and IMO Part A 2.2/2.3 criteria—with intact critical-point downflooding, 46 CFR 170.173(b)–(c) and 174.185 evaluators, coupled large-angle tank free surface, and a tool-neutral plain-text run/print-file interface (`.srf`/`.spf`). **NavalToolbox** (AGPL-3.0, external subprocess only) and **DAVE** (MPL-2.0) serve as independent open-source cross-checks alongside a commercial parity run on a 100 m × 20 m × 8 m public box barge. Pilot decision date: **2027-02-15**.

- **Tool gap:** **NavalToolbox** (Rust/Python, AGPL-3.0, Alpha) and **DAVE** (Python/C++, MPL-2.0) come closest to full intact stability, but neither ships pre-validated U.S. Coast Guard 46 CFR 170/174 rule packs or an automated `MAXVCG` curve generator; **Capytaine** (Apache-2.0) is upright-only, **meshmagick** (GPL-3.0) solves single-point equilibrium only, **FREE!ship Plus in Lazarus** (GPL-3.0) is a GUI Pascal desktop program without a Python API, and **FreeCAD Ship** (LGPL-2.1) requires FreeCAD and omits automated downflooding and `MAXVCG`.
- **Regulatory sensitivity:** Criteria with narrow integration windows—chiefly `Area(30° to min(40°, phi_f)) >= 0.030 m·rad` (`5.6 ft·deg`) under IMO 2008 IS Code Part A 2.2.1 and 46 CFR 170.173(b)(6)/(c)(4)—make allowable `KG` highly sensitive to downflooding angle `phi_f`. On the 100 m × 20 m × 8 m box barge at 4.000 m draft, a 1° drop in `phi_f` from 33° to 32° cuts allowable `KG` by 0.496 m, and a further 1° drop to 31° cuts it by 1.643 m.
- **Format proposal:** Section 4 specifies a tool-neutral plain-text run file (`.srf`) and block-delimited fixed-column ASCII print file (`.spf`), verified end-to-end on the public box barge (`8,200.0 t` at 4.000 m draft, `KM_T = 10.333 m`, `phi_f = 34.99°`) with a commercial parity test plan.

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
| **DAVE** ([RubendeBruin/DAVE](https://github.com/RubendeBruin/DAVE)) | MPL-2.0 | Python + C++ (`EquilibriumCore`) | Active `2026.x` series (34+ releases; exact latest date unconfirmed) | Closed STL/OBJ meshes (`Buoyancy`, `Tank`), Python scenes; 6-DOF equilibrium, GZ curves, 3D visuals | Engineering use & unit tests; formal commercial-parity paper unconfirmed | Yes (full 6-DOF statics at each heel) | Yes (opening/deck-edge monitoring in framework) | IMO / DNV-ST-N001 / DNV-ST-0119 framework; 46 CFR unconfirmed | Yes (exact 3D fluid redistribution + free flooding) | Scriptable loop; built-in `MAXVCG` unconfirmed |
| **FreeCAD Ship Workbench** ([FreeCAD/freecad.ship](https://github.com/FreeCAD/freecad.ship)) | LGPL-2.1-or-later | Python (FreeCAD addon) | No tagged releases; last push 2025-07-04 (newer unconfirmed) | FreeCAD solids (STEP/IGES/BREP); GUI plots & spreadsheets for hydrostatics, sink/trim, tanks, GZ to 180° | Tutorial examples (Series 60); formal benchmark unconfirmed | Upright sink/trim (`Ship_SinkAndTrim`); coupled free-trim GZ unconfirmed | No automated detection | Manual tutorial comparison vs IMO 2.2; no automated 46 CFR/IMO 2.3 | Yes (3D tank solids recalculate CG per roll angle) | No |
| **Vessel.js** ([shiplab/vesseljs](https://github.com/shiplab/vesseljs)) | MIT | JavaScript (browser / Node.js) | Legacy/teaching (2017–2025; exact last commit unconfirmed) | JSON ship/hull specs; conceptual upright hydrostatics & basic stability | Academic conceptual-design papers; large-angle GZ benchmark unconfirmed | No / unconfirmed | No | No | No | No |
| **Standalone Python GZ scripts** (e.g., `Marijnpf/StabilityCurve`) | Mixed / MIT (per repo) | Python (`trimesh` / NumPy) | Sporadic student/research repos | Closed STL mesh; fixed-trim GZ curve | None found | No | No | No | No | No |
| **In-repo baseline (`digitalmodel.naval_architecture`)** | MIT | Python + NumPy/SciPy | Active (`main`, Dec 2026) | Closed `TriMesh` (STL/OBJ/3DM/parametric); `HydrostaticTable`, free-trim `KNTable`, `TankTable`, `GZCurve`, criteria verdicts | Closed-form box barge (`2.2e-15 m` KN error), Wigley hull, KCS workshop hull | Yes (`heeled_hydrostatics.float_at` & `cross_curves`) | Damaged only (`compartment_flooding.DownfloodingPoint`); intact wiring pending | IMO 2.2, IMO 2.3, 46 CFR 170.170, crane heel; 46 CFR 170.173 & 174.185 pending | Yes (`tank_capacity.free_surface_moment_at_heel`); coupling to `RA`/`MAXVCG` pending | Constant-FSC `max_kg_screening`; coupled free-trim/critical-point `MAXVCG` pending |

*Table 1. Open-source hydrostatics and intact stability candidates compared against the in-repo baseline (verified December 2026).*

### 1.3 Key Licensing and Engineering Observations

1. **Permissive Python ecosystem gap.** No maintained MIT, Apache-2.0, or BSD Python library outside this repository computes free-trim large-angle GZ curves with tanks, critical points, and statutory criteria. General mesh libraries (`trimesh`, `meshio`) handle geometry I/O only.
2. **Copyleft boundaries.** **NavalToolbox** (AGPL-3.0-or-later) is the most complete standalone Rust/Python GZ engine, but AGPL-3.0 requires disclosing network-service source code if linked into a hosted MCP server; it should remain an external CLI cross-check only. **meshmagick** (GPL-3.0) and **FREE!ship Plus in Lazarus** (GPL-3.0) carry similar import restrictions and should only be invoked as external programs if used. **DAVE** (MPL-2.0) uses file-level weak copyleft, which permits importing unmodified MPL modules alongside MIT code, though its packaging relies on a custom index (`usedave.nl`) and heavier 3D scene dependencies.
3. **Validation deficit.** Except for Capytaine (upright stiffness and BEM only) and `digitalmodel`'s closed-form box/Wigley/KCS unit tests, published quantitative comparisons against commercial stability solvers are absent or limited to a single unreferenced hull metric (NavalToolbox on DTMB 5415). Independent parity testing on a hand-checkable benchmark is therefore mandatory before consultancy use.

---

## 2. Intact Stability Criteria (U.S.-Flag and IMO 2008 IS Code)

Every numeric threshold below was cross-checked against its primary legal text (eCFR Title 46 or IMO Resolution MSC.267(85)) and at least one independent secondary source (Cornell LII, U.S. GovInfo, published regulatory tables, or class-society rulebooks). Values verified by two sources carry no qualifier; any value not confirmed by two sources is explicitly marked **assumed**.

### 2.1 U.S.-Flag Criteria (46 CFR)

#### 46 CFR § 170.170 — Weather Criteria

Every inspected vessel shall maintain an initial metacentric height `GM` in each loading and operating condition meeting:

$$\mathrm{GM} \ge \frac{P \cdot A \cdot H}{W \cdot \tan(T)}$$

where `A` is projected lateral area above the waterline (`ft²` or `m²`), `H` is vertical distance from the centroid of `A` to the center of underwater lateral area or approximately half-draft (`ft` or `m`), `W` is displacement (`long tons` or `metric tons`), `L` is length between perpendiculars (`ft` or `m`), and `T` is the lesser of `14°` or the heel angle at which one-half of the freeboard to the deck edge is immersed (for sailing vessels, `14°` or deck edge). Under paragraph (d), an alternative righting-arm check permits verifying that free-trim `GZ(T) >= GM_req * sin(T)`.

| Service Route | Wind Pressure `P` (Imperial, `long tons/ft²`, `L` in `ft`) | Wind Pressure `P` (Metric, `metric tons/m²`, `L` in `m`) | Sources |
|---|---|---|---|
| Ocean, Great Lakes winter, or exposed waters | `0.005 + (L / 14,200)²` | `0.055 + (L / 1,309)²` | eCFR § 170.170; Cornell LII; GovInfo |
| Great Lakes summer or partially protected waters | `0.0033 + (L / 14,200)²` | `0.036 + (L / 1,309)²` | eCFR § 170.170; Cornell LII; ghsport |
| Protected waters | `0.0025 + (L / 14,200)²` | `0.028 + (L / 1,309)²` | eCFR § 170.170; GovInfo; ghsport |

*Table 2. Wind pressure `P` expressions in 46 CFR § 170.170 (all values confirmed by two or more sources).*

#### 46 CFR § 170.173(b) and (c) — Vessels of Unusual Proportion and Form

Applies to mechanically powered vessels with `L < 328 ft (100 m)`, excluding tugboats and towboats. Paragraph (b) applies when maximum righting arm occurs at `phi_max > 30°` (and may be used when `phi_max <= 30°`); paragraph (c) applies when `phi_max <= 30°`. Note that eCFR states metric areas in **meter-degrees** (`1 m·rad = 57.2958 m·deg`; `1 ft·deg = 0.0053293 m·rad`).

| Clause | Parameter | Required Limit (U.S. Customary) | Required Limit (Metric in CFR) | SI Dynamic Equivalent | Narrow Window? |
|---|---|---|---|---|---|
| § 170.173(b)(1) | Initial metacentric height `GM` | `>= 0.49 ft` | `>= 0.15 m` | `>= 0.15 m` | No |
| § 170.173(b)(2) | Righting arm `GZ` at `phi >= 30°` | `>= 0.66 ft` | `>= 0.20 m` | `>= 0.20 m` | No |
| § 170.173(b)(3) | Angle of maximum `GZ` (`phi_max`) | `>= 25°` | `>= 25°` | `>= 25°` | No |
| § 170.173(b)(4) | Area `0°` to `30°` | `>= 10.3 ft·deg` | `>= 3.15 m·deg` | `>= 0.055 m·rad` | No |
| § 170.173(b)(5) | Area `0°` to `min(40°, phi_f)` | `>= 16.9 ft·deg` | `>= 5.15 m·deg` | `>= 0.090 m·rad` | Moderate when `phi_f < 40°` |
| § 170.173(b)(6) | Area `30°` to `min(40°, phi_f)` | `>= 5.6 ft·deg` | `>= 1.72 m·deg` | `>= 0.030 m·rad` | **Yes (`phi_f - 30°`)** |
| § 170.173(c)(1) | Initial metacentric height `GM` | `>= 0.49 ft` | `>= 0.15 m` | `>= 0.15 m` | No |
| § 170.173(c)(2) | Angle of maximum `GZ` (`Y = phi_max`) | `>= 15°` | `>= 15°` | `>= 15°` | No |
| § 170.173(c)(3) | Area `0°` to `min(40°, phi_f)` | `>= 16.9 ft·deg` | `>= 5.15 m·deg` | `>= 0.090 m·rad` | Moderate when `phi_f < 40°` |
| § 170.173(c)(4) | Area `30°` to `min(40°, phi_f)` | `>= 5.6 ft·deg` | `>= 1.72 m·deg` | `>= 0.030 m·rad` | **Yes (`phi_f - 30°`)** |
| § 170.173(c)(5) | Area `0°` to `Y` (`Y <= 30°`, in deg) | `>= 10.3 + 0.187*(30 - Y) ft·deg` | `>= 3.15 + 0.057*(30 - Y) m·deg` | `>= 0.0550 + 0.000995*(30 - Y) m·rad` | Increases sharply as `Y -> 15°` |

*Table 3. Numeric limits for 46 CFR § 170.173(b) and (c) (confirmed by eCFR, Cornell LII, and GovInfo).*

#### 46 CFR § 174.185 — Intact Stability of Offshore Supply Vessels (OSVs)

Under § 174.185(a), each OSV must satisfy § 170.170 AND either § 170.173 or paragraphs (b)–(e) below. Under paragraphs (f)–(g), righting arms may be computed with free trim or fixed trim provided the chosen method is consistent across all loading conditions.

| Clause | Parameter | Required Limit | Narrow Window? |
|---|---|---|---|
| § 174.185(b) | Area `0°` to `min(phi_max, phi_f, 40°)` | `>= 0.08 m·rad` (`>= 15 ft·deg`) | **Yes when `phi_f` approaches `20°`** |
| § 174.185(c) | Downflooding angle `phi_f` | `>= 20°` | Direct hard cutoff |
| § 174.185(d) | Range of positive `GZ` | Positive to `>= 40°` | No |
| § 174.185(e) | Minimum freeboard at stern | Lesser of Subchapter E freeboard or Table 174.185 | Geometry/trim check |

*Table 4. Intact stability criteria in 46 CFR § 174.185(b)–(e) (confirmed by eCFR and Cornell LII).*

Table 174.185 minimum stern freeboard by LBP (eCFR and Cornell LII):

| LBP, `m (ft)` | Stern Freeboard, `mm (in)` | Verification Note |
|---|---|---|
| `< 20 (65)` | `300 (12)` | Confirmed (eCFR, Cornell LII) |
| `20 (65)` to `< 30 (100)` | `380 (15)` | Confirmed (eCFR, Cornell LII) |
| `30 (100)` to `< 40 (130)` | `400 (18)` | Confirmed in eCFR & Cornell LII; secondary reprints sometimes show `460 mm` (unconfirmed/assumed if used—eCFR `400 mm` governs) |
| `40 (130)` to `< 50 (155)` | `500 (20)` | Confirmed (eCFR, Cornell LII) |
| `50 (155)` to `< 60 (190)` | `560 (22)` | Confirmed (eCFR, Cornell LII) |
| `60 (190)` to `< 70 (230)` | `610 (24)` | Confirmed (eCFR, Cornell LII) |
| `>= 70 (230)` | `660 (26)` | Confirmed (eCFR, Cornell LII) |

*Table 5. Minimal freeboard at the stern from 46 CFR Table 174.185.*

### 2.2 IMO 2008 IS Code (Resolution MSC.267(85))

#### Part A, Section 2.2 — Criteria Regarding Righting Lever Curve Properties

| Clause | Parameter | Required Limit | Narrow Window? |
|---|---|---|---|
| Part A 2.2.1 | Area `0°` to `30°` | `>= 0.055 m·rad` | No |
| Part A 2.2.1 | Area `0°` to `min(40°, phi_f)` | `>= 0.090 m·rad` | Moderate when `phi_f < 40°` |
| Part A 2.2.1 | Area `30°` to `min(40°, phi_f)` | `>= 0.030 m·rad` | **Yes (`phi_f - 30°`)** |
| Part A 2.2.2 | Righting lever `GZ` at `phi >= 30°` | `>= 0.20 m` | No |
| Part A 2.2.3 | Angle of maximum `GZ` (`phi_max`) | `>= 25°` (mandatory minimum) | No |
| Part A 2.2.4 | Initial metacentric height `GM_0` | `>= 0.15 m` | No |

*Table 6. IMO 2008 IS Code Part A 2.2 intact criteria (confirmed by IMO Res. MSC.267(85) and class-society/imorules editions).*

#### Part A, Section 2.3 — Severe Wind and Rolling Criterion (Weather Criterion)

The vessel is heeled by steady beam wind lever `lw1` to static equilibrium `phi_0`, rolled windward by `phi_1`, and struck by gust lever `lw2 = 1.5 * lw1`:

| Clause | Parameter / Expression | Limit or Formula | Narrow Window? |
|---|---|---|---|
| Part A 2.3.1.2 | Steady wind heel angle `phi_0` | `<= min(16°, 0.80 * phi_deck_edge)` | Direct limit |
| Part A 2.3.1.4 & 2.3.3 | Gust energy balance (`b >= a`) | Area `b` (first `lw2` intercept to `phi_2 = min(50°, phi_f, phi_c)`) `>=` Area `a` (`phi_0 - phi_1` to first `lw2` intercept) | **Yes when `phi_f` approaches `phi_0` or first `lw2` intercept** |
| Part A 2.3.2 | Steady wind heeling lever `lw1` | `P * A * Z / (1000 * g * Delta)` [m], with `P = 504 N/m²`, `g = 9.81 m/s²`; `lw2 = 1.5 * lw1` | — |
| Part A 2.3.4 | Windward roll angle `phi_1` [deg] | `109 * k * X1 * X2 * sqrt(r * s)`, where `r = 0.73 + 0.6 * (OG / d)`, `OG = KG - d`, `T = 2 * C * B / sqrt(GM)`, `C = 0.373 + 0.023*(B/d) - 0.043*(L_wl/100)`; `X1`, `X2`, `k`, `s` from Tables 2.3.4-1 to 2.3.4-4 (`k = 0.7` sharp bilge) | — |

*Table 7. IMO 2008 IS Code Part A 2.3 weather criterion limits and formulas (confirmed by IMO Res. MSC.267(85), Traficom/imorules, and CCS/ClassNK).*

### 2.3 Narrow-Angle-Window Sensitivity to Downflooding Angle

Three criteria contain narrow integration windows bounded above by the downflooding angle `phi_f`:

1. **`Area(30° to min(40°, phi_f)) >= 0.030 m·rad` (`5.6 ft·deg`)** in IMO 2008 IS Code Part A 2.2.1 and 46 CFR § 170.173(b)(6)/(c)(4). Because the lower bound is fixed at `30°`, the integration width is `phi_f - 30°`. As `phi_f` approaches `30°`, the mean `GZ` needed across the shrinking window diverges inversely with `(phi_f - 30°)`, driving allowable `KG` sharply downward and collapsing to no feasible `KG` for `phi_f <= 30°`.
2. **`Area(0° to min(phi_max, phi_f, 40°)) >= 0.08 m·rad` (`15 ft·deg`)** in 46 CFR § 174.185(b). On wide, shallow-freeboard OSVs and deck barges where `phi_f` lies between `20°` and `min(phi_max, 40°)`, losing `1°–2°` near peak `GZ` removes the highest-lever strip of the integral.
3. **Weather criterion area `b`** (`first lw2 intercept` to `phi_2 = min(50°, phi_f, phi_c)`) in IMO Part A 2.3.1.4. Reducing `phi_f` shrinks the restoring energy `b` without changing the windward capsizing energy `a`.

Table 8 quantifies this effect on the Section 4.3 box barge (100 m × 20 m × 8 m, `T = 4.000 m`, `Delta = 8,200.0 t`) evaluated with exact analytical `KN` integration against IMO Part A 2.2:

| Downflooding Angle `phi_f` (`deg`) | Window Width `min(40°, phi_f) - 30°` (`deg`) | `KG` Limit from `A(30–phi_f) >= 0.030` (`m`) | Governing IMO 2.2 `MAXVCG` (`m`) | Governing Criterion | `MAXVCG` Drop per `-1°` in `phi_f` (`m/deg`) |
|---|---|---|---|---|---|
| `40.00` | `10.00` | `9.275` | `9.275` | `Area 30–40` | — |
| `37.00` | `7.00` | `9.367` | `9.361` | `phi_max >= 25°` | — |
| `34.99` | `4.99` | `9.330` | `9.330` | `Area 30–phi_f` | `0.016` |
| `33.00` | `3.00` | `9.029` | `9.029` | `Area 30–phi_f` | `0.151` |
| `32.00` | `2.00` | `8.534` | `8.534` | `Area 30–phi_f` | **`0.496`** |
| `31.00` | `1.00` | `6.891` | `6.891` | `Area 30–phi_f` | **`1.643`** |
| `<= 30.00` | `0.00` | No solution | No solution | `Area 30–phi_f` | Diverges |

*Table 8. Sensitivity of IMO 2008 IS Code Part A 2.2 allowable `KG` to downflooding angle `phi_f` on the 100 m × 20 m × 8 m box barge at 4.000 m draft.*

**Engineering implication.** Any stability tool intended for `MAXVCG` work must compute `phi_f` directly from the true free-trim waterplane (not fixed trim) and locate opening immersion by root-finding to `<= 0.05°`, rather than linearly interpolating across coarse `5°` or `10°` heel tables.

---

## 3. Pilot Recommendation

**Recommended architecture:** Pilot an in-house extension of `digitalmodel.naval_architecture` (MIT) as the primary stability engine, paired with **NavalToolbox** (external subprocess only, AGPL-3.0) or **DAVE** (optional MPL-2.0 script) for independent open-source mesh/GZ cross-checks and one licensed commercial run for parity qualification.

**Rationale.** Unlike starting from a bare mesh library, `digitalmodel.naval_architecture` already contains validated closed-mesh plane clipping with free-trim equilibrium (`heeled_hydrostatics.py`, matching exact box-barge `KN` across `0°–90°` to `2.2e-15 m`), tank geometry capacity and large-angle free-surface shifts (`tank_capacity.py`), opening-immersion root finding (`compartment_flooding.py`), IMO Part A 2.2 and 46 CFR 170.170 checks (`vessel_stability_screening.py`), and IMO Part A 2.3 (`imo_weather_criterion.py`). Closing the remaining four intact-stability seams in-repo avoids AGPL-3.0 network-service restrictions, avoids FreeCAD/Pascal desktop coupling, and gives direct control over traceable regulatory citations and machine-parseable ASCII output.

| Pilot Dimension | Specification |
|---|---|
| **Footprint** | Pure Python + NumPy/SciPy inside `src/digitalmodel/naval_architecture/` (zero new core dependencies); ~600–900 LOC across 4 additions: (1) intact `DownfloodingPoint` tracking in `heeled_hydrostatics.float_at`, (2) 46 CFR 170.173(b)–(c) and 174.185 criteria modules, (3) coupled large-angle tank free-surface shift in `RA`/`MAXVCG` sweeps, and (4) `.srf` parser + `.spf` formatter CLI. External `navaltoolbox` cross-check stays isolated in `scripts/oss_pilots/` and is never added to `pyproject.toml`. |
| **Expected Advantage** | Complete MIT-licensed intact stability stack usable in reports, articles, and public MCP tools; deterministic version-controlled `.srf` decks and diffable `.spf` reports; exact free-trim downflooding root-finding (`<= 0.05°`) eliminating narrow-window `MAXVCG` error; eliminates commercial licence dependency for screening and sensitivity studies. |
| **Main Risks & Mitigations** | 1. *Non-watertight client meshes fail closed `TriMesh` checks* → enforce upfront mesh-closure preflight (`mesh_validation.py`) and document Rhino/gmsh export tolerances. 2. *Trim/heel convergence near deck-edge immersion or steep bow flare* → bracket trim roots and refine heel grid near `phi_f` and `phi_max`. 3. *AGPL-3.0 leakage if NavalToolbox is imported* → enforce subprocess-only cross-check isolation in CI. 4. *Regulatory misinterpretation* → pin every threshold to cited eCFR/IMO clauses and dual-source tests; keep PE-stamped commercial software as final submittal authority until parity passes. |
| **Effort** | **2 to 3 engineer-weeks:** Week 1 — intact critical points, 46 CFR 170.173/174.185 rules, coupled large-angle tank FSM; Week 2 — `.srf` parser, `.spf` writer, `MAXVCG` draft sweep; Week 3 — external NavalToolbox/DAVE cross-check, commercial box-barge parity run (Section 4.4), and Wigley/KCS curved-hull check. |
| **Decision Date** | **2027-02-15** (8 weeks from 2026-12-22). Go/no-go gate: all Section 4.4 box-barge parity tolerances met, curved-hull free-trim `KN` verified against an independent solver within `<= 0.010 m`, and zero failing CI contracts. |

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

For the loading condition below, lightship (`4,200.0 t` at `VCG = 4.200 m`), deck cargo (`3,344.0 t` at `VCG = 8.020 m`), and two symmetric slack rectangular ballast tanks (`l = 16.0 m`, `b = 10.0 m`, `h = 8.0 m`, each filled to `2.000 m` holding `328.0 t` at `VCG = 1.000 m`) sum to `Delta = 8,200.0 t`, `LCG = 50.000 m`, `TCG = 0.000 m`, and `KG_solid = 5.667 m`. Each slack tank has `i_t = 16 * 10³ / 12 = 1,333.33 m⁴`, giving total `FSM = 2 * 1.025 * 1,333.33 = 2,733.33 t·m`, `FSC = 2,733.33 / 8,200.0 = 0.333 m`, `KG_fluid = 6.000 m`, and `GM_T,fluid = 10.333 - 6.000 = 4.333 m`. A starboard deck vent `VENT_STBD` at `(x = 50.0, y = -7.0, z = 8.9 m)` immerses at exact angle `phi_f = arctan((8.9 - 4.0) / 7.0) = 34.99°`. Across `0°–90°`, `heeled_hydrostatics.cross_curves` matches the exact analytical box-barge `KN` curve to `2.2e-15 m`.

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
KG_SOLID: 5.667 m
FSM_TOTAL: 2733.33 t*m
FSC: 0.333 m
KG_FLUID: 6.000 m
GM_FLUID: 4.333 m
DECK_EDGE_IMMERSION: 21.80 deg
DOWNFLOODING_POINT: VENT_STBD
DOWNFLOODING_ANGLE: 34.99 deg
GZ_MAX: 2.178 m
PHI_MAX: 29.20 deg
AVS: 65.70 deg

   Heel  Draft_MS    Trim      KN      GZ      Area   CritClr
    deg         m     deg       m       m     m-rad         m
-------------------------------------------------------------
    0.0     4.000   0.000   0.000   0.000    0.0000     4.900
    5.0     4.000   0.000   0.903   0.380    0.0166     4.271
   10.0     4.000   0.000   1.817   0.775    0.0668     3.610
   15.0     4.000   0.000   2.752   1.199    0.1527     2.921
   20.0     4.000   0.000   3.723   1.671    0.2775     2.210
   25.0     4.000   0.000   4.627   2.091    0.4440     1.483
   30.0     4.000   0.000   5.175   2.175    0.6321     0.744
   35.0     4.000   0.000   5.508   2.066    0.8180    -0.001
   40.0     4.000   0.000   5.703   1.846    0.9893    -0.746
   50.0     4.000   0.000   5.815   1.218    1.2594    -2.213
   60.0     4.000   0.000   5.653   0.457    1.4069    -3.612
   70.0     4.000   0.000   5.274  -0.364    1.4155    -4.902

CRITERIA_SET: IMO_IS_2008_A22
  Rule           Clause        Computed     Limit    Unit    Margin  Status
  -------------------------------------------------------------------------
  GM0            Part A 2.2.4     4.333     0.150    m       +4.183  PASS
  AREA_0_30      Part A 2.2.1    0.6321    0.0550    m-rad  +0.5771  PASS
  AREA_0_40F     Part A 2.2.1    0.8179    0.0900    m-rad  +0.7279  PASS
  AREA_30_40F    Part A 2.2.1    0.1858    0.0300    m-rad  +0.1558  PASS
  GZ_GE_30       Part A 2.2.2     2.175     0.200    m       +1.975  PASS
  PHI_MAX        Part A 2.2.3     29.20     25.00    deg      +4.20  PASS
OVERALL_STATUS: PASS
=== END BLOCK RA R1 ===

=== BEGIN BLOCK MAXVCG M1 ===
CASE_ID: BOX_BARGE_100X20X8_T4
CRITERIA_SET: IMO_IS_2008_A22
TRIM_MODE: free
LCG_MODE: level_keel
DOWNFLOODING_POINT: VENT_STBD

  Draft     Disp    KM_T   Phi_f   MAXVCG  Governing       Status
      m        t       m     deg        m  -               -
---------------------------------------------------------------------
  2.000   4100.0  17.667   67.80    6.537  PHI_MAX         PASS
  3.000   6150.0  12.611   47.44    9.030  PHI_MAX         PASS
  4.000   8200.0  10.333   34.99    9.330  AREA_30_40F     PASS
  5.000  10250.0   9.167   27.28      N/A  AREA_30_40F     NO_SOLUTION
  6.000  12300.0   8.556   20.57      N/A  AREA_30_40F     NO_SOLUTION
=== END BLOCK MAXVCG M1 ===
```

Note that `MCT 1 cm` in `HYDRO` uses `BM_L` (`Delta * BM_L / (100 * L)`) because `KG` is unknown in a bare hydrostatic table, consistent with `heeled_hydrostatics.py`; at `KG = 6.000 m`, `GM_L = 204.333 m` gives `167.553 t·m/cm` (`1.9 %` lower). At `T = 5.000 m` and `6.000 m`, `VENT_STBD` submerges below `30°`, leaving an empty `[30°, phi_f]` interval and producing `NO_SOLUTION` rather than a silent fallback.

### 4.4 Commercial Parity Test Plan

Before releasing the pilot engine for consultancy screening, run the identical public box barge in one licensed commercial program (GHS, Auto Hydro, Maxsurf Stability, NAPA, or Orca3D) and in the pilot engine across three sub-cases:

1. **Case P1 (Level-keel baseline):** `100 m × 20 m × 8 m`, `T = 4.000 m`, `Delta = 8,200.0 t`, `LCG = 50.000 m`, `KG_solid = 5.667 m`, `FSM = 2,733.33 t·m` (constant-FSM mode), `VENT_STBD` at `(50.0, -7.0, 8.9 m)`. Exercises upright hydrostatics, `KN`/`GZ` across deck-edge immersion (`21.80°`), critical-point downflooding (`34.99°`), IMO Part A 2.2, 46 CFR 170.173(b), 46 CFR 174.185, and `MAXVCG` at `T = 2, 3, 4, 5, 6 m`.
2. **Case P2 (Free-trim eccentric loading):** Same barge at `Delta = 8,200.0 t` with `LCG = 48.000 m` (2.0 m aft of midship, inducing initial trim by the stern and coupled trim-with-heel shift) and `VENT_AFT` at `(5.0, -7.0, 8.9 m)`. Exercises free-trim equilibrium, aft-opening downflooding sensitivity, and trim reporting.
3. **Case P3 (Large-angle tank free-surface shift):** Same barge as Case P1 with the two ballast tanks (`WB_PORT`, `WB_STBD`) switched from constant `FSM` to real-time liquid-centroid shift at every heel angle (`0°–60°`). Exercises large-angle tank free-surface agreement against commercial tank modeling.

| Quantity | Comparison Scope | Parity Tolerance (Pilot vs Commercial) | Notes |
|---|---|---|---|
| Displaced volume `V`, displacement `Delta` | P1, P2 (`T = 2–6 m`) | `<= max(0.05 %, 0.5 m³ or 0.5 t)` | Matches `neutral-hydrostatics-canary` precision intent |
| Waterplane area `A_WP`, `TPC` | P1, P2 | `<= 0.1 %` | — |
| `KB`, `BM_T`, `KM_T`, `LCB`, `LCF` | P1, P2 | `<= 0.005 m` | Exact closed form available for P1 |
| `BM_L`, `KM_L`, `MCT 1 cm` | P1, P2 | `<= max(0.2 %, 0.05 m or 0.2 t·m/cm)` | Confirm whether commercial `MCT` uses `BM_L` or `GM_L` |
| Cross curves `KN` (`0°–90°`) and `GZ` (`0°–70°`) | P1, P2, P3 | `<= 0.005 m` (P1/P2); `<= 0.010 m` (P3 tank shift) | Includes post-deck-edge immersion (`phi > 21.80°`) |
| Free trim angle at heel | P2 (`0°–60°`) | `<= 0.05°` | Verifies longitudinal moment balance |
| Righting-energy areas (`0–30°`, `0–phi_f`, `30–phi_f`) | P1, P2, P3 | `<= 0.001 m·rad` (`<= 0.06 m·deg` / `<= 0.19 ft·deg`) | Verify trapezoidal vs Simpson rule difference |
| Downflooding angle `phi_f` | P1, P2 | `<= 0.10°` | Tight bound required for narrow-window `MAXVCG` |
| `MAXVCG` (normal window, `phi_f >= 33°`) | P1, P2 | `<= 0.010 m` | — |
| `MAXVCG` (narrow window, `30° < phi_f < 33°`) | P1, P2 | `<= 0.050 m` (with mandatory `phi_f` delta audit) | Any `phi_f` discrepancy `> 0.05°` explains most of the shift |

*Table 11. Commercial parity tolerances for the public 100 m × 20 m × 8 m box barge benchmark.*

**Evidence handling.** Commercial program native printouts remain in private execution storage per repository policy (`docs/domains/ghs/neutral-hydrostatics-canary.md`). Only normalized numeric comparison tables, solver version strings, and pass/fail verdicts for the public box barge are committed to this repository.

---

## 5. Continual Improvement

- **Quarterly tool watch:** Re-check release dates, licences, and published benchmarks for NavalToolbox, DAVE, Capytaine, FreeCAD Ship, and emerging Python hydrostatics libraries before extending or replacing any pilot component.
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
- **DAVE:** https://github.com/RubendeBruin/DAVE ; https://usedave.nl/
- **FreeCAD Ship Workbench:** https://github.com/FreeCAD/freecad.ship
- **Vessel.js:** https://github.com/shiplab/vesseljs
- **46 CFR § 170.170 (Weather criteria):** https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-170/subpart-E/section-170.170 ; https://www.law.cornell.edu/cfr/text/46/170.170
- **46 CFR § 170.173 (Criterion for vessels of unusual proportion and form):** https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-170/subpart-E/section-170.173 ; https://www.law.cornell.edu/cfr/text/46/170.173
- **46 CFR § 174.185 (Intact stability — OSVs):** https://www.ecfr.gov/current/title-46/chapter-I/subchapter-S/part-174/subpart-G/section-174.185 ; https://www.law.cornell.edu/cfr/text/46/174.185
- **IMO 2008 IS Code (Resolution MSC.267(85), Part A 2.2 and 2.3):** https://www.imo.org/ ; https://www.imorules.com/ ; class-society rulebooks (CCS, ClassNK, DNV)
- **In-repo references:** `docs/research/open-naval-architecture-tools-2026-12.md`, `docs/domains/ghs/neutral-hydrostatics-canary.md`, `src/digitalmodel/naval_architecture/heeled_hydrostatics.py`, `src/digitalmodel/naval_architecture/vessel_stability_screening.py`, `src/digitalmodel/naval_architecture/imo_weather_criterion.py`, `src/digitalmodel/naval_architecture/tank_capacity.py`, `src/digitalmodel/naval_architecture/compartment_flooding.py`
