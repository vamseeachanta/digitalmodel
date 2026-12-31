# JBC full-form resistance validation (Tokyo 2015 cases 1.1a, 1.3a, 1.5a)

## Answer

<!-- RESULTS:ANSWER -->

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-12-16 | First validation of the KCS-verified OpenFOAM chain on a full-form hull (JBC, Cb 0.858). |

## Results

<!-- RESULTS:TABLES -->

## Sources and reference data

All sources were accessed on 2026-12-16. The Tokyo 2015 workshop site loaded
and every file below was downloaded from it, except the two papers.

| Item | Source |
| --- | --- |
| Hull particulars, IGES geometry (hull, spacer, boss, boss cap) | [JBC geometry page](https://t2015.nmri.go.jp/jbc_gc.html), [JBC_IGES.zip](https://t2015.nmri.go.jp/file/Geometry_IGES_files/jbc/JBC_IGES.zip) |
| Case 1.1a conditions and EFD (CT, sinkage, trim) | [Case 1.1a page](https://t2015.nmri.go.jp/Instructions_JBC/Case_1-1a.html), V&V workbook `[Identifier]_V&V_1-1a.xls` |
| Case 1.3a nominal wake (SPIV, plane S4) | [Case 1.3a page](https://t2015.nmri.go.jp/Instructions_JBC/Case_1-3a.html), `Case1.3a_SPIV.zip` |
| Case 1.5a and 1.6a self-propulsion EFD | [Case 1.5a page](https://t2015.nmri.go.jp/Instructions_JBC/Case_1-5a.html), [Case 1.6a page](https://t2015.nmri.go.jp/Instructions_JBC/Case_1-6a.html), V&V workbooks |
| Propeller open-water curve and MP687 particulars | [Open_Water_Tests_for_JBC_NMRI.txt](https://t2015.nmri.go.jp/Instructions_JBC/instruction_JBC_files/Open_Water_Tests_for_JBC_NMRI.txt), [MP687_particulars.zip](https://t2015.nmri.go.jp/file/Geometry_IGES_files/jbc/MP687_particulars.zip) |
| Form factor 1+k = 1.314, dippings 12.3 mm (FP) and -0.3 mm (AP) | [Hirata, JBC test data in NMRI, Tokyo 2015 presentation](https://t2015.nmri.go.jp/Presentations/Day1-AM2-JBC-TestData1-Hirata.pdf) |
| Bare-hull appendage set (hull, spacer, boss, cap) for resistance | [Chalmers MSc thesis 2015, section 3.2](https://publications.lib.chalmers.se/records/fulltext/219361/219361.pdf) |

Published values used, model scale 1:40: Lpp 7.000 m, U 1.179 m/s, Fr 0.142,
Re 7.46e6, rho 998.2 kg/m3, nu 1.107e-6 m2/s, S0 = 0.2494 Lpp^2 = 12.2206 m2.
Case 1.1a EFD: CT = 4.289e-3 (data uncertainty 1 %), sinkage -0.086 %Lpp,
trim -0.18 %Lpp (bow down). Case 1.5a EFD: CT(SP) = 4.811e-3, KT = 0.217,
KQ = 0.0279, n = 7.8 rps, SFC = 18.2 N. Case 1.6a (with duct) EFD: CT(SP) =
4.762e-3, KT = 0.233, KQ = 0.0295, n = 7.5 rps, SFC = 18.1 N; it is recorded for
completeness and is not computed here because the duct is out of scope.

Values derived here from the published ones, and labelled as derived wherever
they appear: CF0 from the ITTC-57 line at Re 7.46e6 (3.159e-3); CP reference
CT - CF0; the thrust deduction t = 1 - (R_T - SFC)/T = 0.188 and the effective
wake w_T = 0.448 from thrust identity on the open-water curve (J = 0.411).
NMRI shows t and w_T only as plots; the derived values sit inside those plots'
axes and reproduce the ship-point force balance to 1 %.

Three corrections to the task statement, from the case pages:

* Case 1.1a is towed free to heave and pitch, not fixed. The runs here fix the
  hull at the measured case 1.1a sinkage and trim, which is the common fixed
  substitute; the attitude transform reproduces NMRI's dippings to 0.1 mm.
* The nominal (towed) wake is case 1.3a, not 1.5a or 1.6a. Cases 1.5a and 1.6a
  are self-propulsion without and with the duct.
* The measured wake plane nearest the propeller is S4 at x/Lpp = 0.9843,
  10 mm ahead of the propeller plane (x/Lpp = 0.985714).

## Geometry

`scripts/cfd/jbc/tessellate_iges.py` tessellates the IGES with FreeCAD's
OpenCASCADE mesher after sewing (0.2 mm), so shared edges are conformal.
`scripts/cfd/jbc/repair_hull_stl.py` then welds, clips at z = 550 mm (the IGES
has no deck; the clip is 125 mm above the dynamic waterline), repairs
T-junctions, removes zero-area folded slivers and caps the transom and clip
plane. Two planar internal partition faces at x = -3298.2 mm inside the
stern-tube stub are dropped. The spacer, boss and cap form a second closed
region whose front face is moved 1.7 mm into the hull stub (radius 21.1 mm
against the boss's 20.7 mm), so snappyHexMesh forms the union; the spacer is a
3 mm ring of the boss radius, so this reproduces it.

<!-- RESULTS:GEOMETRY -->

## Method

The chain is the one verified on KCS: the arbitrary-hull builders
(`hull_case.py`, `hull_double_body.py`) and their templates, unchanged.

* Free surface: interFoam, local time stepping (LTS), k-omega SST,
  `nutUSpaldingWallFunction` (builder default), half domain cut at the
  centreplane, hull and boss fixed at the case 1.1a attitude. Domain from 1 Lpp
  ahead of the FP to 4.5 Lpp aft, 3 Lpp to the side.
* Three grids from the builder's background cell in a constant ratio of
  sqrt(2) (1.111, 1.571, 2.222 m), with every refinement stage, the surface
  level and the near-wall layers scaled with it. The fine grid is the builder's
  default level.
* GCI after Celik et al. (2008), J. Fluids Eng. 130(7) 078001, with
  h = (V/N)^(1/3) from the cell counts, safety factor 1.25
  (`grid_convergence.py`).
* Settling, fixed before any result: at least 6000 iterations and the mean
  resistance over the last 2000 iterations within 0.5 % of the mean over the
  2000 before (`settle_watch.py`); the reported value is the last-window mean.
* Form factor: simpleFoam double body at the static even-keel draft, symmetry
  plane at the waterline, finest background level; 1 + k = CT,db / CF0.
* Wake: U sampled at every SPIV point of plane S4 moved with the hull attitude,
  mirrored across the centreplane, and reduced identically to the EFD
  (circumferential means on r/R = 0.2 to 1.0, area-weighted nominal wake).
* Self-propulsion: a prescribed uniform axial body force at the measured
  ship-point thrust T = KT rho n^2 D^4 = 22.38 N over a hub-to-tip annulus
  0.1 D thick at the published propeller position (no torque, no swirl),
  restarted from the towed medium solution.

<!-- RESULTS:METHOD -->

## What remains before the chain is used on a new full-form hull

<!-- RESULTS:REMAINS -->

## Reproduction

```bash
# geometry (FreeCAD 0.21+, uv)
JBC_FILES=jbc.igs JBC_DROP_X=-3298.2 JBC_OUT=hull_mm.stl freecadcmd scripts/cfd/jbc/tessellate_iges.py
JBC_FILES=jbc-spacer.igs,jbc-boss.igs,jbc-boss-cap.igs JBC_DROP_X=-3376.23 JBC_OUT=boss_mm.stl \
    freecadcmd scripts/cfd/jbc/tessellate_iges.py
uv run --no-project --python 3.12 --with numpy --with scipy python -I \
    scripts/cfd/jbc/repair_hull_stl.py --hull hull_mm.stl --boss boss_mm.stl --out-dir stl
# cases, runs, reduction
uv run --no-project --python 3.11 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' \
    python scripts/cfd/jbc/build_jbc_cases.py --stl-dir stl --out cases
scripts/cfd/jbc/run_jbc_case.sh cases/vof_medium 7 all
python3 scripts/cfd/jbc/settle_watch.py cases/vof_medium
uv run --no-project --python 3.11 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' \
    python scripts/cfd/jbc/sample_wake.py cases/vof_fine S4-woDuct-woProp.dat stl/hull_stl_repair.json
uv run --no-project --python 3.11 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' --with matplotlib \
    python scripts/cfd/jbc/reduce_jbc.py --cases cases --spiv S4-woDuct-woProp.dat --out reduce
```

`scripts/cfd/jbc/package_results.py CASES_DIR REDUCE_DIR STL_DIR DEST` copies
the reduced record, tables, figures, force histories, sampled wake, case
dictionaries and run manifest into `DEST`; the STL digests go to
`DEST/data/hull_stl_repair.json`. Meshes, STL files and time directories are
not kept. No packaged copy of this campaign is held in the repository (the
earlier `case_studies/jbc_resistance/` link pointed at a folder that was never
committed).
