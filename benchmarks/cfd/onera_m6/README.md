# ONERA M6 wing: agent-run OpenFOAM case scored against wind-tunnel data (#6302)

**Answer.** Lift is within target; drag is not. On the medium mesh (1,081,344 cells),
the agent-run OpenFOAM v2606 case gives **CL = 0.2670, 0.9 % below** NASA's CFL3D SA-neg
reference of 0.2693 (target 2 %, met). It gives **CD = 0.0207 +/- 0.0012, 22 % above** the
reference of 0.01696 (target 5 %, not met). At the final sample friction drag is
2.1 % above NASA (0.00541 against 0.00530). Pressure drag accounts for most of the
excess at that step (0.0141 against 0.0117). The mean split is not established.
Cp RMS against the wind tunnel is 0.06 to 0.13 per station (mean 0.093).
The upper-surface shock lies 0.05 to 0.13 chord aft of the measured position. Only two mesh
levels were run, so no grid-convergence index can be given. Between the two levels CL changes
+2.4 % and CD -12 %, which shows the drag is not mesh-converged. Solver wall time was about
1 h 51 min (6,648 s) on 12 ranks of a shared host, failed runs included. The worker agent ran every
step itself, with no manual intervention; the points under "Decisions a person still has to
take" are left to a person.

## Case

ONERA M6 semispan wing, Test 2308 of Schmitt and Charpin (1979, AGARD AR-138),
in the form NASA's Turbulence Modeling Resource (TMR) defines it for code
comparison: M = 0.84, alpha = 3.06 deg, Re = 14.6 million on the root chord
(sharp trailing edge), T = 540 R (300 K), Spalart-Allmaras turbulence model,
fully turbulent. Lengths are normalised by the root chord; reference area
1.15315084119231, reference chord (MAC) 0.801672958512342, moment centre at
the origin. The experiment ran at M = 0.8395 and Re = 11.72 million on the
MAC; TMR states that its CFD set-up approximately corresponds to the test.
Sources and reuse terms: [SOURCES.md](SOURCES.md).

## Method

| Step | Tool | Settings |
|---|---|---|
| Geometry and mesh | NASA TMR `hcf_wing` v5.0 (Fortran, built with gfortran) | Structured hex O-grid with a rounded tip, sharp trailing edge, far field at 100 root chords. Three levels generated directly at a refinement ratio of about 1.31 to 1.33 per direction, with the first-cell height scaled with h (target y+ 1.75, 1.31, 1.0). `scripts/make_grid.sh` |
| Conversion | `scripts/ugrid2msh.py`, `gmshToFoam -keepOrientation` | Patch types set to wall and symmetry. `scripts/run_case.sh mesh` |
| Solver | OpenFOAM v2606 `rhoPimpleFoam`, local time stepping (`localEuler`), 12 MPI ranks | Steady pseudo-time march. Sensible enthalpy, calorically perfect air (gamma 1.4, R 287.0), Sutherland viscosity. Spalart-Allmaras, `nuTilda` far field 3 nu, wall `nut` low-Re (y+ about 1, zero wall eddy viscosity). Free-stream pressure and velocity boundary conditions. |
| Schemes | | Start-up: upwind, maxCo 0.1 to 1 over 400-600 steps. Then `linearUpwind` with `cellLimited` gradients for U, h, K; upwind for `nuTilda` (as FUN3D and USM3D on TMR); limited non-orthogonal correction 0.5; maxCo 1. PBiCGStab/DIC for pressure. `scripts/run_case.sh solve` |
| Scoring | `scripts/postprocess.py` | CL, CD: mean of the last 200 steps of `forceCoeffs`, with half-amplitude and window drift; pressure/viscous split from `forces`. Cp: wing-surface field cut at y = eta b (b = 1.47601797621980); RMS of CFD minus experiment at every tap. Shock position: aft-most x/c on the upper surface where Cp rises through Cp* = -0.3269 (M = 0.84). |

## Results

### Forces against NASA's SA-neg reference

| Mesh | Cells | Last step | CL | CL error | CD (mean +/- half-amplitude) | CD error | CD pressure | CD friction |
|---|---|---|---|---|---|---|---|---|
| Coarse | 456,192 | 3,500 | 0.2608 | -3.2 % | 0.0236 +/- 0.0014 | +38.9 % | 0.0163 | 0.0059 |
| Medium | 1,081,344 | 1,700 | **0.2670** | **-0.9 %** | **0.0207 +/- 0.0012** | **+21.9 %** | 0.0141 | 0.0054 |
| Fine | 2,444,904 | not run | | | | | | |
| NASA CFL3D, finest grid | 69,206,016 | | 0.2693 | reference | 0.01696 | reference | 0.0117 | 0.0053 |
| NASA, four solutions (three codes), finest grids | 60.8 M to 363 M | | 0.2693 to 0.2706 | | 0.01695 to 0.01705 | | | |
| NASA CFL3D at the medium size (L3) | 1,081,344 | | 0.2660 | | 0.01735 | | 0.0118 | 0.0055 |

Means are over the last 200 steps; CD shows a two-step limit cycle at maxCo 1 (half-amplitude
in the table), CL does not. The pressure/friction split is the last 50-step write of the `forces`
object (a low phase of the cycle), so their sums fall below the means by
0.00138 (coarse) and 0.00116 (medium).
Window drift (last 200 against previous 200 steps): coarse CL 0.05 %, CD 0.03 %; medium CL
0.17 %, CD 0.28 %. The medium case is close to, but not fully, settled.

Targets of #6302: CL within 2 % (medium: met); CD within 5 % (not met on either mesh).

![Forces against mesh size](forces_vs_h.png)

*Figure 1. CL and CD against h = N^(-1/3), this run (black, bars = CD half-amplitude) and the
NASA TMR SA-neg grid families. At the medium size OpenFOAM's CL lies on NASA's curves; its CD
is about 0.003 above them and falls more steeply with refinement.*

### Cp per station against experiment (Test 2308)

| eta | Cp RMS coarse | Cp RMS medium | Shock x/c, experiment | Shock x/c, medium | Medium minus experiment |
|---|---|---|---|---|---|
| 0.20 | 0.062 | 0.060 | 0.639 | 0.693 | +0.054 |
| 0.44 | 0.084 | 0.072 | 0.570 | 0.643 | +0.072 |
| 0.65 | 0.094 | 0.087 | 0.497 | 0.590 | +0.093 |
| 0.80 | 0.101 | 0.083 | 0.397 | 0.496 | +0.099 |
| 0.90 | 0.147 | 0.132 | 0.304 | 0.407 | +0.103 |
| 0.96 | 0.122 | 0.102 | 0.253 | 0.351 | +0.097 |
| 0.99 | 0.136 | 0.114 | 0.214 | 0.347 | +0.133 |
| Mean | 0.106 | 0.093 | | | |

Shock position is the aft-most upper-surface crossing of Cp* = -0.327. Experimental tap
spacing is about 0.05 chord near the shock, so the measured positions carry about +/-0.03
chord. At eta 0.20 and 0.44 the experiment shows the lambda shock's two compressions; the
definition takes the rear one. The experimental Cp uncertainty is +/-0.02 (NPARC archive).

![Cp at seven stations](cp_stations.png)

*Figure 2. Cp at the seven stations, medium (solid) and coarse (dashed) meshes, and the
Schmitt and Charpin (1979) data. Dotted line: Cp*.*

### Mesh convergence

Two levels only (ratio r = 1.333 per direction): the observed order cannot be computed and
no GCI is reported. CL changes +2.4 % and CD -12.3 % from coarse to medium. A two-grid
estimate with an assumed order of 2 and a safety factor of 3 (Roache) gives 9 % for CL and
54 % for CD; with an assumed order, it is indicative only. The CFD acceptance gate of #5909
is not on main (issue open), so the run was not put through it.

### Evidence on the drag difference

1. **Shock capturing.** The pressure-based solver smears the shocks over 0.1 to 0.2 chord,
   and the shocks sit aft of the measured positions (Figure 2). This is consistent with the excess pressure drag, but the
   contribution of shock smearing alone is not established. At about the same size (0.96 M to 1.08 M nodes or cells) NASA's codes give CD 0.0171 to 0.0177.
2. **Not mesh-converged.** CD falls 12 % from coarse to medium. NASA's codes change much less
   between the same two sizes (Figure 1), so this discretisation has a larger error at a given h.
3. **Two-step CD cycle.** CD alternates by +/-0.0012 at maxCo 1 (maxCo 2 diverges). The
   tip-trailing-edge cells (interpolation weight 0.005, volume ratio 0.004) are the likely seat.
4. **Set-up differences that are small by estimate.** M 0.84 and Re 14.6 M on the root chord
   (TMR) against M 0.8395 and Re 11.72 M on the MAC in the test; conductivity from OpenFOAM's
   modified Eucken relation (Pr about 0.69, TMR 0.72); SA (OpenFOAM) against SA-neg (TMR: identical in
   resolved flow). Their separate effects on drag were not measured.

The reported y+ ranges are 0.26 to 1.15 (mean 0.65) on the medium grid and 0.33 to
1.90 (mean 0.89) on the coarse grid. Neither y+ nor a single friction sample rules out
a boundary-layer contribution.

## Follow-ups

- #6440: fine mesh (2,444,904 cells), three-level GCI and the #5909 gate.
- #6441: density-based solver on the same meshes, to place the drag gap.
- #6442: tip trailing-edge cells of the TMR grids (GAMG failure, CD limit cycle, mapping stall).

## Interventions log

Every step the agent (worker) took, every mesh or set-up it rejected and why.
Times are local on 23 Dec 2026 and approximate to a few minutes; the run started at 13:26.

| # | Time | Step | Outcome / decision |
|---|---|---|---|
| 1 | 13:26 | Read #6302 and #5909. | #5909 (CFD acceptance gate) is OPEN, not on main: the gate cannot be run; the GCI routine on main (`digitalmodel.verification.grid_convergence`) is used instead. |
| 2 | 13:27 | NASA TMR ONERA M6 pages (turbmodels.larc.nasa.gov). | **Rejected route:** the site's TLS certificate does not match its host name (curl error 60). No certificate bypass was used. |
| 3 | 13:27 | NPARC archive (grc.nasa.gov). | Downloaded geometry notes, Test 2308 Cp (.ex stores -Cp; Tecplot file stores Cp). No CL/CD reference on that page. |
| 4 | 13:28 | TMR pages via the Internet Archive (Wayback snapshots Jun to Nov 2025). | Got case set-up, experimental Cp (case_2308.dat, station 6 at eta 0.96), NASA SA-neg forces for CFL3D, FUN3D, USM3D on grid families, CAD (sharp TE), grid generator. |
| 5 | 13:28 | Decision: run TMR set-up (M 0.84, Re 14.6 M per root chord, T 540 R, sharp TE, root chord = 1) not the issue's M 0.8395 / Re 11.72 M (MAC). | The NASA code reference is for that set-up; TMR states it approximates the experiment. |
| 6 | 13:29 | Built NASA hcf_wing generator (gfortran, aarch64). Test grid 16/48/176 (1.08 M cells). | Generator reports no negative volumes. |
| 7 | 13:30 | gmshToFoam conversion, checkMesh. | **Rejected mesh conversion:** 10,721 negative-volume cells, 5,144 open cells at the tip. Source grid checked: all hex corner Jacobians positive, every interior face shared by exactly two cells. Root cause: gmshToFoam's centre-based orientation test flipped 10,627 valid thin curved tip hexes. Fix: `-keepOrientation`. checkMesh then passes volumes and pyramids; non-orthogonality max 86 deg (163k of 183k faces > 70 deg are in the rounded-tip cap). |
| 8 | 13:36 | rhoSimpleFoam, transonic SIMPLEC, GAMG. | **Rejected:** first p solve needs 724 GAMG sweeps, NaN at iteration 2. |
| 9 | 13:39 | rhoSimpleFoam, SIMPLEC, transonic off. | **Rejected:** NaN at iteration 5, p solve 400-900 sweeps. |
| 10 | 13:43 | rhoSimpleFoam, SIMPLE, p relax 0.3. | **Rejected:** p reaches 1.6 MPa / negative at iteration 1, NaN at 3. |
| 11 | 13:45 | Switch to rhoPimpleFoam with local time stepping (LTS, localEuler), as the closest steady solver. GAMG for p. | **Rejected GAMG:** NaN in the first p solve. PBiCGStab/DIC converges in one sweep: GAMG agglomeration fails on this grid. |
| 12 | 13:47 | LTS, Krylov p. | NaN in nuTilda at step 1; p reaches +/-10 MPa. One laminar step written: all extremes at the rounded tip next to the sharp TE (x 1.1-1.4, y 1.48-1.50). Full checkMesh: interpolation weight 0.008 and volume ratio 0.008 at the tip-TE corner. |
| 13 | 13:50 | Tried generator grid type 4 (prism tip). | **Rejected:** same tip-TE cells (weight 0.005, volume ratio 0.004). Blunt-tip option keeps the same topology. |
| 14 | 13:53 | First order, uncorrected Laplacian, maxCo 0.5. | **Rejected:** NaN at step 2. |
| 15 | 13:54 | maxCo 0.1. | Stable for 20 steps: the start-up transient triggers the failure. Adopted ramp: maxCo 0.1 to 100, 0.5 to 300, 1 to 600 (first order), then second order at maxCo 1. |
| 16 | 13:56 | Run script restarted segments from time 0 (OpenFOAM writes only on writeInterval). | Fixed: writeInterval 50, segment ends multiples of 50. OpenFOAM's bashrc also parsed the script's arguments; fixed. |
| 17 | 14:00 | Mesh family fixed: ratio about 1.31-1.33 per direction, y+ scaled with h. | Coarse 456,192 / medium 1,081,344 (cell-for-cell the size of the CFL3D L3 grid) / fine 2,444,904 cells. |
| 18 | 14:02 | Coarse ramp to 600 (first order), 600-900 second order maxCo 1. | Stable. maxCo 2 at 900: odd-even CD oscillation then NaN: **rejected maxCo 2.** |
| 19 | 14:10 | Post-processing: CL 0.255, CD 0.026 at 900; shocks smeared, suction plateau low. | |
| 20 | 14:11 | transonic yes from 900. | **Rejected:** CL 0.225, CD 0.037-0.039 oscillating. (Also needs DILU, not DIC: asymmetric matrix.) |
| 21 | 14:16 | Gradient limiter variants from 900, run concurrently at 6 ranks each: A cellMDLimited 0.5, B unlimited grad(U). | Both identical to 3 digits (CD 0.0256, CL 0.2535): limiter is not the cause. **Rejected as a lever.** |
| 22 | 14:22 | `forces` function object added. | Friction CD 0.0060 matches FUN3D (0.0054 on 0.96 M nodes, 0.0062 on 0.12 M); the excess is pressure drag (0.0196 vs 0.012-0.014), spread over the span, largest inboard. Point-interpolated wall shear in the VTK output gave a wrong friction split: scorer uses forces.dat. |
| 23 | 14:24 | rhoSimpleFoam restarted from the converged LTS state: SIMPLEC, then SIMPLE p 0.3. | **Rejected:** both diverge within 10 iterations. |
| 24 | 14:25 | Coarse continued 1200-2000+ (12 ranks). | CD shows a two-step limit cycle (0.0256 / 0.0283) at maxCo 1; CL steady. Reported as window mean and half-amplitude. Host shared: load 15-22 from other users, ranks at 60-70 % CPU. |
| 25 | 14:45 | Coarse reached 2500: CL 0.2510, CD 0.0269 (internal energy form). | |
| 26 | 14:46 | mapFields coarse to medium. | **Rejected:** serial mapFields stalled for 10 min in tet-decomposition point searches at the tip-TE cells; mapFieldsPar (mapNearest) segfaulted. Medium started from free stream with the ramp. |
| 27 | 14:58 | Found a set-up error: rhoPimpleFoam's internal-energy equation convects the pressure-work term with `div(phiv,p)`, which was first-order upwind (copied from the tutorial) while e and K were second order. Medium run stopped (still in its first-order phase). | Tested from coarse 2500, concurrently at 6 ranks each: E1 = `div(phiv,p)` second order; H = sensible-enthalpy form (no such term). After 400 steps: E1 CL 0.260 / CD 0.0240; H CL 0.260 / CD 0.0234. **Adopted H** in the template. |
| 28 | 15:06 | Medium (1,081,344 cells), enthalpy form: ramp to 400, second order to 1700. | 47.5 min wall on 12 ranks; no NaN. CL 0.2670, CD 0.0207 +/- 0.0012 (two-step cycle). |
| 29 | 15:56 | Coarse enthalpy case continued 2900-3500 on 12 ranks. | CL 0.2608, CD 0.0236 +/- 0.0014. |
| 30 | 15:58 | Fine mesh (2,444,904 cells) generated and converted but **not run**: about 85 min of solver time needed against about 35 min left of the 2.5 h budget. Two levels reported. | |
| 31 | 16:02 | Scored both levels; plots; scorecard. | Solver wall time, all runs including failed ones: about 111 min: 7,312 s summed over all runs, less 664 s that the two concurrent pairs (steps 21 and 27) put in the sum twice, gives 6,648 s = 110.8 min. |

### Decisions a person still has to take

- Whether the TMR set-up (M 0.84, Re 14.6 M on root chord) or the experiment's (M 0.8395, Re 11.72 M on MAC) is the comparison basis. Taken: TMR, because the NASA force reference uses it.
- Whether a CFD result with CD outside the 5 % target is published as a validation failure. (Medium mesh: CD +22 %.)
- Whether to spend about 1.5 h of solver time on the fine mesh, or first change the discretisation (odd-even CD cycle, pressure-based dissipation), since the two-level change in CD (-12 %) shows the meshes are not in the asymptotic range.
- Whether the committed NASA data files (attributed, NASA content generally not subject to copyright in the United States) satisfy the repository's reuse rule for third-party data.

## Reproduce

Run from this directory. These commands use the final enthalpy template on both grids.
The historical coarse run switched from internal energy at step 2500. Exact replay of
that restart is not established because the original restart fields are unavailable.

Thin near-wall cells can exceed the OpenFOAM v2606 aspect ratio threshold of 1,000.
The mesh step continues with a warning only when high aspect ratio is the sole failed
check. Inspect `log.checkMesh` and the `highAspectRatioCells` set before solving.

```bash
source /usr/lib/openfoam/openfoam2606/etc/bashrc     # any v2606 install
# 1. grid generator from the TMR grids page (wing_release_072319, see SOURCES.md)
gfortran -O2 -o hcf_wing hcf_wing_v5p0.f90
# 2. meshes (coarse, medium, fine): nr_gs, span, radial elements, y+
scripts/make_grid.sh ./hcf_wing om6_wing_section_sharp.dat L3c 12 36 132 1.75
scripts/make_grid.sh ./hcf_wing om6_wing_section_sharp.dat L2m 16 48 176 1.3125
scripts/make_grid.sh ./hcf_wing om6_wing_section_sharp.dat L1f 21 63 231 1.0
python3 -I scripts/ugrid2msh.py L3c/wing_strct.1.ugrid L3c/wing_strct.1.mapbc L3c/wing.msh
python3 -I scripts/ugrid2msh.py L2m/wing_strct.1.ugrid L2m/wing_strct.1.mapbc L2m/wing.msh
# 3. case, then LTS segments end:maxCo:order (ends are multiples of 50)
scripts/run_case.sh mesh cases/L3c "$PWD/L3c/wing.msh"
scripts/run_case.sh solve cases/L3c "100:0.1:1 300:0.5:1 600:1:1 3500:1:2" 12
scripts/run_case.sh mesh cases/L2m "$PWD/L2m/wing.msh"
scripts/run_case.sh solve cases/L2m "100:0.1:1 250:0.5:1 400:1:1 1700:1:2" 12
# 4. score and plot (needs numpy, matplotlib)
python3 -I scripts/postprocess.py score cases/L3c 3500 coarse.json
python3 -I scripts/postprocess.py score cases/L2m 1700 medium.json
python3 -I scripts/postprocess.py scorecard scorecard.json coarse:456192:coarse.json medium:1081344:medium.json
python3 -I scripts/postprocess.py plot plots "medium 1.08 M cells=cases/L2m:1700" "coarse 0.46 M cells=cases/L3c:3500"
python3 -I scripts/postprocess.py plot-convergence plots scorecard.json
```

Meshes (165 MB to 890 MB as text) and result trees are not committed.

## Files

- `case_template/`: OpenFOAM dictionaries; `flowConditions` holds the free stream and reference values.
- `scripts/`: grid generation, conversion, run and scoring scripts.
- `data/`: TMR experimental Cp and NASA SA-neg forces, unchanged ([SOURCES.md](SOURCES.md)).
- `scorecard.json`: measured values per mesh level, reference, errors and mesh-convergence figures.
- `cp_stations.png`: Cp at the seven stations, coarse and medium meshes against the experiment.
- `forces_vs_h.png`: CL and CD against h for this run and NASA's SA-neg grid families.
- Tests: `tests/benchmarks/test_onera_m6_scoring.py` pins the scoring definitions and the reference values.

## Continual improvement

- Run the CFD acceptance gate of #5909 on this case once it merges (balance closure, GCI, V&V 20 error).
- Add a density-based or flux-difference solver to the chain (for example HiSA for OpenFOAM, or SU2) and compare it with the pressure-based result on the same meshes.
- Smooth or re-block the rounded-tip trailing-edge cells of the generated grid, so that GAMG and higher maxCo work and the CD cycle goes.
- Keep the step log format: every rejected mesh or set-up is recorded with its cause, so the next agent run starts from the corrected template.
