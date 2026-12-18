# REEF3D 26.12: desk study and two benchmarks

**Answer.** REEF3D 26.12 is worth a trial as a second free-surface solver for wave tanks and wave loads on fixed piles.
Forced tank sloshing can be tested too, but without mesh refinement: in 26.12 the refined patches never receive the tank motion, and REEF3D does not warn about it.
The two benchmarks are:

- **A. Regular wave on a vertical cylinder.** The published answer is a measured force of 30.3 N. The MacCamy-Fuchs function in digitalmodel gives 31.4 N and the Morison function 30.5 N.
- **B. Sloshing in a rectangular tank.** The published answers are the linear natural frequency and the SPHERIC Test 10 impact pressures.

This note covers steps 1 and 2 of issue #4811. Nothing was installed, built or run.
The exact inputs are in [`reef3d-benchmarks/`](reef3d-benchmarks/benchmarks.yml).
Steps 3 and 4 wait for the owner's yes to install REEF3D on an owned Linux machine.

## What was read

| Source | Version |
|---|---|
| [REEF3D](https://github.com/REEF3D/REEF3D/tree/26.12) user guide, tutorials, regression cases, parts of the source | tag 26.12, `43fd6aa`, 16 Dec 2026 |
| [DIVEMesh](https://github.com/REEF3D/DIVEMesh/tree/26.12) user guide and input reader | tag 26.12, `7200250` |
| [LAGOON](https://github.com/REEF3D/LAGOON) README and user guide | `main`, `a0fd3c5`, 1.0 release candidate |

REEF3D, DIVEMesh and the LAGOON application are GPL-3.0 (the `lagoon-format` package is MIT).
They would run as separate programs through input files.
No REEF3D code or input file is copied here. The decks were written from the command references.

## The models

| Module | Solves | Free surface | Fixed structure | Use here |
|---|---|---|---|---|
| CFD (`A 10 6`) | 3D two-phase Navier-Stokes | Level set by default, can overturn | Solids from DIVEMesh; force from surface pressure (`P 81`) | Loads near a structure, impact, sloshing, scour |
| NHFLOW (`A 10 5`) | 3D non-hydrostatic flow on a sigma grid | Single-valued | Fixed cylinders and bodies, `P 81` | Nearshore waves; a cheaper load check |
| FNPF (`A 10 3`) | Fully nonlinear potential flow | Single-valued, breaking is modelled | None; `P 85` applies Morison to the computed wave | Long wave fields, and waves fed into CFD |
| SFLOW (`A 10 2`) | Depth-averaged flow | Single-valued | Depth-averaged only | Rivers, tides, long waves; little use here |

What is new in 26.12:

- **Mesh refinement (REEFAMR)** is in all four modules. Each level halves the cell size. In CFD, patches follow boxes (`G 15`), the free surface (`G 24`), solids (`G 25`) or vorticity (`G 26`).
- **REEFMG** is the default pressure solver and HYPRE is optional. The guide gives no timing against HYPRE, so "much faster" is not shown there.
- **LAGOON** output is the default (`P 18 1`). Set `P 18 0` for ParaView files. With a moving tank no LAGOON store is written.

## Input format

A case is a folder with two text files. Each line is a letter, a number and values, and everything after `/` is a comment.

1. `control.txt` is read by `DiveMESH`: boundary types (`C`), domain and cells (`B`), solids (`S`), ranks (`M 10`).
2. `ctrl.txt` is read by `REEF3D`: module (`A`), waves (`B`), numerics (`D`, `F`, `N`), refinement (`G`), output (`P`), fluid (`W`).
3. Run `DiveMESH`, then `mpirun -n <M 10> REEF3D`. Time series come out as text files.

Two traps matter for any tool that writes these files:

- An unknown command is ignored without a warning, so a typing error looks like a successful run.
- `M 10` must be the same in both files and in the `mpirun` command.

The default build needs a C++ compiler, OpenMPI and zlib, with make or CMake.

## Validation cases they publish

The main tutorials, and what the guide compares them with:

| Case in `Tutorials/` | Compared with | Interest here |
|---|---|---|
| CFD 11_14 non-breaking wave forces | Measured force and gauge files in the folder (Chen et al. 2014) | **Benchmark A** |
| CFD 11_15 breaking wave forces | Measured force and gauge files (large flume, Hannover) | Slamming on a monopile, later |
| CFD 11_10, NHFLOW 2, FNPF 9_2 submerged bar | Beji and Battjes (1993) | Wave propagation |
| CFD 11_11 and 11_12 plunging breakers | Ting and Kirby (1995) | Breaking waves |
| CFD 11_13 shoaling over a bar | Boers case | Irregular waves |
| CFD 11_1 and 11_2 dam break | No measurement in the guide | Close to the existing dam-break and impact cases |
| CFD 11_16 sphere heave decay | No measurement in the guide | Floating bodies |
| CFD 11_17 and 11_18 abutment and pier scour | No measurement in the guide | Scour around piles |

- There is **no sloshing tutorial and no green-water tutorial**. The sloshing regression cases are short free-surface checks, not comparisons with measurements.
- A search found papers on REEF3D for a rotating rectangular tank (Grotle et al., [OMAE2016-54533](https://doi.org/10.1115/omae2016-54533) and a [2018 paper](https://hdl.handle.net/11250/2580997)). The full texts could not be opened, so no number from them is used.
- The large `Regression/` folder compares one build with another. It points to a `Validation/` folder that is not in the public repository.

## Where it fits

| Case | Verdict |
|---|---|
| Numerical wave tank | Good fit: FNPF for the wave field, CFD near the structure, with built-in coupling |
| Load on a pile or monopile | Good fit: benchmark A |
| Scour around a pile | Possible: a sediment model and two tutorials, but no comparison with tests in the guide. CFD refinement excludes the standard sediment model |
| Sloshing in a rectangular tank | Test it: benchmark B, without refinement for forced motion |
| Synthetic L-tank with perforated members | Later: the solids would need an STL file, and there is no published answer to grade against |
| Green water | Possible in CFD, but nothing published in the tutorials |
| Ship resistance at forward speed | No change: stays on OpenFOAM |

## Limits found in the 26.12 source

These come from reading the source, not from a run. Each needs a short check when REEF3D is installed.

1. **A moving tank does not work with refinement in CFD.** The tank commands (`B 180` to `B 192`) change gravity on the base grid only. The refined patches use a different flow object that keeps gravity fixed, and the scope check for `G 1` does not refuse the combination.
2. **The rotating-tank forcing has no Coriolis term.** It has gravity, angular acceleration and the centrifugal term. At 4 degrees of roll and flow of 1 m/s the missing term is about 5 % of gravity.
3. **Do not use NHFLOW for forced roll.** Its angular-acceleration term has the opposite sign to the one in CFD.
4. **Forces can be wrong where a patch edge crosses a body.** One regression case reports an error of 8 % of the buoyancy and fixes it with `P 93 1`. The 26.12 source does not read `P 93`, so the command does nothing. Benchmark A keeps the whole wetted cylinder inside the finest level.
5. **Some refinement commands are not in the guide** (`G 8`, `G 9`, `G 17`, `G 28`, `G 29`). The decks do not use them.
6. **The sloshing force output (`P 101`) uses the cell size squared as face area.** It is right only for cube-shaped cells, so the benchmark B cells are near cubes.

## What digitalmodel already has

| Item | Where | State |
|---|---|---|
| MacCamy-Fuchs force and phase, Morison inertia force | `solvers/openfoam/validation/maccamy_fuchs.py` | Ready; used for benchmark A |
| OpenFOAM cylinder case at ka = 0.955 | [`docs/api/cfd/cases/maccamy_fuchs/`](../../api/cfd/cases/maccamy_fuchs/README.md) | Solved: 12.12 N against 12.55 N. The run stopped early at 15.4 s because of run-up at the cylinder |
| Natural sloshing periods | `hydrodynamics/sloshing.py` | Ready; used for benchmark B |
| OpenFOAM free decay, 1 m tank, 0.3 m fill | [`sloshing-convergence.json`](../../api/cfd/sloshing-convergence.json) | Solved: 0.7557 Hz against 0.7581 Hz on 80 by 80 cells, 343 s |
| OpenFOAM SPHERIC Test 10, water | [`sloshing-spheric.json`](../../api/cfd/sloshing-spheric.json) | Solved, but see the first gap below |
| Synthetic L-tank | `examples/cfd/synthetic_l_tank/input.yml` | Checks the mesh path only: 0.3 s of motion, marked "no engineering claim" |
| `openfoam_run_batch` | `workflows/openfoam_run_batch.py` | Runs OpenFOAM only. It cannot start REEF3D |

Three gaps to close in step 3:

- **The stored SPHERIC comparison is not like for like.** Its "first peak" of 4,688 Pa is the highest pressure on either wall over six cycles, and it is on the right wall. The published 3,710 Pa is the first peak at Sensor 1 on the left wall. The highest value on the left wall in that run is 2,923 Pa.
- **The cylinder analysis has a fixed gauge window** (`MF_INCIDENT_SPLIT_X`, 2.0 to 3.2 m). It must become a setting before benchmark A can be graded in OpenFOAM.
- **The cylinder README gives a 10 m tank with the cylinder at 6.0 m.** The code and the solved run use 6 m and 3.5 m.

A REEF3D runner should wait until benchmark A has passed. It can then reuse the result tables of `openfoam_run_batch`.

## Benchmark A: regular wave on a vertical cylinder

**Case.** H = 0.07 m, T = 1.22 s, depth 0.505 m, diameter 0.25 m, cylinder 7.5 m from the inlet. This is case R1 of Chen et al. (2014), tested at DHI, and REEF3D tutorial 11_14.

**Why this one.**

- It has a measured force, a closed-form answer, a REEF3D result and an OpenFOAM result, all published.
- The existing digitalmodel case at ka = 0.955 has a wave of only 0.03 m, so the same cells per wave height would need a much larger grid.
- Its weak point: MacCamy-Fuchs and Morison differ by only 3 % here, so it cannot tell them apart. Run the ka = 0.955 case next, where they differ by 28 %.

| Reference | Force amplitude |
|---|---|
| Measured, first harmonic | 30.3 N at a gauge wave height of 0.0711 m, or 426 N per metre of wave height |
| MacCamy-Fuchs at H = 0.07 m | 31.41 N, or 449 N per metre; force leads velocity by 83.9 degrees |
| Morison inertia, Cm = 2 | 30.50 N |

The measured value is a fit made for this note to the data file in the tutorial folder. The paper shows forces only as plots.

| Run | Base cells | Finest cell | Refinement |
|---|---|---|---|
| `coarse` | 672,000 | 50 x 50 x 25 mm | None |
| `amr` | 672,000, plus about 1.0 million refined | 25 x 25 x 12.6 mm | One level: surface band and cylinder |
| `fine` | 5,376,000 | 25 x 25 x 12.6 mm | None |

`amr` against `fine` shows what refinement costs in accuracy and saves in time.
The same case for OpenFOAM is the `openfoam_twin` block in `benchmarks.yml`, and the existing builder accepts it.
For scale, Chen et al. report 11.3 hours on 8 cores for 24.5 wave periods with 2.04 million cells in OpenFOAM 2.1.

**Pass, over eight wave periods from 12 s:**

- force per metre of wave height within 10 % of the measurement;
- force within 15 % of MacCamy-Fuchs at the wave height the run produced, and phase within 15 degrees (the existing gates);
- `amr` within 3 % of `fine`;
- inline force below 0.3 N before the wave arrives, which checks the patch edges.

## Benchmark B: sloshing in a rectangular tank

**Why a rectangular tank and not the L-tank.** No published answer exists for the L-tank. Test 10 is the same physics (a part-filled tank in forced roll), has public data and is already in the OpenFOAM suite.

**B1, free decay (with and without refinement).** A 1.0 m tank filled to 0.30 m starts with a tilted surface.

- Reference: 0.7581 Hz from linear theory.
- Pass: frequency within 1 %, and `amr` within 0.5 % of `fine`.

**B2, forced roll (no refinement).** SPHERIC Test 10, lateral impact: tank 0.9 x 0.508 m, fill 0.093 m, roll about the middle of the floor, pressure at Sensor 1 on the left wall.

| | Water | Oil |
|---|---|---|
| Roll fitted to the recorded angle | 3.988 deg, 1.6365 s | 3.991 deg, 1.5407 s |
| First peak, mean and standard deviation of 102 tests | 37.1 ± 7.3 mbar | 6.86 ± 0.16 mbar |
| Time of the first peak in the run | 2.204 s | 2.258 s |
| Pass: first peak | 22.5 to 51.7 mbar | 6.18 to 7.55 mbar |
| Pass: time of the first peak | within 0.05 s | within 0.05 s |

- **Grade on oil.** Its first peak varies by 2 % between tests; water varies by 20 %. Water is kept because the stored OpenFOAM run used it.
- **Use the recorded motion, not the nominal one.** The test document gives 1.6295 s for water, but the recorded angle has a period of 1.6365 s.
- **Shift the time.** The real tank starts smoothly, while REEF3D starts a pure sine at once. Subtracting 0.1705 s (water) or 0.1725 s (oil) from the test time lines them up. The remaining difference is up to 0.5 degrees at the start and about 0.03 degrees after the first cycle.
- The model is 2D. The test tank was 62 mm wide.
- Rerun OpenFOAM with the same fitted motion, for water and oil. The stored run used 4.0 degrees and 1.630 s.

All pass limits are project choices, not published tolerances.

## Next steps

1. Owner: approve installing REEF3D and DIVEMesh 26.12 on one owned Linux machine. LAGOON is optional, because every graded result is a text file.
2. Run B1 first. It is 2D and small, and it shows whether the build and refinement work.
3. Run A (`coarse`, `amr`, `fine`), then B2. Record run time, cores and the answers.
4. Run the OpenFOAM twins on the same machine, then write the "when to use which" note.

## References

- Chen, L.F., Zang, J., Hillis, A.J., Morgan, G.C.J., Plummer, A.R. (2014). Numerical investigation of wave-structure interaction using OpenFOAM. *Ocean Engineering* 88, 91-109. [doi:10.1016/j.oceaneng.2014.06.003](https://doi.org/10.1016/j.oceaneng.2014.06.003)
- MacCamy, R.C., Fuchs, R.A. (1954). *Wave Forces on Piles: A Diffraction Theory*. Beach Erosion Board, TM-69.
- Souto-Iglesias, A., Botia-Vera, E. *SPHERIC benchmark test case 10*. [spheric-sph.org/tests/test-10](https://spheric-sph.org/tests/test-10)
- Delorme, L., Colagrossi, A., Souto-Iglesias, A., Zamora-Rodríguez, R., Botia-Vera, E. (2009). A set of canonical problems in sloshing, Part I. *Ocean Engineering* 36(2), 168-178.
- Souto-Iglesias, A., Botia-Vera, E., Bulian, G. (2011). Repeatability and two-dimensionality of model scale sloshing impacts. ISOPE.
- Botia-Vera, E., Souto-Iglesias, A., Bulian, G., Lobovský, L. (2010). Three SPH novel benchmark test cases for free surface flows. 5th ERCOFTAC SPHERIC workshop.
