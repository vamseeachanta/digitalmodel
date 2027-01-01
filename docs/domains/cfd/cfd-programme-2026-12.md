# CFD programme: tools, machines, life cycle and first ten runs

**Answer.** Run the programme on OpenFOAM, on the machines already owned, and buy no commercial licence now. The evidence does not show commercial codes to be more accurate on these case types; set-up and validation decide accuracy. Chip cooling and data-center airflow are the new capability. Ten runs, about 150 solver-hours in total and nearly all on one machine (M3), take them from first cases to benchmarked methods. Two of the ten use published OpenFOAM cases with measured data under an open licence.

As of 18 December 2026. Case matrix: [cfd-programme-2026-12-cases.yaml](cfd-programme-2026-12-cases.yaml). Run hours are planning estimates, good to about a factor of two, unless marked *measured*.

## Executive summary

1. **Commercial or open source.**
   - In the one blind workshop with a per-code breakdown found, mean propeller thrust error was 2.7 % for OpenFOAM, 1.8 % for Fluent, 3.0 % for STAR-CCM+ and 1.2 % for CFX (one entry). Groups using the same code differed as much as the codes did [1].
   - A commercial seat costs roughly $12 000 to $35 000 a year for the tools with a price found in public (Table 2). OpenFOAM costs nothing per seat or core.
   - The cost of open source is the loss of vendor support, easier meshing of complex CAD and, for electronics, libraries of chip-package and fan models.
2. **When to pay.** Rent a commercial tool by the hour or month only if a client names the code, or if a job needs vendor chip-package models. That is an owner decision.
3. **Machines.** M3 does the main runs, M2 takes independent benchmarks up to about 6 million cells, and M4 takes small cases of under two hours. M1 stays on its hull study. M3's limit is about 30 million cells for a steady run.
4. **GPUs.** GPU acceleration of OpenFOAM is real but young. It entered the main release only in v2612 (16 December 2026) and suits shared-memory chips such as M3 better than the separate cards in M4. Do not plan on it yet. The RTX 3090 cards pay off for lattice-Boltzmann airflow and for post-processing.
5. **A licence trap.** FluidX3D, the best-known GPU lattice-Boltzmann code, forbids commercial use. Use XLB (Apache-2.0), OpenLB (GPL-2.0) or waLBerla (GPL-3.0) instead.
6. **What exists already.** Hull, wave and sloshing cases are the mature part. Draft PR #4745 holds first runs of a cold plate, a data-center pod, an engine room and a subsea vessel. None of the four has been compared with detailed measurements.
7. **What is missing.** Heat-transfer cases cannot be set up from YAML, there is no cooling geometry or multi-region mesh gate, no heat-balance stop rule, and no list of which case class has a passed benchmark. Nine issues cover the gaps (Table 9).
8. **Main limit.** No open measured data was found for a high-power hall or a production cold plate. Those results stay "screening" until a vendor curve or site data is available.

## 1. Basis

### 1.1 Machines

| Class | Hardware | Free disk | State | [Rerun-rules](rerun-rules.md) class |
|---|---|---:|---|---|
| M1 | 2 × Xeon E5-2630 v3, 16 cores, 31 GB | 51 GB | Busy: hull grid study on 12 cores | C |
| M2 | Same as M1 | 155 GB | Free; GPU driver not working | C |
| M3 | NVIDIA GB10, 20 Arm cores, 121 GB unified memory | 638 GB | Free | B |
| M4 | Threadripper PRO 3955WX, 8 threads visible, 62 GB, 2 × RTX 3090 24 GB | 60 GB | Shared with other work | D |

Table 1. Linux machines, all with OpenFOAM v2606. A client-managed Windows workstation exists and is treated as unavailable.

### 1.2 Lessons from earlier runs that shape the plan

- **Fix the partition.** Identical cases have differed by up to 2.5 % because the scotch decomposition changed between runs. A smaller difference between two designs means nothing unless both used the same partition.
- **Judge the parts, not only the total.** A steady free-surface solution can settle in two states with the same total but different friction and pressure. The same check for cooling is the heat path: chip, interface layer, base, fins and coolant.
- **Use coarse grids to order the work, not to choose a design.**
- **Test the turbulence model early.** It moved hull resistance by 15.7 %, more than any other setting.

## 2. Commercial against open source

### 2.1 Commercial tools

| Tool | Licence cost | Basis of the price | Strong for | Weak for this programme |
|---|---|---|---|---|
| Ansys Fluent / CFX | About $22 000 per seat-year (range $14 000 to $32 000), 4 cores; a 32-core pack adds about $12 500 a year | Third-party estimates; no list price is published [1][2] | Widest physics; mature meshing; GPU solver covers conjugate heat transfer [3] | Cost rises with cores |
| Simcenter STAR-CCM+ | $17 847.50 per seat-year; or about $22 per hour on demand, unlimited cores and GPUs | Government contract 2025-26; third-party figure [1]; terms [4] | Hulls, free surface, one tool from CAD to report | Hourly pool expires after 12 months |
| COMSOL with CFD module | About $11 700 to $13 300 per year | Converted from a Czech price list [1] | Coupled physics at small scale | Large turbulent flows |
| SimScale (cloud) | Free plan with 2 000 core-hours and 10 simulations, for testing and learning; paid plans on quote | Vendor page [5] | Quick start in a browser. Its heat-sink and data-center validation pages state "Tool Type: OpenFOAM" [6][7] | Data leaves the owned machines; pay per core-hour |
| Simcenter Flotherm | Quote only | Reseller page [8] | Chip-package models, board import, fan and heat-sink libraries | General flows |
| Celsius EC Solver (was 6SigmaET); 6SigmaDCX for halls | "Starting price" £25 000 for Celsius EC; period not stated; none found for the hall tool | Software directory [9], not a vendor quote | Equipment and hall libraries | As above |

Table 2. Commercial tools. Every price is approximate; get a quote before any decision.

### 2.2 Open-source tools

| Tool | Licence | Use it for | GPU | Fit for text-file, AI-driven work | Decision |
|---|---|---|---|---|---|
| OpenFOAM v2606 / v2612 (ESI) | GPL-3.0 | All case classes here | In the main release from v2612 [10] | Best: every case is a text folder | **Main tool.** Stay on v2606 for the first ten runs |
| OpenFOAM 14 (Foundation, July 2026) [11] | GPL-3.0 | Same; different solver names and inputs | Not found in the release page | Good, but cases do not transfer directly | Reference only; do not mix the two lines |
| REEF3D 26.12 | GPL-3.0 | Wave tanks, wave loads, sloshing | Not checked | Good (text input) | Trial under #4811 |
| SU2 | LGPL-2.1 | External aero, shape optimisation; has conjugate heat-transfer tutorials [12] | Experimental linear solver only | Good | Second code for heat-sink cross-checks |
| code_saturne + SYRTHES | GPL-2.0 (code_saturne) | Buildings, plant, solid-fluid heat transfer | Not confirmed | Fair (XML and C) | Watch |
| Basilisk | GPL | Droplets, breaking waves, adaptive grids | Not checked | Fair (own C dialect) | Watch |
| Nek5000 / NekRS | BSD-3-Clause style | Very accurate reference runs in simple shapes; conjugate heat transfer | Yes, designed for it | Fair; needs all-hexahedral meshes | Later, for reference data |
| XLB; OpenLB; waLBerla (lattice-Boltzmann) | Apache-2.0; GPL-2.0; GPL-3.0 | Unsteady airflow round buildings and in rooms | XLB: yes [13] | XLB is Python | Trial XLB on M4 after WL-01 |
| FluidX3D | Own licence: **no commercial or military use** [14] | | Yes | | **Do not use** |
| PhysicsNeMo (was Modulus) | Apache-2.0 | Surrogates trained on in-house runs; has a data-center example | Yes; that example needs 80 GB of GPU memory [15] | Python | After about 50 finished runs of one case family |

Table 3. Open-source tools. Licences were read from each project's repository on 18 December 2026, except Basilisk (from papers that use it).

### 2.3 Accuracy evidence

| Case type | Evidence | Reading |
|---|---|---|
| Propeller, 19 blind entries | Mean thrust error: OpenFOAM 2.7 %, Fluent 1.8 %, STAR-CCM+ 3.0 %, CFX 1.2 % (one entry) [1] | No clear winner; best single entry used OpenFOAM |
| Ship resistance, 113 hulls | 95 % error band: STAR-CCM+ -2.64 to +2.32 %; OpenFOAM -1.82 to +1.87 % [1], abstract only | Equal |
| Submarine drag | Fluent and OpenFOAM up to 15 % apart, unexplained [1], abstract only | The main warning: cross-check a new class |
| Heat sink in air | OpenFOAM-based cloud tool within 1.2 % of measured resistance at five air speeds; 3.9 and 9.2 % off at the two highest [6] | Good, but vendor-published |
| Server room, 4 racks | OpenFOAM mean error 0.56 and 0.47 K, maximum 1.1 and 1.6 K [16] | Good at low power (2 kW) |
| Server room, 10 racks | CFX: the k-epsilon model misses low-speed regions; a Reynolds-stress model did as well as a far costlier one [17] | The turbulence model matters more than the code |

Table 4. Published accuracy by case type.

A desktop run of the same propeller by an AI agent read thrust 4.8 to 17 % low. A finer mesh did not help; the authors blame near-wall treatment and the fully turbulent assumption [1]. An AI can write a plausible case that is wrong, so the benchmark step in this programme is not optional.

## 3. Case classes and what each needs

| Class | Solver and model | Cells (million) | Memory, solver | Hours on M2 / M3 / M4, one run | Benchmark |
|---|---|---|---|---|---|
| Hull resistance, free surface | interFoam with local time stepping; k-omega SST; half domain | 1 to 6 | 2 to 12 GB | 3 M cells, 10 000 iterations: 48 / 11 / 27 | DTCHull, then KCS |
| Propeller | simpleFoam with a rotating zone; then a transition model | 3 to 6 | 5 to 9 GB | 3.7 M, 2 000 iterations: 8 / 2 / 4 per advance ratio | Potsdam propeller (PPTC) |
| Wave loads | interFoam, wave generation and absorption | 1 to 4 | 2 to 8 GB | 2 M, 12 000 steps: 43 / 10 / 23 | MacCamy-Fuchs cylinder |
| Sloshing | interFoam, prescribed motion | 0.01 (2-D) to 2 | up to 4 GB | 2 M, 20 000 steps: 71 / 16 / 39 | SPHERIC Test 10; linear theory |
| Cold plate | chtMultiRegionSimpleFoam; laminar liquid; interface layer as a thin region or contact resistance; porous fin block in larger models | 0.3 to 6 | 1 to 15 GB | 2.7 M, 4 000 iterations: 7.5 / 1.8 / 3.8 | Qu and Mudawar micro-channels |
| Air-cooled heat sink | chtMultiRegionSimpleFoam; k-omega SST; surface radiation when air speed is low | 0.6 to 5 | 2 to 12 GB | 4.8 M, 4 000 iterations: 13 / 3.2 / 6.7 | Ventola plate-fin heat sink |
| Immersion cooling | Same solver; Boussinesq; viscosity varies with temperature; thin thermal layers (Pr above 100) | 1 to 4 | 3 to 10 GB | 4 M, 8 000 iterations: 22 / 5.3 / 11 | Cold plate in EC-100, University of Texas at Arlington [18] |
| Data-center hall | buoyantSimpleFoam; racks as black boxes (flow and heat) or porous blocks; CRAH units as flow and temperature boundaries; perforated tiles as porous jumps | 1 to 12 | 2 to 24 GB | 6 M, 6 000 iterations: 50 / 12 / 25 | Kuzay four-rack room; Wibron ten-rack module |
| Engine room | buoyantSimpleFoam; view-factor radiation (air is transparent); engines as heat-flux surfaces | 0.2 to 3 | up to 5 GB | 2.3 M, 6 000 iterations: 19 / 4.6 / 9.6 | Annex 20 room, then ISO 8861 hand calculation |
| Subsea enclosure | Gas inside: buoyantSimpleFoam; wall and sea: chtMultiRegionSimpleFoam, wall-resolved outside | 0.1 to 8 | up to 16 GB | 8 M, 6 000 iterations: 67 / 16 / 33 | Kuehn and Goldstein annulus |
| Wind on topsides | simpleFoam; atmospheric boundary layer; porous blocks for dense piping; 12 directions | 2 to 8 | 3 to 12 GB | 8 M, 4 000 iterations: 36 / 8.9 / 18 per direction | Silsoe 6 m cube |

Table 5. Case classes. Hours = cells × iterations × rate (Table 6). Grid triplets and full condition counts are in the case matrix.

Choices that decide the answer:

- **Boussinesq or variable density.** Boussinesq is adequate while the temperature spread is small against absolute temperature (limit used here: 30 K in air). Use variable density for engine rooms and hot aisles above that.
- **Steady or transient.** Start steady. Go transient when monitored values oscillate without settling, as happened in the wake of the subsea vessel case (draft PR #4745).
- **Porous blocks** need a resolved model or a measured pressure curve behind them. Run HT-06 produces the first one.
- **Radiation.** Ignore it for liquid cooling. Include it for passive heat sinks and engine rooms. The ray-based model diverged in the engine-room case, so use view factors.
- **Near the wall.** With wall functions keep y+ at 30 to 100. For liquids with a high Prandtl number, resolve the wall: wall functions put the subsea hull coefficient 37 % above the flat-plate value.

## 4. Compute plan

### 4.1 Speed of each machine

| Solver type | M1, M2 | M3 | M4 | Basis |
|---|---:|---:|---:|---|
| Free surface, local time stepping | 5.8 | 1.3 | 3.2 | *Measured* at about 6 M cells: 5.4 to 6.1; 1.0 to 1.6; 2.9 to 3.5 |
| Steady single phase | 4.0 | 1.0 | 2.0 | *Measured* near 3.9 M cells on the M2 class (2.0 to 4.4) and an 8-core x86 machine (2.0); M3 scaled |
| Steady with buoyancy | 5.0 | 1.2 | 2.5 | Estimate: single phase × 1.2. *Measured* on M4 at 0.12 to 0.20 M cells: 0.72 to 0.78 |
| Steady conjugate heat transfer | 2.5 | 0.6 | 1.25 | Estimate: half of the row above. *Measured* on M4 at 0.24 M cells: 0.20 |
| Transient with buoyancy, per step | 20 | 4.5 | 9.3 | *Measured* on M4 (42 000 cells); others scaled |

Table 6. Planning rates in microseconds of wall time per cell and iteration, whole machine. Sources: [rerun rules](rerun-rules.md) Table 2, [run_cost_benchmarks.yml](../../../src/digitalmodel/solvers/openfoam/data/run_cost_benchmarks.yml) and the run manifests in draft PR #4745. Small meshes fit in cache and run faster, so do not scale them up.

### 4.2 Who runs what

| Machine | Runs | Ranks | Largest steady case | Memory limit |
|---|---|---:|---|---|
| M3 | All main studies: cold plates, heat sinks, halls, wind, KCS | 20 | About 30 M cells (60 h at 6 000 iterations) | 121 GB |
| M2 | Duisburg hull triplet; independent benchmarks; meshing and post-processing | 16 | About 6 M cells | 31 GB; meshing sets the limit |
| M4 | Cases under about 0.5 M cells and 2 h; GPU trials; rendering | 6 | About 3 M cells | 62 GB, but only 60 GB of disk |
| M1 | Nothing new until the hull study ends; then as M2 | 16 | As M2 | 31 GB; 51 GB of disk |

Table 7. Assignment. A study stays on one machine from its benchmark to its last run. One run at a time per machine, on physical cores.

**Memory.** Plan 2 GB per million cells for a steady solver and 2.5 GB for conjugate heat transfer. The repository lane notes give 1.5 to 2 GB for free-surface runs; users report 0.6 to 4 GB [19]. Allow 4 GB per million cells for snappyHexMesh (estimate) and record the peak of each first run.

### 4.3 Is GPU acceleration real for OpenFOAM?

| Route | What is shown | Verdict for this programme |
|---|---|---|
| Pressure solver only (AmgX through PETSc4FOAM) | NVIDIA reported up to 9 times on the pressure solve, one A100 against a CPU server node [20]. If pressure is 60 % of the run, the whole run gains only 2.1 times (arithmetic) | Not worth the build effort on M4 |
| GPU code in the v2612 main release | Linear solvers, field algebra and most discretisation; tested on AMD MI300A and NVIDIA. Better support for separate cards is listed as future work [10] | The route to watch, on M3 |
| The C++ method behind that class of port | 2.25 to 11.1 times on matrix assembly for a simple diffusion solver; small meshes can run slower than the CPU [21] | Not evidence for the solvers used here |

Table 8. GPU routes for OpenFOAM.

On M3 the CPU and GPU share one memory of 273 GB/s [22]. OpenFOAM is limited by memory speed, so expect perhaps 1 to 3 times there (estimate). Test it once, on HT-05, after v2612 packages arrive in January 2027 and the owner agrees to the install.

**Where the GPUs pay off.**

- **Lattice-Boltzmann airflow on M4.** One 24 GB card holds about 150 million nodes in single precision (arithmetic: 19 directions, two copies, 152 bytes a node). Good for gusts round a topside and unsteady room air. Not for conjugate heat transfer until benchmarked.
- **Surrogates.** PhysicsNeMo's data-center example needs 80 GB of GPU memory, which only M3 has. A surrogate repeats the errors of the runs it learns from, so it comes after validation.
- **Pictures and animations** on either GPU machine.

### 4.4 When to rent cloud

Rent only when one of these is true:

- the mesh is above about 30 million cells;
- one run would hold M3 for more than three days;
- a set of ten or more runs has a deadline M3 cannot meet.

A 192-core AWS machine (hpc7a.96xlarge) is listed at about $7.20 to $9.08 an hour, by source and region [23]. A 30 million-cell steady run would take about 32 hours there, or $230 to $290 (estimate, scaled by memory bandwidth from M2). Spending is an owner decision. The scripts for a temporary remote machine are issue #1179.

## 5. The life cycle, end to end

| Step | Open tools | digitalmodel has | Missing | Issue |
|---|---|---|---|---|
| 1. Geometry | build123d, CadQuery (both Apache-2.0), FreeCAD (LGPL-2.1) | Hull library, tank fixtures, one build123d script | Cold plates, heat sinks, racks and halls with named faces | #4829 |
| 2. Clean-up and meshing | snappyHexMesh, cfMesh, Gmsh, Salome | Gmsh module and bridge, hull refinement and layer checks. Mesh study in draft PR #4746 favours hex-dominant meshes | Several regions, interface checks, systematic grid families | #4830 |
| 3. Case set-up from YAML | foamlib (GPL-3.0, call it only) | `case_definition.py` and contracts for interFoam, pimpleFoam, simpleFoam | All heat-transfer solvers, porous zones, racks, radiation | #4831 |
| 4. Run and decompose | OpenFOAM tools, Open MPI | `openfoam_run_batch`, `rerun_case.sh`, warm start | A stored partition, so runs can be compared | #4832 |
| 5. Monitor and stop | Function objects | Force settling and convergence audit for hulls | Heat balance and per-component stop rule | #4833 |
| 6. Post-process | ParaView (BSD-3-Clause), PyVista (MIT), LAGOON (GPL-3.0, for REEF3D) | VTK export, force, wave and pressure reduction | Scripted figures for every class | #3861 (already open) |
| 7. Verify and validate | Repository code | Three-grid GCI; eleven benchmark case folders, mostly marine | Registry by class; uncertainty beyond three grids | #4834, #4835 |
| 8. Report | Repository builders | One builder per study | One report from the run records | #4836 |
| 9. Archive | Git, compressed archives | Run manifest and small results archive | Index, retention rule, restore test | #4837 |

Table 9. Life cycle: tools, what exists and what is missing. The whole-pipeline issue is #155, run-cost modelling is #1439 and cloud burst is #1179.

### 5.1 Rules for every study

1. **Benchmark first.** No result from a new class until its benchmark in Table 5 has passed on the same version, machine class and settings.
2. **Read y+ from the solved field** on every wall that matters.
3. **Three grids at least,** refined by the same factor, at one representative condition. State the uncertainty, or say that the grids did not converge.
4. **Stop on settled quantities.** Residuals down three orders, every monitored value flat over two windows, heat balance within 1 %.
5. **Compare like with like.** Same partition, same patches, same reference temperature.
6. **Report the parts behind every ratio or total.**
7. **Re-run the leading designs on a finer grid** before choosing one.

Rules 1 to 3 and 5 to 7 follow the seven-point practice in [1]; rule 4 adds the heat balance.

### 5.2 Benchmarks for heat transfer and airflow

| Benchmark | What it proves | Data access |
|---|---|---|
| de Vahl Davis heated cavity | Laminar buoyancy, grid order | Published tables. Done in draft PR #4746: within 1.71 % |
| Betts and Bokhari tall cavity, Ra 0.86 × 10⁶ | Turbulent buoyancy | ERCOFTAC case 79; OpenFOAM ships the case [24] |
| Saitoh hot-water pipe | Heat passing between fluid and solid | OpenFOAM cases on Zenodo, CC BY 4.0 [25]. The source reports 2.4 % error at about 0.55 M cells [26] |
| Qu and Mudawar copper micro-channels | Cold plate: pressure drop and wall temperature | Paper online; values read from figures [27] |
| Ventola plate-fin heat sink | Air-cooled heat sink | Open-access paper [28]; table in [6] |
| Nielsen Annex 20 room | Room air and choice of turbulence model | cfd-benchmarks.com [29] |
| Kuzay four-rack room | Racks, cooler and containment | OpenFOAM cases and sensor data on Zenodo, CC BY 4.0 [16] |
| Wibron ten-rack module | Rack rows and coolers | Open-access paper; probe positions from figures [17] |
| Kuehn and Goldstein annulus | Gas inside a subsea housing | Paper, with a Sandia review [30] |

Table 10. Heat-transfer and airflow benchmarks. The two Zenodo sets were written for OpenFOAM 8 and need porting to v2606.

## 6. Open work to reuse or join

| Item | Licence | Use |
|---|---|---|
| OpenFOAM tutorials `buoyantCavity`, `cpuCabinet`, `circuitBoardCooling`, `multiRegionHeaterRadiation`, `windAroundBuildings`, `DTCHull` (all in v2606) | GPL-3.0 | Starting templates. Run them; do not copy the files into this MIT-licensed repository |
| Zenodo 7035829: data-center room [16] | CC BY 4.0 | Run HT-08. Credit the authors |
| Zenodo 7635861: conjugate heat-transfer validation [25] | CC BY 4.0 | Run HT-02. Credit the authors |
| PhysicsNeMo data-center set on Hugging Face [31] | Apache-2.0 | Surrogate trial. Computed data only; parts of the set-up are masked, so it is not validation |
| SU2 `steady_cht` and `contact_resistance_cht` tutorials [12] | LGPL-2.1 | Cross-check of the heat path in a second code |
| ERCOFTAC wiki and database; cfd-benchmarks.com | Not stated; cite, do not copy | Reference data |
| foamlib, fluidfoam; PyVista | GPL-3.0; MIT | Case editing, field reading, figures |
| preCICE and its OpenFOAM adapter | LGPL-3.0; GPL-3.0 | Coupling to a structural solver, later |
| XLB | Apache-2.0 | GPU airflow trial |
| REEF3D, DIVEMesh, LAGOON | GPL-3.0 | Wave cases, #4811 |

Table 11. Open work to reuse.

**Useful to give back.** The v2606 ports of the two Zenodo sets and a tutorial of the Qu and Mudawar heat sink would serve other users. Publishing them needs the owner's yes.

**OpenFOAM v2612.** It adds `multiphysicsFoam`, one solver for coupled fluid and solid regions. The release notes call it an initial implementation [32]. Stay on v2606 for the ten runs, then repeat HT-01 and HT-03 on v2612 before moving.

## 7. Run plan: the first ten analyses

| Order | Run | Machine | Cells (million) | Solver hours | Pass when |
|---:|---|---|---|---:|---|
| 1 | HT-01 Tall air cavity | M4 | 0.08 / 0.16 / 0.32 | 0.5 | Temperature profile within 5 % of the plate difference; peak velocity within 10 % |
| 2 | HT-02 Hot-water pipe | M3 | 0.10 / 0.55 | 16 | Nusselt number within 5 %; heat flow equal on both sides within 1 % |
| 3 | HT-03 Micro-channel heat sink | M3 | 0.35 / 1.0 / 2.8 | 4 | Pressure drop within 10 %, temperature rise within 5 %, at three flows; grid uncertainty at most 3 % |
| 4 | HT-04 Plate-fin heat sink | M3 | 0.6 / 1.7 / 4.8 | 7 | Thermal resistance within 5 % at three air speeds; grid uncertainty at most 3 % |
| 5 | HT-05 GPU cold plate, 700 W, grid study | M3 | 0.24 / 0.81 / 2.7 | 2.5 | Grid uncertainty at most 2 %; pressure drop within 5 % of theory (31 Dec, numerical limits met on the three finest grids. Resistance uncertainty 0.50 %, pressure drop −2.1 % on the 8.1 M-cell grid, −17 % on the coarse. Registry pass pending verification of setups and settling) |
| 6 | HT-06 Production-pitch plate with manifold | M3 | 6.0 resolved; 0.8 porous | 17 | Porous model within 5 % of the resolved one at three flows |
| 7 | HT-07 Annex 20 room, four turbulence models | M4 | 0.05 to 0.25 | 0.6 | 80 % of points within 10 % of supply velocity; model for rooms chosen |
| 8 | HT-08 Four-rack room, two layouts | M3 | 0.8 | 24 | Mean exhaust error at most 1.0 K, maximum at most 2.0 K |
| 9 | HT-09 Ten-rack module | M3 | 0.5 / 1.5 / 4.2 | 12 | 70 % of velocity points within 0.1 m/s or the grid band; heat balance within 1 % |
| 10 | HT-10 Hall of 100 racks, three layouts | M3 | 3 / 6 / 12, then 2 × 6 | 66 | Heat balance within 1 %; grid uncertainty on rack inlet rise at most 10 % |

Table 12. First ten analyses. Hours cover all grids and conditions listed, for the solver only, and exclude geometry, meshing, set-up and repeats. HT-09 covers one turbulence model; the second adds up to 12 hours.

**Total: about 150 hours, or six to seven days of continuous running on M3.** One full round of failed and repeated runs would double it.

The order has three stages, and each must pass before the next:

1. **Physics (runs 1 and 2).** Buoyancy and heat passing between fluid and solid. If these fail, the settings are wrong and nothing later counts.
2. **Chip cooling (runs 3 to 6).** Measured cases first, then the GPU plate. After run 6 a cold-plate resistance can be quoted with a stated uncertainty.
3. **Rooms (runs 7 to 10).** Turbulence model, then racks, then the hall. Run 7 can go in parallel on M4.

**Before run 1.**

- Land draft PRs #4745 and #4746. They hold the case generators, the mesh study and run 5's starting case.
- Confirm M3 is free for a week.
- Read the Ventola resistances in the original paper. The secondary table [6] shows two different powers for one point.

**After run 10.** Immersion cooling (HT-11), engine room with radiation (HT-12), subsea housings (HT-13, HT-14), then wind (WL-01, WL-02). Hull, wave and sloshing cases continue on their own plan ([road map](roadmaps/ship-resistance-cfd.md)).

## 8. Limits of this report

- **Nothing was run for it.** Rates come from earlier runs, and those marked as estimates are scaled.
- **Pass criteria are proposals,** set from published errors where they exist.
- **Prices are weak.** Only STAR-CCM+ (one government contract) and the free SimScale plan rest on a stated figure for the product itself.
- **Several sources were read second-hand:** Betts and Bokhari, Saitoh, Ventola, Kuehn and Goldstein, the Silsoe cube papers and the sources inside [1].
- **No open measured data** was found for a hall above a few kilowatts per rack, a production cold plate, or a full-scale engine room.

## References

Accessed 18 December 2026.

1. Poseidon Robotics (2026). OpenFOAM on an AI-Run Desktop vs. Commercial CFD, v0.2, CC BY 4.0. https://poseidonrobotics2024.github.io/cfd-on-the-desktop/whitepaper/OpenFOAM-Desktop-vs-Commercial-CFD-White-Paper-v0.2.pdf
2. CFDLand (2026). Ansys Fluent capability levels (third-party estimate: $10 000 to $50 000 per licence). https://cfdland.com/ansys-fluent-capability-levels-a-full-guide-to-choosing-the-best-license-for-your-project/
3. Ansys (2025). What's new in Ansys Fluids 2025 R2 (search summary only). https://www.ansys.com/blog/whats-new-ansys-fluids-2025-r2
4. Resolved Analytics. STAR-CCM+ Power on Demand (terms; no price shown). https://www.resolvedanalytics.com/starccm/starccm-power-on-demand-license-pricing
5. SimScale. Pricing. https://www.simscale.com/product/pricing/
6. SimScale (2026). Validation case: conjugate heat transfer, rectangular fins. https://www.simscale.com/?p=18150
7. SimScale (2026). Validation case: airflow in a data center. https://www.simscale.com/docs/validation-cases/validation-case-airflow-in-a-data-center/
8. Volupe. What does Simcenter Flotherm cost? https://volupe.com/products-simcenter/simcenter-flotherm/how-much-flotherm/
9. Capterra. Celsius EC Solver (search summary only). https://www.capterra.com/p/142567/6SigmaET/
10. OpenCFD (2026). OpenFOAM v2612: infrastructure. https://www.openfoam.com/news/main-news/openfoam-v2612/infrastructure
11. OpenFOAM Foundation (2026). OpenFOAM 14. https://openfoam.org/release/14/
12. SU2 tutorials, multiphysics. https://github.com/su2code/Tutorials/tree/master/multiphysics ; GPU item in release 8.3.0: https://newreleases.io/project/github/su2code/SU2/release/v8.3.0
13. Autodesk. XLB. https://github.com/Autodesk/XLB
14. FluidX3D licence. https://github.com/ProjectPhysX/FluidX3D/blob/master/LICENSE.md
15. NVIDIA. PhysicsNeMo data-center example. https://docs.nvidia.com/physicsnemo/26.05/physicsnemo/examples/cfd/datacenter/README.html
16. Kuzay, M. et al. (2022). Numerical and experimental dataset for a retrofitted data center. Data in Brief 45:108587. https://pmc.ncbi.nlm.nih.gov/articles/PMC9508504/ ; data: https://doi.org/10.5281/zenodo.7035829
17. Wibron, E., Ljung, A.-L., Lundström, T. S. (2018). Computational fluid dynamics modeling and validating experiments of airflow in a data center. Energies 11(3):644. https://doi.org/10.3390/en11030644
18. Simon, V. S. et al. (2023). Parametric multi-objective optimization of cold plate for single-phase immersion cooling. IPACK2023-112010. https://par.nsf.gov/servlets/purl/10537459
19. CFD Online. How much RAM does OpenFOAM need? (forum, search summary only). https://www.cfd-online.com/Forums/openfoam/255626-how-much-ram-does-openfoam-need.html
20. Martineau (2021). NVIDIA abstract, OpenFOAM Conference (search summary only). https://www.esi-group.com/sites/default/files/resource/other/2611/OpenFOAM_Conference_2021_Abstract_Martineau_NVIDIA.pdf
21. Building an accelerated OpenFOAM proof-of-concept application using modern C++ (2025). arXiv:2507.18268. https://arxiv.org/html/2507.18268v1
22. NVIDIA. DGX Spark specifications (GB10). https://www.nvidia.com/en-us/products/workstations/dgx-spark/
23. Vantage ($9.08). https://instances.vantage.sh/aws/ec2/hpc7a.96xlarge ; $7.20 in AWS region us-east-2 from other price trackers (search summary only).
24. Betts, P. L., Bokhari, I. H. (2000). Experiments on turbulent natural convection in an enclosed tall cavity. Int. J. Heat and Fluid Flow 21(6):675-683. Cited in the OpenFOAM v2606 `buoyantCavity` README. https://kbwiki.ercoftac.org/w/index.php/UFR_4-10_Test_Case
25. OpenFOAM cases for the validation of the CHT model (2023). https://doi.org/10.5281/zenodo.7635861
26. Conjugate heat transfer modeling of a cold plate design for hybrid-cooled data centers (2023). Energies 16(7):3088. https://www.mdpi.com/1996-1073/16/7/3088
27. Qu, W., Mudawar, I. (2002). Experimental and numerical study of pressure drop and heat transfer in a single-phase micro-channel heat sink. Int. J. Heat and Mass Transfer 45:2549-2565. https://engineering.purdue.edu/mudawar/files/articles-all/2002/2002_1.pdf
28. Ventola, L. et al. (2016). Unshrouded plate fin heat sinks for electronics cooling. Energies 9(8):608. https://doi.org/10.3390/en9080608
29. Aalborg University. CFD benchmarks. https://www.cfd-benchmarks.com/
30. Francis, N. D., Itamura, M. T., Webb, S. W. (2002). SAND2002-3132 (search summary only). https://www.osti.gov/biblio/808039
31. NVIDIA and Wistron. PhysicsNeMo-Datacenter-CFD. https://huggingface.co/datasets/nvidia/PhysicsNeMo-Datacenter-CFD
32. OpenCFD (2026). OpenFOAM v2612: solvers and physics. https://www.openfoam.com/news/main-news/openfoam-v2612/solvers-and-physics
