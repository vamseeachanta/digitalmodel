# CFD run records

One folder per case of the [December 2026 programme](../cfd-programme-2026-12.md). Each holds the case generator, the reduction and plot scripts, the reduced results and a results note. Raw fields are not in git; the generators rebuild them.

`common/` holds the dictionary writer, the block-lattice mesher, the run driver, the grid-uncertainty routine and the figure style shared by these cases. OpenFOAM v2606 must be installed; set `FOAM_BASHRC` if it is not in the default place. The partition is geometric (`hierarchical`), so the same mesh always gets the same partition; `manifest.json` stores its checksum.

`cav-02-tall-cavity/` is the second rung of the closed-enclosure thermal ladder: the OpenFOAM `buoyantCavity` tutorial itself against Betts and Bokhari at all seven measured heights, on three uniform meshes. It repeats HT-01 with an independent mesh family.

`vs-01-cylinder-re100/` is outside the programme table: it is the foundational vortex-shedding validation (laminar cylinder at Re = 100, issue 1166) for the wind and VIV work.

For a quantity run on four or more grids, and for a validation statement, use the method in [numerical and validation uncertainty](../numerical-uncertainty.md).

Before a laminar channel or cold-plate run, run the stencil closed form (`scripts/cfd/heat_transfer/ht05_closed_form.py`, used by HT-05). It gives the friction and Nusselt-number error that a grid with a given number of cells across the channel produces in developed flow. With 4 cells across, the friction is 13 % low and the Nusselt number 6.5 % high, which was most of HT-05's coarse-grid pressure gap.

## Benchmark registry

[`../benchmark-registry.yaml`](../benchmark-registry.yaml) lists one known-answer case for each case class, with its status: passed, failed or not run. A case is "passed" only when a record in this folder (or another committed record) proves it, and the registry's evidence checks read that record again. Before a report says "validated", run `python -m digitalmodel.solvers.openfoam.benchmark_registry check-report REPORT.md`: the check refuses the word when the case class has no passed entry. Add `--openfoam-version v2606` to require a pass on that version. `python -m digitalmodel.solvers.openfoam.benchmark_fetch zenodo-7635861 --dest DIR` downloads an open data set to a directory outside the repository and checks every file against its checksum.

## HT-00c parallel plates and plate-fin heat sink

`ht-00c-parallel-plates/` is the third rung of the closed-enclosure thermal ladder: natural convection between vertical isothermal plates (Elenbaas 1942; Bar-Cohen and Rohsenow 1984) at Ra* = 2 to 5000, and a plate-fin heat-sink unit cell with conduction in the fin (chtMultiRegionSimpleFoam), including the optimum fin spacing. Driver: `scripts/cfd/heat_transfer/ht00c_parallel_plates.py`.
