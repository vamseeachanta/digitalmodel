# CFD run records

One folder per case of the [December 2026 programme](../cfd-programme-2026-12.md). Each holds the case generator, the reduction and plot scripts, the reduced results and a results note. Raw fields are not in git; the generators rebuild them.

`common/` holds the dictionary writer, the block-lattice mesher, the run driver, the grid-uncertainty routine and the figure style shared by these cases. OpenFOAM v2606 must be installed; set `FOAM_BASHRC` if it is not in the default place. The partition is geometric (`hierarchical`), so the same mesh always gets the same partition; `manifest.json` stores its checksum.

`vs-01-cylinder-re100/` is outside the programme table: it is the foundational vortex-shedding validation (laminar cylinder at Re = 100, issue 1166) for the wind and VIV work.
