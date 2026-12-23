# Fixed, recorded decomposition

**Answer.** `digitalmodel.solvers.openfoam.decomposition_record` fixes the partition of an OpenFOAM case and records it, so that two runs can be compared. It writes `system/decomposeParDict` with every entry that decides the partition, pins a cell-to-rank map from `decomposePar -cellDist` as a `manual` decomposition, writes `decomposition-record.json` (method, rank count, coefficients, cells per part, partition hash, mesh hash, solver version) and compares two records. Two runs are comparable only when mesh, solver version, method, rank count, coefficients and partition are all recorded and equal; otherwise the first difference is named. It has been run on a hand-written 4-cell mesh and on live OpenFOAM v2606 output of the cavity tutorial (400 cells, 4 ranks); `scripts/cfd/rerun_case.sh` records every decomposed run with it (issue #4832).

## Why

Identical cases have differed by up to 2.5 % when the scotch partition changed between runs ([cfd-programme-2026-12.md](cfd-programme-2026-12.md), section 1.2). OpenFOAM's scotch interface exposes a `strategy` string but no seed, so a scotch partition is fixed only by storing it after the first run and reusing it with `method manual`. Where the mesh changes between runs, `hierarchical` with a stated `n` and `order` is the fixed alternative.

## Use

```
decomposePar -cellDist                                    # first run: writes constant/cellDecomposition
python -m digitalmodel.solvers.openfoam.decomposition_record pin <case> --from <case>/constant/cellDecomposition
python -m digitalmodel.solvers.openfoam.decomposition_record record <case> --log <case>/log.<solver>
python -m digitalmodel.solvers.openfoam.decomposition_record from-processors <case>  # after a run without -cellDist
python -m digitalmodel.solvers.openfoam.decomposition_record compare run1/decomposition-record.json run2/decomposition-record.json
```

`from-processors` rebuilds the cell-to-rank map a run solved on from `processorN/constant/[region/]polyMesh/cellProcAddressing` and writes it to `constant/[region/]cellDecomposition`. It needs `processor0` to `processor{N-1}` for the dictionary's rank count, and every cell held by exactly one rank. It refuses collated `processorsN` output, binary files, and an existing `cellDecomposition` that holds another partition.

`rerun_case.sh` runs `from-processors` and `record` after `Allrun`, keeps `cellDecomposition` and `decomposition-record.json` in the run's results folder, and copies the record's method and partition hash into `manifest.json`. `--partition <earlier run>/cellDecomposition` runs a later case on that map with `method manual`.

`compare` exits 0 when the runs are comparable and 1 when not, and prints the first difference. `record` and `pin` exit 2 and print the reason when they refuse.

## What is checked

| Item | Rule |
|---|---|
| Method entries | `simple` needs `n`; `hierarchical` needs `n` and `order`; `manual` needs `dataFile`; `scotch` takes an optional `strategy`. An entry the method does not take is refused. The product of `n` equals the rank count |
| Partition map | ASCII labelList; one label per mesh cell; labels in 0 to ranks - 1; every rank receives a cell |
| Stored map | An existing `constant/cellDecomposition` with another partition is not replaced |
| Partition hash | SHA-256 of the count and the labels, one per line, so spacing does not change it |
| Mesh hash | SHA-256 over `boundary`, `faces`, `neighbour`, `owner`, `points`, each from its `FoamFile` header onward; `.gz` files are decompressed first |
| Dictionary blocks | `<method>Coeffs`, else the generic `coeffs` block, as OpenFOAM reads them (`decompositionMethod.C`); entries the method does not take are ignored |
| Comparison order | schema, region, mesh hash, cell count, solver version, method, rank count, coefficients, partition hash, cells per part |

Table 1. Checks. No threshold is used: every comparison is equality, and a missing mesh hash, solver version or partition hash makes the pair not comparable.

## Live check, OpenFOAM v2606

Cavity tutorial (`incompressible/icoFoam/cavity/cavity`, 400 cells), 4 ranks, one host, build `_481094f-20260618`:

| Runs | Method | Partition hashes |
|---|---|---|
| 3 fresh `decomposePar -cellDist` | scotch | 2 different (`88dad84c6b27` twice, `4ad42fc4efd6` once) |
| 2 `rerun_case.sh` runs | scotch | 2 different (`a2c49a76ac9e`, `4b7f17e8c8c1`) |
| 3 `rerun_case.sh --partition` runs on the first map | manual | all `a2c49a76ac9e`, equal to the first run |

Table 2. Scotch partitions are not repeatable on one host; a pinned map is. For each live run, the map rebuilt from `cellProcAddressing` equals the map `decomposePar -cellDist` writes.

## Not verified

- No binary mesh or multi-region case has been read. Binary labelLists are refused, not read.
- The run-to-run spread of results per case class (issue item 3) is not measured or written into any study record.
