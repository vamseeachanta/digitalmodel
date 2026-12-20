# Decomposition fixtures (#4832)

A row of four hexahedral cells, 0.25 m x 0.1 m x 0.1 m each, written by hand in the ASCII polyMesh format: 20 points, 21 faces, 3 internal faces, patches `inlet`, `outlet` and `walls`. The `owner` header note gives `nCells:4`.

- `case/constant/cellDecomposition`: partition A, `(0 0 1 1)`.
- `cellDecomposition.other`: partition B, `(0 1 1 0)`; same cells per part `[2, 2]`, different cell-to-rank map.
- `case/system/decomposeParDict`: `scotch` on 2 ranks, with unused `simple`, `hierarchical` and `manual` blocks as tutorial dictionaries carry them.
- `case/log.simpleFoam`: banner only, for the solver version.

No solver produced these files.
