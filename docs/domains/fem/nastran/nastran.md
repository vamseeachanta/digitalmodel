## History

<https://forum.freecad.org/viewtopic.php?f=18&t=12753>

<https://en.wikipedia.org/wiki/Nastran>

## Key References

<https://github.com/nasa/NASTRAN-95>

<https://opensource.gsfc.nasa.gov/projects/mystran/index.php>
<https://github.com/dr-bill-c/MYSTRAN>
<https://www.mystran.com/>
<https://github.com/MYSTRANsolver/MYSTRAN>

## pyNastran

pyNastran is an interface library to the various Nastran file formats (BDF, OP2, OP4).

What is pyNastran?
<https://github.com/SteveDoyle2/pyNastran>

<https://www.mystran.com/forums/showthread.php?tid=53>

## FreeCAD vs. Nastran

The solver debate
<https://forum.freecad.org/viewtopic.php?f=9&t=48695&sid=3156dd12a4c274de232923d726d1e5b0>
<https://forum.freecad.org/viewtopic.php?f=18&t=39234>

## OpenFOAM vs. FreeCAD vs. Nastran

<https://www.openfoam.com/documentation/tutorial-guide/5-stress-analysis/5.1-stress-analysis-of-a-plate-with-a-hole>

## MYSTRAN in digitalmodel (2026-09-24)

MYSTRAN (MIT, [MYSTRANsolver/MYSTRAN](https://github.com/MYSTRANsolver/MYSTRAN))
is the open-source Nastran-format solver adopted for linear static, modal and
buckling work. NASA's NASTRAN-95 (NOSA 1.3, frozen, Fortran 77) was evaluated
and rejected because it is no longer developed or supported.

- Solver chain: `src/digitalmodel/solvers/mystran/` (`BDFWriter`,
  `MystranResultParser`, `MystranChain`, `MeshConvergenceStudy`), mirroring
  the CalculiX chain in `solvers/calculix/`.
- Tests: `tests/solvers/mystran/` — writer/parser/convergence tests run
  anywhere; integration tests (CBAR cantilever vs `PL^3/3EI`, CHEXA8
  mesh-convergence sweep) skip unless `mystran` is on PATH or `MYSTRAN_EXE`
  is set.
- OP2 output is readable with pyNastran: `uv sync --extra nastran`.
- Windows: prebuilt `mystran-19.0.0-windows-x86_64.exe` from GitHub Releases.
  Linux: no official binary as of September 2026; build from source (below).
- Gotchas found: MYSTRAN exits 0 on FATAL errors (check stdout/F06);
  `PSOLID` needs the IN field for HEXA8; output extension is upper-case `.F06`.
- `PBAR` without stress recovery points reports zero bar stress; pass
  `stress_points` to `BDFWriter.add_bar_section`.
- With pyNastran 1.4.1 read stresses through `model.op2_results.stress.*`. The
  shortcut `model.cbar_stress` raises `call stack is not deep enough`.
- There is no `--version` flag; test for the program on PATH.

### Building MYSTRAN 19.0.0 on Linux

Needs gfortran, CMake, Ninja, git and the OpenBLAS development package.

```bash
git clone --depth 1 --branch 19.0.0 https://github.com/MYSTRANsolver/MYSTRAN.git
cmake -S MYSTRAN -B MYSTRAN/build -G Ninja
cmake --build MYSTRAN/build --parallel
find MYSTRAN -type f -name mystran -perm -u+x
```

Do not set `CMAKE_BUILD_TYPE=Release`. It passes `-DNDEBUG` to the Fortran
preprocessor, which rewrites the MYSTRAN parameter `NDEBUG` and stops the build
with "Invalid character in name". The project sets `-O3` itself.

Put the program on PATH or set `MYSTRAN_EXE`, then run `tests/solvers/mystran`.
The four-element CBAR cantilever must give a tip deflection of 1.904762E-04 m.

### Reference convergence sweep

Cantilever, L = 1 m, 0.1 x 0.1 m section, E = 210 GPa, 1 kN tip load, CHEXA8
elements, MYSTRAN 19.0.0. The error is against `PL^3/3EI` = 1.904762E-04 m.

| Mesh | Tip deflection (m) | Error |
|---|---:|---:|
| 4x1x1 | 1.648865E-04 | 13.435% |
| 8x2x2 | 1.803450E-04 | 5.319% |
| 16x2x4 | 1.870553E-04 | 1.796% |
| 32x4x8 | 1.894183E-04 | 0.555% |
| 64x4x8 | 1.899503E-04 | 0.276% |

Source: workspace-hub at tag `before-cleanup-2026-12-19`,
`docs/research/mystran-eval.md` and `scripts/setup/mystran-build-linux.sh`.
