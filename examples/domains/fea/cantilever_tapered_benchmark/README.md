# Cantilever benchmark to tapered section

Study files for the AceEngineer newsletter article "Cantilever benchmark to tapered section: an assistant-built
model checked against the closed form". A steel tube cantilever is solved in CalculiX with 20-node solid
elements and checked against closed forms: first a uniform tube with a textbook answer (the benchmark), then the
same tube tapered towards its fixed base.

## What is modelled

- A circular steel tube, fixed at the base and loaded sideways at the free tip.
- Base: every node of the base face is fixed in x, y and z.
- Tip: the tip face is a rigid body (`*RIGID BODY, REF NODE, ROT NODE`); the lateral load acts at its reference
  node at the centre of the tip.
- Three members, all with the same bore and tip diameter:
  - uniform: base outside diameter equal to the tip, 273.1 mm;
  - taper324: base outside diameter 323.9 mm;
  - taper356: base outside diameter 355.6 mm.
  In the tapered members the outside diameter falls linearly from the base to the tip and the bore is constant,
  so the wall is thickest at the base.
- Element: C3D20R (20-node hexahedron, reduced integration), a structured mesh of the tube wall.
- Meshes (elements around, through the wall, along the length): M1 16, 1, 12; M2 24, 1, 24; M3 32, 2, 48;
  M4 48, 2, 96. M4 has 9,216 elements and 51,072 nodes.
- Outputs: tip deflection (static), outer-surface axial stress at a quarter, half and three quarters of the
  length (static), summed base reactions (static) and natural frequencies of the uniform tube (frequency step,
  no rigid tip, no load).

## Inputs

Every input is ASSUMED: a representative value for a 10-inch steel pipe, not taken from a real member. A real
member takes them from its design basis and drawings, and the rigid base from the stiffness of the component it
meets.

| Input | Value | Status |
|---|---|---|
| Tip outside diameter (mm) | 273.1 | ASSUMED |
| Bore (mm) | 247.7 (wall 12.7 mm at the tip) | ASSUMED |
| Base outside diameter (mm) | 273.1, 323.9, 355.6 | ASSUMED |
| Length (m) | 6.0 | ASSUMED |
| Young's modulus (GPa) | 207 | ASSUMED |
| Poisson's ratio | 0.3 | ASSUMED |
| Density (kg/m³) | 7850 | ASSUMED |
| Tip load (kN) | 10, lateral | ASSUMED |
| Base fixity | fully rigid | ASSUMED |

The same values are written in `run_ccx.py` and repeated in `results.json` under `config.inputs` (SI units).

## Files

| File | What it holds |
|---|---|
| `run_ccx.py` | Writes the meshes and CalculiX input files, runs CalculiX for every member and mesh, reads the outputs and writes `results.json`. Imports `closed_form.py` and reads `tolerances.json`. |
| `closed_form.py` | The comparator: Euler-Bernoulli tip deflection by unit-load integration of M/EI for the tapered tube, the outer-fibre bending stress, and the first natural frequency of the uniform tube. Run on its own, it checks its own algebra (see below). |
| `tolerances.json` | The tolerances and the rule for applying them, written before the first solid run. |
| `results.json` | Every run of 23 Nov 2026: run configuration, solver outputs and closed-form values. |
| `OUTPUTS-MANIFEST.csv` | Path, size in bytes and SHA-256 of every solver file not stored here (see below). |

The files are the ones used for the article's runs. The one edit since: the eight file calls in
`run_ccx.py` name `encoding="utf-8"` for this repository's text check; behaviour is unchanged for these
ASCII files. The runs used the earlier text (SHA-256 `129f992badf1565754ea1b1a2526022727588c52539f43536702d4755243be11`).
The docstring of `run_ccx.py` mentions a `results.csv`; the script writes `results.json` only.

## How to rerun

Requirements: CalculiX CrunchiX 2.21 with the `ccx` command on the path (the runs used the Debian package
calculix-ccx 2.21-1; `ccx -v` printed "This is Version 2.21"), and Python 3 with the standard library only (the
runs used Python 3.12.3 on Linux x86_64).

```
python3 -I closed_form.py
python3 -I run_ccx.py <workdir>
```

- `closed_form.py` prints the closed form against a composite Simpson integration of the same integral
  (200,000 intervals) for four base diameters, and the textbook first frequency of the uniform tube.
- `run_ccx.py` writes `<workdir>/runs/<member>_<mesh>/job.inp`, runs `ccx -i job` in each folder with four
  threads (it sets `OMP_NUM_THREADS=4` and `CCX_NPROC_EQUATION_SOLVER=4`), and writes `<workdir>/results.json`.
  Give it a scratch folder: without an argument it writes about 100 MB of solver files into this folder and
  overwrites the stored `results.json`.
- The full matrix (12 static runs and 4 frequency runs) took 111 s of wall-clock time on 23 Nov 2026
  (`config.started_utc` 17:44:55Z to `config.finished_utc` 17:46:46Z in `results.json`).
- A rerun with another CalculiX version, thread count or platform can differ in the last digits; compare it with
  the tolerances below, not with the stored values digit for digit.

## Tolerances

`tolerances.json` was written before the first solid run and was not changed after it. `results.json` records
the SHA-256 of the tolerance file the run read (`config.tolerances_sha256`,
`18ae0da29f5c09726796cb697f60aba9cd3a09a769aeb375bdeab4d5b5201cc9`), which is the SHA-256 of the file stored
here. The time the file was written is held in the internal run record named in its `fixed_utc` field, which is
not published; the article's change record gives the file as written at 17:41:46Z, before the first solid run
started at 17:44:55Z.

| Check | Tolerance (relative) |
|---|---|
| Uniform tube, tip deflection against PL³/(3EI) | 1 % |
| Uniform tube, first natural frequency against the textbook value | 1 % |
| Tapered members, tip deflection against the closed form | 1 % |
| Outer-fibre bending stress at a quarter, half and three quarters of the length | 2 % |
| Equilibrium, summed base force against the tip load | 0.001 % |
| Equilibrium, summed base moment against the tip load times the length | 0.01 % |
| Mesh, change in tip deflection between the two finest meshes | 0.1 % |

Rule, as written in the file: tolerances are not changed after the run; a result outside its tolerance is
reported as outside, with the gap. The deflection, frequency and stress tolerances are applied to the finest
mesh, M4. On the coarsest mesh, M1, the stress at three quarters of the length is +1.99 % (taper324) and
+2.10 % (taper356) from the closed form; M1 is not used for any reported result.

## Comparators

| Member | Compared against | Class |
|---|---|---|
| Uniform tube | Textbook closed forms: tip deflection PL³/(3EI); first natural frequency (β₁L)²/(2π) · √(EI/(mL⁴)) with β₁L = 1.875104, m the mass per metre (R. D. Blevins, Formulas for Natural Frequency and Mode Shape, 1979, clamped-free uniform beam; table and page not confirmed) | closed-form |
| Tapered tubes | A closed form derived for this study: Euler-Bernoulli beam theory, tip deflection by unit-load integration of M/EI with `I` varying along the length (derivation in the docstring of `closed_form.py`), and the outer-fibre stress M(x) · (D(x)/2) / I(x) | closed-form, derived here, not a published solution |
| All three members | Equilibrium: the summed base reactions against the applied load and its moment | conservation |

The tapered closed form is not taken from a published source. Its algebra is checked by `closed_form.py` against
a numerical (Simpson) integration of the same integral: relative difference 4.6e-15 for the 323.9 mm base and
7.4e-14 for the 355.6 mm base, and it returns PL³/(3EI) when the taper vanishes. That check confirms the
integration, not the beam theory: the tapered closed form and the solid model are independent calculations, but
the closed form carries the Euler-Bernoulli assumptions (no shear deformation, plane sections). No measured
result and no second solver is compared for the tapered members.

Known limit of `closed_form.py`: for a taper smaller than about 1e-6 m the expression loses its digits to
cancellation (a base of 273.101 mm returns 0 against 0.0394 m from the numerical integration, as its own check
prints). The uniform case uses PL³/(3EI) directly, and the two tapers studied are far from that range.

## Results, finest mesh (M4)

Difference = solver / closed form - 1.

| Member | Tip deflection, closed form (mm) | Tip deflection, solver (mm) | Deflection difference (%) | Stress difference, three stations (%) |
|---|---|---|---|---|
| Uniform, 273.1 mm | 39.404 | 39.489 | +0.21 | +0.14 at all three |
| Tapered, base 323.9 mm | 13.166 | 13.210 | +0.33 | +0.15 to +0.19 |
| Tapered, base 355.6 mm | 8.618 | 8.652 | +0.40 | +0.16 to +0.22 |

- First natural frequency of the uniform tube: 7.340 Hz against 7.358 Hz from the closed form, -0.24 %.
- Equilibrium: the summed base force and moment match the load and its moment within 0.0001 % for all three
  members.
- Mesh: the tip deflection changes by less than 0.001 % between M3 and M4 for all three members, and the first
  frequency by less than 0.001 %.
- Every check is inside its tolerance. The solid model is slightly more flexible than the closed forms; shear
  deformation, which the Euler-Bernoulli closed forms leave out, fits the sign of the differences, but that cause
  is a hypothesis, not established by these runs.
- The frequency run on M1 returned one mode with a negative eigenvalue (printed as 0.0 Hz) ahead of the two
  bending modes; M1 is not used for frequency, and the cause is not established.

## Solver files not stored

The CalculiX input (`.inp`), printed output (`.dat`) and results (`.frd`) files, and the other solver files, are
not stored in this repository: 153 files, about 105 MB, most of it `.frd`. `run_ccx.py` regenerates them.
`OUTPUTS-MANIFEST.csv` lists each one with its size and SHA-256, so a kept copy can be checked against the
runs behind `results.json`. Paths are relative to the run folder: `runs/<member>_<mesh>[_freq]/` for the study
matrix, `probe/` for the set-up probes made before it (a user-defined beam element and a misnamed rigid-body
parameter, both reported in the article's Table 2, and an expanded beam element that was not used further), and
`run.log` and `run.time` for the console output and timing of the matrix run.

## Reusable prompt

The prompt below rebuilds the study with an AI assistant and adapts it to another member. Replace the values in
angle brackets.

```
Set up a CalculiX model of a circular steel tube cantilever, fixed at the base and loaded sideways at the tip,
and check it before using any result.

1. Write the tolerances to a file before the first solver run, and do not change them after it: tip deflection
   1 %, first natural frequency 1 %, outer-fibre bending stress 2 %, summed base force 0.001 %, summed base
   moment 0.01 %, change in tip deflection between the two finest meshes 0.1 %.
2. Benchmark: a uniform tube, outside diameter <D_tip>, bore <d>, length <L>, steel, tip load <P>. Mesh the wall
   in 20-node solid elements (C3D20R), at least four meshes, each finer than the last. Fix every base node; make
   the tip face a rigid body (*RIGID BODY with REF NODE and ROT NODE) and load its reference node.
3. Compare tip deflection with PL^3/(3EI) and the first natural frequency with (beta1 L)^2/(2 pi) sqrt(EI/(m L^4)),
   beta1 L = 1.875104, m the mass per metre.
4. Sum the base reactions and compare them with the load and its moment about the base. A solved cantilever must
   return its full tip load at the base; an exit code of zero is not evidence.
5. Read the mode list of every frequency run and reject a mesh that returns a negative eigenvalue.
6. Only when the benchmark is inside every tolerance: taper the outside diameter linearly from <D_base> at the
   base to <D_tip> at the tip, bore constant. Derive the tip deflection by unit-load integration of M/EI, check
   the algebra against a numerical integration of the same integral, and compare the solver's tip deflection
   and outer-fibre stress at a quarter, half and three quarters of the length.
7. Report every result against its tolerance, inside or outside, with the gap; record the solver version,
   command, thread count, platform and mesh sizes with the results; mark every assumed input as ASSUMED.
```
