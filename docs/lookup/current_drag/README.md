# Steady current drag as lookup tables (P14 module 18)

**Answer.** There are two tables, with 426,907 cells in all, and no invariant breaks in any cell.
The `drag` table (366,912 cells) gives the drag coefficient and the drag per metre against
roughness, speed, diameter and density. The `regime` table (59,995 cells) gives the Reynolds
number and the post-critical boundary against speed, diameter and viscosity. Two issues were
filed, both from probing unusual inputs: #6366 (`drag_per_metre` returns NaN or inf for a NaN or
infinite speed, and inf on overflow) and #6367 (booleans are read as numbers). Neither reaches a
table cell. The Deckhand tool `current_drag` matches the table at all 15 nodes checked, with a
relative difference of 0 in drag, Cd and Reynolds number, and its Reynolds warning agrees with
the table flag at all 15. Six hand calculations agree with the table.

## How to read the table

* **Inputs.** Choose `k_over_D` (roughness height over diameter, with marine growth in the
  diameter), `V` (m/s, normal to the member), `D` (m) and `rho` (kg/m3). Call
  `digitalmodel.lookup.current_drag.lookup_drag(table, k_over_D=..., V=..., D=..., rho=...)`, or
  read the CSV row at a node.
* **Outputs.** `Cd` is the DNV-RP-C205 steady-flow coefficient C_DS. `f_N_per_m` is the drag per
  metre, 0.5 rho Cd D V^2. `Re` is V D / nu with nu = 1.19e-6 m2/s, the module value.
* **The flag `post_critical`.** This is Re > 1e6, the range in which the C_DS relation applies.
  Below it the module still returns the post-critical C_DS: the module holds no coefficient that
  depends on the Reynolds number. A smooth cylinder in the subcritical range can have a higher Cd
  than this, so supply a coefficient for that flow, as the Deckhand tool advises. A lookup whose
  cell straddles the boundary lists `post_critical` in `flag_boundary` and is not `trusted`.
* **Below the first speed node (0 < V < 0.01 m/s).** A straight line from V = 0 would give
  0.01 / V times the drag (twice the drag at 0.005 m/s). `lookup_drag` instead takes the
  lookup at V = 0.01 m/s and scales drag, drag / D and drag / rho by (V / 0.01)^2, so drag
  follows V^2 there. At k/D 1e-3, D 1 m and rho 1025 kg/m3 the drag at 0.005 m/s is
  435.625 x 0.005^2 = 0.010890625 N/m. The plain `digitalmodel.lookup.lookup` does not apply
  this correction.
* **Accuracy.** Over 2,000 random points (seed 218; k/D 1e-6 to 0.1, V 0.01 to 10 m/s and D
  0.001 to 50 m log-uniform, rho 900 to 1100 kg/m3 uniform), the interpolated drag differs from
  a direct call by a median of 0.10 % and at most 0.15 %. Nearly all of that comes from the V^2
  term between V nodes; D and rho are exactly linear. Cd differs by at most 0.02 %. One lookup takes
  about 67 µs and one direct call about 7.5 µs, so the table is for reading and review, not for
  speed.
* **Another viscosity.** Use the `regime` table, or compute Re = V D / nu. The drag does not
  depend on nu.

## What is built

* `src/digitalmodel/lookup/current_drag.py` builds both tables. Each cell calls the module code
  and repeats no formula for the tabulated values:
  * `drag`: `current_loads.codes.dnv_cd_steady` (C_DS against k/D),
    `current_loads.loads.drag_per_metre`, `current_loads.loads.reynolds_number` and
    `current_loads.codes.dnv_cd_reynolds_check`. These are the functions the Deckhand tool ports
    (its `portedFrom`).
  * `regime`: `current_loads.loads.reynolds_number` at the cell viscosity, the flag Re > 1e6 (the
    register key `dnv.cd.steady_reynolds_min`), and the module's own check for comparison. Both
    are flags (`post_critical` and `module_post_critical`): a lookup whose cell straddles either
    lists it in `flag_boundary` and is not `trusted`, and neither is interpolated as a number.
    Only `post_critical` drives refinement.
* `scripts/lookup/build_current_drag_table.py` builds the tables and writes `summary.json` in
  this folder. The tables (CSV 63.2 MB `drag` + 5.8 MB `regime`, 69,018,159 bytes; Parquet
  4.8 MB + 0.29 MB, 5,107,792 bytes; meta JSON) and the full violation list go
  to `reports/lookup/current_drag/`, which git ignores.
* `tests/lookup/test_current_drag_lookup.py` covers small grids, the hand checks, the Deckhand
  cells, unusual inputs, a check that the invariants can fail, and a rebuild against
  `summary.json`.

The sweep tool (`digitalmodel.lookup.table`, `digitalmodel.lookup.invariants`) is unchanged.

## Grid

| Table | Axes | Base grid | Refined |
|---|---|---|---|
| `drag` | k/D 0-0.1; V 0-10 m/s; D 0.001-50 m; rho 900, 1025, 1100 kg/m3 | 14 x 104 x 21 x 3 = 91,728 | 56 x 104 x 21 x 3 = 366,912 (3 passes, not capped) |
| `regime` | V 0.01-10 m/s; D 0.001-50 m; nu 5e-7 to 5e-6 m2/s | 10 x 11 x 5 = 550 | 71 x 65 x 13 = 59,995 (3 passes, stopped at the 60,000 cap) |

Table 1: Sweep definition. Building both tables takes about 11 s (timings vary from run to run).

* **Ranges.** The module requires only D, Cd, rho and nu > 0 and V, k/D >= 0. The axes use the
  input limits of the Deckhand tool, so the two can be compared.
* **Speed.** V has 30 nodes per decade from 0.01 to 10 m/s, plus 0 and round values (0.25, 0.5,
  0.75, 1, 1.19, 1.25, 1.5, 2, 2.5, 3, 4, 5, 7.5, 10). The drag is quadratic in V, and no
  refinement column follows that curve, so the axis starts dense.
* **Refinement.** In `drag`, a midpoint is added on k/D (geometric) where neighbouring Cd differ by
  more than 0.01. Cd is flat below k/D = 1e-4 and above 1e-2, and both kinks are nodes, so all 42
  new nodes fall between them. The post-critical boundary is the curve V D = 1e6 nu.
  Midpoint refinement could follow that curve only by filling the whole V-D plane, so in `drag`
  the flag is attached after the sweep: it marks the boundary for `lookup` but does not drive
  refinement. The `regime` table is refined on the flag (geometric on V, D and nu), and it
  narrows the boundary until it reaches the cap.
* **Shown here but not tabulated.** The tool's supplied-Cd path is the same `drag_per_metre`
  with Cd as an input. Because the drag is linear in Cd, scale `f_N_per_m` by Cd / `Cd`.

## Invariants (every cell)

`drag`:

1. No NaN or infinite Cd, drag or Reynolds number.
2. The drag does not fall as V rises.
3. Drag / V^2 is the same along every V line, to a relative 1e-12: at a fixed coefficient the
   drag rises with V^2.
4. Drag / D is the same along every D line, at fixed k/D and so fixed C_DS: the force scales with
   the diameter.
5. Drag / rho is the same along every rho line.
6. The three ratio columns behind invariants 3 to 5 equal this cell's drag divided by V^2, D and
   rho, to a relative 1e-12 (NaN at V = 0). Without it a wrong drag with stale ratios would pass.
7. V = 0 gives no drag.
8. Cd does not fall as k/D rises: a rougher surface never lowers the coefficient. This is checked
   in every cell, post-critical or not, because C_DS does not depend on Re.
9. Cd lies between 0.65 and 1.05.
10. Re does not fall as V or D rises.
11. The module's Reynolds check equals `reynolds_number`, and its flag equals Re > 1e6.

`regime`: no NaN; Re rises with V and D and falls with nu; Re nu / (V D) = 1; and at the module
viscosity, the module's flag equals the table flag.

| Table | Breaks | Pairs or cells checked |
|---|---|---|
| `drag` | 0 | 242,256 to 366,912 per invariant |
| `regime` | 0 | 55,380 to 59,995 per invariant |

Table 2: Invariant breaks. The base grids also have none. A test sets one cell wrong and confirms
that invariants 3, 4, 5, 8 and 9 then report it, and another changes only the drag and confirms
that invariant 6 reports it.

**Viscosity in the module's check (not a fault).** `dnv_cd_reynolds_check` always uses
NU_SEAWATER = 1.19e-6 m2/s, as its docstring says. At any other viscosity its flag can differ
from Re > 1e6 at the cell viscosity: in the `regime` table it differs in 4,149 cells, from 548
cells at 5e-7 m2/s to 695 at 5e-6 m2/s, and in none at 1.19e-6. The Deckhand tool takes a
viscosity and uses it for its warning.

## Unusual inputs (issues)

| Input | Result | Issue |
|---|---|---|
| `drag_per_metre(nan, 1, 1)`, `(inf, 1, 1)` | nan, inf; no error (`reynolds_number` refuses both) | #6366 |
| `drag_per_metre(1e200, 1e200, 1)` | inf from finite inputs | #6366 |
| `dnv_cd_steady(True)`, `drag_per_metre(True, 1, 1)`, `reynolds_number(True, 1)` | read as 1.0: 1.05, 512.5, 840,336 | #6367 |
| NaN, inf or negative k/D, D, Cd, rho or nu | ValueError | |
| V = 0 | drag 0, Re 0, not post-critical | |
| NumPy integer and float scalars | same result as Python floats | |
| `lookup_drag` with NaN or inf, or with an input missing | ValueError or KeyError naming the axis | |

Table 3: Probes. A table cell calls `reynolds_number` as well as `drag_per_metre`, so a NaN speed
cannot reach a cell. The tests accept either the present behaviour or a refusal, so they stay
green once the issues are fixed.

## Hand checks

C_DS = 0.65 for k/D < 1e-4, (29 + 4 log10(k/D)) / 20 for 1e-4 <= k/D <= 1e-2, and 1.05 above.
The drag is f = 0.5 rho Cd D V^2 and Re = V D / 1.19e-6.

| Cell | k/D | V (m/s) | D (m) | rho | Hand Cd | Hand f (N/m) | Re, regime | Table |
|---|---|---|---|---|---|---|---|---|
| H1 | 0 | 1.0 | 1.0 | 1025 | 0.65 | 0.5 x 1025 x 0.65 x 1 x 1 = 333.125 | 840,336, below | equal |
| H2 | 1e-3 | 1.5 | 1.2 | 1025 | (29 - 12) / 20 = 0.85 | 0.5 x 1025 x 0.85 x 1.2 x 2.25 = 1176.1875 | 1.8 / 1.19e-6 = 1,512,605, post-critical | equal |
| H3 | 0.05 | 2.0 | 0.5 | 1100 | 1.05 | 0.5 x 1100 x 1.05 x 0.5 x 4 = 1155.0 | 840,336, below | equal |
| H4 | 5e-3 | 1.0 | 10 | 1025 | (29 + 4 x (-2.30103)) / 20 = 0.989794 | 0.5 x 1025 x 0.989794 x 10 = 5072.694 | 8,403,361, post-critical | 0.9897940, 5072.694 |
| H5 | 2e-4 | 0.5 | 0.3 | 900 | (29 + 4 x (-3.69897)) / 20 = 0.710206 | 0.5 x 900 x 0.710206 x 0.3 x 0.25 = 23.96945 | 126,050, below | 0.7102060, 23.96945 |
| H6 | 1e-2 | 0 | 2.0 | 1025 | 1.05 | 0 | 0, below | equal |

Table 4: Hand calculations. Each cell is a node of the published table, and the test checks it to
a relative 1e-6.

## Deckhand MCP tool check

The tool `current_drag` (server commit c6f946f9, captured 23 Dec 2026 by JSON-RPC `tools/call`;
one case was repeated through the MCP connector and gave the same numbers) was called with
`roughness_ratio` at 15 table nodes. These cover all three Cd branches, the edges of every axis
(V 0 and 10 m/s, D 0.001 and 50 m, k/D 0 and 0.1, rho 900 and 1100), the default density, and
Re just below and above 1e6 (V 1.19 and 1.25 m/s at D = 1 m). In all 15 the drag, Cd and Re equal
the table cell exactly. The tool's Reynolds warning appears exactly where the table is not
post-critical. The tool counts a value within a relative 1e-9 of 1e6 as at the limit, whereas
the module uses a strict Re > 1e6. The only table node inside that band is V 1.19 m/s,
D 1 m (Re 999,999.9999999999), which is below the limit by both rules. The cells are in
`tests/lookup/data/current_drag_deckhand_cells.json`.

## Sources

| Value | DNV-RP-C205 October 2010, Sec. 6.7.1.5 (p. 56) | DNV-RP-C205 April 2014, Sec. 6.7.1.5 (p. 84) | Status |
|---|---|---|---|
| C_DS = 0.65 for k/D < 1e-4 | yes | yes | confirmed |
| C_DS = (29 + 4 log10(k/D)) / 20 for 1e-4 < k/D < 1e-2 | yes | yes | confirmed |
| C_DS = 1.05 for k/D > 1e-2 | yes | yes | confirmed |
| Applies for Re > 1e6 (and large KC) | yes | yes | confirmed |
| Table 6-1 roughness k: steel new uncoated 5e-5 m, painted 5e-6 m, highly corroded 3e-3 m, concrete 3e-3 m, marine growth 5e-3 to 5e-2 m | yes | yes | confirmed (guidance only, not used by the module) |

Table 5: Sources. Both editions were read from the PDFs that DNV publishes at rules.dnv.com.
The two sources are two editions from one publisher: no independent second publisher of the
relation was found. The current edition (2025-04, amended 2026-03) is by subscription and was not
checked. Seawater density 1025 kg/m3 and viscosity 1.19e-6 m2/s are the module defaults (register
keys `fluid.seawater_density` and `fluid.seawater_kinematic_viscosity`). They are not checked
here; read them as assumed.

## Rebuild

```
python scripts/lookup/build_current_drag_table.py
```
