---
topic: engineering-optimization
issue: 5871
---

# Engineering optimization: learning path and solver choice

A free interactive course book, "Engineering Optimization" (modeling,
algorithms and design with Python, examples in GEKKO), sets the order below.
The notes are a summary in this repository's own words; no book text is copied.
The topic order and the issue mapping below are this repository's reading;
they are not established against the book's chapter list.

## Method map

| Book topic | Use here | Open item |
|---|---|---|
| Linear optimization | Cost-minimum anode count and mass by zone | #1726 |
| Smooth (nonlinear) optimization | Line pretension balance, buoyancy module spacing | #1947, `marine_ops/pretension_balance.py` |
| Optimality conditions (KKT) | Check that an active bound (for example a line at its tension limit) governs | `pretension_balance` bound case |
| Branch and bound (integer) | Number of lines, anodes or buoyancy modules; architecture choices | #1745, #1726 |
| Global search | Multi-modal layouts where a local solver depends on the start point | #1745 |
| Trade-offs (multi-objective) | Cost against margin; plot a Pareto front, not one weighted answer | #1745 |
| Surrogates | Lookup tables over non-linear regions as the objective in place of the full screen | lookup-table direction |
| Robustness | Re-solve over input scatter; report the spread of the governing result | all of the above |

Table: book topics mapped to modules and open items.

## GEKKO and scipy.optimize on one example

Worked example: `balance_pretension` with 8 lines, two at each of four hull
corners. Fairlead and heading (x m, y m, heading deg), each used twice:
(60, 15, 45), (60, -15, -45), (-60, 15, 135), (-60, -15, -135). Target
250 kN, bounds 50 kN to 600 kN (free) or 50 kN to 260 kN (bound active),
steady load (50 kN, -80 kN, 2000 kN.m). Five solves per case in one process
on one Linux x86_64 workstation: Python 3.12.16, scipy 1.15.3 SLSQP, GEKKO
1.3.3 with `remote=False`. The local GEKKO run used the bundled APMonitor
1.0.3 executable, which reported IPOPT 3.14.20 with the ma57 linear solver.

| Item | scipy SLSQP | GEKKO (local IPOPT) |
|---|---|---|
| Solve times, free case (ms) | 208.66, 1.04, 0.96, 0.97, 0.96 | 52.44, 13.89, 13.44, 12.81, 13.77 |
| Median, free case | 0.97 ms | 13.77 ms (about 14 times) |
| Solve times, bound case (ms) | 1.30, 1.09, 1.07, 1.07, 1.05 | 14.14, 13.60, 12.91, 13.07, 16.81 |
| Median, bound case | 1.07 ms | 13.60 ms (about 13 times) |
| Tensions, free case (kN, per pair) | 247.45, 234.88, 280.84, 236.84 | same; largest difference 4.6e-9 kN |
| Tensions, bound case (kN, per pair) | 226.61, 214.04, 260.00, 216.00 | same; largest difference 2.6e-6 kN |
| Constraint handling | explicit Jacobians and bounds by hand | equations written as algebra, exact derivatives by automatic differentiation |
| Integer variables | not in SLSQP (`milp` is linear only) | documented (APOPT); not exercised here |
| Licence | BSD-3-Clause | MIT |
| Dependency | already a project dependency | optional install, not a project dependency |

Table: solver comparison on the pretension-balance example. The first time
of each solver includes one-off import and set-up; the medians exclude no
run. Every time is one `balance_pretension` call, including the equilibrium
and optimality (KKT) checks of the result; every run passed them, so no
retry ran and each result names its own solver.
`tests/marine_ops/test_pretension_balance.py` repeats both cases with scipy
and, when GEKKO is installed, with GEKKO.

The bound case is the free case with every line reduced by 20.84 kN: a uniform
change cancels in surge, sway and yaw for this symmetric layout, and the
third pair then sits at the 260 kN bound. The speed figures hold for this
case and this machine only; they are not a general solver ranking.

Findings:

- On this 8-line case scipy is about 13 to 14 times faster; GEKKO writes a
  model file and starts an external executable for each solve. The gap
  matters for lookup-table sweeps with many solves.
- GEKKO is the better fit for mixed-integer design choices (#1745, #1947 module
  count) and for models with many equations, where hand-written Jacobians fail.
- `balance_pretension` constructs `GEKKO(remote=False)` explicitly, so the
  solve runs on the local machine. (In GEKKO 1.3.3 `remote=False` is also the
  constructor default; the explicit setting keeps it local whatever the
  release.)

## Next step

Item 3 of #5871 (a thin optimization pattern with a surrogate option and a
robustness check) is not established; it is a decision after this note.
