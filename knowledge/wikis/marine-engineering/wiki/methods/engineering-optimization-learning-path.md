---
topic: engineering-optimization
issue: 5871
---

# Engineering optimization: learning path and solver choice

A free interactive course book, "Engineering Optimization" (modeling,
algorithms and design with Python, examples in GEKKO), sets the order below.
The notes are a summary in this repository's own words; no book text is copied.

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

Worked example: `balance_pretension` with 8 lines at four hull corners,
target 250 kN, bounds 50 kN to 600 kN (free) or 50 kN to 260 kN (bound
active), steady load (50 kN, -80 kN, 2000 kN.m). Median of 5 solves on one
workstation, GEKKO 1.3.3 with its local IPOPT, scipy 1.18.1 SLSQP.

| Item | scipy SLSQP | GEKKO (IPOPT, local) |
|---|---|---|
| Solve time, free case | 0.6 ms | 7.0 ms |
| Solve time, bound case | 0.4 ms | 7.2 ms |
| Tensions | equal to 0.1 kN | equal to 0.1 kN |
| Constraint handling | explicit Jacobians and bounds by hand | equations written as algebra, exact derivatives by automatic differentiation |
| Integer variables | not in SLSQP (`milp` is linear only) | yes (APOPT mixed-integer solver) |
| Licence | BSD-3-Clause | MIT; ships IPOPT and APOPT binaries |
| Dependency | already a project dependency | optional install, not a project dependency |

Table: solver comparison on the pretension-balance example.

Findings:

- scipy is faster on small smooth problems because GEKKO writes and compiles a
  model file for each solve. The gap matters for lookup-table sweeps with many
  solves.
- GEKKO is the better fit for mixed-integer design choices (#1745, #1947 module
  count) and for models with many equations, where hand-written Jacobians fail.
- GEKKO solves on a public remote server by default. Use `GEKKO(remote=False)`
  so that inputs stay on the local machine.

## Next step

Item 3 of #5871 (a thin optimization pattern with a surrogate option and a
robustness check) is not established; it is a decision after this note.
