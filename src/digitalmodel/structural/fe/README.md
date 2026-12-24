# Structural FE workflows

Offline 2-node Euler-Bernoulli beam workflows for the engine: `von_mises`
(linear static bending stress) and `elastic_buckling` (Euler-type eigenvalue
buckling). Each node carries a transverse displacement and a rotation, so
elements must run along +x. Static loads are `y` (transverse force, N) or
`moment` (N·m); the static workflow reads `fixed_nodes` only.

The [module report](../../../../docs/reports/modules/structural_fe/index.html)
checks both workflows against closed-form hand calculations and lists the
open findings and limits. Examples: `examples/workflows/von-mises/` and
`examples/workflows/elastic-buckling/`.
