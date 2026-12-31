---
code_id: guided-cantilever
publisher: Public engineering references
revision: "2026-12-26"
---
Public reference record, verified 2026-12-26. No standard text or tables.

Guided-cantilever expansion leg, L = sqrt(3 E D delta / SA) in consistent units
(the published US-customary form carries a 144 in^2/ft^2 conversion for L in ft,
D and delta in in, E and SA in psi):
https://www.engineersedge.com/calculators/l_pipe_bend_guided_cantilever_beam__15716.htm
Method assumptions (legs parallel to the coordinate axes, no end rotation,
simple two-anchor geometry, no fitting flexibility or stress intensification):
https://whatispiping.com/guided-cantilever-method/

Beam basis: a leg fixed against rotation at both ends with one end displaced
transversely by delta carries end moment M = 6 E I delta / L^2 and end shear
V = 12 E I delta / L^3. With c = D/2 the bending stress is
sigma = M c / I = 3 E D delta / L^2, which inverts to the leg length above.
The relation is standard beam theory, not a code provision; no edition applies.

Scope: a screening estimate only. The method is conservative for simple
geometries and is not applicable to multi-anchor systems or to two-anchor
systems with intermediate restraints. It does not replace a formal piping
flexibility analysis, and the ASME B31.3 319.4.1 exemption criterion and its
constant are separate inputs the caller supplies from the governing edition.
