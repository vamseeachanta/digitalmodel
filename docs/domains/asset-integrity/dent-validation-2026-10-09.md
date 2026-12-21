# Dent workflow qualification record — 2026-10-09

Workflow: `api579-dent-screen`. Dataset owner: digitalmodel; source: synthetic
manual geometry in `examples/workflows/api579-dent-screen/input.yml`, version:
synthetic-input-v1. Method: existing ASME B31.8 Nonmandatory Appendix R strain estimate
with parabolic apex radii and reversed curvature in both planes. API 579-1 Part
12 defines the scope; its worked-example method is not reproduced.

## Formula anchor

Case SYNTHETIC-DENT: OD 24 in, WT 0.500 in, dent depth 1.2 in, axial length
12 in, circumferential length 10 in. Weld association, restraint and coincident
gouge/metal loss are explicitly false. The inputs are synthetic, not transcribed
from a licensed example or measured asset.

Revised 2026-12-19 (#5058). The combined strain before that date used
sqrt(x² − xy + y²), the form for stresses, and gave 0.040288 for this case.

The hand recomputation uses eps1 = 0.25 × (1/12 + 8 × 1.2/10²),
eps2 = 0.25 × 8 × 1.2/12², eps3 = 0.5 × (1.2/12)²;
eps = (2/√3) × sqrt(x² + xy + y²), with x = eps1, y = eps2+eps3 inside and
x = −eps1, y = eps3−eps2 outside. The greater value governs. Sources that print
the ASME B31.8-2018 Appendix R relations: PRCI PR-214-203806-R01, Eq. (4.1) to
(4.4) (PHMSA research report), and Yu et al., Latin American Journal of Solids
and Structures 22(9), 2025, e8183, Eq. (19) to (22). The ASME text itself was not
checked.

| Case / quantity | Hand recomputation | Workflow value | Absolute difference | Criterion |
|---|---:|---:|---:|---|
| SYNTHETIC-DENT, maximum strain (1) | 0.06783176356360013 | 0.06783176356360013 | < 1e-12 | Absolute tolerance 1e-9 |
| Dent depth / OD (1) | 0.050000 | 0.050000 | < 1e-12 | Below existing 0.07 plain-dent depth screen |

Table 1. Regenerated synthetic formula checks, not published worked examples.

The calculated strain exceeds the 0.06 strain criterion. The depth screen passes,
the strain screen does not, and the shared screening verdict is ESCALATE (it was
ACCEPT before the revision). This disposition does not establish
fatigue life, pressure-cycle suitability or a pressure rating.

## Published cases and applicability

API 579-1 Part 12 published worked examples: **not evaluated**. No verified
published input/reference-value pair within this parabolic geometry method is
established in the repository. A published numerical difference cannot be
calculated. A strain-only formula anchor does not qualify a Part 12 assessment.

Manual geometry entry is required; dents are not detected from UT wall grids.
All geometry is finite, positive and in inches, depth < OD, WT < OD/2. Feature
flags shall be explicit booleans; missing/unknown values fail input validation.
The engine's joint depth, strain, weld, restraint and gouge checks are retained.
A depth greater than half either dent length invalidates the parabolic estimate
and yields ESCALATE. Dent-gouge interaction yields ESCALATE. Screening REJECT
maps to REPAIR (repair or higher-level assessment), MONITOR remains MONITOR,
and ACCEPT remains ACCEPT. Unknown engine dispositions raise an error.
No physical RSF, remaining life or pressure rerating is inferred from that map.

Fatigue, pressure cycling, liquid-service code qualification and quantitative
dent-gouge fracture are **not evaluated**. Catalog disposition: **workflow**;
`live` promotion requires a verified supported published case and a passing
comparison against its reference value. No licensed tables are committed.

Input integrity: SHA-256 `07a1b4a4fe70978bd7f7ce5214cd0759339a2c32eb93824957441ebcde3df827`.
