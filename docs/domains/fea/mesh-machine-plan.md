# Mesh machine: research and implementation plan

Status: proposed, 21 December 2026. Related: #4703 and PR #5559. This plan responds to the radial-nozzle review of 21 December 2026, 11:21 UTC. It proposes a reusable mesh, solve, convergence and interpretation workflow, beginning with plates. It does not establish code compliance or approve an MCP release.

## 1. Research basis and acceptance policy

### Evidence boundary and standards register

No held edition of a licensed standard was consulted for this plan. Every normative locator, title, edition-specific interpretation and limit below is **to verify** against the selected held edition before implementing code acceptance. Public catalogues and course outlines establish context, not normative requirements. No licensed standard text or tables are reproduced. A numerical benchmark passing is distinct from a component satisfying a design code.

| Standard number | Candidate edition | Clause title / locator to verify | Intended use |
|---|---|---|---|
| ASME BPVC Section VIII, Division 2 | 2025 | Part 5, Design by Analysis Requirements; 5.1, General Requirements | Analysis basis, model adequacy, documentation and loads |
| ASME BPVC Section VIII, Division 2 | 2025 | 5.2, Protection Against Plastic Collapse; 5.2.2, Elastic Stress Analysis Method | Classified elastic assessment and applicability |
| ASME BPVC Section VIII, Division 2 | 2025 | Annex 5-A, Linearization of Stress Results for Stress Classification | Stress classification lines and component treatment |
| ASME BPVC Section VIII, Division 2 | 2025 | 5.3, Protection Against Local Failure; 5.4, Protection Against Collapse From Buckling; 5.5, Protection Against Failure From Cyclic Loading | Separate failure modes; exact 2025 titles and changes to verify |
| ASME B36.10 | 2022 | Dimensions; Wall Thickness; Wall-Thickness Selection | Candidate carbon-steel nozzle-neck size basis; titles to verify |
| ASME B36.19 | 2022 | Dimensions; Wall Thickness; Wall-Thickness Selection | Candidate stainless nozzle-neck size basis; titles to verify |

Table 1. Standards research register; every row is to verify. Edition selection is a design-basis decision, not an automatic latest-edition update.

ASME's [design-by-analysis course outline](https://www.asme.org/learning-development/find-course/ippd121-design-by-analysis-requirements-in-asme-bpv-code-section-viii-division-2-alternative-rules) distinguishes elastic, limit-load, elastic-plastic, buckling, fatigue and ratcheting assessments. Passing a membrane-plus-bending screen cannot stand for all of them. The [B36 committee summary](https://www.asme.org/codes-standards/about-standards/technology-highlights/product-standardization-and-specifications) identifies the 2022 size standards, while the [B36.10 catalogue](https://www.asme.org/codes-standards/find-codes-standards/welded-and-seamless-wrought-steel-pipe) now lists 2026. Freeze an approved edition per catalogue; do not mix rows across revisions.

### Mesh convergence: what is being accepted

Mesh convergence concerns discretization error in specified quantities of interest (QoIs). It differs from nonlinear solver iteration convergence, geometric fidelity, equilibrium, code utilization and physical validation. NAFEMS defines [mesh convergence](https://www.nafems.org/publications/glossary/terms_j-m/) through h- or p-refinement. Practical studies should track both local and global quantities; see COMSOL's [mesh-refinement guidance](https://www.comsol.com/support/knowledgebase/1261).

No universal ASME percentage or universal number of elements through thickness is established by the sources reviewed. Proposed **project policy**, subject to owner approval:

- Use at least three systematically refined meshes with unchanged geometry, material, load resultants, boundary conditions, element family/order and physical sampling locations. Record local sizes and through-thickness layers, not only total node count. Start with refinement ratio 2 where practical. Separate geometry and element-order sensitivity studies.
- Require two consecutive changes at or below 2% for displacement and 5% for membrane and membrane-plus-bending QoIs. Define change as `abs(q_new-q_old)/max(abs(q_new), q_scale)` with a declared, unit-bearing scale; also require an absolute tolerance near zero. These are proposed screening thresholds, not a proof of accuracy or a standard prescription.
- Require force and moment balance within 1% of declared nonzero load scales. Check energy and element quality, load transfer, Jacobian sign, aspect ratios and locking sensitivity independently. Do not adopt an aspect-ratio cutoff without element-specific evidence.
- Report Richardson extrapolation and GCI only for suitable monotone, systematically refined sequences in the asymptotic range. Report oscillation, stagnation or divergence explicitly. A finite GCI is not a code pass. Refine further when the remaining numerical uncertainty could change the utilization decision.
- Cap the initial study at five meshes and a configured runtime/element budget. Exhaustion, missing fields, unmapped path segments, solver failure or failed quality checks yield `NOT_ESTABLISHED`, never a zero utilization. Store all attempted levels.

A sharp re-entrant corner or point load can produce a divergent stress maximum while displacement and section forces converge. Retain that maximum as a diagnostic; do not smooth it into a pass. Use physically fixed paths or distances across meshes, and model a real radius only when justified by geometry. COMSOL's [discussion of stress singularities](https://www.comsol.com/blogs/singularities-in-finite-element-models-dealing-with-red-spots) illustrates this distinction. Fatigue at a weld needs its own verified structural/hot-spot/notch method; arbitrary peak removal is not such a method.

### Averaging, linearization and classification

Keep three operations distinct: element-to-node recovery and smoothing; through-wall integration into membrane and bending; engineering classification by load origin and structural function. CalculiX [extrapolation-error documentation](https://www.bconverged.com/calculix/doc/ccx/html/node149.html) explains that nodal stresses are averages of extrapolated element tensors. Its estimator is a useful discontinuity indicator, not a certified error bound.

Preserve integration-point tensors and element identities as primary evidence. Store recovered unaveraged element-nodal tensors separately from averaged nodal contours, with method and coverage. Do not merge across materials, thickness/section changes, contact interfaces or sharp geometric discontinuities. Rotate all six signed tensor components into a common orthonormal frame before combining them. Averaging von Mises values is not equivalent to taking von Mises of the averaged tensor. Comparing both can diagnose smoothing sensitivity but cannot choose the smaller value for acceptance.

For a straight, constant-width section of thickness t, with z measured from its midplane, use the mechanics identities `sigma_m = integral(sigma dz)/t`, `M = integral(z sigma dz)`, `sigma_b(z) = 12 M z/t^3`, component by component. The bending surface amplitude is `6M/t^2`; the residual is total minus membrane minus bending. This preserves section force and moment. It does not itself assign ASME categories. Curved paths, axisymmetric sections and changing section weights need separately verified integration rules; the straight-line formula is not a universal substitute for Annex 5-A.

Place SCLs across the full physical wall, with explicit endpoints, normals, local axes, material, side and load case. Use remote vessel, nozzle neck and junction locations on both relevant sides, plus a location-sensitivity study. Refine both the FE mesh and path quadrature independently. Missing thickness coverage is an error. Evaluate signed tensor sums at matching faces and load states before invariants. A residual peak is not automatically a fatigue stress or automatically dispensable.

Classification requires a reviewed map of general/local primary membrane, primary bending, secondary and peak contributions, considering equilibrium and whether the response is self-limiting. Membrane is not synonymous with primary; bending is not synonymous with secondary. A geometric discontinuity alone cannot settle the category. Keep Pm, PL, Pb, Q and F as explicit reviewed labels with rationale and load provenance. Temperature-dependent allowables, service combinations and stress-range rules remain supplied inputs with edition provenance until verified. Report membrane plus bending wherever the representation supports it; do not force a classification where it does not.

### Global and local models

The global model establishes stiffness, supports, load paths and boundary displacements. A local solid submodel resolves junction or weld detail. Begin with displacement-driven solid-to-solid mapping; qualify shell-to-solid rotation/offset transfer separately. The [CalculiX 2.18 SUBMODEL documentation](https://www.feacluster.com/CalculiX/ccx_2.18/doc/ccx/node333.html) describes boundary mapping and cautions that mapping extrapolated stresses can violate equilibrium. Confirm behavior for the installed solver version before production use.

Converge the global model first. Keep the cut boundary outside the detail's disturbed region, then enlarge the submodel and compare the same SCL QoIs; no fixed distance is universally sufficient. Preserve local pressure/body loads and avoid double application at cut faces. Check mapped coverage, coordinate frames, rigid-body motion, resultant force/moment and overlap agreement. One-way submodelling assumes local refinement does not materially change global stiffness; extensive plasticity, contact changes or large deformation can invalidate that assumption. Such cases require a coupled/global nonlinear study outside the first release.

### Plate and nozzle comparators

Plate references: Chulya and Thompson, *Improved Finite Strip Mindlin Plate Bending Element Using Assumed Shear Strain Distributions*, NASA TM-100928 (1988), [Tables I–II](https://ntrs.nasa.gov/api/citations/19880019811/downloads/19880019811.pdf), provide simply supported square-plate values. Bentley ADINA, [Verification Manual A.25, Clamped square plate under pressure load](https://docs.bentley.com/LiveContent/web/ADINA%20Examples-v26.00.0/Verification%20Manual/en/topics/verify/a_25_clamped_square_plate_under_pressure_load.html), gives the clamped comparison. These are public verification sources, not design-code limits.

For an isotropic square of side a, uniform pressure q and small deflection, `D=Et^3/[12(1-nu^2)]`: simply supported center deflection is approximately `0.00406 qa^4/D`, center moments `Mx=My=0.0479 qa^2` at nu=0.3. Fully clamped center deflection is approximately `0.00126 qa^4/D`; center and edge-midpoint moment magnitudes are approximately `0.0231 qa^2` and `0.0513 qa^2`. Edge hogging and center sagging have opposite signs. Record the sign convention and compare the same surface and point.

Use Navier series for supported rectangles, with series truncation convergence separate from FE convergence. Clamped rectangles require a sourced solution/series or validated coefficients; do not interpolate between support types. Supported means transverse displacement constrained with free bending rotation; avoid unintended in-plane restraint. A completely unsupported plate under net pressure has no static equilibrium unless another balancing mechanism exists.

Stiffeners require compatibility and eccentricity, not a universal multiplier on the unstiffened coefficient. First validate an ideal infinitely rigid line support and a beam-strip limit for both supported and clamped ends. Then qualify finite-stiffness shell-plus-beam models with actual offsets, torsion and effective-width assumptions. Compare plate bay bending, stiffener force, deflection and joint effects separately. Thin-plate bending benchmarks do not validate buckling resistance, effective width or large-deflection membrane action.

Nozzle comparators: WRC Bulletin 537 (2010), *Precision Equations and Enhanced Diagrams for Local Stresses in Spherical and Cylindrical Shells Due to External Loadings for Implementation of WRC Bulletin 107*; WRC Bulletin 297 (1984; revised 1987), *Local Stresses in Cylindrical Shells Due to External Loadings on Nozzles—Supplement to WRC Bulletin No. 107*. Full bulletin methods and applicability limits were not read: **to verify**. Public summaries from [Hexagon](https://docs.hexagonppm.com/r/en-US/CodeCalc-Help/25/337127) and [Arveng](https://arvengtraining.com/en/nozzle-loads-wrc-fea/) support using these as restricted external-load comparators, not generic pressure-plus-load solutions. Do not treat WRC bulletins as open licences to reproduce coefficient tables. Record revision and errata before any implementation.

## 2. Design in this repository

### Reuse inventory inspected at the planning baseline

| Existing path under repository root | Reuse and required boundary |
|---|---|
| `src/digitalmodel/solvers/calculix/fem_chain.py` | `FEMChain`, mesh injection, solver execution and plate-with-hole example; add provenance and bounded execution through an adapter |
| `src/digitalmodel/solvers/calculix/inp_writer.py` | Named sets, shell/solid/beam sections and loads; retain connectivity and section validation |
| `src/digitalmodel/solvers/calculix/result_parser.py` | FRD stresses/displacements, DAT reactions and buckling factors, STA increments; DAT integration-point tensors need implementation. FRD fields are latest complete blocks, not necessarily a synchronized frame |
| `src/digitalmodel/solvers/calculix/stress_linearization.py` | Reuse `linearize` and `equivalent`; straight fixed-frame, six-component integration. `elastic_checks` is illustrative, filters bending components and uses supplied limits; do not promote it unchanged into generic compliance |
| `src/digitalmodel/verification.py` | `grid_convergence`, `mesh_independence`, Richardson/GCI; preserve assumptions and invalid-sequence handling |
| `src/digitalmodel/solvers/mystran/convergence.py` | Evaluator and table pattern; current last-pair convergence property does not implement the proposed two-change, multi-QoI policy |
| `examples/calculix/nozzle_vessel.py`, `.geo`, `nozzle_corner.py` | Parameterized radial-nozzle mesh, loading, SCL and corner-convergence examples. Extract reusable parts incrementally with golden behavior tests; quarter symmetry does not cover arbitrary six-axis loads |
| `tests/solvers/calculix/test_stress_linearization.py`, `test_nozzle_vessel.py`, `test_nozzle_corner.py` | Existing hand solutions and regressions; extend rather than duplicate |
| `src/digitalmodel/structural/plate_capacity/{elastic_buckling,classical_elastic_buckling}.py` and `docs/method_coverage.md` | Keep elastic buckling and legacy resistance methods separate from new transverse-bending comparisons; documented unit, global-state and method gaps remain |
| `src/digitalmodel/parametrics/sweep.py`, `parametric/atlas.py` | Sweep orchestration, categorical axes and validation provenance; add explicit applicability and utilization margins |
| `src/digitalmodel/cad/mesh.py` | Surface mesh import with explicit units, not a structural volume mesher |

Table 2. Inspected reuse candidates. Searches also located ANSYS pressure-vessel code; no generic nozzle mesher in `src/digitalmodel` was established. The existing example is the concrete starting point.

### Proposed interface and modules

Add `src/digitalmodel/fea/mesh_machine/` as orchestration; retain solver-specific IO in `solvers/calculix`. Avoid a second linearization or GCI implementation.

| Module | Inputs | Outputs / responsibility |
|---|---|---|
| `schema.py` | Versioned case, units, geometry, material, load combinations, BCs, solver version, mesh ladder, QoIs, SCLs, classification and basis | Validated immutable case; missing-input errors; deterministic fingerprint |
| `components/plate.py`, later `components/nozzle.py` | Dimensions, section offsets, support type and mesh specification | Nodes, elements, physical sets, pressure faces, local frames, quality/geometry report |
| `run.py` | Case and existing solver adapter | Deck, logs, exit/STA status, version, timings, complete result-frame identity and artifact manifest |
| `convergence.py` | Ordered mesh results and explicit policy | Per-QoI history, changes, eligible GCI, uncertainty and stop reason |
| `paths.py`, `averaging.py` | Full-wall paths and tensors with frame/element/material identity | Validated sampling, rotation, recovery provenance, coverage, smoothing sensitivity |
| `interpret.py` | Existing tensor linearizer plus reviewed classification and code basis | Membrane/bending/residual tensors, face invariants, category, limit, utilization, margin and evidence status |
| `catalog.py`, `curves.py` | Provenanced size rows, fixed vessel/material/temperature, load rays and qualified unit-response tensors | Applicability-checked size choices, CSV/JSON curves and plots; controlling location/category |

Table 3. Proposed modules; each first increment is bounded below.

Canonical calculation units are N, mm, MPa and temperature with explicit absolute/difference semantics. Inputs accept explicit convertible units; reject ambiguous bare dimensions. Record design versus nominal thickness, corrosion allowance, mill tolerance, weld geometry, E, nu, thermal expansion, load application point and six signed force/moment components. Allowables and code editions have no silent default. Hash inputs and mesh/deck artifacts, not credentials or machine environment. Results are portable relative artifacts with public synthetic examples.

Statuses separate `NUMERICALLY_CONVERGED`, `REFERENCE_MATCH`, `CLASSIFICATION_REVIEW_REQUIRED`, `NOT_ESTABLISHED` and code checks. A missing mandatory failure-mode assessment prevents an overall code-pass claim. APIs return structured evidence; reports and future MCP adapters consume that same object. Cache keys include recovery method, path geometry, solver version, material, loads and mesh policy. No solver installation is part of this plan.

### Plate improvements and nozzle curves

Add a callable `structural/plate_capacity/elastic_bending.py` with explicit boundary-condition identity, deflection, moments and surface tensor stress. Keep existing buckling APIs unchanged. Store dimensionless reference coefficients and applicability with sources; expose w/t and a/t diagnostics. Do not tune coefficients to compensate for FE locking or bad supports. Investigate mismatches in units, loads, supports, element formulation, mesh and plate theory before fitting any correction. Finite-stiffener corrections need held-out cases and a stated range of stiffness, eccentricity, aspect ratio and spacing.

Start the nozzle catalogue with NPS 2, 4 and 6, schedules 40 and 80 under one approved carbon-steel size edition; add stainless S schedules separately. These are collection targets, not certified dimension rows. Each row needs OD, nominal wall, source/edition, independent review, material family and provenance. Design thickness is calculated separately; a schedule is not a pressure rating. Never infer arbitrary fabrication/nozzle reinforcement geometry from nominal pipe size.

For each qualified size and fixed vessel configuration, solve pressure plus unit external load cases. Superpose signed tensors only in linear elasticity; evaluate invariants and category limits afterward. Plot `U(lambda)` along a declared six-component load direction at fixed pressure, with governing category/location and numerical uncertainty. Pressure means U need not scale through the origin. Include pressure-only, single-load and at least one combined-load ray. CSV/JSON and plots expose valid ranges and metadata. No extrapolation across sizes, codes, materials or reinforcement categories. Invalid catalogue rows and unqualified meshes remain visible but cannot generate design curves. Use upper uncertainty bounds for screening near U=1; an unresolved crossing triggers a new solve, not a green lookup.

## 3. Ten bounded PRs with hand-worked acceptance tests

Each PR is a first vertical increment, estimated 75–110 minutes including focused tests and review. It is not a promise to finish a general production FEA platform in ten desk jobs. Prerequisites are merged preceding increments and an existing qualified solver runner. A missing executable produces an explicit native-test gap; offline fixtures never substitute for a claimed native result. Exceeding the scope/time budget creates a follow-up, without broadening the PR. Every PR retains a reproducible fixture, expected arithmetic and command; run repository gates on the eventual PR head.

1. **Case schema and evidence states (75 min).** Add one plate case and unit conversion, classification/basis fields and missing-input errors. Hand test: 1 m = 1000 mm; 1 kPa = 0.001 MPa; q=0.001 MPa on 1000 by 1000 mm gives 1000 N. Reject unspecified load units, t<=0 and an allowable without provenance. No mesher or code acceptance yet.

2. **Convergence adapter (90 min).** Wrap existing verification for scalar QoIs and declared tolerances; no remesher. Hand sequence at h=4,2,1: q=116,104,101 gives order `ln(12/3)/ln(2)=2`, extrapolate `101+(101-104)/3=100`, fine GCI `1.25*(3/101)/3=1.2376%`. Relative changes 10.3448% and 2.9703% do not satisfy two successive 5% changes. Adding q=100.25 at h=0.5 gives 0.7481%, satisfying that screening rule. Test zero-scale handling, NaN, oscillation, missing results and budget exhaustion.

3. **One DAT tensor record family (100 min).** Extend parser for one pinned solver version's integration-point stress table and frame identity; retain FRD display data separately. Hand tensor `(100,0,0,0,0,0)` MPa gives von Mises=100 MPa; hydrostatic `(100,100,100,0,0,0)` gives zero. Duplicate/truncated records and mixed increments fail explicitly. No generic recovery algorithm in this PR.

4. **Straight SCL evidence wrapper (100 min).** Reuse linearization; add local frame validation, coverage and recovery labels, plus reviewed category metadata. Hand: t=10.000 mm, sigma_x=100+12z MPa on z=-5..5 gives membrane=100, bending faces=-60,+60, N=1000 N/mm, M=1000 N mm/mm, total faces=40,160 MPa, residual=0. Pure bending has zero membrane despite positive averaged von Mises. Rotate the tensor 90 degrees and recover the same invariant. Missing wall endpoint fails. Classification absent returns review required, not automatic Pb or Q.

5. **Simply supported square plate (110 min).** Structured shell plate, deck and one pressure case using existing writer; analytic bending helper and 8/16/32 mesh ladder. Hand: E=200000 MPa, nu=0.3, t=10.000 mm, a=1000 mm, q=0.001 MPa gives D=18,315,018.315 N mm; w=0.221676 mm; Mx=My=47.9 N mm/mm; surface sigma_x=sigma_y=2.874 MPa. Sum reactions=1000 N. Target native discrepancy <=2% in center deflection and <=5% in center moments, plus section 1 convergence gates. Test support freedom and load direction explicitly.

6. **Clamped square and plate comparison report (90 min).** Reuse PR5 mesh; change physically correct rotational restraint. Same inputs give w=0.068796 mm, center moment magnitude=23.1 N mm/mm and edge-midpoint=51.3, surface stress magnitudes=1.386 and 3.078 MPa. Check opposite moment signs, total reaction and bending metrics under PR5 tolerances; do not compare the edge singular corner maximum with the center reference. Emit a common analytic/FE table and proposed API changes, without altering buckling formulas.

7. **Two stiffened limiting cases (100 min).** Add an ideal rigid center-line support and a separate beam-strip stiffener-limit fixture; defer finite-stiffness coupling. For the infinite-width, nu=0 beam-strip limit with E=200000 MPa, t=10.000 mm, q=0.001 MPa, span L=1000 mm: second moment per unit width=t^3/12=83.3333 mm^3, EI=16,666,666.667 N mm; simply supported w=5qL^4/(384EI)=0.78125 mm, fixed ends w=qL^4/(384EI)=0.15625 mm. Halving span with ideal supports divides w by 16 and bending moment by 4 in the corresponding independently supported bays. Test both limits within 2% displacement/5% moment. Explicitly release rotation where an independent bay is assumed; a continuous plate over a stiffener is different. Report finite-stiffener validity as not established.

8. **Radial-nozzle adapter and second component evidence (110 min).** Extract the existing pressure-only quarter-nozzle case into the component contract, preserving its deck and mesh topology; no arbitrary load expansion. Add remote thin-cylinder comparator: p=1 MPa, mean r=500 mm, t=10.000 mm gives hoop=50 MPa, closed-end axial=25 MPa and plane-stress von Mises=sqrt(50^2+25^2-50*25)=43.3013 MPa. This is a remote thin-wall approximation, not a junction reference. Require <=5% remote agreement, reaction balance and converged SCLs; preserve divergent corner diagnostic. Reuse the plate-with-hole example as the next component: infinite-plate uniaxial tension gives Kt=3, with finite-width/domain sensitivity before comparing native values.

9. **One solid-to-solid submodel transfer (110 min).** Implement displacement mapping for a homogeneous tension-block patch only; record coverage and cut boundary. Hand: E=200000 MPa, nu=0.3, sigma_x=100 MPa gives epsilon_x=0.0005 and epsilon_y=epsilon_z=-0.00015. Map u=(0.0005x,-0.00015y,-0.00015z); at x=200 mm, u_x=0.1 mm. On area 100 mm², reaction=10000 N. Native stresses/reactions within 1%, and moving the cut leaves stress unchanged within 1%. This qualifies affine transfer, not a nozzle submodel: nozzle cut-boundary sensitivity remains a required later case before using submodelling in curves.

10. **Catalogue schema and utilization-curve pilot (110 min).** Add schema, collection manifest for six target size/schedule pairs and one synthetic tensor-response curve; include verified public dimension rows only when source review is complete. Hand geometry: synthetic OD=100 mm, nominal t=5.000 mm, explicitly assumed zero mill deduction and corrosion allowance=1.000 mm gives design t=4.000 mm and nominal ID=90 mm (design remaining-wall ID depends on corrosion side). Uniaxial synthetic response sigma=20+40lambda MPa with supplied illustrative limit=100 MPa gives U=0.2,0.6,1.0 at lambda=0,1,2. Opposing responses +40 and -40 cancel as tensors. Test forbidden extrapolation, missing limit/source and nonconverged responses. Label pilot curves synthetic; no standard-size design curves become qualified until native multi-load responses and classification are reviewed.

Table/plot generation in PR10 is code-driven. General finite-stiffener models, arbitrary six-axis nozzle loads, curved SCL integration, nonlinear code methods and a production size atlas require subsequent bounded PRs. Their absence is explicit in returned capability/status fields.

## 4. Decisions and contradictions for the owner

These rows are ready for an ecosystem decision register. This task writes the plan only; it does not change a dashboard or deploy tools.

| ID / decision | Root cause | Recommendation | How the AI will execute after decision |
|---|---|---|---|
| M01: first design code and edition | Existing helpers cite clauses without a pinned verified basis; editions can change methods | Begin with ASME VIII-2 elastic assessment under one held, project-approved edition; candidate 2025 remains to verify | Build a clause-title/basis ledger, review classification examples and limits, then add versioned policy; leave other modes not assessed |
| M02: numerical acceptance tolerances | No universal mesh percentage was established; tolerances depend on QoI and decision margin | Approve section 1 as initial benchmark policy, with tighter limits near utilization crossings | Store tolerances in each case; retain all levels, uncertainty and stop reasons; never label them ASME tolerances |
| M03: independent checks versus mesh machine | Current examples demonstrate selected mechanics; that phrase understates the requested reusable workflow | Retain analytical checks as evidence inside the broader mesh machine | Extract reusable contracts and adapters in the listed PRs; keep compatibility with old examples |
| M04: plate bending versus buckling | Existing plate APIs and legacy scripts represent distinct failure modes, sometimes distinct units/methods | Add bending comparison API; do not recalibrate buckling capacity from bending-only FEA | Produce supported/clamped comparisons, then qualify finite-stiffener corrections on held-out cases before changing any production calculation |
| M05: membrane/bending classification | Tensor decomposition cannot identify whether a stress is primary or secondary | Require reviewed category/load-origin metadata | Reject automatic classification from contour values; expose incomplete classification in reports |
| M06: nozzle sizes and reusable utilization | Neck size alone omits vessel stiffness, reinforcement, corrosion, material, temperature and load interaction | Publish configuration-specific curves, with explicit validity, rather than a universal nozzle rating | Collect approved dimension rows; solve qualified unit cases; combine tensors; validate intermediate curve points and crossings |
| M07: submodelling versus a full local mesh | One-way transfer can hide global compliance changes; quarter symmetry restricts loads | Qualify solid-to-solid elastic transfer first; keep full-model solutions as comparator | Run affine patch, boundary-distance and overlap checks; add shell-to-solid or nonlinear transfer only in separate qualified work |
| M08: public MCP exposure | Review explicitly reserves MCP until approval; current evidence is not a production tool contract | Keep Python/examples first; request explicit approval of demonstrated scope before MCP work | Present code/test evidence and proposed stable input/output signatures; after approval add parity fixtures and update Python/website contract together |
| M09: licensed references versus public code | A searchable copy/catalogue is not a held edition or permission to republish tables | Verify normative methods against held editions; publish identifiers, provenance and original code only | Maintain verification status per method and size source; use public synthetic fixtures until dimension rights and accuracy are established |

Table 4. Owner decisions with root causes and implementation actions. No decision is assumed approved by this plan.

## Planning validation and limits

This change contains research and design, not new solver calculations or a completed atlas. Hand arithmetic above is the proposed regression oracle, not evidence that the future native runs pass. No standard edition has been verified. Solver-version qualification, native benchmark convergence, finite-stiffener behavior, nozzle load combinations and complete Part 5 acceptance remain not established. The staged acceptance criteria make those gaps testable without presenting the current radial-nozzle example as a generic design certificate.
