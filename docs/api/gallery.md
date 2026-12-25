# Report gallery

This page lists the curated reports and interactive explorers in this site. Each
entry opens a self-contained HTML page or a site page. The list is a whitelist: a page under
`docs/api` is published in the gallery only when it is listed here, and
`tests/docs/test_report_gallery.py` fails when a page is neither listed here nor
excluded with a stated reason.

Every page is built from public data, published benchmarks or synthetic inputs.
The page states its own data source, limits and caveats. A page is a screening
or verification record. It is not a design approval.

## Hydrodynamics and vessel motion

- [AQWA vs OrcaWave RAO comparison](hydro/rao-comparison/index.html)
- [OCIMF wind and current coefficient explorer](hydro/ocimf-coefficient-explorer.html)
- [Passing-ship benchmark against Wang](hydro/passing-ship-benchmark.html)
- [Rudder and low-speed manoeuvring explorer](hydro/rudder-maneuvering-explorer.html)
- [Short-horizon motion forecast console](hydro/short-horizon-motion-forecast.html)
- [Self-elevating unit monitoring demonstrator](hydro/self-elevating-monitoring.html)
- [Report-pipeline self-test on synthetic coefficients](hydro/unit-box-benchmark/benchmark_report.html):
  checks the report tooling only; it is not a comparison of analysis programs.

## CFD verification

- [CFD verification suite index](cfd/index.html)
- [Laminar flow past a cylinder](cfd/cylinder-re100-verification.html)
- [Dam break](cfd/dam-break-verification.html)
- [Laminar flat plate (Blasius)](cfd/flat-plate-blasius-verification.html)
- [Turbulent flat plate](cfd/turbulent-flat-plate-verification.html)
- [Floating-body heave free decay](cfd/floating-body-decay-verification.html)
- [Green-water impact (Kleefsman)](cfd/kleefsman-impact-verification.html)
- [MacCamy-Fuchs cylinder wave loading](cfd/maccamy-fuchs-cylinder-verification.html)
- [NACA0012 airfoil lift curve](cfd/naca0012-airfoil-verification.html)
- [KCS calm-water resistance](cfd/kcs-calm-water-resistance-verification.html)
- [Numerical wave tank](cfd/wave-tank-verification.html)
- [Wave-excited floating body (overset)](cfd/wave-excited-body-verification.html)
- [Overset body free-decay heave damping](cfd/wave-excited-body-decay-verification.html)
- [Wave-excited body heave RAO curve](cfd/wave-excited-body-rao-verification.html)
- [2D tank sloshing under forced roll](cfd/tank-sloshing-verification.html)
- [Ballast-tank sloshing CFD study](cfd/sloshing-cfd-study.html)
- [Connected-tank sloshing study](cfd/dual-tank-sloshing-cfd-study.html)
- [Generic hull coupled roll screening](cfd/generic-hull-roll-screening.html)
- [CFD run-time estimator](cfd/cfd-runtime-estimator.html)

## Risers, pipelines and subsea

- [Riser mesh sensitivity](orcaflex/riser-mesh-sensitivity.html)
- [Riser validation report](orcaflex/riser-validation-report.html)
- [Wall-thickness multi-code explorer](structural/wall-thickness-explorer.html)
- [Wall-thickness 3D load explorer](structural/wall-thickness-3d-explorer.html)
- [VIV lock-in screening explorer](structural/viv-explorer.html)
- [Cable, umbilical and pipeline cross-section report](subsea/offshore-cross-section-report.html)
- [Drilling-riser operability envelope](drilling/drilling-riser-operability-explorer.html)
- [Drilling-riser operability and integrity monitor](drilling/operability-monitor.html)

## Fitness for service and corrosion

- [Pipeline FFS assessment](ffs/pipeline-ffs-assessment.html)
- [FFS decision-layer showcase](ffs/ffs-showcase.html)
- [FFS inspection campaign (synthetic data)](ffs/ffs-campaign-demo.html)
- [FFS field dashboard](ffs/ffs-field-dashboard.html)
- [Riser-joint flaw-acceptance explorer](ffs/riser-joint-acceptance-explorer.html)
- [Reinspection timing under wall-loss uncertainty](installation/inspection-uncertainty.html)
- [Cathodic-protection anode explorer](structural/cathodic-protection-explorer.html)
- [Galvanic compatibility explorer](corrosion/galvanic-compatibility-explorer.html)

## Structures, moorings and installation

- [Fatigue engine: S-N curves, rainflow and spectral fatigue](structural/fatigue-engine.md)
- [Ship plate buckling curves](buckling/ship-plate-buckling.html)
- [Ship stiffened-panel buckling curves](buckling/ship-panel-buckling.html)
- [Drag-anchor holding-capacity explorer](structural/anchor-holding-explorer.html)
- [Tank sloshing natural-period explorer](structural/sloshing-explorer.html)
- [Ship resistance and powering explorer](structural/ship-resistance-explorer.html)
- [Installation heading and allowable wave height](installation/installation-heading-explorer.html)
- [Installation forecast (simulated demo)](installation/installation-forecast.html)

## Wells, production and economics

- [Casing design explorer](well/casing-design-explorer.html)
- [Pore-pressure and mud-weight explorer](structural/pore-pressure-explorer.html)
- [Well inflow-performance explorer](structural/ipr-explorer.html)
- [Dynacard troubleshooting explorer](artificial-lift/dynacard-troubleshooting.html)
- [Mineral-scale saturation-index explorer](production/scale-si-explorer.html)
- [Field-development economics explorer](structural/field-economics-explorer.html)

## Not in this gallery

- Pages that record project status or evidence for review, rather than an
  analysis, are excluded; the test file lists each one with its reason.

## Confidentiality pass

Recorded 24 Dec 2026 for #913, over the tracked files under `docs/api`:

- `scripts/legal/check_identifiers.py` scanned the text files and found no client
  identifier. It does not read images.
- The images under `docs/api/cfd` (the heat-transfer results, the mesh-topology
  results and the sloshing animations under `cfd/viz`) were reviewed by eye. Each
  shows only plots, meshes, axis labels and generic case names; none shows a client
  name, logo, project code or file path. For the two GIF animations, every third
  frame was reviewed.
