# Floating wind module report: LCOE and TOTEX economics

The [module report](index.html) reviews `economics` in `src/digitalmodel/floating_wind`. It works
a synthetic 100 MW project by closed-form annuities, reports the packaged
base case and sweeps the discount rate. It records two fixed defects (a
boolean count was accepted; infinite inputs were accepted) and three open
findings. Revision B adds the `reliability` and `scaling` drivers, worked by
hand, and two more fixed defects (F6, F7). Revision C adds the concept
screen (`floaters`, `screening`) on a synthetic spar, worked by hand, and
three more fixed defects (F8 to F10). Revision D adds a synthetic
semi-submersible, worked by hand, and two more fixed defects (F12, F13).
Revision E adds a synthetic TLP, worked by hand, one more fixed defect
(F14, TLP part) and one open finding on its period factors (F15).
Revision F adds a synthetic barge, worked by hand, the rest of F14 (Spar,
Barge and TurbineTopside) and one open finding on the barge KB and BM (F16).
Revision G adds the cost-driver `sweep`, worked by hand, and three more
fixed defects (F17 to F19). Revision H adds the `tradespace` Pareto front and
correlations, checked against independent implementations, and two more
fixed defects (F20, F21). The `tradespace_economics` LCOE per variant,
worked by hand, and two more fixed defects (F22, F23) are in revision I.
Revision J adds the `economics_report` data sheet, each cell checked
against its closed form, and one more fixed defect (F24). Revision K adds
the `economics_workflow` router summary, checked against the same closed
forms, and two more fixed defects (F25, F26). Revision L adds an optional
centre column to the semi-submersible, worked by hand (F14, centre column).
Revision M adds the `qualification` gate, worked by hand, and four more
fixed defects (F27 to F30). Revision N adds the `standardization` lever,
worked by hand, and three more fixed defects (F31 to F33). Revision O adds
the elastic catenary of `fowt_static_checks`, checked against an integration
of the line equations, and one more fixed defect (F34). Revision P adds
the horizontal mooring stiffness of a three-line spread, worked by hand,
and one more fixed defect (F35). Revision Q adds
the still-water equilibrium of the moored spread, worked by hand, and one
more fixed defect (F36). Revision R adds the full 6x6 mooring stiffness of
the spread, checked against a closed-form linearisation, and one more fixed
defect (F37). Revision S adds the surge equilibrium of the spread under a
steady thrust, checked against an independent bisection solve, and one more
fixed defect (F38). Revision T frees heave and pitch under the same thrust,
checked against an independent Newton solve; no defect was found. Revision U
adds the natural periods of the moored hull, checked against closed forms,
and two more fixed defects (F39, F40). Revision V adds those periods with an
added mass that changes with frequency and a centre of mass off the origin,
checked against independent determinant roots; no defect was found, and one
open finding records that the uncoupled yaw leaves out the sway-yaw coupling
(F41). Revision W completes F1: a NumPy boolean, or a boolean in any
float field, is now refused too. Revision X fixes F41 with a note in the
result that names the terms coupling yaw to the other degrees of freedom.
Revision Y solves the coupled sway-roll-yaw modes beside that note.
Revision Z adds the full 6x6 coupling of the two blocks.
Revision AA adds `fowt_flexible_body`, worked by hand, and two more fixed
defects (F42, F43).
Revision AB records F44, the unknown-builder refusal of `platform_cases`.
Revision AC fixes F45, the `iea15_mass_basis` disposition sentence.
Revision AD completes F7: a NumPy boolean in `ReliabilityScenario` is now
refused too.
Revision AE states that the revision H margins are for the operational
sea state only.
Revision AF adds the OC3 spar builder `oc3_orcaflex_spec`: its member drag
worked by hand (H31) and two more fixed defects (F46, F47).
Revision AG updates TLP and barge pitch, uses the exact section integrals for
tower bending and holds the Table 1 mass fixed for the comparison cases.
It keeps a separate beam-based barge roll radius of gyration (H13) and marks
the 1.0 m GM screening default as assumed.
Revision AH checks boolean inputs and named modal bands and limits the
reported motion result to the H10 spar.
Revision AI adds the ITI barge and MIT/NREL TLP builders: their member drag
worked by hand (H32); no defect was found.
Revision AJ adds the OC4-DeepCwind builder: its whole-system mass, centre of
mass and inertia aggregated by hand from four components (H33); no defect was found.
Revision AK identifies the synthetic model masses in F45 and rejects
unknown cost inputs. The workflow accepts project fields directly or in
a `project` block, which takes precedence. In both forms the router handles
`reliability` and `sensitivities` separately and replaces `result` on rerun.
The other floating_wind sub-modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_floating_wind_module_report.py --output-dir docs/reports/modules/floating_wind
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_floating_wind_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
