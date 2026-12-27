# W4 spec: loadout, ballast and barge strength workflow

Workflow W4 of the structural epic (#2899, issue #6735). Each step is a tested
module under `digitalmodel.marine_ops.installation`:

| Step | Module | Basis |
|---|---|---|
| 1. Ballast in two groups that keeps the barge level | `loadout_ballast` | Statics (Archimedes, moment equilibrium) |
| 2. Still-water shear and bending per stage | `loadout_girder` | Barrass & Derrett, Ship Stability for Masters and Mates, 6th ed., ch. 51 |
| 3. Cargo share on the barge at each skid position | `loadout_stages` | Statics, uniform bearing (assumed) |
| 4. Chained workflow and synthetic sample | `loadout_workflow` | Steps 1-3 and the #4668 check (ABS Steel Barges 2024, 3-2-1/3.1 and /5; 3-2-1/1 and /7 stated as not established; clause headings read in the January 2024 edition, pp. 24 and 26) |

Table 1. W4 steps, modules and their basis.

Sample report: [w4-loadout-sample-report.md](w4-loadout-sample-report.md), built
by `loadout_workflow.sample_report()` from synthetic inputs (no client data). A
test keeps the committed file equal to the generated text.

## Writer rules

Every W4 report follows these rules, on top of `.claude/rules/engineering-register.md`:

1. The first line after the title is the overall verdict (PASS or FAIL): ballast
   within capacity at every stage and the hull girder checks it names (section
   modulus and inertia, ABS 3-2-1/3.1 and /5). It does not claim the rest of 3-2-1.
2. The stage table gives cargo front, cargo on the barge, its centre and the
   ballast in each group, so a reader can redo the moment balance.
3. Each girder row gives the clause, required and actual values, the ratio
   (required / actual, passing at 1.0 or less) and the result together.
4. Name the governing stage with its still-water moment in t m and kN m.
5. Masses to 0.1 t, positions to 0.01 m, section modulus and inertia to four
   decimals; a ratio never reads 1.0 unless it is 1.0.
6. A check without its input is stated as not established, with the reason
   named (for example, a stage that needs negative ballast). Section 2 states
   breadth / depth above 4 (ABS 3-2-1/1, can be specially considered) and
   still-water shear stress (ABS 3-2-1/7, "Still-water Bending Moment and Shear
   Force Calculations", not checked) as not established, on every path,
   including a stage that needs negative ballast. On that path the verdict says
   the girder checks were not run.
7. Captions go below tables. No client, barge or project names.
8. The report ends with: "Screening result. Verify with a qualified engineer before use."
