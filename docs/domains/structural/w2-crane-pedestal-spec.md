# W2 spec: equipment foundation and crane pedestal workflow

Workflow W2 of the structural epic (#2899, issue #6733). Each step is a tested
module under `digitalmodel.structural`:

| Step | Module | Basis |
|---|---|---|
| 1. Pedestal shell section, envelope von Mises | `crane_pedestal` | Gere and Goodno, Mechanics of Materials, 8th ed., 2013 (sections assumed) |
| 2. Flange bolt group, elastic method | `crane_pedestal_bolts` | Budynas and Nisbett, Shigley's, 10th ed., 2015 (sections assumed) |
| 3. Deck insert plate, perimeter shear | `crane_pedestal_deck` | Gere and Goodno, 2013, thin-tube limit of step 1 |
| 4. Combined report and synthetic sample | `crane_pedestal_report` | Steps 1 to 3 |

Table 1. W2 steps, modules and their basis.

Sample report: [w2-crane-pedestal-sample-report.md](w2-crane-pedestal-sample-report.md),
built by `crane_pedestal_report.sample_report()` from synthetic inputs (no
client data). A test keeps the committed file equal to the generated text.

Not yet established: the ABS allowable stresses and bolt capacities with their
clause numbers (the checks take them as inputs) and the CAD geometry hook (#2903).

## Writer rules

Every W2 report follows these rules, on top of `.claude/rules/engineering-register.md`:

1. The first line after the title is the overall verdict (PASS or FAIL) across
   all checks, with the governing check and its utilisation.
2. Each check row gives the step, the working value, the allowable value, the
   unit, the utilisation and the result together.
3. Utilisation is working / allowable and passes at 1.0 or less; it is never
   rounded to read 1.0 unless it is 1.0.
4. Stresses in MPa and bolt forces in kN to one decimal; utilisations to three
   decimals; thickness to three decimals in mm.
5. An allowable without its rule clause is stated as not established in the report.
6. Captions go below tables. No client, vessel or project names; sample inputs
   are synthetic.
7. The report ends with: "Screening result. Verify with a qualified engineer before use."
