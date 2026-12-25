# W2 spec: equipment foundation and crane pedestal workflow

Workflow W2 of the structural epic (#2899, issue #6733). Each step is a tested
module under `digitalmodel.structural`:

| Step | Module | Basis |
|---|---|---|
| 1. Pedestal shell section, envelope von Mises | `crane_pedestal` | Gere and Goodno, Mechanics of Materials, 8th ed., 2013 (sections assumed) |
| 2. Flange bolt group, elastic method | `crane_pedestal_bolts` | Budynas and Nisbett, Shigley's, 10th ed., 2015 (sections assumed) |
| 3. Deck insert plate, perimeter shear | `crane_pedestal_deck` | Gere and Goodno, 2013, thin-tube limit of step 1 |
| 4. Combined report and synthetic sample | `crane_pedestal_report` | Steps 1 to 3 |
| 5. ABS allowables and pedestal factor | `crane_pedestal_abs` | ABS Guide for Certification of Lifting Appliances, May 2025, 2-2/5.3 Table 1, 2-2/5.5, 2-2/5.15 |

Table 1. W2 steps, modules and their basis.

Sample report: [w2-crane-pedestal-sample-report.md](w2-crane-pedestal-sample-report.md),
built by `crane_pedestal_report.sample_report()` from synthetic inputs (no
client data). A test keeps the committed file equal to the generated text.

Step 5 gives the ABS allowable stress `F = Fy Sc` (2-2/5.5, `Sc` from 2-2/5.3
Table 1; for steps 1 and 3 use `von_mises` and `shear`) and the pedestal factor
`PF` (2-2/5.15) that multiplies the live-load reactions before steps 1 to 3.
The hold-down bolt load of 2-2/5.13.3, `Pb = 4M/(ND) - V/N`, is the step 2
bolt tension with the vertical load as a negative axial force; its limit there
is the minimum specified ultimate tensile strength of the bolt.

Not yet established: the flange bolt shear capacity (2-2/5.11 refers to AISC or
other recognized standards, not checked here), the pedestal factor of shipboard
cranes (2-2/5.15 states no lower bound for them) and the CAD geometry hook (#2903).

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
