# W5 spec: ABS buckling and scantlings workflow

Workflow W5 of the structural epic (#2899, issue #6736). Each step is a tested
module under `digitalmodel.structural.structural_analysis`:

| Step | Module | Basis |
|---|---|---|
| 1. Panel buckling, mode utilisations, flange check | `abs_buckling_workflow` | ABS Steel Vessel Rules 2024, 3-2-A4/9.1 |
| 2. Bulkhead plate thickness and stiffener section modulus | `abs_scantlings` | ABS Steel Vessel Rules 2014, 3-2-9/5.1 and 5.3 |
| 3. Combined report and synthetic sample | `abs_w5_report` | Steps 1 and 2 |

Table 1. W5 steps, modules and their rule basis.

Sample report: [w5-abs-sample-report.md](w5-abs-sample-report.md), built by
`abs_w5_report.sample_report()` from synthetic inputs (no client data). A test
keeps the committed file equal to the generated text.

## Writer rules

Every W5 report follows these rules, on top of `.claude/rules/engineering-register.md`:

1. The first line after the title is the overall verdict (PASS or FAIL) across all checks.
2. Each check row gives the clause, the working or actual value, the allowable
   or required value, the ratio and the result together.
3. Name the rule edition with each section: buckling to the 2024 edition,
   scantlings to the 2014 edition. A later edition is not checked.
4. Ratios read as utilisation (working / allowable or required / actual) and
   pass at 1.0 or less; a ratio is never rounded to read 1.0 unless it is 1.0.
5. Thickness to three decimals in mm; stresses in MPa and section modulus in
   cm3 to one decimal.
6. A check without its input is stated as not established, with the missing
   input named (for example, no as-built flange thickness).
7. Captions go below tables. No client, vessel or project names; sample inputs
   are synthetic.
8. The report ends with: "Screening result. Verify with a qualified engineer before use."
