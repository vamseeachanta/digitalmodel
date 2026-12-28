# Berth mooring line limits: how far the codes lie apart

**For the same 80 t synthetic line, OCIMF MEG4 (2018) allows 320.0 kN of steady tension and UFC 4-159-03 (Digital UFC, version 12/04/2026) allows 261.5 kN, a ratio of 1.224.** A 300 kN line passes under MEG4 and fails under UFC. MEG4 uses ship design MBL and UFC uses new line strength. PIANC MarCom WG 153B (2022) sets the winch brake, not a line limit, and is the only one of the three that gives a pretension percentage; its brake and pretension clauses are assumed, not confirmed from the book. The UFC factor of 3 and 15 % wet-nylon cut are those of the 2020 edition, Table 3-7; the 2026 Table 3-4 locator is assumed. The BS 6349-4:2014 values are not established, because no public source the repository can cite holds them.

`code_sensitivity("berth_line_limit", inputs, code)` runs one line through every code in `digitalmodel.subsea.mooring_analysis.berth_limits`. It does not say which code to use. The example `examples/code_sensitivity/berth_line_spread.py` writes the [one-page report](line-limit-code-spread.html), with its sign-off block and appendix.

## Worked case

80 t line (784.5 kN MBL), synthetic and dry. Steady tension 300 kN. Ship design MBL 640 kN (IMO MSC.1/Circ.1175/Rev.2, annex, appendix A, 3.2.1, at 2900 m² side area). Pretension 7.5 % of MBL. `tests/code_sensitivity/test_berth_line_codes.py` works the values by hand.

| | OCIMF MEG4 (2018) | UFC 4-159-03 (2026) | PIANC MarCom WG 153B (2022) | BS 6349-4:2014 |
|---|---|---|---|---|
| Line working limit, synthetic | 50 % of ship design MBL (pp. 97 and 153) | factor of safety 3.0 on new line, 33.3 % (3-2.8, Table 3-4, assumed) | not established from the clauses held | not established |
| Line working limit, wire | 55 % of ship design MBL (p. 97) | factor of safety 3.0, 33.3 % (3-2.8, Table 3-4, assumed) | not established | not established |
| Wet nylon | no reduction in the values held | strength less 15 % (Table 3-4, note b, assumed) | not established | not established |
| One line missing | not held | factor of safety at least 75 % of the intact value (3-2.7) | not held | not established |
| Heavy weather | not held | not established: moved to UFS 4-159-03, not public; the 2020 edition gave 2.5 (11-4.2, p. 181) | not held | not established |
| Winch brake | 60 % of ship design MBL (6.3.4.1, p. 157) | none found in a text search | 60 % of ship design MBL (7.5, p. 7-171, assumed) | not established |
| Pretension | no percentage (1.4.3, p. 11; 1.7.1, p. 19) | none found for ships at piers | 5 to 10 % of MBL typical (chapter 7, p. 7-166, assumed) | not established |
| Vertical angle | 25 deg guideline (3.4.2) | no rule (3-11 refers to UFS 4-159-03); the 2020 edition said "limit the vertical angles", no number (Table 3-18, p. 51) | not held | not established |
| **Allowed tension, this line** | **320.0 kN, 300 kN passes** | **261.5 kN, 300 kN fails** | assumed brake setting of 384.0 kN (excluded from spread) | — |

Table 1. What each code allows for the same line. The [PIANC publication page](https://www.pianc.org/publication/recommendations-for-the-design-and-assessment-of-marine-oil-gas-and-petrochemical-terminals/) confirms the October 2022 edition. It does not show either clause. The brake setting and pretension range remain assumptions. UFC 4-159-03 is read from the current edition, the Digital UFC version 12/04/2026 (published 4 December 2026 on digital.wbdg.org, linked from wbdg.org/dod/ufc/ufc-4-159-03). It has no page numbers, so clauses and tables are cited without pages. Its factors of safety are those of the superseded 12 March 2020 PDF (3-2.8, Table 3-7, p. 23); only the table number changed. The 2026 UFC keeps the requirements and refers to UFS 4-159-03 for the guidance chapters (heavy weather, vertical angles, design methods); UFS 4-159-03 has no page on WBDG on 21 December 2026, so those values are given from the 2020 edition and marked not established.

With wet nylon the UFC limit falls to 222.3 kN, and MEG4 stays at 320.0 kN. For wire, MEG4 allows 352.0 kN and UFC 261.5 kN.

## Where the spread comes from

- **Strength basis.** MEG4 uses the 640 kN ship design MBL. UFC uses the 784.5 kN new line strength. The ratios of working limits are 1.224 for synthetic line and 1.346 for wire.
- **Different questions.** UFC's factor is a quasi-static design factor for the whole mooring. It drops to 75 % of the intact value with one line lost; the 2020 edition also gave 2.5 for heavy weather moorings, a value the 2026 UFC moved to UFS 4-159-03. MEG4's 50 % is a working limit for a ship's line. The PIANC row assumes a brake setting of 60 % of ship design MBL. The spread excludes brake settings.
- **Brake check.** The brake holds 0.60 × 640 = 384 kN, above both MEG4 working limits and below the line strength of 784.5 kN.
- **Pretension target.** The example uses the midpoint of the assumed PIANC range, (5 + 10) / 2 = 7.5 % of line MBL.

## Not compared

BS 6349-4:2014 is not compared, because its clauses on mooring line loads and pretension are not held in a public source the repository can cite. UFS 4-159-03, the guidance that goes with the 2026 UFC, is not compared: it has no public page on WBDG on 21 December 2026. PIANC WG 186 is not compared either.
