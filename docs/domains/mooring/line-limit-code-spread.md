# Berth mooring line limits: how far the codes lie apart

**For the same 80 t synthetic line, OCIMF MEG4 (2018) allows 392.3 kN of steady tension and UFC 4-159-03 (Digital UFC, version 12/04/2026) allows 261.5 kN, a spread of 1.5.** A 300 kN line passes under MEG4 and fails under UFC. The whole spread is one safety factor on the same breaking load: 50 % of MBL against a factor of safety of 3.0. PIANC MarCom WG 153B (2022) sets the winch brake, not a line limit, and supplies the only pretension range used in this example. The BS 6349-4:2014 values are not established, because no public source the repository can cite holds them.

`code_sensitivity("berth_line_limit", inputs, code)` runs one line through every code in `digitalmodel.subsea.mooring_analysis.berth_limits`. It does not say which code to use. The example `examples/code_sensitivity/berth_line_spread.py` writes the [one-page report](line-limit-code-spread.html), with its sign-off block and appendix.

## Worked case

80 t line (784.5 kN MBL), synthetic and dry. Steady tension 300 kN. Ship design MBL 640 kN (IMO MSC.1/Circ.1175/Rev.2, annex, appendix A, 3.2.1, at 2900 m² side area). Pretension 7.5 % of MBL. `tests/code_sensitivity/test_berth_line_codes.py` works the values by hand.

| | OCIMF MEG4 (2018) | UFC 4-159-03 (2026) | PIANC MarCom WG 153B (2022) | BS 6349-4:2014 |
|---|---|---|---|---|
| Line working limit, synthetic | 50 % of MBL (pp. 97 and 153) | factor of safety 3.0 on new line, 33.3 % (3-2.8, Table 3-4) | not established from the clauses held | not established |
| Line working limit, wire | 55 % of MBL (p. 97) | factor of safety 3.0, 33.3 % (3-2.8, Table 3-4) | not established | not established |
| Wet nylon | no reduction in the values held | strength less 15 % (Table 3-4, note b) | not established | not established |
| One line missing | not held | factor of safety at least 75 % of the intact value (3-2.7) | not held | not established |
| Heavy weather | not held | not established: moved to UFS 4-159-03, not public; the 2020 edition gave 2.5 (11-4.2, p. 181) | not held | not established |
| Winch brake | 60 % of ship design MBL (6.3.4.1, p. 157) | none found in a text search | 60 % of ship design MBL (7.5, p. 7-171) | not established |
| Pretension | percentage not established (1.4.3 and 1.7.1 unverified) | none found for ships at piers | 5 to 10 % of MBL typical (chapter 7, p. 7-166) | not established |
| Vertical angle | 25 deg guideline (3.4.2) | no rule (3-11 refers to UFS 4-159-03); the 2020 edition said "limit the vertical angles", no number (Table 3-18, p. 51) | not held | not established |
| **Allowed tension, this line** | **392.3 kN, 300 kN passes** | **261.5 kN, 300 kN fails** | brake renders at 384.0 kN; not comparable | — |

Table 1. What each code allows for the same line. MEG4 and PIANC values are paraphrased in `berth_limits` and `berth_pretension`; read the book before citing them. UFC 4-159-03 is read from the current edition, the Digital UFC version 12/04/2026 (published 4 December 2026 on digital.wbdg.org, linked from wbdg.org/dod/ufc/ufc-4-159-03). It has no page numbers, so clauses and tables are cited without pages. Its factors of safety are those of the superseded 12 March 2020 PDF (3-2.8, Table 3-7, p. 23); only the table number changed. The 2026 UFC keeps the requirements and refers to UFS 4-159-03 for the guidance chapters (heavy weather, vertical angles, design methods); UFS 4-159-03 has no page on WBDG on 21 December 2026, so those values are given from the 2020 edition and marked not established.

With wet nylon the UFC limit falls to 222.3 kN, and MEG4 stays at 392.3 kN. For wire, MEG4 allows 431.5 kN and UFC 261.5 kN.

## Where the spread comes from

- **One safety factor, same breaking load.** Both codes divide the same new-line MBL. MEG4 allows half of it; UFC asks for a factor of safety of 3.0. That gives a ratio of 1.5 for synthetic line and 1.65 for wire. The comparison reports the step "line working fraction of MBL" as the main cause.
- **Different questions.** UFC's factor is a quasi-static design factor for the whole mooring. It drops to 75 % of the intact value with one line lost; the 2020 edition also gave 2.5 for heavy weather moorings, a value the 2026 UFC moved to UFS 4-159-03. MEG4's 50 % is a working limit for a ship's line. PIANC's 60 % is where the winch brake should render, and it is taken on the ship design MBL, not the line MBL. It is shown for each line but left out of the spread.
- **The brake can govern.** The brake holds 0.60 × ship design MBL, and the MEG4 line limit is 0.50 × line MBL, so the brake renders first when the ship design MBL is under 0.83 of the line MBL. Here it holds 0.60 × 640 = 384 kN, below the 392.3 kN line limit and 0.489 of the line MBL: the brake renders before the line reaches its limit. A line stronger than the ship design MBL moves the governing check from the line to the brake.
- **Pretension.** The example uses 7.5 % of line MBL, the midpoint of the assumed PIANC range of 5 to 10 %. A percentage for MEG4 or UFC is not established.

## Not compared

BS 6349-4:2014 is not compared, because its clauses on mooring line loads and pretension are not held in a public source the repository can cite. UFS 4-159-03, the guidance that goes with the 2026 UFC, is not compared: it has no public page on WBDG on 21 December 2026. PIANC WG 186 is not compared either.
