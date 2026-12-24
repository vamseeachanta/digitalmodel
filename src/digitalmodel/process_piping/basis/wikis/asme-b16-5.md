---
code_id: asme-b16-5
publisher: ASME
revision: "2013"
---
Public reference record, checked 2026-12-21 against a held copy of the 2013
edition. No standard text or tables.

Rules used by `process_piping/flange_rating.py`, as read in B16.5-2013:
linear interpolation between tabulated temperatures and none between classes
(para. 2.1, p. 2); rating at the shell temperature and the -20 F lowest-row
limit (para. 2.4, p. 2); system test at 1.5 x the 100 F rating rounded up to
the next 25 psi (para. 2.6, pp. 2-3); shell test of flanged fittings by the
same rule (para. 8.2.2, p. 14).
The "Min. to 100 F" lowest row of later editions is applied as read from
public reports; confirm against the cited edition.
Pressure-temperature ratings are user-supplied input for the edition in use.
Edition: https://www.asme.org/codes-standards/find-codes-standards/b16-5-pipe-flanges-flanged-fittings-nps-1-2-nps-24-metric-inch-standard
Multi-source check, 23 Dec 2026 (docs/standards/code-provision-source-check-process-thermal-corrosion-economics.yaml, row pp.b16_5.min_to_100_row):
assumed. The 2020 front matter on asme.org lists the Summary of Changes but does not include it.
