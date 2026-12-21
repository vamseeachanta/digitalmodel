- Duplicate engines (PRO-108, #5433): members of 13 calculation groups are compared on 50
  cases each (`scripts/audits/duplicate_engines/`, `docs/audits/duplicate-engines-2026-12-20.md`).
  Corrected: API STD 2RD collapse in `stress_calculations` and `APISTD2RDCollapse` used t/ID
  (up to 27.13 % high at D/t 10); `dnv_propagating_buckle_pressure` used SMYS for f_y
  (4.167 % high); two `PipeCapacity` copies raised `TypeError` for a plain external pressure in
  the RP 1111 propagation minimum wall; three plate shear-buckling coefficients used
  5.34 + 4(b/a)^2 for a < b (12.74 % low); two rainflow counters rounded the reported ranges;
  the parachute drag used a shortened lbf-to-N factor. Each corrected member calls the shared
  function where its interface allows.
