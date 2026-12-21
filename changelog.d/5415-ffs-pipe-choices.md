- asset_integrity Level 2 LML (#5415): t_c is no longer t_min alone. Both t_min and
  the mean wall outside the flaw less FCA are evaluated, the lower RSF governs, and
  the basis is named beside the result (`t_c_basis`). The governing API 579-1 Part 5
  text is not held in the repository. FFS campaign demo: PIPE-03 RSF 0.991 to 0.812
  (REPAIR to RE_RATE), PIPE-02 RSF 1.000 to 0.892 (risk 6 to 12).
- structural.pipe_capacity (#5415): the API STD 2RD burst factor k comes from
  `k_basis`; without it the lowest k governs. `k_used` is reported.
- Demo 02 prints the calculated external pressure, 5.026 MPa, instead of the fixed
  text "5.02 MPa".
