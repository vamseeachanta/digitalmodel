- viv: the legacy core `orcaflex.viv_screening.viv_screening` no longer passes a case whose
  physical inputs are left at the illustrative model defaults (`screening_pass=False`,
  `disposition="undeclared_inputs"`, #3283 V09). A cross-flow locked mode with zero modelled
  A/D (band edge Vr = 4 or 8, or suppressed response) reports `a_d_ratio=None` instead of 0.0,
  so the adapter's A/D and fatigue proxy are not evaluated (V02); a positive A/D or proxy that
  four or six decimals would round to zero keeps four significant figures (V03).
