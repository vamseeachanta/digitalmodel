- GTM demo 1 (#5242): the allowable span and the verdicts come from `SpanAllowableLength`,
  the in-line and cross-flow screens of DNV-RP-F105 (February 2006) Sec. 2.3. The 8 inch pipe
  at 1.0 m/s goes from 15.9 m to 7.96 m. A span that violates the in-line screen is `FAIL_IL`
  and no longer passes. `a_over_d` and `FAIL_LOCKIN` are removed.
