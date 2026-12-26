- subsea.pipeline.free_span (#3839, first slice): `span_modes` reads FE modes (frequency,
  IL or CF, unit-amplitude stress) from a CSV or YAML table, and `FreespanVIVFatigue.assess_modes`
  sums the DNV-RP-F105 Sec. 4 stress-range damage over them in place of the beam formula.
  The multi-mode total is an independent-mode approximation: each mode's full-year damage at
  its own maximum stress range is added, without the F105 Appendix A spatial coincidence,
  weak-mode reduction, combined IL/CF stress or combined cycle frequency (stated in
  `ModalFatigueResult.method`). `modal_fatigue` takes gamma_s and the SCF from the input, as
  `assess_modes` does. Tables that repeat a field, use a YAML `<<` merge key or
  raise a csv parser error under strict parsing (for example an unclosed quote) are refused
  with the file and the physical line the parser reached. One current speed; wave scatter, direct wave loading and the Sec. 2 screening criterion
  remain open.
