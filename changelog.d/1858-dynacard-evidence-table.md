- marine_ops.artificial_lift.dynacard (#1858, #1864, #1874): new
  `dynacard/evidence.md` tabulates, for classification, load calculation and
  pump fillage, the data that tests each claim (synthetic, normalized plate or
  archive, published worked example, field capture), what it proves and what
  is missing. The downhole card, fillage and fluid load agree with the stored
  results of a second analysis program on the retained field captures; the
  RP 11L correlations reproduce three published examples; classifier field
  accuracy remains NOT_EVALUATED. README, docstrings and the troubleshooting
  explorer drop "AI-driven" and "pump health assessment" wording, mark the
  legacy finite-difference solver as unqualified, and state that
  classifier confidence is synthetic class separation. New test isolates the
  fillage rule on the stored downhole cards (within 0.83 percentage point of
  the stored values; criterion 1.0). No data added.
