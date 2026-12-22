- subsea.pipeline.free_span (#1732): `PipeSpanInput.stress_concentration_factor` and
  `gamma_s` multiply the VIV stress range before the S-N lookup (S_eff = S x SCF x gamma_s),
  in `assess` and `assess_modes`. Both default to 1.0, a neutral software default (factor
  not applied), so default results are unchanged; DNV-RP-F105 (2006) Table 2-2 gives one
  gamma_s = 1.3 for all safety classes, so supply it for a design check. The strake correction
  is not added: its formula needs a decision (see the issue).
