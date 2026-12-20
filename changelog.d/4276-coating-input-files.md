- cathodic_protection (#4276): the three coating sensitivity inputs `config/input/cp_*_coating.yaml`
  run again. Their `coating.resistance_ohm_m2` values had no source and no thickness, which the
  DNV-RP-F103 (2010) solver refuses since #5393, so they are removed; the breakdown values are
  now given as the Annex 1 constants `coating_breakdown_a` and `coating_breakdown_b`, which the
  solver reads (it did not read the former `coating_*_breakdown_pct` keys). On main, mean current
  demand against good (a = 0.005, b = 0.002) is -48.3 % (excellent), +100.0 % (average) and
  +200.0 % (poor), not the 60 to 70 %, 50 % and 150 % the files stated; the attenuation length
  does not change. `scripts/generate_coating_comparison_report.py` computes its data from the
  solver instead of fixed numbers, and `docs/domains/cathodic_protection/CP_ANALYSIS_FINDINGS.md`
  withdraws the results the solver does not give.
