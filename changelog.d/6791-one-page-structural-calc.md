- code_sensitivity.structural_calc (#6791): `render_structural_calc` prints a one-page
  structural calculation on the #5698 template (answer, governing case, code and FE
  utilisations side by side with standard, edition and clause, blank sign-off) and an
  appendix (inputs, model, convergence, equilibrium, twin comparison, excluded peaks, run
  receipts). A FAIL or NOT_EVALUATED check shows in the answer line; missing evidence
  (no table, a headers-only table, None, NaN or blank text) reads "missing", while Rev 0
  reads "0". An empty check group gives NOT_EVALUATED. PASS requires an established
  reference and a utilisation at or below 1 before rounding. `write_structural_calc`
  adds the PDF where a renderer exists.
