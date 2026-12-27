- floating_wind module report revision J: `economics_report`, the LCOE/TOTEX data sheet checked cell by cell against closed forms; `lcoe_data_sheet` refuses a result that `compute_lcoe(econ)` does not reproduce (F24), part of #7105.
  The report `results.json` gains the `economics_report` block and `manifest.json` takes the new file digests; no existing value changes.
