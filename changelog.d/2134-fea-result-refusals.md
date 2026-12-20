- FEA result readers (#2134, PRO-83): a missing, unreadable or repeated result
  raises `ValueError`; it is no longer passed on as a lower or zero stress.
  ANSYS: the summary keeps the largest of all `MAXIMUM SEQV`/`USUM` lines,
  not the first. A PRETAB row that is overflowed, has a dropped exponent
  letter or is short, or that repeats an element, is refused; such rows were
  skipped before. `compare_load_cases` reports `None` for a missing maximum,
  and `extract_max_values` gives NaN for no values and refuses a NaN value.
  CalculiX: `get_max_von_mises` and `get_max_displacement` refuse a file
  without the field. MYSTRAN: stress rows need one finite value per column,
  vector rows need finite values, and an element or grid listed again with
  different values is refused. An F06 without von Mises, displacement or SPC
  rows is no longer reported as zero; `extract_results` gives `None`.
