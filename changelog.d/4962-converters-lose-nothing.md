- orcaflex converters (#4962): `modular_to_single` fails, and writes no file, when an include
  is missing or empty. The template generator refuses a name that matches several files and
  no longer picks the first file found. A buoy `Cm` column is converted to the added-mass
  coefficient (Ca = Cm - 1). The example downloaders share one manifest layout, and model
  merging has one rule for includes and one for variations
  (`solvers/orcaflex/model_merge.py`).
