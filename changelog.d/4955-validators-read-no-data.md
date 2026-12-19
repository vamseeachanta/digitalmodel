- orcaflex validators (#4955): a comment-only file and a folder without YAML files are now
  invalid, because nothing was validated. The validator, the modular converter and the format
  detector use one list of section names (`solvers/orcaflex/section_names.py`); names found in
  no OrcaFlex-written file of this repository give a warning. The converter now places
  stiffener, p-y model and other known sections in include order instead of last.
