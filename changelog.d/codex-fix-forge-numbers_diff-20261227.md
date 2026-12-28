- `scripts/reusable/numbers_diff.py` compares numeric results at two commits and reports signed changes and the recorded safety direction. A change above 1% in magnitude or away from zero returns exit code 1.
  Replay rejects ambiguous YAML numbers such as `1:30` and `012`, reads `1.0e6` as a number and converts quantities to declared or documented units. It rejects ASCII periods and double slashes in units and checks unit names even when they match.
  `bbl`, `bbls`, `barrel` and `barrels` all mean 42 US gallons, including in rates such as `barrels/day`.
