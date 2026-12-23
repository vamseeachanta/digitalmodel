- tests: the slowest tests of the full suite take less time with the same assertions. The nightly
  unused-input sweep (`scripts/audits/unused_inputs.py`) overlaps its forked engine runs while
  processors are idle, so `platform-screen` returns the same 193 rows in 350 s instead of 2,540 s;
  the riser provenance build (`scripts/riser_capability/build_orcaflex_riser_provenance_evidence.py`)
  normalizes its 1,700 comparison YAML files over forked processes and memoizes repeated scalars
  (137 s to 42 s, committed evidence unchanged); the Blender batch directory tests simulate Blender as
  the other wrapper tests do; and two berth mooring tests share one 0-100-200 s campaign build.
