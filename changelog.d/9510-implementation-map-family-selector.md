- docs/registry/implementation-map.yaml (#9510): drop the `validate_family_map`
  candidate row that #9357 removed from `scripts/ci/select_family_tests.py`, and
  move `validate_revisions` to line 69, so the reference check on main passes again.
