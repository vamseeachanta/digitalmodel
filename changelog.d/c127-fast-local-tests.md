- tests: `scripts/test_changed.sh` (`make test-changed`) runs the pull request
  gate's selection for the branch locally, over all cores and without
  `.pytest_cache`; `--all` runs the nightly set. The gate's pytest runs skip the
  cache plugin, and 99 unchanged tests over 5 s carry the `slow` mark.
