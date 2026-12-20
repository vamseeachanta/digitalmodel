- CI (#5345): when the fast gate selects `tests/report_pack`, the workflow opens the browser
  once before the tests, so the first browser start on a fresh runner no longer counts against
  the 60 s limit of `test_example_pack_end_to_end`. The test and its limit are unchanged.
