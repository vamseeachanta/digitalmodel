- engine: a misspelled top-level or `default` key is refused before the input is merged with the
  module base configuration; the message names the key and the nearest known key
  (`digitalmodel.common.input_keys`, key table `base_configs/workflow_keys.yml` written by
  `scripts/audits/workflow_keys.py`). `parametric_run` leaves a variant column that is only a label
  out of the run, with a warning. The 21 registry workflows that still had an input without effect
  now name it in `inputs_not_used` or are listed as harmless with the reason; the sample FFT of
  `time-series` now reads its `fft` block instead of built-in defaults. A nightly test runs the
  unused-input sweep (#5415).
