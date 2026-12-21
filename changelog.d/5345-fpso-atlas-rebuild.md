- parametric (#5345): atlas `fpso_mooring_full` is rebuilt as `385ee07b419b` after the wave
  spectrum grid change in `fpso_full_workflow.py`. The grid agrees with `ff145d68304b` to
  1.2e-5 N (relative difference 1.8e-12); no engineering value moves.
- CI (#5345): a pull request that changes an atlas, or a file an atlas fingerprint hashes, runs
  the atlas coverage and durable workflow tests in the fast gate. The durable workflow test was
  left to the nightly run as slow, so a stale atlas reached main.
