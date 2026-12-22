# Six public-data fixes

Each issue has a separate local commit. The desk job handles publication.
No existing engineering result changed.

| Issue | PR | Outcome |
|---|---|---|
| [#1927](https://github.com/vamseeachanta/digitalmodel/issues/1927) | Pending · `93fcfc28e` | All 23 installed commands returned help outside the checkout. 40 CLI tests passed. |
| [#2128](https://github.com/vamseeachanta/digitalmodel/issues/2128) | Pending · `7aebc7f1d` | Pool and MPI runs retain the original outcome on checkpoint failure. 88 tests passed and one skipped. Other solver audit candidates remain open. |
| [#326](https://github.com/vamseeachanta/digitalmodel/issues/326) | Pending · `12577c31b` | Added spec summaries, mesh conversion and mesh quality reports. 51 tests passed. |
| [#2103](https://github.com/vamseeachanta/digitalmodel/issues/2103) | Pending · `75a3c9b66` | Reproduced the timing failure with one allowed CPU. Two CPUs passed. Recorded a CI proposal and kept the gate unchanged. 24 tests passed under normal affinity. |
| [#3888](https://github.com/vamseeachanta/digitalmodel/issues/3888) | Pending · `19cfc87be` | Both Git checkout modes reproduced the input digests and full strict comparison report on Linux. 35 tests passed. |
| [#390](https://github.com/vamseeachanta/digitalmodel/issues/390) | Pending · `20648948a` | Registered complete OrcaFlex spec lookup for all 12 catalogue entries. 56 tests passed. |

Table 1. Focused tests used the fleet Python environment. The CLI run used
distribution metadata generated from this checkout in the temporary environment.
The OpenFOAM layout test requires a temporary directory outside Git metadata.
No licensed solver ran. Native Windows behavior remains unverified.

The combined fast gate passed across 55 files with 1,208 passes and nine
skips. The engineering writing and repository structure checks passed.
Ruff reported six pre-existing findings in the diffraction CLI and OpenFOAM
batch module. Comparison with the base revision found no new lint findings.
