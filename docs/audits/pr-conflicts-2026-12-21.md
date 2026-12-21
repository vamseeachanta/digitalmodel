# Pull request conflicts, 21 December 2026

Fifteen local branches include main at `24d653026976`. Each branch first merged
`4b244f982ac4` into the reviewed head. A second merge retained that history
and added the three changes that landed during testing.
No pull request was fully superseded on this revision of main.
No remote branches or pull request states changed.

| PR | Reviewed head | Local merge | Resolution | Passed | Skipped |
|---|---|---|---|---:|---:|
| #5539 | `ff1a7502e1f4` | `493227a93b85` | Keep the portable Git fixture and the nightly budget replay. | 675 | 1 |
| #5535 | `92715837b53c` | `f3877c8dafc5` | Keep the two-point sweeps and refresh the pull calculation from #5497. | 36 | 0 |
| #5532 | `8a4d6b0ccafb` | `4c6d80add4a0` | Retain both module reports and regenerate the inventory for 53 pages. | 67 | 0 |
| #5525 | `f210a7bc6247` | `78afcac6ae8e` | Keep independent documentation and atlas checks and the nightly budget. | 307 | 0 |
| #5524 | `f5bc3d7f9748` | `db21fa1b15f8` | Keep the 32-entry cache and verify independent reads after edits. | 448 | 7 |
| #5519 | `02203c646de7` | `50bab14a0c59` | Keep the nozzle corner and signed shear checks beyond #5505. | 21 | 14 |
| #5518 | `1006f2d4f656` | `92b4bb1f39dc` | Retain seven restored runs alongside the #5514 inventory. | 18 | 0 |
| #5499 | `33fa05ec6d3b` | `437be8e173b7` | Split the registry while preserving all 138 ordered rows, caching and provenance checks. | 1136 | 30 |
| #5496 | `1a806056509d` | `42aab1d1051c` | Keep the current calculation guide and local demo and report inputs. | 563 | 0 |
| #5322 | `0da69655eb53` | `4e47c200dccd` | Keep isolated imports and both report manifests. Preserve the additional leak checks. | 440 | 38 |
| #5313 | `62da7eb1d7c7` | `4e6dea268709` | Keep YAML reports and separate citation versions. Git merged cleanly. | 609 | 0 |
| #5302 | `43d815a7a6c5` | `6ea28c9cf44c` | Keep current fatigue tests, isolated imports and report source digests. | 438 | 38 |
| #4748 | `99968ac2838e` | `b0f3f12a5981` | Keep coupled verification and the current quasi-static report. Git merged cleanly. | 54 | 11 |
| #4746 | `74477fa6cd32` | `97003b50729e` | Add the mesh study to the heat-transfer roadmap from #4745. | 34 | 0 |
| #4744 | `ff5acf38718d` | `99e04f3d31fb` | Keep runtime selection, pinned reruns and the ladder mesh gate. | 864 | 1 |
| #4736 | `ccae50243bdb` | Left open | Decide whether equality at the wave-height limit counts as workable. | 12 on main | 0 |

The counts cover distinct Python 3.12 tests across the two local merges,
including targeted reruns after the setup queue and sensitivity changes.
Skipped tests and hosted CI remain unverified.
The separate smoke and repository contract run on the #5499 tree passed
all 515 tests. The input audit flagged an unused plotting switch in the
platform screen and code sensitivity examples. Removing it left both JSON
summaries byte-identical. The audit and its criteria are unchanged.

## Engineering results

- #5535 reproduces #5497. Required pull changes from 46.346890928 to
  46.362723254 t. The two responses to varying gravity change from
  +8.162334% and −6.678273% to −2.6539% and +2.6539%.
- #5532 retains the proposed single-pad-eye load correction from 3 R g
  to 5 R g. The merge changed report indexing only.
- #4736 would accept wave heights equal to the installation limit. Main
  requires a strictly lower wave height. The main tests for weather downtime
  passed. No merged result was tested for this pull request.

The head of #5302 is an ancestor of the reviewed #5322 head. Both were
outside main at the time of review. Recheck the overlap if either lands.
