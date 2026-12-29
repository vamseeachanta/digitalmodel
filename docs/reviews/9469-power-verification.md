# Power report verification for PR #9469

All five revision U files rebuilt byte for byte after merging main at
`b9a1a4ff08`. GitHub identifies `4e6836999d` as the merge commit for
[#9074](https://github.com/vamseeachanta/digitalmodel/pull/9074). Its relay
source contains all four input checks cited in the protection guide.

## Revision U

The merge retained the complete PR versions of both inputs. GitHub and the
local Git tree agree on these blob IDs.

| Source | Main at `b9a1a4ff08` | PR at `73f56fe186` and after the merge |
| --- | --- | --- |
| Load flow | [8face3f941](https://github.com/vamseeachanta/digitalmodel/blob/b9a1a4ff08ec705409a35572a69c26d9f0cc29c7/src/digitalmodel/power/analysis/load_flow.py) | [659a2aa6d6](https://github.com/vamseeachanta/digitalmodel/blob/73f56fe18662cdaa505e072df12e64f963e8e07f/src/digitalmodel/power/analysis/load_flow.py) |
| Island detector | [8661c2a94e](https://github.com/vamseeachanta/digitalmodel/blob/b9a1a4ff08ec705409a35572a69c26d9f0cc29c7/src/digitalmodel/power/microgrid/island_detector.py) | [37d5b67c3b](https://github.com/vamseeachanta/digitalmodel/blob/73f56fe18662cdaa505e072df12e64f963e8e07f/src/digitalmodel/power/microgrid/island_detector.py) |

The [revision U manifest](https://github.com/vamseeachanta/digitalmodel/blob/73f56fe18662cdaa505e072df12e64f963e8e07f/docs/reports/modules/power/manifest.json)
binds 41 source files and four outputs. The rebuilt manifest itself has SHA-256
`8c7efce9ccc22179d7faa103ef95ede01f357bcbe2f75fad971463c8649ef63a`.
The worked results in `results.json` are byte-identical to main.

Run these checks from the repository root with the project environment active.
The first test builds in an empty directory and compares the HTML, README,
results, change history and manifest. The second verifies every digest.

```sh
python -m pytest -q \
  tests/reporting/test_power_module_report.py::test_rebuild_is_byte_identical \
  tests/reporting/test_power_module_report.py::test_manifest_binds_artifacts_and_sources
```

## Relay source

The [file at the merged revision](https://github.com/vamseeachanta/digitalmodel/blob/4e6836999dd8bfeee3dfc0bd8dd437aa1c94dc06/src/digitalmodel/power/protection/relay_coordination.py)
and the file used in the rebuild share Git blob
`d03f94da50ca37de4947bd2e720fd0e4f081ac90`.
The instantaneous pickup check is at line 127, the minimum operate current
check at 157, the restraint current checks at 158–162 and the required
margin checks at 259–261.

With the merge commit available locally, compare both blob IDs and read
the cited ranges directly from that commit.

```sh
revision=4e6836999dd8bfeee3dfc0bd8dd437aa1c94dc06
path=src/digitalmodel/power/protection/relay_coordination.py
git rev-parse "$revision:$path" "HEAD:$path"
git show "$revision:$path" | nl -ba | sed -n '121,127p;149,162p;223,261p'
python -m pytest -q tests/power/protection/test_relay_inputs_7106.py::test_guard_citations_point_to_the_merged_relay_checks
```

## Continual improvement

Include the full source revisions with future report reviews so the second
reader can reproduce the build from the same inputs.
