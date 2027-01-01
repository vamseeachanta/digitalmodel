# Screening report source verification for PR #9455

All nine source hashes and all four artifact hashes match the Git blobs at
the reviewed head `7e965451dd52103696cc084989de72a7570b0f29` and after merging
main at `a1c98fe8d7c33478185bcd5d3c2bf16a74b8bdf1`. The builder reproduced all
five delivered files byte for byte, including the manifest, with the original
styles, imports and source hashes.

Main commit `3f6803eb8f` changed how `onshore_layout.py` handles GeoTIFF
NODATA. Rebuilding revision B updated that source digest in the HTML and
manifest and the HTML digest in the manifest. The calculation results
remain byte-identical.

The Git tree at `8a4a7892be` explains the earlier mismatch. It lacks the
builder and report test. The four files that differ are
`onshore_layout.py`, `screening.py`, `line_pipe.py` and `test_screening.py`.
The defaults and both styling files (`brand.css` and
`turbulent-flat-plate-verification.html`) have the same Git blob IDs at both
revisions. The two styling files were unavailable in the review snapshot.

## Repeat the check

Run this from the repository root on the PR branch. The manifest digest pins
the complete list of paths and expected SHA-256 values for each revision.
Git supplies the unmodified bytes even if a local editor has changed line
endings.

```sh
python - <<'PY'
from hashlib import sha256
import json
from subprocess import check_output

report = "docs/reports/modules/field_development_screening/"
pins = {
    "7e965451dd52103696cc084989de72a7570b0f29": "a9ff6e0f0ffa898e86231d4dd60838beeaf2e536fdc330bb621559dfd2899116",
    "HEAD": "07616fbc7d2223eb42d97cfc8a4a9ee550af75e57a01507f85aa6cbeea1d2f09",
}
for rev, pin in pins.items():
    raw = check_output(["git", "cat-file", "blob", f"{rev}:{report}manifest.json"])
    if sha256(raw).hexdigest() != pin:
        raise SystemExit(f"{rev} manifest mismatch")
    manifest = json.loads(raw)
    for group, prefix in (("sources", ""), ("artifacts", report)):
        for name, expected in manifest[group].items():
            path = f"{rev}:{prefix}{name}"
            data = check_output(["git", "cat-file", "blob", path])
            if sha256(data).hexdigest() != expected:
                raise SystemExit(f"{path} digest mismatch")
        print(rev, len(manifest[group]), group, "matched")
PY
python -m pytest -q tests/reporting/test_field_development_screening_module_report.py
```

All 17 tests passed. `test_manifest_binds_artifacts_and_sources` checks the
checkout. `test_rebuild_is_byte_identical` compares a fresh build with each
committed file, including the source table in the HTML.

## Continual improvement

Include every manifest source in future review snapshots so the second reader
can rebuild the report directly.
