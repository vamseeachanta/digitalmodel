# Power report digest for PR #9809

The [complete page](https://raw.githubusercontent.com/vamseeachanta/digitalmodel/a8f3c8380d51e9aff7305fd32e460efcd743b6a4/docs/reports/modules/power/index.html)
matches the [manifest](https://raw.githubusercontent.com/vamseeachanta/digitalmodel/a8f3c8380d51e9aff7305fd32e460efcd743b6a4/docs/reports/modules/power/manifest.json).
SHA-256 over all 135,962 bytes is
`5533ab2f2ffc8cbd13831c5337d4fdfb70ad56d6410390151aa395b3ebacc273`.

## Reproduce the page from the base revision

Run this check from the repository root on the PR branch. It replaces the two
64-byte source digests at their zero-based offsets in the original HTML.
It computes the new hash before reading the revised page or its manifest.

```python
import json
import subprocess
from hashlib import sha256
from pathlib import Path

base = "9f764a65514acda98ede8725f78b5d51bfeca446"
report = Path("docs/reports/modules/power")
page = bytearray(subprocess.check_output(["git", "show", f"{base}:{report.as_posix()}/index.html"]))
for offset, source in [
    (95991, "src/digitalmodel/power/protection/arc_flash.py"),
    (96150, "tests/power/protection/test_arc_flash_lee_8056.py"),
]:
    page[offset:offset + 64] = sha256(Path(source).read_bytes()).hexdigest().encode("ascii")

digest = sha256(page).hexdigest()
print(len(page), digest)
assert digest == "5533ab2f2ffc8cbd13831c5337d4fdfb70ad56d6410390151aa395b3ebacc273"
assert page == (report / "index.html").read_bytes()
assert digest == json.loads((report / "manifest.json").read_bytes())["artifacts"]["index.html"]
```

In `tests/reporting/test_power_module_report.py`, `test_rebuild_is_byte_identical`
compares a fresh build with the committed files. `test_manifest_binds_artifacts_and_sources`
hashes the files against the manifest.

## Continual improvement

Include the complete HTML or a link pinned to its commit in future review packages.
