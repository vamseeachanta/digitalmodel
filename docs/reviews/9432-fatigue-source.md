# Fatigue report source verification for PR #9432

All 14 source files at [commit `5ebb098265`](https://github.com/vamseeachanta/digitalmodel/commit/5ebb0982654878ec4851b44a15d052c30f37adea)
match the SHA-256 digests in the [report manifest](https://github.com/vamseeachanta/digitalmodel/blob/8dcb691e46b2a78d1a6996871bc2ff9406e086ff/docs/reports/modules/fatigue_apps/manifest.json).
The next commit, `8dcb691e46`, recorded the revision in the builder, HTML and manifest.

The heading correction distinguishes the two source versions. GitHub lists
blob `5067329ac626afd09cdd91601fdaac36179053f2` for `integrated_processor.py`
at the reviewed commit. Its SHA-256 is
`fb8679709c50072835b7a6baca2511e26c79435ace6df46543a97c2c59c2391b`.
The parent commit, `760744c2ca`, lacks the modulo operation and fails this comparison.

## Repeat the check without a local Git history

Run this Python 3 snippet with access to GitHub. It reads the published manifest
and hashes the exact bytes at the source revision, independently of the checkout.

```python
import hashlib
import json
from urllib.request import urlopen

base = "https://raw.githubusercontent.com/vamseeachanta/digitalmodel"
report = "8dcb691e46b2a78d1a6996871bc2ff9406e086ff"
source = "5ebb0982654878ec4851b44a15d052c30f37adea"
with urlopen(f"{base}/{report}/docs/reports/modules/fatigue_apps/manifest.json", timeout=30) as response:
    manifest = json.load(response)
if manifest["reviewed_source_revision"] != source or len(manifest["sources"]) != 14:
    raise ValueError("Unexpected source revision or file count")
for path, expected in manifest["sources"].items():
    with urlopen(f"{base}/{source}/{path}", timeout=30) as response:
        actual = hashlib.sha256(response.read()).hexdigest()
    if actual != expected:
        raise ValueError(f"{path} has SHA-256 {actual}, expected {expected}")
print("All 14 source digests match")
```

## Continual improvement

Include the reviewed Git object in future review packages so readers can verify source bytes offline.
