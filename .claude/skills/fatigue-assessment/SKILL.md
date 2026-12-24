---
name: fatigue-assessment
description: Assess load-block fatigue damage and life from stress histories or histograms, export traced reports, or connect signed jumper bend-radius histories to fatigue.
---

# Fatigue assessment (registered skill)

This file registers the fatigue-assessment skill for native agent discovery.
The contract is maintained in one place,
`docs/skills/fatigue-assessment/SKILL.md`. Read it in full before running an
assessment; it states the input rules, the curve-selection limits, the export
behaviour and the calculation basis. The frontmatter above is kept identical to
that file by `tests/fatigue/test_fatigue_skill_registration.py`.

## Files

| Path | Content |
| --- | --- |
| `docs/skills/fatigue-assessment/SKILL.md` | Canonical skill contract |
| `docs/skills/fatigue-assessment/input.schema.json` | JSON schema generated from `AssessmentInput.model_json_schema()` |
| `docs/skills/fatigue-assessment/example.input.json` | Synthetic three-case input used by the end-to-end test |
| `src/digitalmodel/fatigue/assessment.py` | `AssessmentInput`, `assess_fatigue` |
| `src/digitalmodel/fatigue/assessment_export.py` | `export_assessment` (JSON, Excel, HTML, PDF when a renderer is installed) |
| `src/digitalmodel/subsea/connectors/fatigue.py` | `assess_jumper_fatigue` (signed bend-radius history to fatigue) |

## Run

```python
import json
from pathlib import Path

from digitalmodel.fatigue.assessment import AssessmentInput, assess_fatigue
from digitalmodel.fatigue.assessment_export import export_assessment
from digitalmodel.reporting import DocumentMeta

data = json.loads(Path("docs/skills/fatigue-assessment/example.input.json").read_text())
inp = AssessmentInput.model_validate(data)
result = assess_fatigue(inp)  # block damage, life, utilisation, governing case
artifacts = export_assessment(inp, Path("out"), document=DocumentMeta(...), pdf="auto")
```

`DocumentMeta` needs the document number, revision, title, project, client,
date and revision history; see the canonical contract.

## Output

`AssessmentResult` carries per-cycle endurance and damage, per-case damage,
block damage, unfactored life in years (null for zero damage), design
utilisation including the design fatigue factor, `passed` against
utilisation `<= 1.0`, and `governing_load_case`, the case with the largest
damage contribution.

## Limits

The example input is synthetic: its result is a wrapper check, not the fatigue
life of any component. The S-N curve class is an engineering selection from the
qualified weld or detail classification; geometry alone does not establish it.
No mean-stress, thickness, multiaxial or hot-spot correction is applied.
