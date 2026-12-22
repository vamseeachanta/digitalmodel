---
name: orcaflex-template-library
description: Find a complete public OrcaFlex spec.yml by structure type or catalogue name before setting up a modular model.
---

# OrcaFlex template library

Use the repository checkout with its docs tree and Python environment.
Read the returned path to inspect or adapt the complete YAML.

```python
from digitalmodel.workflows.agents.orcaflex.spec_templates import get_orcaflex_template

spec = get_orcaflex_template("riser_lazy_wave")
print(spec)
```

Prefer an exact [catalogue name](../../../../docs/domains/orcaflex/library/templates/catalog.yaml)
when the configuration is known. Hyphens and underscores are interchangeable.
Broad queries return starting examples. Identify the selected example in the answer.

| Query | Example |
|---|---|
| riser | riser_catenary |
| mooring | mooring_buoy |
| installation | installation_subsea |
| jumper | jumper_rigid_subsea |
| pipeline | pipeline_installation |
| vessel | wind_turbine_fixed |

The vessel entry is a fixed turbine. A generic hull spec is unavailable.
For a hull or vessel Jinja fragment use the existing `template_library` module.
Keep project edits in a separate working directory. Review inputs before passing
the adapted spec to `modular-generator`. Lookup alone establishes no solver result.
