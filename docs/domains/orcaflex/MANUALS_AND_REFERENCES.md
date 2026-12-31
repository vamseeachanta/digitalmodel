# OrcaFlex & OrcaWave Manuals and References

Last Updated: 2026-12-26

## Official Online Documentation

### OrcaFlex (Dynamic Analysis)
| Resource | URL |
|----------|-----|
| OrcaFlex Help (online) | https://www.orcina.com/webhelp/OrcaFlex/Default.htm |
| OrcaFlex Help (download) | https://www.orcina.com/wp-content/uploads/releases/114/OrcaFlexHelp.zip |
| Resources & Examples | https://www.orcina.com/resources/ |
| Documentation Landing | https://www.orcina.com/resources/documentation/ |
| Technical Papers | https://www.orcina.com/resources/papers/ |
| Release Notes | https://www.orcina.com/releases/ |

### OrcaWave (Diffraction/Radiation)
| Resource | URL |
|----------|-----|
| OrcaWave Help (online) | https://www.orcina.com/webhelp/OrcaWave/Default.htm |
| OrcaWave Help (download) | https://www.orcina.com/wp-content/uploads/releases/114/OrcaWaveHelp.zip |

### OrcFxAPI (Programming Interface)
| Resource | URL |
|----------|-----|
| OrcFxAPI Help (online) | https://www.orcina.com/webhelp/OrcFxAPI/Default.htm |
| OrcFxAPI Help (download) | https://www.orcina.com/wp-content/uploads/orcaflex/help/OrcFxAPIHelp.zip |
| Python Interface Training | https://www.orcina.com/wp-content/uploads/training/An%20introduction%20to%20the%20Python%20interface%20to%20OrcaFlex.zip |

### Key Topic Pages (Direct Links)
| Topic | OrcaFlex URL |
|-------|-------------|
| Text Data Files (YAML) | https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles.htm |
| YAML Examples | https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles,Examplesofsettingdata.htm |
| Variation Models | https://www.orcina.com/webhelp/OrcaFlex/Content/html/Variationmodels.htm |
| Data Files Overview | https://www.orcina.com/webhelp/OrcaFlex/Content/html/Datafiles.htm |
| OrcaWave Text Files | https://www.orcina.com/webhelp/OrcaWave/Content/html/Userinterface,Textdatafiles.htm |
| OrcaWave Data: Environment | https://www.orcina.com/webhelp/OrcaWave/Content/html/Data,Environment.htm |
| OrcaWave Data: Calculation | https://www.orcina.com/webhelp/OrcaWave/Content/html/Data,Calculationandoutput.htm |
| OrcaWave Results: Load RAOs | https://www.orcina.com/webhelp/OrcaWave/Content/html/Results,LoadRAOs.htm |

## Current Software Versions

- OrcaFlex 11.6c (released 2026-02-23)
- OrcaFlex 11.6 (released 2025-11-13)
- DLL Version tested in repo: 11.5e

## YAML Format Reference (OrcaFlex & OrcaWave)

### File Structure
```yaml
%YAML 1.1
# Type: Model
# Program: OrcaFlex 11.6c
---
General:
  UnitsSystem: SI
  ...
Environment:
  WaterDepth: 1500.0
  ...
...
```

### Critical Rules
1. UTF-8 encoding mandatory
2. Indentation with SPACE characters only (convention: 2 spaces), never TAB
3. Name: value syntax (colon + space before value)
4. Referenced objects must precede references (line types before lines, vessels before connections)
5. Only active data can appear in YAML; set configuration flags before dependent parameters
6. Comments (`# text`) are not preserved when OrcaFlex re-saves the file
7. IncludeFile directive for modular composition
8. Expression evaluator with `=` prefix (e.g., `=4+3`, supports `pi`, trig functions, `if()`)
9. Variables section for reusable named values

### File Types
| Extension | Format | Notes |
|-----------|--------|-------|
| `.dat` | Binary | Stronger version compatibility, stores hidden/inactive data |
| `.yml` | YAML text | Human-readable, active data only, ideal for QA/archival/automation |
| `.sim` | Simulation | Generated analysis results (3-4 MB typical) |

### Variation Models (Parametric Studies)
```yaml
BaseFile: parent.dat
Environment:
  WaveTrains:
    Wave1:
      WaveHeight: 2.2
```
Variation files store only differences from a parent model. Changes to parent auto-propagate.

### Common YAML Pitfalls (from repo experience)
| Wrong | Correct | Notes |
|-------|---------|-------|
| `WaterDensity` | `Density` | Under Environment section |
| `SeabedModel: Flat` | `SeabedModel: Elastic` | Valid options: Elastic, Nonlinear soil model |
| `StageDuration: [0, 10]` | `StageDuration: [8, 16]` | All stage durations must be positive |
| Hybrid YAML structure | Flat or include-based only | See CRITICAL_YAML_FORMAT_FINDINGS.md |

## OrcaWave-Specific Reference

### Capabilities
- Diffraction/radiation analysis via potential flow theory
- Added mass and damping matrices
- Load RAOs and displacement RAOs
- QTF (Quadratic Transfer Function) calculations
- Multi-body interaction analysis
- Results export to OrcaFlex (.owr files)

### OrcaWave File Types
| Extension | Format |
|-----------|--------|
| `.owd` | Binary model data |
| `.yml` | YAML text model |
| `.owr` | Results file (importable by OrcaFlex) |
| `.gdf` | Panel mesh geometry |

### OrcaWave YAML Ordering Constraints
- Referenced objects must appear before references
- Solve type must be set before QTF calculation method data
- Active data must precede dependent settings

## OrcFxAPI Reference

### Supported Languages
- Python (recommended for automation/scripting)
- MATLAB (recommended for automation/scripting)
- C++ (recommended for software integration)
- Delphi (recommended for software integration)

### Python Quick Start
```python
import OrcFxAPI

# Version check
print(OrcFxAPI.DLLVersion())  # Not Version()

# Create and manipulate model
model = OrcFxAPI.Model()
vessel = model.CreateObject(OrcFxAPI.otVessel, "FPSO")
model.CalculateStatics()
model.SaveData("output.dat")
model.SaveSimulation("output.sim")
```

## In-Repo Documentation Map

Checked against the tree on 26 Dec 2026 (#7600). Every path below exists.

### Skills (agent capabilities)
| Skill | Path | Purpose |
|-------|------|---------|
| OrcaFlex agent | `.claude/skills/engineering/orcaflex-agents/orcaflex/` | OrcaFlex analysis guidance and API notes |
| OrcaFlex template library | `.claude/skills/eng/orcaflex-template-library/` | Find a public modular `spec.yml` by structure type or catalogue name |
| OrcaFlex jumper analysis | `.claude/skills/orcaflex-jumper-analysis/` | Jumper-library cases and parametric YAML |
| Diffraction spec converter | `.claude/skills/diffraction-spec-converter/` | DiffractionSpec YAML to AQWA or OrcaWave decks; legacy deck import |
| Fatigue assessment | `.claude/skills/fatigue-assessment/` | Load-block fatigue damage from stress histories |

The other 21 skills that this table listed before (the OrcaWave core agent,
line wizard, batch manager, file conversion, post-processing and others) are
no longer in this repository.

### Code
| Area | Path |
|------|------|
| OrcaFlex solver tools, modular model generator | `src/digitalmodel/solvers/orcaflex/`, `src/digitalmodel/solvers/orcaflex/modular_generator/` |
| OrcaWave tools | `src/digitalmodel/orcawave/` |
| Private help retrieval | `scripts/retrieve_orcina_help.py` (see below) |

### Domain Docs
| Doc | Path | Purpose |
|-----|------|---------|
| YAML format findings | `docs/domains/orcaflex/CRITICAL_YAML_FORMAT_FINDINGS.md` | Known YAML pitfalls |
| File requirements | `docs/domains/orcaflex/FILE_REQUIREMENTS.md` | Format specs |
| Human-friendly YAML | `docs/domains/orcaflex/HUMAN_FRIENDLY_YAML_FORMAT.md` | Readable format guide |
| Batch YAML | `docs/domains/orcaflex/orcaflex-batch-yml.md` | Batch config format |
| Examples catalogue | `docs/domains/orcaflex/examples/catalog/` | Download statistics and listing of the public Orcina examples (55 OrcaFlex files in 40 archives, `complete_catalog.md`) |
| Modular examples | `docs/domains/orcaflex/examples/modular/` | Converted copies of the public examples in the modular layout (50 folders) |
| OrcaWave examples | `docs/domains/orcawave/examples/` | L01 to L06 examples and their parameter reference |

The examples knowledge base under the OrcaFlex agent's `context/` folder
(`examples_index.json`, `examples_knowledge.json`,
`examples_knowledge_summary.md`) is no longer in this repository; the
catalogue and modular folders above replace it.

## LLM Ingestion Notes

No document-index pipeline or knowledge-base skill is held in this repository.
The earlier plan to convert the offline help (OrcaFlexHelp.zip, OrcaWaveHelp.zip)
to Markdown on a private data drive is superseded by the private help retrieval
below; the historical drive locations are not evidence that a converted corpus
exists. The repository already contains [converted OrcaWave help](../orcawave/reference/INDEX.md).
The private retrieval command returns citation pointers and excludes licensed
section text from its JSON output.

## Private help retrieval

`scripts/retrieve_orcina_help.py` searches an explicitly configured private wiki
through read-only `gh api` requests. Supply `--wiki-repo <organisation/repository>`,
`--prefix <corpus-directory>` and a query; `--revision` defaults to `main` and
is resolved to one commit before topic blobs are read. Product directories
below the prefix are `orcaflex`, `orcawave` and `orcfxapi`.

Ranking operates on Markdown sections, preserving code fences. JSON output
contains topic and section pointers, line numbers, Orcina attribution and
source URLs. It excludes licensed section text. There is no public-corpus
fallback and no solver interface is imported or called.

A truncated private tree fails explicitly rather than returning an incomplete
result. Corpus placement, live demonstrations over all three products and
agent-skill wiring remain open under #2004. Existing converted files and the
historical ingestion locations are not evidence of private-corpus readiness.
