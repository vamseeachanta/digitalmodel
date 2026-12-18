# OrcaFlex Module

## Overview
The OrcaFlex module provides comprehensive Python integration with OrcaFlex for offshore engineering analysis, including hydrodynamic analysis, mooring systems, and vessel dynamics.

## 🏗️ Standardized Folder Structure

### MANDATORY: All OrcaFlex analyses must follow this structure
```
<analysis_directory>/
├── .dat/                    # OrcaFlex data files
│   ├── original/           # Original unmodified files
│   ├── modified/           # Modified during iteration
│   └── archive/            # Timestamped archives
│
├── .sim/                    # OrcaFlex simulation files
│   ├── baseline/           # Initial results
│   ├── iterations/         # Iteration results
│   └── final/              # Converged results
│
├── configs/                 # Configuration files
├── results/                 # Analysis outputs
│   ├── csv/
│   ├── plots/
│   └── reports/
├── logs/                    # Execution logs
└── scripts/                 # Analysis scripts
```

### Key Benefits
- **Repeatability**: Consistent file locations across all analyses
- **Organization**: Clear separation of file types and versions
- **Automation**: Scripts know exactly where to find files
- **Version Control**: .dat/original tracked, .sim files can be gitignored

See [ORCAFLEX_FOLDER_STANDARD.md](../../../specs/modules/orcaflex/mooring-tension-iteration/ORCAFLEX_FOLDER_STANDARD.md) for complete details.

## Which generator to use

For a new OrcaFlex input file, use `modular_generator`. It is the only path that takes a
validated project spec and checks the finished model before publishing it.

```
modular-generator generate --input spec.yml --output model_dir
```

| Use for | Path | Note |
|---|---|---|
| New models from a project spec | `modular_generator/` | Default choice; command `modular-generator` |
| Changing an existing file between spec, modular and single YAML | `format_converter/` | Command `orcaflex-convert` |
| A base template plus a variation file | `template_generator.py` | `python -m digitalmodel.solvers.orcaflex.template_generator` |
| Library component files from equipment CSV tables | `library_generator.py` | Parts for `IncludeFile`, not a whole model |
| Mooring lines from a `MooringSystem` object | `subsea/mooring_analysis/orcaflex_generator.py` | Class `OrcaFlexModelGenerator` |
| Object settings as plain Python dicts | `orcaflex/model_builder.py` | Not a loadable OrcaFlex file |
| Existing scripts that assemble models from lookup tables | `model_generator/` | Also a class `OrcaFlexModelGenerator`; do not use for new work |
| Existing agent projects built from Jinja2 templates | `workflows/agents/orcaflex/generators/` | Do not use for new work |

Two different classes are named `OrcaFlexModelGenerator`, so import them by full path.

## Quick Links

[OrcaFlex Documentation](https://www.orcina.com/webhelp/OrcaFlex/Default.htm)

[OrcaWave Documentation](https://www.orcina.com/webhelp/OrcaWave/Default.htm)

[OrcFxAPI Documentation](https://www.orcina.com/webhelp/OrcFxAPI/Default.htm)
