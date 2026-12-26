# Issue 2090: YAML context and diagnostic provenance audit

- Issue: [#2090](https://github.com/vamseeachanta/digitalmodel/issues/2090)
- Status: audit done; two defects reproduced and repaired, plus a crash in the second repair (section 5); no blanket refactor.
- Date: 2026-12-24

## 1. Defect classes from issue 716

1. A walker erases sequence edges or gives a list item, or a key, the context of its parent mapping.
2. Deduplication drops distinct source locations.
3. A construction error hides findings already collected from the nodes.

## 2. Modules inspected

Every file under `src/` and `scripts/` that walks `yaml.nodes` objects or reads `start_mark`.

| Module | Walk | Finding |
|---|---|---|
| `solvers/orcaflex/yaml_timestep_validation.py` | path-tracked node inventory | Class 1 reproduced: a complex key under `General` took the `General` path (section 3) |
| `solvers/orcaflex/yaml_validator.py` | calls `inspect_source`, then `safe_load` | Class 3 already handled: source findings are added after a parse error |
| `solvers/orcaflex/modular_generator/input_manifest.py` | include references by node identity | No defect: an aliased node is one source location; keys are names only |
| `solvers/orcaflex/corpus_inventory.py` | issue set, no locations | Class 2 not applicable. Key equality used raw text only, so `1`/`0x1` was missed; repaired in section 5 |
| `common/fast_yaml.py` | flow-span check | Positions only; no context or diagnostics |
| `drilling_riser/generic_campaign.py` | value and line per leaf | Reads its own generic specification only; duplicates keep the last value and its line |
| `scripts/check_spec_validity.py` | schema location to line | Duplicate keys are refused before lookup; merged fields report the parent line by design |
| `scripts/riser_capability/build_orcaflex_riser_provenance_evidence.py` | canonical digest | Refuses complex, duplicate and merge keys |
| Duplicate-key loaders (`cathodic_protection/design_spec.py`, `code_checks/plan_appraisal_report.py`, `hydrodynamics/diffraction/*`, `hydrodynamics/roll_damping_benchmarks.py`, `riser_database/loader.py`, `hydrodynamics/diffraction/convergence_study_schema.py`) | constructor | Refuse on the first duplicate; no context is inferred |

## 3. Reproduced defect and repair

`_inventory` pushed a complex mapping key with its parent's path. For

```yaml
General:
  ? {DynamicsSolutionMethod: Implicit time domain, ImplicitUseVariableTimeStep: true, ImplicitVariableMaxTimeStep: 0.125}
  : x
```

`inspect_source` returned no finding, as if the key's content were assigned in `General`.
`validate_orcaflex_yaml` then reported only the construction error for the unhashable key.
A sequence key gave the wrong message "belongs in General, not this section".

Repair: a key node takes a separate `KEY_EDGE` path step. Its content never gets `General`
placement or a known-section placement, so the time step is reported as unresolved context
with its source line.

## 4. Adversarial review

- *Could the change hide an error?* Placement for scalar keys is unchanged; only mapping
  and sequence keys gain the edge. Under a known section, a complex key now gives a
  context warning, not "belongs in General"; construction still refuses the file.
- *Native acceptance?* None is claimed. The check stays an offline source profile.
- *Traversal bound?* The edge adds one tuple element per key path; visit counting is unchanged.

## 5. Follow-up: resolved-value duplicate keys in the corpus census

`corpus_inventory._node_issues` compared scalar keys by raw text. `1: x` and `0x1: y`
both resolve to the integer 1, so `yaml.safe_load` keeps one entry, yet the file was
counted as a `local_census`. The same held for `1`/`1.0`, `true`/`yes`, `010`/`0x8`
and `.nan`/`.NaN` (PyYAML returns one shared NaN object).

Repair: a scalar key is a duplicate when its raw text or its safe-constructed value
matches an earlier key. Raw-text matches such as `"1"`/`1` are still refused, so no
file that was refused before is now accepted. A key that cannot be built (for example
`2026-02-30`) or has an unknown tag falls back to its raw text. The committed public
inventory regenerates byte for byte.

Follow-up crash (after the merge of #7153): the first repair caught only
`YAMLError`, `ValueError`, `TypeError` and `OverflowError`. An explicit core tag that
does not fit its text raises other errors in PyYAML's constructor: `!!int ''` and
`!!float ''` raise `IndexError`, `!!bool maybe` raises `KeyError`, and
`!!timestamp 10:30` raises `AttributeError`. Nothing above caught them, so one such
key stopped the whole run and no artifact was written. Every exception now falls
back to the raw text, so these files are counted as `local_census` again, as before
the first repair.
