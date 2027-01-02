- `config/ci/module-families.json` holds no rows, so it is the same on every
  branch and cannot conflict. `generate_module_families.py --check` now refuses a
  version-two row even when it matches the rules; `--prune` removes it.
