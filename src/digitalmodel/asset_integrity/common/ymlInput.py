"""YAML input file handling for asset integrity configurations."""

from collections.abc import Mapping

import yaml


def ymlInput(defaultYml, updateYml):

    with open(defaultYml, 'r') as ymlfile:
        cfg = yaml.safe_load(ymlfile)

    if updateYml is not None:
        # A requested overlay that cannot be applied raises; it used to be
        # printed and the default values returned as if it had been applied
        # (#3279 A87). updateYml=None is the only intentionally absent overlay.
        try:
            with open(updateYml, 'r') as ymlfile:
                cfgUpdateValues = yaml.safe_load(ymlfile)
        except (OSError, yaml.YAMLError) as exc:
            raise ValueError(
                f"Requested update overlay {updateYml} could not be loaded: {exc}"
            ) from exc
        if not isinstance(cfgUpdateValues, Mapping):
            raise ValueError(
                f"Requested update overlay {updateYml} must be a non-empty "
                f"mapping, got {type(cfgUpdateValues).__name__}"
            )
        cfg = update_deep(cfg, cfgUpdateValues)

    return cfg


def update_deep(d, u):
    for k, v in u.items():
        # this condition handles the problem
        if not isinstance(d, Mapping):
            d = u
        elif isinstance(v, Mapping):
            r = update_deep(d.get(k, {}), v)
            d[k] = r
        else:
            d[k] = u[k]

    return d