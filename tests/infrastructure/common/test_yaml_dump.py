"""No-alias YAML dumpers for files read by another program (assetutilities #250).

The OrcaFlex and OrcaWave YAML readers reject anchors (``&id001``) and aliases
(``*id001``). PyYAML writes them whenever one object appears twice in the data.
"""

from __future__ import annotations

import subprocess
import sys
import textwrap

import pytest
import yaml

from digitalmodel.common.yaml_dump import (
    NoAliasDumper,
    NoAliasSafeDumper,
    no_alias_dump,
    no_alias_safe_dump,
)


def _shared() -> dict:
    row = [1.0, 2.0, 3.0]
    return {"a": row, "b": row}


def _has_alias(text: str) -> bool:
    return "&id" in text or "*id" in text


def test_plain_dumpers_write_aliases_for_shared_objects():
    # The premise of every test below: without the subclass, PyYAML aliases.
    # A fresh interpreter: the pinned assetutilities release (before #250 step 1)
    # still patches yaml.SafeDumper on import, so in a shared test process the
    # answer depends on which tests ran first.
    code = textwrap.dedent(
        """
        import yaml
        row = [1, 2]
        assert "&id" in yaml.dump({"a": row, "b": row}, Dumper=yaml.Dumper)
        assert "&id" in yaml.dump({"a": row, "b": row}, Dumper=yaml.SafeDumper)
        """
    )
    result = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True)
    assert result.returncode == 0, result.stderr


@pytest.mark.parametrize("dumper", [NoAliasDumper, NoAliasSafeDumper])
def test_no_alias_dumpers_write_shared_objects_in_full(dumper):
    text = yaml.dump(_shared(), Dumper=dumper)
    assert not _has_alias(text)
    assert yaml.safe_load(text) == {"a": [1.0, 2.0, 3.0], "b": [1.0, 2.0, 3.0]}


def test_helpers_match_their_bases_apart_from_aliases():
    data = {"x": None, "y": True, "z": [1, 2]}
    assert no_alias_dump(data) == yaml.dump(data)
    assert no_alias_safe_dump(data) == yaml.safe_dump(data)
    assert not _has_alias(no_alias_safe_dump(_shared()))


def test_orcaflex_dumper_writes_no_aliases():
    from digitalmodel.solvers.orcaflex.yaml_utils import OrcaFlexDumper

    text = yaml.dump(_shared(), Dumper=OrcaFlexDumper)
    assert not _has_alias(text)


def test_orcawave_dumper_writes_no_aliases():
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import _CleanDumper

    assert not _has_alias(yaml.dump(_shared(), Dumper=_CleanDumper))


def test_parameterised_model_dumper_writes_no_aliases():
    from digitalmodel.solvers.orcaflex.parameterised_model import dump_model

    assert not _has_alias(dump_model({"Lines": _shared()}))


def test_asset_integrity_save_data_leaves_safe_dumper_unchanged():
    # A fresh interpreter, so no other test's imports decide the outcome.
    code = textwrap.dedent(
        """
        import yaml
        import digitalmodel.asset_integrity.common.saveData as sd
        row = [1, 2]
        assert "&id" in yaml.safe_dump({"a": row, "b": row}), "SafeDumper changed globally"
        assert "&id" not in yaml.dump({"a": row, "b": row}, Dumper=sd.noalias_dumper)
        assert "&id" not in yaml.dump({"a": row, "b": row}, Dumper=sd.OrderedDumper)
        """
    )
    result = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True)
    assert result.returncode == 0, result.stderr


@pytest.mark.parametrize(
    "module",
    [
        "digitalmodel.asset_integrity.common.data",
        "digitalmodel.infrastructure.utils.data",
    ],
)
def test_save_data_nonalias_option_writes_without_aliases(module, tmp_path):
    # The 'NonAlias' option named an undefined dumper and raised NameError.
    import importlib

    save = importlib.import_module(module).SaveData()
    target = tmp_path / "out"
    save.saveDataYaml(_shared(), str(target), default_flow_style="NonAlias")
    text = (tmp_path / "out.yml").read_text()
    assert not _has_alias(text)
    assert yaml.safe_load(text) == {"a": [1.0, 2.0, 3.0], "b": [1.0, 2.0, 3.0]}
