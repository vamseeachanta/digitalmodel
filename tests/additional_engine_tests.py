"""
Additional engine tests to achieve higher coverage.

This module provides targeted tests to cover the missing lines identified
in the coverage analysis, focusing on edge cases and conditional paths.
"""

import os
import tempfile
from unittest.mock import patch, MagicMock

import pytest
import yaml

from tests.engine_test_support import MockAttributeDict, engine
from tests.engine_test_support import mocked_engine as mocked_engine


# The engine doubles last for one test. This module used to replace entries of
# sys.modules at import, which broke tests/test_aqwa.py in the same process.
pytestmark = pytest.mark.usefixtures("mocked_engine")


def test_engine_configuration_paths():
    """Test configuration-related paths and edge cases."""
    print("Testing configuration paths...")

    # Test config_flag=True path
    cfg = MockAttributeDict({"basename": "transformation"})

    with patch('digitalmodel.engine.app_manager') as mock_app_manager:
        with patch('digitalmodel.engine.FileManagement') as mock_fm:
            # Setup mocks for configuration path
            mock_app_manager.configure.return_value = cfg
            mock_app_manager.configure_result_folder.return_value = ({}, cfg)
            mock_app_manager.save_cfg = MagicMock()

            mock_fm_instance = MagicMock()
            mock_fm_instance.router.return_value = cfg
            mock_fm.return_value = mock_fm_instance

            with patch('digitalmodel.engine.logger'):
                result = engine(cfg=cfg, config_flag=True)

            # Verify configuration methods were called
            mock_app_manager.configure.assert_called_once()
            mock_app_manager.configure_result_folder.assert_called_once()

    print("✓ Configuration paths tested")


def test_yaml_input_path():
    """Test YAML input file processing path."""
    print("Testing YAML input processing...")

    # Create a temporary YAML file
    with tempfile.NamedTemporaryFile(mode='w', suffix='.yml', delete=False) as f:
        yaml.dump({"basename": "transformation"}, f)
        temp_file = f.name

    try:
        with patch('digitalmodel.engine.app_manager') as mock_app_manager:
            with patch('digitalmodel.engine.wwyaml') as mock_wwyaml:
                # Setup validation and YAML loading
                mock_app_manager.validate_arguments_run_methods.return_value = (temp_file, {})
                mock_wwyaml.ymlInput.return_value = {"basename": "transformation"}
                # engine now runs configure + configure_result_folder on the
                # inputfile path too; the latter's return is tuple-unpacked
                cfg_configured = MockAttributeDict({"basename": "transformation"})
                mock_app_manager.configure.return_value = cfg_configured
                mock_app_manager.configure_result_folder.return_value = ({}, cfg_configured)

                with patch('digitalmodel.engine.logger'):
                    with patch('os.path.exists', return_value=True):
                        with patch('os.path.abspath', return_value=temp_file):
                            with patch('os.path.dirname', return_value=os.path.dirname(temp_file)):
                                result = engine(inputfile=temp_file, cfg=None)

                # Verify YAML processing was called
                mock_app_manager.validate_arguments_run_methods.assert_called_once()
                mock_wwyaml.ymlInput.assert_called_once()

    finally:
        os.unlink(temp_file)

    print("✓ YAML input processing tested")


def test_output_control_levels():
    """Test output control level settings."""
    print("Testing output control levels...")

    cfg = MockAttributeDict({"basename": "transformation"})

    # Transformation router must be identity so the cfg dict (with the
    # quiet/verbose flags engine set) is what engine returns
    with patch('digitalmodel.engine.Transformation') as mock_trans:
        mock_trans.return_value.router.side_effect = lambda c: c

        # Test QUIET output level
        with patch('digitalmodel.engine.get_output_level_from_argv') as mock_output:
            # Use engine's own OutputController binding (sibling test modules
            # swap sys.modules entries at collection time; re-importing from
            # the mocked module path yields a different object)
            from digitalmodel.engine import OutputController
            mock_output.return_value = OutputController.QUIET

            with patch('digitalmodel.engine.logger'):
                result = engine(cfg=cfg, config_flag=False)

            assert result.get('quiet') is True
            assert result.get('verbose') is False

        # Test VERBOSE output level
        with patch('digitalmodel.engine.get_output_level_from_argv') as mock_output:
            mock_output.return_value = OutputController.VERBOSE

            with patch('digitalmodel.engine.logger'):
                result = engine(cfg=cfg, config_flag=False)

            assert result.get('quiet') is False
            assert result.get('verbose') is True

    print("✓ Output control levels tested")


def test_basename_extraction_meta():
    """Test basename extraction from meta structure."""
    print("Testing meta basename extraction...")

    # Test basename in meta
    cfg_meta = MockAttributeDict({"meta": {"basename": "transformation"}})

    with patch('digitalmodel.engine.logger'):
        result = engine(cfg=cfg_meta, config_flag=False)

    assert result is not None
    print("✓ Meta basename extraction tested")


def test_config_path_preservation():
    """Test config file path preservation."""
    print("Testing config path preservation...")

    test_file = "/tmp/test_config.yml"
    test_dir = "/tmp"

    with patch('digitalmodel.engine.app_manager') as mock_app_manager:
        with patch('digitalmodel.engine.wwyaml') as mock_wwyaml:
            mock_app_manager.validate_arguments_run_methods.return_value = (test_file, {})
            mock_wwyaml.ymlInput.return_value = {"basename": "transformation"}
            # engine copies _config_*_path onto configure()'s cfg, then
            # tuple-unpacks configure_result_folder — return the same object
            cfg_configured = MockAttributeDict({"basename": "transformation"})
            mock_app_manager.configure.return_value = cfg_configured
            mock_app_manager.configure_result_folder.return_value = ({}, cfg_configured)

            with patch('digitalmodel.engine.Transformation') as mock_trans:
                mock_trans.return_value.router.side_effect = lambda c: c
                with patch('os.path.exists', return_value=True):
                    with patch('os.path.abspath', return_value=test_file):
                        with patch('os.path.dirname', return_value=test_dir):
                            with patch('digitalmodel.engine.logger'):
                                result = engine(inputfile=test_file, cfg=None)

            # Verify path tracking
            assert "_config_file_path" in result
            assert "_config_dir_path" in result

    print("✓ Config path preservation tested")


def test_rigging_dynamic_import():
    """Test rigging dynamic import path."""
    print("Testing rigging dynamic import...")

    cfg = MockAttributeDict({"basename": "rigging"})

    # Rigging is lazily imported inside engine() from its source module
    with patch('digitalmodel.specialized.rigging.rigging.Rigging') as mock_rigging:
        mock_instance = MagicMock()
        mock_instance.get_rigging_groups.return_value = cfg
        mock_rigging.return_value = mock_instance

        with patch('digitalmodel.engine.logger'):
            result = engine(cfg=cfg, config_flag=False)

        mock_rigging.assert_called_once()
        mock_instance.get_rigging_groups.assert_called_once()

    print("✓ Rigging dynamic import tested")


def test_catenary_dynamic_import():
    """Test catenary dynamic import path."""
    print("Testing catenary dynamic import...")

    cfg = MockAttributeDict({"basename": "catenary_analysis"})

    # Catenary is lazily imported inside engine() from its source module
    with patch('digitalmodel.subsea.catenary_riser.legacy.catenary.Catenary') as mock_catenary:
        mock_instance = MagicMock()
        mock_instance.router.return_value = cfg
        mock_catenary.return_value = mock_instance

        with patch('digitalmodel.engine.logger'):
            result = engine(cfg=cfg, config_flag=False)

        mock_catenary.assert_called_once()
        mock_instance.router.assert_called_once()

    print("✓ Catenary dynamic import tested")


def test_app_manager_save_cfg():
    """Test app_manager.save_cfg call."""
    print("Testing app_manager.save_cfg...")

    cfg = MockAttributeDict({"basename": "transformation"})

    with patch('digitalmodel.engine.app_manager') as mock_app_manager:
        mock_app_manager.save_cfg = MagicMock()

        with patch('digitalmodel.engine.logger'):
            result = engine(cfg=cfg, config_flag=False)

        mock_app_manager.save_cfg.assert_called_once()

    print("✓ app_manager.save_cfg tested")


def test_installation_structure_flag_false():
    """Test installation with structure flag False."""
    print("Testing installation with structure flag False...")

    cfg = MockAttributeDict({
        "basename": "installation",
        "structure": {"flag": False}
    })

    with patch('digitalmodel.engine.OrcInstallation') as mock_install:
        mock_instance = MagicMock()
        mock_install.return_value = mock_instance

        with patch('digitalmodel.engine.logger'):
            result = engine(cfg=cfg, config_flag=False)

        # Should not call create_model_for_water_depth when flag is False
        mock_instance.create_model_for_water_depth.assert_not_called()

    print("✓ Installation structure flag False tested")


def test_orcaflex_variations():
    """Test all OrcaFlex basename variations."""
    print("Testing OrcaFlex variations...")

    orcaflex_basenames = ["orcaflex", "orcaflex_analysis", "orcaflex_post_process"]

    for basename in orcaflex_basenames:
        cfg = MockAttributeDict({"basename": basename})

        with patch('digitalmodel.engine.OrcaFlex') as mock_orcaflex:
            mock_instance = MagicMock()
            mock_instance.router.return_value = cfg
            mock_orcaflex.return_value = mock_instance

            with patch('digitalmodel.engine.logger'):
                result = engine(cfg=cfg, config_flag=False)

            mock_orcaflex.assert_called_once()

    print("✓ OrcaFlex variations tested")


def test_copy_and_paste_module():
    """Test copy_and_paste module routing."""
    print("Testing copy_and_paste module...")

    cfg = MockAttributeDict({"basename": "copy_and_paste"})

    with patch('digitalmodel.engine.CopyAndPasteFiles') as mock_cpf:
        mock_instance = MagicMock()
        mock_instance.iterate_all_cfgs.return_value = cfg
        mock_cpf.return_value = mock_instance

        with patch('digitalmodel.engine.logger'):
            result = engine(cfg=cfg, config_flag=False)

        mock_cpf.assert_called_once()
        mock_instance.iterate_all_cfgs.assert_called_once()

    print("✓ copy_and_paste module tested")
