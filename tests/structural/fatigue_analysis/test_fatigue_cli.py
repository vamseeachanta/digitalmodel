#!/usr/bin/env python3
"""
Test Suite for Fatigue Analysis CLI

Tests the command-line interface for the fatigue analysis module.
"""

import pytest
import sys
import os
from pathlib import Path
import tempfile
import json
import pandas as pd
from unittest.mock import patch, MagicMock, call
from io import StringIO

# Add module path
sys.path.insert(0, str(Path(__file__).parent.parent.parent.parent))

from digitalmodel.structural.fatigue_apps.__main__ import (
    parse_arguments,
    validate_inputs,
    setup_logging,
    run_analysis
)


class TestArgumentParsing:
    """Test command line argument parsing"""
    
    def test_default_arguments(self):
        """Test default argument values"""
        with patch('sys.argv', ['prog']):
            args = parse_arguments()
            
            assert args.input_directory is None
            assert args.output_directory == 'output'
            assert args.struts == '1,2,3,4,5,6,7,8'
            assert args.sn_curve == 'ABS_E_AIR'
            assert args.scf == 1.0
            assert args.design_life == 20.0
            assert args.timesteps == 1000
            assert not args.sample
            assert not args.dry_run
            assert not args.verbose
    
    def test_input_directory_arguments(self):
        """Test input directory argument variations"""
        test_cases = [
            (['prog', '--input-directory', '/path/to/data'], '/path/to/data'),
            (['prog', '--directory', '/path/to/data'], '/path/to/data'),
            (['prog', '-d', '/path/to/data'], '/path/to/data'),
        ]
        
        for argv, expected in test_cases:
            with patch('sys.argv', argv):
                args = parse_arguments()
                assert args.input_directory == expected
    
    def test_output_directory_arguments(self):
        """Test output directory argument variations"""
        test_cases = [
            (['prog', '--output-directory', '/path/to/output'], '/path/to/output'),
            (['prog', '--output', '/path/to/output'], '/path/to/output'),
            (['prog', '-o', '/path/to/output'], '/path/to/output'),
        ]
        
        for argv, expected in test_cases:
            with patch('sys.argv', argv):
                args = parse_arguments()
                assert args.output_directory == expected
    
    def test_configuration_selection(self):
        """Test configuration selection arguments"""
        with patch('sys.argv', ['prog', '--configs', 'fsts_l015,fsts_l095']):
            args = parse_arguments()
            assert args.configs == 'fsts_l015,fsts_l095'
    
    def test_strut_selection(self):
        """Test strut selection arguments"""
        with patch('sys.argv', ['prog', '--struts', '1,2,3']):
            args = parse_arguments()
            assert args.struts == '1,2,3'
    
    def test_sn_curve_selection(self):
        """Test S-N curve selection"""
        curves = ['ABS_E_AIR', 'ABS_F_AIR', 'DNV_D_AIR', 'DNV_C_SEAWATER']
        
        for curve in curves:
            with patch('sys.argv', ['prog', '--sn-curve', curve]):
                args = parse_arguments()
                assert args.sn_curve == curve
    
    def test_sample_mode(self):
        """Test sample data mode"""
        with patch('sys.argv', ['prog', '--sample', '--timesteps', '500']):
            args = parse_arguments()
            assert args.sample is True
            assert args.timesteps == 500
    
    def test_processing_options(self):
        """Test processing control options"""
        with patch('sys.argv', ['prog', '--parallel', '4', '--dry-run', '--verbose']):
            args = parse_arguments()
            assert args.parallel == 4
            assert args.dry_run is True
            assert args.verbose is True
    
    def test_fatigue_parameters(self):
        """Test fatigue analysis parameters"""
        with patch('sys.argv', ['prog', '--scf', '1.5', '--design-life', '30']):
            args = parse_arguments()
            assert args.scf == 1.5
            assert args.design_life == 30.0


class TestInputValidation:
    """Test input validation"""
    
    def test_valid_inputs(self, tmp_path):
        """Test validation with valid inputs"""
        # Create mock directory
        data_dir = tmp_path / "data"
        data_dir.mkdir()
        
        args = MagicMock()
        args.input_directory = str(data_dir)
        args.conditions = None
        args.weights = None
        args.stress_table = None
        args.dry_run = True
        args.struts = "1,2,3"
        args.sample = False
        
        with patch('digitalmodel.structural.fatigue_apps.__main__.logging') as mock_logging:
            result = validate_inputs(args)
            assert result is True
            mock_logging.error.assert_not_called()
    
    def test_missing_input_directory(self):
        """Test validation with missing input directory"""
        args = MagicMock()
        args.input_directory = "/nonexistent/path"
        args.conditions = None
        args.weights = None
        args.stress_table = None
        args.dry_run = True
        args.struts = "1,2,3"
        args.sample = False
        
        with patch('digitalmodel.structural.fatigue_apps.__main__.logging') as mock_logging:
            result = validate_inputs(args)
            assert result is False
            mock_logging.error.assert_called()
    
    def test_invalid_strut_numbers(self):
        """Test validation with invalid strut numbers"""
        args = MagicMock()
        args.input_directory = None
        args.sample = True
        args.conditions = None
        args.weights = None
        args.stress_table = None
        args.struts = "1,9,10"  # Invalid: > 8
        
        with patch('digitalmodel.structural.fatigue_apps.__main__.logging') as mock_logging:
            result = validate_inputs(args)
            assert result is False
            assert any("between 1 and 8" in str(call) for call in mock_logging.error.call_args_list)
    
    def test_missing_optional_files(self, tmp_path):
        """Test validation with missing optional files"""
        args = MagicMock()
        args.input_directory = None
        args.sample = True
        args.conditions = str(tmp_path / "missing_conditions.csv")
        args.weights = str(tmp_path / "missing_weights.csv")
        args.stress_table = str(tmp_path / "missing_stress.csv")
        args.struts = "1,2"
        
        with patch('digitalmodel.structural.fatigue_apps.__main__.logging') as mock_logging:
            result = validate_inputs(args)
            assert result is False
            assert mock_logging.error.call_count >= 3  # Three missing files


class TestLogging:
    """Test logging configuration"""
    
    def test_normal_logging(self):
        """Test normal logging setup"""
        with patch('digitalmodel.structural.fatigue_apps.__main__.logging') as mock_logging:
            setup_logging(verbose=False)
            mock_logging.basicConfig.assert_called_once()
            config_call = mock_logging.basicConfig.call_args
            assert config_call[1]['level'] == mock_logging.INFO
    
    def test_verbose_logging(self):
        """Test verbose logging setup"""
        with patch('digitalmodel.structural.fatigue_apps.__main__.logging') as mock_logging:
            setup_logging(verbose=True)
            mock_logging.basicConfig.assert_called_once()
            config_call = mock_logging.basicConfig.call_args
            assert config_call[1]['level'] == mock_logging.DEBUG


class TestAnalysisExecution:
    """Test analysis execution"""

    @pytest.mark.parametrize(("curve_key", "workers"), [("ABS_E_CP", 1), ("ABS_F_CP", 2)])
    def test_selected_curve_used_for_damage_and_plot(self, tmp_path, monkeypatch, curve_key, workers):
        from concurrent.futures import ThreadPoolExecutor
        from dataclasses import asdict
        from digitalmodel.structural.fatigue_apps import parallel_processor, visualizer
        from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import FatigueDamageCalculator

        monkeypatch.chdir(tmp_path)
        # Run worker tasks in process so this regression also runs in restricted CI.
        monkeypatch.setattr(parallel_processor, "ProcessPoolExecutor", ThreadPoolExecutor)
        for ref, peak in [("wind_000deg", 1600), ("wave_000deg_Tp193cs", 0)]:
            folder = tmp_path / "fsts_l015" / ref
            folder.mkdir(parents=True)
            (folder / "Strut1.csv").write_text(f"time,Vessel End Effective\n0,0\n1,{peak}\n2,0\n")
        # Synthetic stress = tension / 4 table wide enough for every scaled condition (#6749).
        (tmp_path / "table.csv").write_text("Tension Range (kN),Stress Range (Mpa)\n0,0\n100000,25000\n")
        monkeypatch.setattr(sys, "argv", [
            "prog", "-d", str(tmp_path), "-o", "results", "--configs", "fsts_l015",
            "--struts", "1", "--sn-curve", curve_key, "--scf", "2", "--parallel", str(workers),
            "--stress-table", str(tmp_path / "table.csv"),
        ])
        assert run_analysis(parse_arguments())
        results = pd.read_csv("results/fatigue_analysis_results.csv")
        first = results.loc[results["condition_id"] == 1].iloc[0]
        # One full cycle at 100 MPa nominal and 200 MPa effective stress.
        curve = FatigueDamageCalculator.CURVES[curve_key]
        assert first.max_stress_range == pytest.approx(100.0)
        assert first.damage == pytest.approx(200.0**curve.m1 / curve.a1)

        with patch.object(visualizer, "FatigueVisualizer", autospec=True) as plotter:
            visualizer.generate_all_visualizations("results", "plots")
        params, stresses = plotter.return_value.plot_sn_curve.call_args.args
        assert params == {**asdict(curve), "scf": 2}
        assert list(stresses) == list(results["max_stress_range"])
    
    def test_worker_count_does_not_change_results(self, tmp_path, monkeypatch):
        """Every requested strut and condition counts, whatever the worker count."""
        from concurrent.futures import ThreadPoolExecutor
        from digitalmodel.structural.fatigue_apps import parallel_processor
        from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import FatigueDamageCalculator

        monkeypatch.chdir(tmp_path)
        monkeypatch.setattr(parallel_processor, "ProcessPoolExecutor", ThreadPoolExecutor)
        peaks = {2: 800, 7: 1600}
        for ref, scale in [("wind_000deg", 1), ("wave_000deg_Tp193cs", 0)]:
            folder = tmp_path / "fsts_l015" / ref
            folder.mkdir(parents=True)
            for strut, peak in peaks.items():
                # The second, larger cycle lies beyond --timesteps and must not count.
                rows = [0, peak * scale, 0, 5 * peak * scale, 0]
                (folder / f"Strut{strut}.csv").write_text("time,Vessel End Effective\n" + "".join(
                    f"{i},{value}\n" for i, value in enumerate(rows)), encoding="utf-8")
        (tmp_path / "input").mkdir()
        # Synthetic stress = tension / 2.
        (tmp_path / "input/tension_range_to_stress_range_function.csv").write_text(
            "Tension Range (kN),Stress Range (Mpa)\n0,0\n2000,1000\n", encoding="utf-8")
        (tmp_path / "conditions.csv").write_text("Row,Wind Speed (m/s),Occurrence (%)\n" + "".join(
            f"{i},10,25\n" for i in range(1, 5)), encoding="utf-8")

        runs = {}
        for workers in (1, 2):
            out = tmp_path / f"results{workers}"
            monkeypatch.setattr(sys, "argv", [
                "prog", "-d", str(tmp_path), "-o", str(out), "--configs", "fsts_l015",
                "--struts", "2,7", "--conditions", "conditions.csv", "--timesteps", "3",
                "--parallel", str(workers), "--stress-table", "input/tension_range_to_stress_range_function.csv",
            ])
            assert run_analysis(parse_arguments())
            rows = pd.read_csv(out / "fatigue_analysis_results.csv")
            summary = json.loads((out / "configuration_summary.json").read_text(encoding="utf-8"))
            runs[workers] = (rows.sort_values(["strut", "condition_id"]), summary["fsts_l015"])

        # One cycle at 800 MPa on strut 7 in each 2 s record (timestamps 0, 1, 2), four conditions at 25 %.
        curve = FatigueDamageCalculator.CURVES["ABS_E_AIR"]
        annual = 800.0**curve.m1 / curve.a1 * (365.25 * 24 * 3600 / 2.0)
        for rows, summary in runs.values():
            assert len(rows) == 8
            assert summary["critical_strut"] == "Strut7"
            assert summary["min_fatigue_life"] == pytest.approx(1 / annual)
        for column in ("strut", "condition_id", "max_stress_range", "annual_damage"):
            assert list(runs[1][0][column]) == pytest.approx(list(runs[2][0][column]))

    def test_sample_mode_execution(self, tmp_path):
        """Test execution in sample mode"""
        args = MagicMock()
        args.sample = True
        args.input_directory = None
        args.output_directory = str(tmp_path / "output")
        args.configs = None
        args.struts = "1,2"
        args.conditions = None
        args.weights = None
        args.stress_table = 'table.csv'
        args.sn_curve = 'ABS_E_AIR'
        args.scf = 1.0
        args.design_life = 20.0
        args.timesteps = 100
        args.dry_run = False
        args.verbose = False
        args.export_intermediate = False
        
        with patch('digitalmodel.structural.fatigue_apps.__main__.IntegratedFatigueProcessor') as MockProcessor:
            with patch('digitalmodel.structural.fatigue_apps.__main__.ProductionDataHandler') as MockHandler:
                with patch('digitalmodel.structural.fatigue_apps.__main__.run_integrated_analysis') as mock_analysis:
                    mock_analysis.return_value = ([], {})
                    
                    result = run_analysis(args)
                    
                    # Should use sample_data path
                    MockHandler.assert_called_with(
                        base_path="sample_data",
                        sample_timesteps=100
                    )
    
    def test_production_mode_execution(self, tmp_path):
        """Test execution with production data"""
        data_dir = tmp_path / "data"
        data_dir.mkdir()
        
        args = MagicMock()
        args.sample = False
        args.input_directory = str(data_dir)
        args.output_directory = str(tmp_path / "output")
        args.configs = "fsts_l015"
        args.struts = "1"
        args.conditions = None
        args.weights = None
        args.stress_table = 'table.csv'
        args.sn_curve = 'DNV_D_AIR'
        args.scf = 1.2
        args.design_life = 25.0
        args.timesteps = 1000
        args.dry_run = False
        args.verbose = False
        args.export_intermediate = False
        
        with patch('digitalmodel.structural.fatigue_apps.__main__.IntegratedFatigueProcessor') as MockProcessor:
            with patch('digitalmodel.structural.fatigue_apps.__main__.ProductionDataHandler') as MockHandler:
                mock_handler = MagicMock()
                mock_handler.configurations = {
                    'fsts_l015': MagicMock(description="Test Config", weight=100.0)
                }
                MockHandler.return_value = mock_handler

                with patch('digitalmodel.structural.fatigue_apps.__main__.run_integrated_analysis') as mock_analysis:
                    mock_analysis.return_value = (
                        [{"test": "result"}],
                        {
                            "fsts_l015": {
                                "weight_pct": 100.0,
                                "critical_strut": "Strut1",
                                "min_fatigue_life": 25.0,
                            }
                        },
                    )
                    
                    result = run_analysis(args)
                    
                    # Should use provided data directory
                    MockHandler.assert_called_with(
                        base_path=str(data_dir),
                        sample_timesteps=1000
                    )
                    
                    assert result is True
    
    def test_dry_run_mode(self, tmp_path):
        """Test dry run preview mode"""
        args = MagicMock()
        args.sample = True
        args.input_directory = None
        args.output_directory = str(tmp_path / "output")
        args.configs = None
        args.struts = "1,2,3,4,5,6,7,8"
        args.conditions = None
        args.weights = None
        args.stress_table = None
        args.sn_curve = 'ABS_E_AIR'
        args.scf = 1.0
        args.design_life = 20.0
        args.timesteps = 1000
        args.dry_run = True
        args.verbose = False
        args.export_intermediate = False
        
        with patch('digitalmodel.structural.fatigue_apps.__main__.IntegratedFatigueProcessor') as MockProcessor:
            with patch('digitalmodel.structural.fatigue_apps.__main__.ProductionDataHandler') as MockHandler:
                mock_handler = MagicMock()
                mock_handler.configurations = {
                    'config1': MagicMock(description="Test Config", weight=50.0)
                }
                MockHandler.return_value = mock_handler
                
                with patch('digitalmodel.structural.fatigue_apps.__main__.logging') as mock_logging:
                    result = run_analysis(args)
                    
                    # Should not run actual analysis in dry-run
                    assert result is True
                    # Should log preview information
                    assert any("DRY RUN" in str(call) for call in mock_logging.info.call_args_list)
                    assert any("without --dry-run" in str(call) for call in mock_logging.info.call_args_list)
    
    def test_custom_conditions_loading(self, tmp_path):
        """Test loading custom fatigue conditions"""
        # Create conditions file
        conditions_file = tmp_path / "conditions.csv"
        df = pd.DataFrame({
            'Row': [1],
            'Wind Speed (m/s)': [10.0],
            'Wind Dir (°)': [45],
            'Hs (m)': [2.0],
            'Tp (s)': [8.0],
            'Wave Dir (°)': [90],
            'Occurrence (%)': [5.0]
        })
        df.to_csv(conditions_file, index=False)
        
        args = MagicMock()
        args.sample = True
        args.input_directory = None
        args.output_directory = str(tmp_path / "output")
        args.configs = None
        args.struts = "1"
        args.conditions = str(conditions_file)
        args.weights = None
        args.stress_table = 'table.csv'
        args.sn_curve = 'ABS_E_AIR'
        args.scf = 1.0
        args.design_life = 20.0
        args.timesteps = 100
        args.dry_run = False
        args.verbose = False
        args.export_intermediate = False
        
        with patch('digitalmodel.structural.fatigue_apps.__main__.IntegratedFatigueProcessor') as MockProcessor:
            with patch('digitalmodel.structural.fatigue_apps.__main__.ProductionDataHandler') as MockHandler:
                with patch('digitalmodel.structural.fatigue_apps.__main__.run_integrated_analysis') as mock_analysis:
                    mock_processor = MagicMock()
                    MockProcessor.return_value = mock_processor
                    mock_analysis.return_value = ([], {})
                    
                    result = run_analysis(args)
                    
                    # Should load and set custom conditions
                    assert len(mock_processor.fatigue_conditions) > 0


class TestEndToEnd:
    """End-to-end integration tests"""
    
    @pytest.mark.integration
    def test_help_display(self, capsys):
        """Test help message display"""
        with patch('sys.argv', ['prog', '--help']):
            with pytest.raises(SystemExit) as exc_info:
                parse_arguments()
            
            assert exc_info.value.code == 0
            captured = capsys.readouterr()
            assert "Reference Seastate Scaling Fatigue Analysis" in captured.out
            assert "--input-directory" in captured.out
            assert "--sn-curve" in captured.out
            assert "Examples:" in captured.out
    
    @pytest.mark.integration
    def test_complete_cli_flow(self, tmp_path, monkeypatch):
        """Test complete CLI execution flow"""
        # Create minimal data structure
        data_dir = tmp_path / "test_data"
        data_dir.mkdir()
        output_dir = tmp_path / "output"
        
        # Mock sys.argv
        test_args = [
            'prog',
            '--input-directory', str(data_dir),
            '--output-directory', str(output_dir),
            '--struts', '1',
            '--timesteps', '10',
            '--dry-run'
        ]
        
        with patch('sys.argv', test_args):
            # Mock the main function to avoid actual processing
            with patch('digitalmodel.structural.fatigue_apps.__main__.run_analysis') as mock_run:
                mock_run.return_value = True
                
                # Import and run main
                from digitalmodel.structural.fatigue_apps.__main__ import main
                
                with pytest.raises(SystemExit) as exc_info:
                    main()
                
                assert exc_info.value.code == 0
                mock_run.assert_called_once()


@pytest.mark.parametrize("options", [[], ["--stress-table", ""]])
def test_analysis_refuses_implicit_table(tmp_path, monkeypatch, options):
    monkeypatch.chdir(tmp_path)
    (tmp_path / "input").mkdir()
    (tmp_path / "input/tension_range_to_stress_range_function.csv").write_text(
        "Tension Range (kN),Stress Range (Mpa)\n0,0\n2000,500\n")
    monkeypatch.setattr(sys, "argv", ["prog", "-d", ".", *options])
    assert not validate_inputs(parse_arguments())
    with patch("digitalmodel.structural.fatigue_apps.__main__.run_integrated_analysis") as run:
        assert not run_analysis(parse_arguments())
        run.assert_not_called()


@pytest.mark.parametrize("source", ["wind", "wave"])
def test_equivalent_signed_headings_give_same_life(tmp_path, monkeypatch, source):
    monkeypatch.chdir(tmp_path)
    for kind in ("wind", "wave"):
        for heading, peak in [(0, 400), (270, 400), (315, 200)]:
            folder = tmp_path / "fsts_l015" / f"{kind}_{heading:03d}deg"
            folder.mkdir(parents=True)
            (folder / "Strut1.csv").write_text(
                f"time,Vessel End Effective\n0,0\n0.1,{peak if kind == source else 0}\n0.2,0\n",
                encoding="utf-8")
    Path("table.csv").write_text("Tension Range (kN),Stress Range (Mpa)\n0,0\n400,100\n",
                                 encoding="utf-8")
    Path("conditions.csv").write_text(
        "Row,Wind Speed (m/s),Wind Dir (°),Hs (m),Wave Dir (°),Occurrence (%),Note\n"
        '1,10,-90,0.5,-90,0.1,"signed, degrees"\n2,10,270,0.5,270,0.1,unsigned\n',
        encoding="utf-8")
    monkeypatch.setattr(sys, "argv", [
        "prog", "-d", ".", "--configs", "fsts_l015", "--struts", "1",
        "--stress-table", "table.csv", "--conditions", "conditions.csv",
    ])
    assert run_analysis(parse_arguments())
    rows = pd.read_csv("output/fatigue_analysis_results.csv")
    # ABS E in air at 100 MPa gives 1.04e12 / 100**3 cycles.
    # One cycle in the 0.2 s between the first and last timestamps (0 to 0.2 s)
    # at 0.1% occurrence for each heading.
    life = 1_040_000 * 0.2 / (31_557_600 * 0.001)
    assert rows.max_stress_range.tolist() == pytest.approx([100, 100])
    assert rows.fatigue_life_years.tolist() == pytest.approx([life, life])


@pytest.mark.parametrize("option,header,row", [
    ("--conditions", "condition_id,wind_speed,occurrence_pct", "1,10,5,0"),
    ("--conditions", "Row,Wind Speed (m/s),Occurrence (%)", "1,10,5,0"),
    ("--conditions", "Row,Wind Speed (m/s),Occurrence (%)", "1,10"),
    ("--weights", "configuration,weight_pct", "1,fsts_l015,0"),
    ("--weights", "configuration,weight_pct", "fsts_l015"),
    (None, "Row,Wind Speed (m/s),Occurrence (%)", "1,10,5,0"),
])
def test_reject_shifted_fatigue_csv(tmp_path, monkeypatch, caplog, option, header, row):
    monkeypatch.chdir(tmp_path)
    path = Path("case.csv" if option else "input/fatigue_conditions.csv")
    path.parent.mkdir(exist_ok=True)
    path.write_text(f"{header}\n{row}\n", encoding="utf-8")
    options = [option, str(path)] if option else []
    monkeypatch.setattr(sys, "argv", ["prog", "-d", ".", "--dry-run", *options])
    assert not run_analysis(parse_arguments())
    assert path.name in caplog.text and "fields" in caplog.text
    assert not Path("output").exists()


def test_preview_without_table(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(sys, "argv", ["prog", "-d", ".", "--dry-run"])
    assert run_analysis(parse_arguments())


if __name__ == "__main__":
    pytest.main([__file__, "-v"])
