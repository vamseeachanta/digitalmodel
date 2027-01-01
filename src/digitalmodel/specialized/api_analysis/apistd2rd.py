"""
API STD 2RD Analysis Module

This module provides the main analysis class for API STD 2RD (American Petroleum Institute
Standard 2RD) pipe stress analysis, including burst pressure, collapse pressure, and
interaction analysis methods.

Author: Digitally Modernized from Legacy Code
Date: 2025-01-15
"""

from copy import deepcopy
from datetime import date
import sys
from tempfile import TemporaryDirectory
import logging
from pathlib import Path
from typing import Dict, Any, List, Optional, Union, Tuple
import pandas as pd
import numpy as np
import yaml

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import non_negative, positive
from digitalmodel.subsea.pipeline.calculations.pipe_properties import (
    calculate_geometric_properties,
    validate_pipe_geometry,
)
from digitalmodel.subsea.pipeline.calculations.stress_calculations import (
    APISTD2RDCalculations,
    calculate_utilization,
    apply_temperature_derating
)
from digitalmodel.data_manager.configuration import ConfigurationManager

logger = logging.getLogger(__name__)


class _SummaryDumper(yaml.SafeDumper):
    """Emit finite NumPy numbers as standard YAML numbers only in this export."""


_SummaryDumper.add_multi_representer(
    np.number, lambda dumper, value: dumper.represent_float(validate.finite("configuration", value))
)
_SummaryDumper.add_multi_representer(
    np.ndarray, lambda dumper, value: dumper.represent_data(validate.finite_values("configuration", value).tolist())
)


def _configuration_snapshot(value):
    """Compare finite real inputs by value and preserve the types of YAML metadata."""
    if isinstance(value, dict):
        return {key: _configuration_snapshot(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [_configuration_snapshot(item) for item in value]
    if isinstance(value, np.ndarray):
        return validate.finite_values("configuration", value).tolist()
    if value is None or isinstance(value, (bool, str, date)):
        # YAML dates and flags retain their types. True must differ from 1.
        return (type(value), value)
    return validate.finite("configuration", value)


class APISTD2RDAnalyzer:
    """
    Main class for API STD 2RD stress analysis.

    This class provides comprehensive analysis capabilities including:
    - Variable wall thickness burst analysis
    - Nominal wall thickness Method 1 analysis
    - Collapse pressure analysis
    - Load interaction analysis
    """

    def __init__(self, config_manager: Optional[ConfigurationManager] = None):
        """
        Initialize the API STD 2RD analyzer.

        Args:
            config_manager: Optional configuration manager instance
        """
        self.config_manager = config_manager or ConfigurationManager()
        self.config: Dict[str, Any] = {}
        self._results: Dict[str, Any] = {}
        self._result_inputs = None
        self._fixed_id = False
        self._derive_free = False
        self.calculator = APISTD2RDCalculations()

    def _current_results(self) -> Dict[str, Any]:
        """Require comparable YAML inputs and finite numbers before starting an analysis."""
        inputs = _configuration_snapshot(self.config)
        if inputs != self._result_inputs:
            self._results.clear()
            self._result_inputs = inputs
        return self._results

    @property
    def results(self) -> Dict[str, Any]:
        """Hide stale results after an invalid in-place edit, even before a rerun."""
        try:
            return self._current_results()
        except (TypeError, ValueError):
            self._results.clear()
            return self._results

    def load_configuration(
        self,
        default_config: Union[str, Path],
        update_config: Optional[Union[str, Path]] = None
    ) -> None:
        """
        Load analysis configuration from files.

        Args:
            default_config: Path to default configuration file
            update_config: Optional path to update configuration file
        """
        self.config = self.config_manager.load_configuration(default_config, update_config)
        self._results.clear()
        self._fixed_id = self.config.get("geometry", {}).get("NominalOD") is None
        # Only a diameter the YAML leaves out follows later wall edits. Given
        # diameters must agree with DesignWT (checked before collapse).
        self._derive_free = self._fixed_id or self.config.get("geometry", {}).get("NominalID") is None
        self.config_manager.update_plot_settings()
        self.config_manager.update_geometry_properties()

        # Validate configuration
        warnings = self.config_manager.validate_configuration()
        if warnings:
            for warning in warnings:
                logger.warning(warning)

    def _refresh_geometry(self):
        """Derive the free diameter from the positive fixed diameter and design wall in inches."""
        geometry = self.config["geometry"]
        if not self._derive_free:
            return
        wall = validate.positive("DesignWT", geometry.get("DesignWT"))
        if self._fixed_id:
            bore = validate.positive("NominalID", geometry.get("NominalID"))
            geometry["NominalOD"] = validate.positive("NominalOD", bore + 2 * wall)
        else:
            od = validate.positive("NominalOD", geometry.get("NominalOD"))
            geometry["NominalID"] = validate.positive("NominalID", od - 2 * wall)

    def _design_strengths(self) -> Tuple[float, float]:
        """Return positive yield and ultimate strengths in psi for the design temperature.

        SMYS and SMUS must be finite and positive. An optional finite temperature
        in degrees Fahrenheit selects the provisional repository derating curve.
        """
        material = self.config["material"]
        smys = validate.positive("SMYS", material.get("SMYS"))
        smus = validate.positive("SMUS", material.get("SMUS"))
        design = self.config.get("design", {})
        if not isinstance(design, dict):
            raise ValueError("design must be a mapping with optional temperature in degrees Fahrenheit")
        if "temperature" not in design:
            return smys, smus
        fahrenheit = validate.finite("temperature", design["temperature"])
        strengths = apply_temperature_derating(smys, smus, (fahrenheit - 32) * 5 / 9)
        return strengths["yield_strength"], strengths["ultimate_strength"]

    def run_variable_wt_burst_analysis(self) -> Tuple[pd.DataFrame, Dict[str, Any]]:
        """
        Analyze a nonempty vector of positive wall thicknesses, with a
        positive fixed diameter and an open bore. Strengths and pressure
        factors including k (default 0.45) are positive. Corrosion is
        nonnegative and smaller than each wall. Optional design temperature
        is in degrees Fahrenheit. All numeric inputs must be finite reals.
        A supplied DesignWT must also leave a positive bore.

        Returns:
            Tuple containing results DataFrame and updated configuration

        Raises:
            ValueError: If required configuration is missing
        """
        if not self.config:
            raise ValueError("Configuration must be loaded before running analysis")

        logger.info("Starting variable wall thickness burst analysis")

        geometry = self.config["geometry"]
        if "DesignWT" in geometry:
            self._refresh_geometry()
        walls = validate.non_negative_values("NominalWT", geometry.get("NominalWT", []))
        if walls.ndim != 1 or not walls.size or (walls == 0).any():
            raise ValueError("NominalWT must be a nonempty vector of positive walls")

        fixed = "NominalID" if self._fixed_id else "NominalOD"
        diameter = validate.positive(fixed, geometry.get(fixed))
        if not self._fixed_id and (walls >= diameter / 2).any():
            raise ValueError("NominalWT must leave a positive bore")
        results = self._current_results()
        results.pop("variable_wt_burst", None)
        smys, smus = self._design_strengths()
        k = validate.positive("k", self.config["material"].get("k", 0.45))
        allowance = validate.non_negative("CorrosionAllowance", geometry.get("CorrosionAllowance", 0))
        internal = self.config["designFactors"]["internalPressure"]
        factors = {key: validate.positive(key, internal[key])
                   for key in ("design", "hydroStaticTest", "incidentalPressure")}

        rows = []
        for wt in walls.tolist():
            od = diameter + 2 * wt if self._fixed_id else diameter
            bore = diameter if self._fixed_id else diameter - 2 * wt
            burst = self.calculator.calculate_burst_pressure(od, bore, smys, smus, allowance, k=k)
            # Hydrostatic testing uses the uncorroded wall.
            new_pipe = self.calculator.calculate_burst_pressure(od, bore, smys, smus, k=k)
            rows.append({
                "OD": od, "ID": bore, "t": wt,
                "Pd": factors["design"] * burst,
                "Pa": factors["incidentalPressure"] * burst,
                "Pt": factors["hydroStaticTest"] * new_pipe,
                "Pb": burst,
            })
        results_df = pd.DataFrame(rows)
        validate.finite_values("burst results", results_df)

        logger.info(f"Variable WT burst analysis completed with {len(results_df)} cases")
        results['variable_wt_burst'] = results_df

        return results_df, self.config

    def run_nominal_wt_method1_analysis(self) -> List[pd.DataFrame]:
        """
        Analyze nonempty Method 1 cases with positive dimensions, material
        properties and design factors, 0 < Poisson ratio < 0.5 and nonnegative
        pressures and corrosion allowance. All numeric inputs must be finite.
        Optional design temperature in degrees Fahrenheit adjusts both strengths
        with the same provisional curve used for variable-wall burst and collapse.
        The wall variability factor k must be positive and defaults to 0.45.
        The initially supplied diameter stays fixed (OD takes precedence).
        A case with no remaining pressure margin has an empty interaction
        curve. Check pressure_check_pass to distinguish equality from failure.
        """
        if not self.config:
            raise ValueError("Configuration must be loaded before running analysis")

        logger.info("Starting nominal WT Method 1 analysis")

        method1_config = self.config.get('nominalWTAPISTD2RDMethod1', {})
        data_cases = method1_config.get('data', [])

        if not data_cases:
            raise ValueError("No data cases found for Method 1 analysis")

        self._refresh_geometry()
        results = self._current_results()
        results.pop("method1_cases", None)
        geometry = self.config["geometry"]
        smys, smus = self._design_strengths()

        utilization_dfs = []
        cases = []

        for case_index, case_data in enumerate(data_cases):
            logger.debug(f"Processing Method 1 case {case_index + 1}")

            # Prepare input data for this case
            input_data = self.config_manager.get_analysis_input_data(case_index)

            input_data["S"], input_data["U"] = smys, smus
            input_data["k"] = validate.positive("k", self.config["material"].get("k", 0.45))
            input_data["CorrosionAllowance"] = case_data.get(
                "CorrosionAllowance", geometry.get("CorrosionAllowance", 0))
            for key in ("OD", "ID", "t", "E", "alphafab"):
                input_data[key] = validate.positive(key, input_data[key])
            input_data["Poissionsratio"] = validate.in_range(
                "Poissionsratio", input_data["Poissionsratio"], 0, 0.5,
                low_inclusive=False, high_inclusive=False,
            )
            for key in ("CorrosionAllowance", "externalPressure", "internalPressure"):
                input_data[key] = validate.non_negative(key, input_data[key])

            # Calculate geometric properties
            geom_props = calculate_geometric_properties(
                input_data['OD'], input_data['ID'], input_data['t']
            )

            # Update input data with geometric properties
            input_data.update({
                'A': geom_props['A'],
                'Ai': geom_props['Ai'],
                'Ao': geom_props['Ao'],
                'I': geom_props['I']
            })

            # Calculate burst pressure
            burst_pressure = self.calculator.calculate_burst_pressure(
                input_data['OD'],
                input_data['ID'],
                input_data['S'],
                input_data['U'],
                input_data['CorrosionAllowance'], k=input_data['k']
            )

            collapse_data = self._collapse_pressures(input_data)
            # Method 1 normalizes the differential by the governing resistance.
            resistance = burst_pressure
            net_external = input_data["externalPressure"] - input_data["internalPressure"]
            if net_external > 0:
                resistance = collapse_data["combined_collapse"]
                factor = input_data["designFactors"]["internalPressure"][input_data["LimitState"]]
                if not within_limit(net_external, factor * resistance):
                    raise ValueError("External pressure exceeds the factored collapse resistance")

            # Calculate Method 1 limits and interaction curves
            method1_results = self.calculator.calculate_method1_limits(
                input_data['OD'],
                input_data['ID'],
                input_data['t'],
                input_data['S'],
                resistance,
                input_data['designFactors'],
                input_data['LimitState'],
                input_data['internalPressure'],
                input_data['externalPressure']
            )

            factor = method1_results["pressure_corrected_factor"]
            if factor is None:
                interaction_df = pd.DataFrame()
            else:
                interaction_df = self.calculator.generate_interaction_curves(
                    method1_results["yield_tension"],
                    method1_results["yield_moment"],
                    method1_results["plastic_moment"],
                    factor,
                )

            utilization_dfs.append(interaction_df)

            # Store results for this case
            case_results = {
                'input_data': input_data,
                'burst_pressure': burst_pressure,
                'collapse_data': collapse_data,
                'method1_results': method1_results,
                'interaction_curves': interaction_df
            }

            # Store in main results
            cases.append(case_results)

        results['method1_cases'] = cases

        logger.info(f"Method 1 analysis completed for {len(data_cases)} cases")
        return utilization_dfs

    def calculate_load_utilization(
        self,
        loading_conditions: List[Dict[str, Any]],
        case_index: int = 0
    ) -> List[Dict[str, Any]]:
        """
        Calculate utilization for applied loading conditions.

        Args:
            loading_conditions: Finite signed tensions and moments, nonnegative
                finite pressures and a named positive design factor. Omitted
                pressures and category inherit the analyzed case.
            case_index: Nonnegative integer index of a completed analysis case

        Returns:
            List of utilization results

        Raises:
            ValueError: If case results not available
        """
        validate.non_negative("case_index", case_index)
        if not isinstance(case_index, (int, np.integer)):
            raise ValueError("case_index must be an integer")
        if 'method1_cases' not in self.results or case_index >= len(self.results['method1_cases']):
            raise ValueError(f"Method 1 results for case {case_index} not available")

        case_results = self.results['method1_cases'][case_index]
        inputs = case_results["input_data"]
        if not case_results["method1_results"]["pressure_check_pass"]:
            raise ValueError("Case exceeds its pressure limit")

        utilization_results = []

        for i, condition in enumerate(loading_conditions):
            internal_pressure = validate.non_negative(
                "InternalPressure", condition.get("InternalPressure", inputs["internalPressure"]))
            external_pressure = validate.non_negative(
                "ExternalPressure", condition.get("ExternalPressure", inputs["externalPressure"]))
            load_category = condition.get("LoadCategory", inputs["LimitState"])
            if internal_pressure >= external_pressure:
                pressure_condition = "Internal OverPressure"
                pressure_capacity = case_results["burst_pressure"]
            else:
                pressure_condition = "External OverPressure"
                pressure_capacity = case_results["collapse_data"]["combined_collapse"]

            method1_data = self.calculator.calculate_method1_limits(
                inputs["OD"], inputs["ID"], inputs["t"], inputs["S"], pressure_capacity,
                inputs["designFactors"], load_category, internal_pressure, external_pressure,
            )
            design_factor = inputs["designFactors"]["internalPressure"][load_category]
            fd_pressure_corrected = method1_data["pressure_corrected_factor"]
            if fd_pressure_corrected is None:
                raise ValueError("Net pressure exceeds the factored resistance")
            applied_tension = validate.finite("Tension", condition.get("Tension", 0))
            applied_moment = validate.finite("BendingMoment", condition.get("BendingMoment", 0))

            utilization_method1 = calculate_utilization(
                applied_tension,
                applied_moment,
                method1_data['yield_tension'],
                method1_data['yield_moment'],
                fd_pressure_corrected,
                method="method1"
            )

            utilization_method2 = calculate_utilization(
                applied_tension,
                applied_moment,
                method1_data['yield_tension'],
                method1_data['yield_moment'],
                fd_pressure_corrected,
                method="method2"
            )

            result = {
                **condition,
                'condition_index': i,
                'pressure_condition': pressure_condition,
                'design_factor': design_factor,
                'pressure_corrected_factor': fd_pressure_corrected,
                'utilization_method1': utilization_method1,
                'utilization_method2': utilization_method2,
                'applied_tension': applied_tension,
                'applied_moment': applied_moment,
            }

            utilization_results.append(result)

        return utilization_results

    def _collapse_pressures(self, input_data):
        """Collapse pressures on the remaining wall.

        Accepted domain: OD, ID and t are finite real scalars above zero with
        t = (OD - ID) / 2 to within 1e-6 in (``validate_pipe_geometry``);
        CorrosionAllowance is a finite real scalar of at least zero. Other
        inputs (booleans, NaN, None, timedelta, datetime, complex, text) and
        inconsistent geometry raise before any collapse calculation.
        """
        # Orcina API STD 2RD code check: nominal wall is (OD - ID) / 2 and the
        # collapse check uses the remaining wall, nominal less the allowance.
        od = positive("OD", input_data["OD"])
        bore = positive("ID", input_data["ID"])
        wall = positive("t", input_data["t"])
        if not validate_pipe_geometry(od, bore, wall):
            raise ValueError(
                f"DesignWT {wall} does not equal (OD - ID) / 2 = {(od - bore) / 2}"
            )
        allowance = non_negative("CorrosionAllowance", input_data["CorrosionAllowance"])
        return self.calculator.calculate_collapse_pressure(
            od,
            bore,
            wall,
            input_data['S'],
            input_data['E'],
            input_data['Poissionsratio'],
            input_data.get('alphafab', 1.0),
            corrosion_allowance=allowance,
        )

    def run_collapse_analysis(self) -> Dict[str, Any]:
        """
        Analyze the first case using positive finite dimensions, strength,
        modulus and fabrication factor, 0 < Poisson ratio < 0.5 and finite
        nonnegative corrosion smaller than the wall. Optional finite design
        temperature in degrees Fahrenheit adjusts yield strength provisionally.

        Returns:
            Dictionary containing collapse analysis results

        Raises:
            ValueError: If required configuration is missing
        """
        if not self.config:
            raise ValueError("Configuration must be loaded before running analysis")

        self._refresh_geometry()
        results = self._current_results()
        results.pop("collapse_analysis", None)
        logger.info("Starting collapse pressure analysis")

        # Get input data
        smys, _ = self._design_strengths()
        input_data = self.config_manager.get_analysis_input_data()
        cases = self.config.get("nominalWTAPISTD2RDMethod1", {}).get("data", [{}])
        allowance = cases[0].get("CorrosionAllowance", self.config["geometry"].get("CorrosionAllowance", 0))

        collapse_results = self._collapse_pressures(
            {**input_data, "S": smys, "CorrosionAllowance": allowance})
        results['collapse_analysis'] = collapse_results
        logger.info("Collapse analysis completed")

        return collapse_results

    def get_analysis_summary(self) -> Dict[str, Any]:
        """
        Summarize completed analyses for the current YAML configuration.
        A supplied finite design temperature is in degrees Fahrenheit.

        Returns:
            Dictionary containing analysis summary
        """
        results = self.results
        summary = {
            'configuration': deepcopy(self.config),
            'results_available': list(results),
            'analysis_timestamp': pd.Timestamp.now().isoformat()
        }
        if results and "temperature" in self.config.get("design", {}):
            summary["temperature_derating"] = (
                "Provisional strength curve. Material-specific derating is not established. "
                "Screening result. Verify with a qualified engineer before use."
            )

        # Add summaries for each analysis type
        if 'variable_wt_burst' in results:
            df = results['variable_wt_burst']
            summary['variable_wt_burst_summary'] = {
                'num_cases': len(df),
                'wall_thickness_range': [float(df['t'].min()), float(df['t'].max())],
                'burst_pressure_range': [float(df['Pb'].min()), float(df['Pb'].max())]
            }

        if 'method1_cases' in results:
            num_cases = len(results['method1_cases'])
            summary['method1_analysis_summary'] = {
                'num_cases': num_cases,
                'cases_analyzed': True,
                'pressure_check_pass': all(
                    case["method1_results"]["pressure_check_pass"]
                    for case in results["method1_cases"]
                ),
            }

        if 'collapse_analysis' in results:
            collapse = results['collapse_analysis']
            summary['collapse_analysis_summary'] = {
                'yield_collapse': collapse['yield_collapse'],
                'elastic_collapse': collapse['elastic_collapse'],
                'combined_collapse': collapse['combined_collapse']
            }

        return summary

    def export_results(self, output_dir: Union[str, Path]) -> None:
        """
        Export current results to a directory path with finite numeric inputs.

        Args:
            output_dir: Directory where to save results
        """
        output_path = Path(output_dir)
        output_path.mkdir(parents=True, exist_ok=True)

        # Export variable WT burst results
        if 'variable_wt_burst' in self.results:
            df = self.results['variable_wt_burst']
            df.to_csv(output_path / 'variable_wt_burst_results.csv', index=False)
            df.to_excel(output_path / 'variable_wt_burst_results.xlsx', index=False)

        # Export Method 1 results
        if 'method1_cases' in self.results:
            for i, case in enumerate(self.results['method1_cases']):
                case_df = case['interaction_curves']
                case_df.to_csv(output_path / f'method1_case_{i+1}_interaction_curves.csv', index=False)

        # Export summary
        summary = self.get_analysis_summary()
        payload = yaml.dump(summary, Dumper=_SummaryDumper, default_flow_style=False)
        with TemporaryDirectory(dir=output_path) as staging:
            staged = Path(staging) / "analysis_summary.yaml"
            staged.write_text(payload, encoding="utf-8")
            staged.replace(output_path / staged.name)

        logger.info(f"Results exported to: {output_path}")


def main():
    """
    Main function for command-line execution.
    """
    # Set up logging
    logging.basicConfig(
        level=logging.INFO,
        format='%(asctime)s - %(name)s - %(levelname)s - %(message)s'
    )

    # Parse command line arguments
    default_config = Path("config") / "APISTD2RD.yml"
    update_config = None

    if len(sys.argv) > 1:
        update_config = Path("config") / sys.argv[1]
        logger.info(f"Using update configuration: {update_config}")
    else:
        logger.info("No update configuration provided, using defaults")

    try:
        # Initialize analyzer
        analyzer = APISTD2RDAnalyzer()

        # Load configuration
        analyzer.load_configuration(default_config, update_config)

        # Run analyses based on configuration
        config = analyzer.config

        if config.get('default', {}).get('Analysis', {}).get('variableWTBurst', False):
            logger.info("Running variable WT burst analysis")
            results_df, _ = analyzer.run_variable_wt_burst_analysis()
            logger.info(f"Variable WT burst analysis completed with {len(results_df)} cases")

        if config.get('default', {}).get('Analysis', {}).get('nominalWTAPISTD2RDMethod1', False):
            logger.info("Running Method 1 analysis")
            utilization_dfs = analyzer.run_nominal_wt_method1_analysis()
            logger.info(f"Method 1 analysis completed with {len(utilization_dfs)} cases")

        if config.get('default', {}).get('Analysis', {}).get('variableWTCollapse', False):
            logger.info("Running collapse analysis")
            collapse_results = analyzer.run_collapse_analysis()
            logger.info("Collapse analysis completed")

        # Export results
        output_dir = Path("results") / "apistd2rd"
        analyzer.export_results(output_dir)

        logger.info("Analysis completed successfully")

    except Exception as e:
        logger.error(f"Analysis failed: {e}")
        raise


if __name__ == "__main__":
    main()
