"""
Report Generator for Mooring Analysis

Generates comprehensive markdown reports from analysis results.
"""

import math
import re

import pandas as pd
from pathlib import Path
from datetime import datetime
from typing import Dict, Optional, Union, List

NOT_EVALUATED = "not evaluated"


def configuration_label(name) -> str:
    """'PB' or 'SB' when the name holds that side as a token, else the name.

    The report used to call every configuration without "pb" in it "SB" (#4958).
    """
    sides = {s.upper() for s in re.findall(r"(?<![a-z])(pb|sb)(?![a-z])", str(name).lower())}
    return sides.pop() if len(sides) == 1 else str(name)


def _number(value) -> Optional[float]:
    """The value as a finite float, or None."""
    try:
        number = float(value)
    except (TypeError, ValueError):
        return None
    return number if math.isfinite(number) else None


def _text(value, spec: str = ".1f", unit: str = "") -> str:
    """A formatted value, or "not evaluated" when there is none."""
    number = _number(value)
    return NOT_EVALUATED if number is None else f"{number:{spec}}{unit}"


def _ratio(numerator, denominator) -> Optional[float]:
    top, bottom = _number(numerator), _number(denominator)
    return None if top is None or not bottom else top / bottom


def _resultant(row) -> Optional[float]:
    parts = [_number(row.get(f"total_force_{axis}")) for axis in "xyz"]
    return None if None in parts else math.sqrt(sum(p * p for p in parts))


def _numeric(df: pd.DataFrame, columns: List[str]) -> pd.DataFrame:
    """The named columns as numbers; a column that is absent is all missing."""
    return df.reindex(columns=columns).apply(pd.to_numeric, errors="coerce")


class ReportGenerator:
    """Generate comprehensive analysis reports in markdown format."""
    
    def __init__(self, analysis_results: Dict[str, pd.DataFrame], csv_dir: Path):
        """
        Initialize report generator.
        
        Args:
            analysis_results: Dictionary of analysis DataFrames
            csv_dir: Path to CSV directory
        """
        self.analysis_results = analysis_results
        self.csv_dir = csv_dir
        self.report = []
        
    def generate(self, output_file: Optional[Union[str, Path]] = None) -> str:
        """
        Generate the complete report.
        
        Args:
            output_file: Path to save report
            
        Returns:
            Generated report as string
        """
        print("\n=== GENERATING REPORT ===")
        
        if output_file is None:
            output_file = self.csv_dir.parent / 'report' / 'analysis_report.md'
        output_file = Path(output_file)
        output_file.parent.mkdir(exist_ok=True, parents=True)
        
        # Build report sections
        self._add_header()
        self._add_executive_summary()
        self._add_stiffness_analysis()
        self._add_pretension_analysis()
        self._add_line_group_analysis()
        self._add_fender_analysis()
        self._add_conclusions()
        self._add_footer()
        
        # Write report to file
        report_text = '\n'.join(self.report)
        with open(output_file, 'w', encoding='utf-8') as f:
            f.write(report_text)
        
        print(f"Report saved to {output_file}")
        return report_text
    
    def _add_header(self):
        """Add report header."""
        self.report.append("# Mooring System Comparative Analysis Report")
        self.report.append(f"\n**Generated:** {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}")
        self.report.append(f"\n**Data Directory:** `{self.csv_dir}`")
        self.report.append("\n---\n")
    
    def _add_executive_summary(self):
        """Add executive summary section."""
        self.report.append("## Executive Summary\n")
        self.report.append("This report presents a comparative analysis of mooring system configurations, ")
        self.report.append("evaluating pretension characteristics, stiffness properties, and force distributions.\n")
    
    def _add_stiffness_analysis(self):
        """Add stiffness analysis section."""
        if 'stiffness' not in self.analysis_results or self.analysis_results['stiffness'].empty:
            return
            
        self.report.append("\n## 1. Mooring Stiffness Analysis\n")
        df = self.analysis_results['stiffness']
        
        # System stiffness comparison table
        self.report.append("### 1.1 System Stiffness Comparison\n")
        self.report.append("| Configuration | Kxx (kN/m) | Kyy (kN/m) | Kzz (kN/m) | T_surge (s) | T_sway (s) | T_heave (s) |")
        self.report.append("|--------------|------------|------------|------------|-------------|------------|-------------|")
        
        for _, row in df.iterrows():
            config = configuration_label(row['configuration'])
            self.report.append(f"| {config} | {_text(row['K_xx_total'])} | {_text(row['K_yy_total'])} | "
                             f"{_text(row['K_zz_total'])} | {_text(row['T_surge'])} | "
                             f"{_text(row['T_sway'])} | {_text(row['T_heave'])} |")
        
        # Key findings
        self._add_stiffness_findings(df)
        
        # Cross-coupling effects
        self._add_coupling_analysis(df)
    
    def _add_stiffness_findings(self, df: pd.DataFrame):
        """Add stiffness key findings."""
        self.report.append("\n### 1.2 Key Findings\n")
        
        labels = df['configuration'].map(configuration_label)
        pb, sb = df[labels == 'PB'], df[labels == 'SB']
        if len(pb) == 1 and len(sb) == 1:
            pb_data, sb_data = pb.iloc[0], sb.iloc[0]
            for name, column in (('Surge', 'K_xx_total'), ('Sway', 'K_yy_total'), ('Heave', 'K_zz_total')):
                ratio = _ratio(pb_data[column], sb_data[column])
                difference = None if ratio is None else (ratio - 1) * 100
                self.report.append(f"- **{name} Stiffness Difference:** "
                                   + (NOT_EVALUATED if difference is None
                                      else f"PB is {difference:+.1f}% compared to SB"))
            self.report.append("")
            for name, column in (('Surge', 'T_surge'), ('Sway', 'T_sway'), ('Heave', 'T_heave')):
                self.report.append(f"- **Natural Period - {name}:** PB = {_text(pb_data[column], unit='s')}, "
                                   f"SB = {_text(sb_data[column], unit='s')}")
        else:
            self.report.append(f"- PB to SB comparison {NOT_EVALUATED}: it needs one PB and one SB configuration")
        
        # General characteristics
        self.report.append("\n### 1.3 Stiffness Characteristics\n")
        avg_kxx, avg_kyy, avg_kzz = _numeric(
            df, ['K_xx_total', 'K_yy_total', 'K_zz_total']).mean(skipna=False)
        
        self.report.append(f"- **Average System Stiffness:** Kxx = {_text(avg_kxx, unit=' kN/m')}, "
                           f"Kyy = {_text(avg_kyy, unit=' kN/m')}, Kzz = {_text(avg_kzz, unit=' kN/m')}")
        self.report.append(f"- **Stiffness Ratios:** Kyy/Kxx = {_text(_ratio(avg_kyy, avg_kxx), '.2f')}, "
                           f"Kzz/Kxx = {_text(_ratio(avg_kzz, avg_kxx), '.2f')}")
    
    def _add_coupling_analysis(self, df: pd.DataFrame):
        """Add cross-coupling analysis."""
        self.report.append("\n### 1.4 Cross-Coupling Effects\n")
        self.report.append("| Configuration | Kxy (kN/m) | Kxz (kN/m) | Kyz (kN/m) |")
        self.report.append("|--------------|------------|------------|------------|")
        
        for _, row in df.iterrows():
            config = configuration_label(row['configuration'])
            self.report.append(f"| {config} | {_text(row['K_xy_coupling'])} | "
                             f"{_text(row['K_xz_coupling'])} | {_text(row['K_yz_coupling'])} |")
    
    def _add_pretension_analysis(self):
        """Add pretension analysis section."""
        if 'pretension' not in self.analysis_results or self.analysis_results['pretension'].empty:
            return
            
        self.report.append("\n## 2. Pretension Analysis\n")
        df = self.analysis_results['pretension']
        
        # Summary table
        self.report.append("### 2.1 Pretension Summary\n")
        self.report.append("| Configuration | Avg Target (kN) | Avg Actual (kN) | Max (kN) | Min (kN) | Convergence Rate |")
        self.report.append("|--------------|-----------------|-----------------|----------|----------|------------------|")
        
        for _, row in df.iterrows():
            config = configuration_label(row['configuration'])
            conv_rate = _ratio(row['converged_lines'], row['num_lines'])
            self.report.append(f"| {config} | {_text(row['avg_target_tension'])} | "
                             f"{_text(row['avg_current_tension'])} | {_text(row['max_tension'])} | "
                             f"{_text(row['min_tension'])} | {_text(conv_rate, '.1%')} |")
        
        # Force balance
        self._add_force_balance(df)
        
        # Tension distribution
        self._add_tension_distribution(df)
    
    def _add_force_balance(self, df: pd.DataFrame):
        """Add force balance analysis."""
        self.report.append("\n### 2.2 Force Balance\n")
        if all(col in df.columns for col in ['total_force_x', 'total_force_y', 'total_force_z']):
            self.report.append("| Configuration | Fx Total (kN) | Fy Total (kN) | Fz Total (kN) | Resultant (kN) |")
            self.report.append("|--------------|---------------|---------------|---------------|----------------|")
            
            for _, row in df.iterrows():
                config = configuration_label(row['configuration'])
                resultant = _resultant(row)
                self.report.append(f"| {config} | {_text(row['total_force_x'])} | {_text(row['total_force_y'])} | "
                                 f"{_text(row['total_force_z'])} | {_text(resultant)} |")
    
    def _add_tension_distribution(self, df: pd.DataFrame):
        """Add tension distribution analysis."""
        self.report.append("\n### 2.3 Tension Distribution\n")
        for _, row in df.iterrows():
            config = configuration_label(row['configuration'])
            high, low = _number(row['max_tension']), _number(row['min_tension'])
            tension_range = None if high is None or low is None else high - low
            self.report.append(f"- **{config} Configuration:**")
            self.report.append(f"  - Tension Range: {_text(tension_range, unit=' kN')} ({_text(row['min_tension'])} - {_text(row['max_tension'], unit=' kN')})")
            # The average is signed, so a slack and a tight line cancel; the
            # maximum is the largest magnitude, so a slack line is not hidden
            # behind a smaller positive difference (#4966).
            self.report.append(f"  - Average Signed Deviation from Target: {_text(row['avg_tension_diff_percent'], unit='%')}")
            self.report.append(f"  - Maximum Deviation (magnitude): {_text(row.get('max_abs_tension_diff_percent'), unit='%')}")
    
    def _add_line_group_analysis(self):
        """Add line group analysis section."""
        if 'line_stiffness' not in self.analysis_results or self.analysis_results['line_stiffness'].empty:
            return
            
        self.report.append("\n## 3. Line Group Analysis\n")
        df = self.analysis_results['line_stiffness']
        
        values = ['k_axial', 'force_magnitude', 'k_x', 'k_y']
        df = df.assign(**_numeric(df, values))
        # A missing value makes the group mean missing ("not evaluated"),
        # not a mean over the remaining lines (#4966).
        group_stats = df.groupby(['configuration', 'line_group'])[values].agg(
            lambda column: column.mean(skipna=False)).round(1)
        
        self.report.append("### 3.1 Average Properties by Line Group\n")
        
        for config in df['configuration'].unique():
            config_label = configuration_label(config)
            self.report.append(f"\n**{config_label} Configuration:**\n")
            self.report.append("| Line Group | Avg Axial Stiffness (kN/m) | Avg Force (kN) | Avg Kx (kN/m) | Avg Ky (kN/m) |")
            self.report.append("|------------|---------------------------|----------------|---------------|---------------|")
            
            config_data = group_stats.loc[config]
            for group in config_data.index:
                row = config_data.loc[group]
                self.report.append(f"| {group} | {_text(row['k_axial'])} | {_text(row['force_magnitude'])} | "
                                 f"{_text(row['k_x'])} | {_text(row['k_y'])} |")
    
    def _add_fender_analysis(self):
        """Add fender force analysis section."""
        if 'fender' not in self.analysis_results or self.analysis_results['fender'] is None:
            return
            
        df = self.analysis_results['fender']
        if df.empty:
            return
            
        self.report.append("\n## 4. Fender Force Analysis\n")
        self.report.append("### 4.1 Fender Loading Summary\n")
        self.report.append("| Configuration | Total Force (kN) | Max Force (kN) | Avg Force (kN) | Max Compression (m) |")
        self.report.append("|--------------|------------------|----------------|----------------|-------------------|")
        
        for _, row in df.iterrows():
            config = configuration_label(row['configuration'])
            total_force = _text(row['total_compression_force'])
            max_force = _text(row['max_fender_force'])
            avg_force = _text(row['avg_fender_force'])
            max_comp = _text(row['max_compression'], '.3f')
            self.report.append(f"| {config} | {total_force} | {max_force} | {avg_force} | {max_comp} |")
    
    def _add_conclusions(self):
        """Add conclusions and recommendations section."""
        self.report.append("\n## 5. Conclusions and Recommendations\n")
        
        self._add_performance_summary()
        self._add_pretension_performance()
        self._add_recommendations()
        self._add_next_steps()
    
    def _add_performance_summary(self):
        """Add system performance summary."""
        self.report.append("### 5.1 System Performance Summary\n")
        
        if 'stiffness' in self.analysis_results and len(self.analysis_results['stiffness']) > 0:
            df = self.analysis_results['stiffness']
            
            periods = _numeric(df, ['T_surge', 'T_sway'])
            for name, column in (('Surge', 'T_surge'), ('Sway', 'T_sway')):
                if periods[column].notna().any():
                    row = df.loc[periods[column].idxmax()]
                    self.report.append(f"- **Longest {name} Natural Period:** {configuration_label(row['configuration'])} "
                                       f"configuration with T = {_text(row[column])}s")
                else:
                    self.report.append(f"- **Longest {name} Natural Period:** {NOT_EVALUATED}, no {column} in the results")
            
            # Largest coupling term as a share of the mean main stiffness. The
            # report states the ratio; no limit for it is established here.
            coupling = _numeric(df, ['K_xy_coupling', 'K_xz_coupling', 'K_yz_coupling'])
            main = _numeric(df, ['K_xx_total', 'K_yy_total', 'K_zz_total'])
            ratio = None
            if coupling.notna().all(axis=None) and main.notna().all(axis=None):
                ratio = _ratio(coupling.abs().max().max(), main.mean().mean())
            if ratio is None:
                self.report.append(f"\n- **Cross-coupling:** {NOT_EVALUATED}, stiffness or coupling terms are missing")
            else:
                self.report.append(f"\n- **Cross-coupling:** largest term is {ratio:.1%} of the mean main stiffness "
                                   "(no acceptance limit established)")
    
    def _add_pretension_performance(self):
        """Add pretension performance analysis."""
        if 'pretension' not in self.analysis_results or len(self.analysis_results['pretension']) == 0:
            return
            
        self.report.append("\n### 5.2 Pretension Performance\n")
        df = self.analysis_results['pretension']
        
        for _, row in df.iterrows():
            config = configuration_label(row['configuration'])
            conv_rate = _ratio(row['converged_lines'], row['num_lines'])
            
            if conv_rate is None:
                self.report.append(f"- **{config}:** convergence {NOT_EVALUATED}, tension differences are missing from the results")
            else:
                self.report.append(f"- **{config}:** {conv_rate:.1%} of lines within 10% of the target tension")
            
            total_force = _resultant(row)
            if total_force is None:
                self.report.append(f"  - Force balance {NOT_EVALUATED}, force components are missing")
            else:
                self.report.append(f"  - Force imbalance: resultant = {total_force:.1f} kN "
                                   "(no acceptance limit established)")
    
    def _add_recommendations(self):
        """Add recommendations based on analysis."""
        self.report.append("\n### 5.3 Recommendations\n")
        
        recommendations = []
        checked = []
        unchecked = []
        
        # Screening levels of this report, not limits from a standard
        stiffness = self.analysis_results.get('stiffness')
        periods = None if stiffness is None else _numeric(
            stiffness, ['T_surge', 'T_sway', 'T_heave'])
        if periods is None or periods.empty or periods.isna().any(axis=None):
            unchecked.append("natural periods")
        else:
            checked.append("natural periods")
        if periods is not None and periods.notna().any(axis=None):
            min_period, max_period = periods.min().min(), periods.max().max()
            if min_period < 20:
                recommendations.append(f"- Consider reducing mooring stiffness to increase natural periods (current min: {min_period:.1f}s)")
            if max_period > 100:
                recommendations.append(f"- Consider increasing mooring stiffness to reduce excessive natural periods (current max: {max_period:.1f}s)")
        
        pretension = self.analysis_results.get('pretension')
        if pretension is None or pretension.empty:
            unchecked.append("tension distribution")
        else:
            for _, row in pretension.iterrows():
                config = configuration_label(row['configuration'])
                high, low = _number(row.get('max_tension')), _number(row.get('min_tension'))
                share = None if high is None or low is None else _ratio(
                    high - low, row.get('avg_current_tension'))
                if share is None or share < 0:
                    unchecked.append(f"tension distribution of {config}")
                    continue
                checked.append(f"tension distribution of {config}")
                if share > 0.5:
                    recommendations.append(f"- **{config}:** Review line arrangement to improve tension distribution "
                                         f"(current range: {share:.1%} of average)")
        
        self.report.extend(recommendations)
        if checked and not recommendations:
            self.report.append(f"- No recommendation from the checks made: {', '.join(checked)}")
        if unchecked:
            self.report.append(f"- Not evaluated, no data: {', '.join(unchecked)}")
        self.report.append("- The screening levels used here (periods of 20 s and 100 s, tension range of 50% of the "
                           "average) are not limits from a standard")
    
    def _add_next_steps(self):
        """Add next steps section."""
        self.report.append("\n### 5.4 Next Steps\n")
        self.report.append("1. Verify mooring line specifications against design requirements")
        self.report.append("2. Conduct dynamic analysis for critical configurations")
        self.report.append("3. Review fender capacity for maximum observed loads")
        self.report.append("4. Consider optimization of line pretensions for better force distribution")
    
    def _add_footer(self):
        """Add report footer."""
        self.report.append("\n---\n")
        self.report.append("*End of Report*")