# ABOUTME: Chain database client for mooring chains (R3-R6 grades, all sizes)
# ABOUTME: Repository-based component selection with property calculation and OrcaFlex export

"""
Chain Database Client
======================

Repository-based mooring chain database.

Data Coverage:
- Chain grades: R3, R3S, R4, R4S, R5, R6
- Diameters: 50-200mm (typical offshore range)
- Complete mechanical properties
- Standards compliance (API RP 2SK, DNV-OS-E301, ISO 20438)

Source: Industry-standard specifications and manufacturer catalogs
Authentication: None (repository data)

Example:
    client = ChainDatabaseClient()

    # Find chains by design load
    chains = client.find_by_design_load(5000, grade='R4S')

    # Get specific chain
    chain = client.get_chain(grade='R4S', diameter=127)

    # Export to OrcaFlex
    orcaflex = client.to_orcaflex_line_type(chain)
"""

import logging
import warnings
from typing import Dict, Any, List, Optional, Iterator
from pathlib import Path
import json
import numpy as np

from ...common.base_client import BaseAPIClient
from digitalmodel.common.limits import within_limit

logger = logging.getLogger(__name__)



# MBL (kN) = c * d^2 * (44 - 0.08 d), d in mm, with the grade coefficients of
# solvers/orcaflex/modular_generator/routers/mooring_router.py CHAIN_DATABASE
# (attributed there to DNV-OS-E302; edition and clause not selected). R6 has no
# coefficient in this repository. Before #5426 the MBL was 3 d^2 x "grade factor"
# with the factor 44 taken from (44 - 0.08 d), 79 to 88 % below this formula.
CHAIN_MBL_COEFFICIENTS = {'R3': 0.0223, 'R3S': 0.0249, 'R4': 0.0274, 'R4S': 0.0304, 'R5': 0.0320}
# Mass in air (kg/m) = c d^2, d in mm (#4363):
#   stud link c = 0.0219: Orcina, OrcaFlex help "Chain" and "Chain: Mechanical
#     properties" (21.9 d^2 te/m, d in m, from Scana Ramnas catalogue data 1990
#     and 1995), and Ramnas Bruk Technical Brochure p. 9, "Weight = 0,0219 x d2
#     kg/m" (https://ramnas.com/wp-content/uploads/2012/11/Ramnas-Technical-Broschure.pdf).
#   studless c = 0.0199: Orcina, same pages (19.9 d^2 te/m). The Ramnas table on
#     p. 8 lists studless 116 / 200 / 288 kg/m at 76 / 100 / 120 mm (0.0200 d^2,
#     within 1 %) and stud link 126 / 219 / 315 kg/m.
# A record with unspecified construction keeps the stud link value, as before.
CHAIN_MASS_COEFFICIENTS = {'studlink': 0.0219, 'studless': 0.0199}
CHAIN_MASS_COEFFICIENT = CHAIN_MASS_COEFFICIENTS['studlink']
# Submerged mass = mass in air x (1 - rho_seawater / rho_steel), 1025 and 7850
# kg/m^3. Orcina derives its link volume with 7.8 te/m^3, which gives a factor
# 0.1 % lower (0.8686 against 0.8694); that difference is not applied here.
CHAIN_SUBMERGED_FACTOR = 1 - 1.025 / 7.85
# EA (kN) = 85.4 d^2, d in mm, as in the mooring router.
CHAIN_EA_COEFFICIENT = 85.4


def chain_mass_kg_per_m(diameter_mm: float, stud_type: str = 'studlink') -> float:
    """Chain mass in air (kg/m) for "studlink" or "studless" construction (#4363)."""
    if stud_type not in CHAIN_MASS_COEFFICIENTS:
        raise ValueError(f"Unknown stud type: {stud_type}. Available: {list(CHAIN_MASS_COEFFICIENTS)}")
    d = float(diameter_mm)
    if not np.isfinite(d) or d <= 0:
        raise ValueError("Chain diameter must be finite and positive")
    return CHAIN_MASS_COEFFICIENTS[stud_type] * d ** 2


def chain_mbl_kn(grade: str, diameter_mm: float) -> float:
    """Minimum breaking load (kN) of a chain grade; ValueError for a grade with no coefficient."""
    if grade not in CHAIN_MBL_COEFFICIENTS:
        raise ValueError(f"no breaking-load coefficient in this repository for chain grade {grade}")
    d = float(diameter_mm)
    if not np.isfinite(d) or d <= 0:
        raise ValueError("Chain diameter must be finite and positive")
    return CHAIN_MBL_COEFFICIENTS[grade] * d ** 2 * (44 - 0.08 * d)

class ChainDatabaseClient(BaseAPIClient):
    """
    Mooring chain database client.

    Repository-based database of mooring chains with complete properties.

    Example:
        client = ChainDatabaseClient()
        chain = client.get_chain(grade='R4S', diameter=127)
        print(f"MBL: {chain['minimum_breaking_load']} kN")
        print(f"Mass: {chain['mass_per_meter']} kg/m")
    """

    # Chain grade factors (kN per mm²)
    GRADE_FACTORS = {
        'R3': 44,
        'R3S': 44,
        'R4': 50,
        'R4S': 50,
        'R5': 58,
        'R6': 66
    }

    # Standard chain diameters (mm)
    STANDARD_DIAMETERS = [
        50, 56, 62, 68, 73, 76, 81, 84, 87, 90,
        95, 100, 102, 105, 107, 111, 114, 117, 120, 122,
        127, 130, 132, 137, 142, 147, 152, 157, 162, 168,
        173, 178, 183, 200
    ]

    def __init__(self, database_path: str = None, **kwargs):
        """
        Initialize Chain Database Client.

        Args:
            database_path: Path to chain database directory
                          Default: mooring/data/chains/
            **kwargs: Additional BaseAPIClient arguments
        """
        auth_config = {'method': 'none'}  # Repository data, no authentication

        # Not a web API, but we use BaseAPIClient for consistency
        super().__init__(
            base_url="file://localhost",
            auth_config=auth_config,
            **kwargs
        )

        # Set database path
        if database_path:
            self.db_path = Path(database_path)
        else:
            # Default to repository location
            self.db_path = Path(__file__).parent.parent / 'data' / 'chains'

        # Initialize chain database (embedded)
        self.chain_database = self._initialize_chain_database()

        # Build indexes for O(1) lookup (Phase 1 optimization)
        self._grade_index = {}
        self._diameter_index = {}
        for chain in self.chain_database:
            grade = chain['grade']
            diameter = chain['diameter']

            # Grade index
            if grade not in self._grade_index:
                self._grade_index[grade] = []
            self._grade_index[grade].append(chain)

            # Diameter index
            if diameter not in self._diameter_index:
                self._diameter_index[diameter] = []
            self._diameter_index[diameter].append(chain)

        logger.info(f"Initialized ChainDatabaseClient with {len(self.chain_database)} chain specifications")

    def _initialize_chain_database(self) -> List[Dict[str, Any]]:
        """
        Initialize chain database with standard specifications.

        Returns:
            List of chain specifications
        """
        chains = []

        # Generate chains for all grades and standard diameters
        for grade in self.GRADE_FACTORS.keys():
            for diameter in self.STANDARD_DIAMETERS:
                chain = self._generate_chain_spec(grade, diameter)
                chains.append(chain)

        return chains

    def _generate_chain_spec(self, grade: str, diameter: float) -> Dict[str, Any]:
        """
        Generate complete chain specification.

        Args:
            grade: Chain grade (R3, R3S, R4, R4S, R5, R6)
            diameter: Chain diameter in mm

        Returns:
            Complete chain specification dict
        """
        if not np.isfinite(diameter) or diameter <= 0:
            raise ValueError("Chain diameter must be finite and positive")
        diameter_m = diameter / 1000  # Convert to meters

        if grade not in self.GRADE_FACTORS:
            raise KeyError(f"unknown chain grade {grade!r}")
        # Mechanical properties (#5426): MBL from chain_mbl_kn; R6 has no source here,
        # so its strength is None and the record is not confirmed.
        confirmed = grade in CHAIN_MBL_COEFFICIENTS
        mbl = chain_mbl_kn(grade, diameter) if confirmed else None
        # Proof load kept at 2/3 of the MBL, the ratio used before; no proof-load
        # coefficient is held in this repository.
        proof_load = 2.0 / 3.0 * mbl if confirmed else None

        # Mass per meter (kg/m), stud link value while the construction is
        # unspecified (was 7.86 d^2 / 1000, 60 % low); get_chain applies the
        # studless value when the caller names it (#4363).
        mass_per_meter = chain_mass_kg_per_m(diameter, 'studlink')

        # Submerged mass (in seawater, density 1025 kg/m³)
        submerged_mass = mass_per_meter * CHAIN_SUBMERGED_FACTOR

        # Axial stiffness EA (kN), router coefficient (was 0.25 fill x 200 GPa, 54 % low)
        ea = CHAIN_EA_COEFFICIENT * (diameter ** 2)

        # Link dimensions (typical ratios)
        link_length = diameter * 6.35
        link_width = diameter * 3.18

        # Grade and stud construction are separate attributes: the trailing
        # "S" in R3S/R4S is part of the grade, not a studless marker. The
        # construction is unknown until the caller supplies it (get_chain).
        stud_type = "unspecified"

        return {
            # Identification
            'grade': grade,
            'diameter': diameter,  # mm
            'stud_type': stud_type,

            # Mechanical properties
            'proof_load': None if proof_load is None else float(proof_load),  # kN
            'minimum_breaking_load': None if mbl is None else float(mbl),  # kN, full value
            'confirmed': confirmed,
            'strength_basis': ('c d^2 (44 - 0.08 d), grade coefficient from mooring_router CHAIN_DATABASE'
                               if confirmed else 'no breaking-load source in this repository'),
            'elongation_at_break': 15.0,  # % minimum per standards

            # Physical properties
            'mass_per_meter': round(mass_per_meter, 2),  # kg/m
            'submerged_mass_per_meter': round(submerged_mass, 2),  # kg/m
            'axial_stiffness_ea': round(ea, 0),  # kN

            # Dimensions
            'link_length': round(link_length, 1),  # mm
            'link_width': round(link_width, 1),  # mm

            # Standards
            'standards': ['API RP 2SK', 'DNV-OS-E301', 'ISO 20438'],

            # Material
            'material': {
                'steel_grade': grade,
                'carbon_content_max': 0.30,  # %
                'tensile_strength': 690 if 'R4' in grade else 580,  # MPa
            },

            # Corrosion
            'corrosion_allowance': 2.0,  # mm per side

            # Fatigue
            't_curve': 'API T-curve',
            's_n_curve_slope': 3.0
        }

    def get_all_grades(self) -> List[str]:
        """
        Get list of available chain grades.

        Returns:
            List of grade identifiers
        """
        return list(self.GRADE_FACTORS.keys())

    def get_standard_diameters(self, min_diameter: float = None,
                              max_diameter: float = None) -> List[float]:
        """
        Get list of standard chain diameters.

        Args:
            min_diameter: Minimum diameter filter (mm)
            max_diameter: Maximum diameter filter (mm)

        Returns:
            List of standard diameters
        """
        diameters = self.STANDARD_DIAMETERS.copy()

        if min_diameter:
            diameters = [d for d in diameters if d >= min_diameter]

        if max_diameter:
            diameters = [d for d in diameters if d <= max_diameter]

        return diameters

    STUD_TYPES = ("studless", "studlink")

    def get_chain(self, grade: str, diameter: float,
                  stud_type: str = None) -> Dict[str, Any]:
        """
        Get specific chain by grade and diameter.

        Args:
            grade: Chain grade (R3, R3S, R4, R4S, R5, R6)
            diameter: Chain diameter in mm
            stud_type: Link construction, "studless" or "studlink", given
                independently of grade. When omitted the construction is
                reported as "unspecified".

        Returns:
            Chain specification dict

        Raises:
            ValueError: If grade or diameter not found

        Example:
            chain = client.get_chain(grade='R4S', diameter=127)
            print(f"MBL: {chain['minimum_breaking_load']} kN")
        """
        if grade not in self.GRADE_FACTORS:
            raise ValueError(f"Unknown chain grade: {grade}. "
                           f"Available: {list(self.GRADE_FACTORS.keys())}")
        if stud_type is not None and stud_type not in self.STUD_TYPES:
            raise ValueError(f"Unknown stud type: {stud_type}. "
                             f"Available: {list(self.STUD_TYPES)}")

        # Find exact diameter match
        for chain in self.chain_database:
            if chain['grade'] == grade and chain['diameter'] == diameter:
                result = chain.copy()
                if stud_type is not None:
                    result['stud_type'] = stud_type
                    # Mass depends on construction (#4363); MBL and EA do not here.
                    mass = chain_mass_kg_per_m(diameter, stud_type)
                    result['mass_per_meter'] = round(mass, 2)
                    result['submerged_mass_per_meter'] = round(mass * CHAIN_SUBMERGED_FACTOR, 2)
                return result

        # If not found, check if diameter is close to standard
        closest_diameter = min(self.STANDARD_DIAMETERS,
                             key=lambda d: abs(d - diameter))

        if abs(closest_diameter - diameter) <= 2:  # Within 2mm tolerance
            logger.warning(f"Exact diameter {diameter}mm not found, using closest: {closest_diameter}mm")
            return self.get_chain(grade, closest_diameter, stud_type=stud_type)

        raise ValueError(f"Diameter {diameter}mm not in standard sizes. "
                        f"Closest: {closest_diameter}mm")

    def find_by_design_load(self, design_load: float,
                           grade: str = None,
                           safety_factor: float = 1.67) -> List[Dict[str, Any]]:
        """
        Find chains that meet design load requirement.

        Args:
            design_load: Required design load in kN
            grade: Filter by specific grade (optional)
            safety_factor: Safety factor (default 1.67 per API RP 2SK)

        Returns:
            List of suitable chains sorted by diameter

        Example:
            # Find R4S chains for 5000 kN design load
            chains = client.find_by_design_load(5000, grade='R4S')
            for chain in chains:
                print(f"{chain['diameter']}mm: MBL={chain['minimum_breaking_load']}kN")
        """
        # Required MBL = design_load × safety_factor
        required_mbl = design_load * safety_factor

        # Use grade index if specified (O(1) lookup instead of O(n))
        if grade:
            candidates = self._grade_index.get(grade, [])
        else:
            candidates = self.chain_database

        # Filter chains by MBL requirement
        suitable_chains = []
        unsourced = sorted({c['grade'] for c in candidates if c['minimum_breaking_load'] is None})
        if unsourced:
            warnings.warn(f"chain grades without a breaking-load source are not offered: {unsourced} (#5426)",
                          UserWarning, stacklevel=2)
        for chain in candidates:
            if chain['minimum_breaking_load'] is None:
                continue
            if within_limit(required_mbl, chain['minimum_breaking_load']):
                suitable_chains.append(chain.copy())

        # Sort by diameter (smallest first for optimization)
        suitable_chains.sort(key=lambda c: c['diameter'])

        return suitable_chains

    def compare_grades(self, design_load: float,
                      safety_factor: float = 1.67) -> Dict[str, Dict[str, Any]]:
        """
        Compare different grades for design load.

        Args:
            design_load: Required design load in kN
            safety_factor: Safety factor (default 1.67)

        Returns:
            Dict of grade → optimal chain

        Example:
            comparison = client.compare_grades(design_load=5000)
            for grade, chain in comparison.items():
                print(f"{grade}: {chain['diameter']}mm, {chain['mass_per_meter']}kg/m")
        """
        comparison = {}

        for grade in self.GRADE_FACTORS.keys():
            chains = self.find_by_design_load(design_load, grade=grade,
                                             safety_factor=safety_factor)
            if chains:
                # Return smallest (most optimal) chain
                comparison[grade] = chains[0]

        return comparison

    def to_orcaflex_line_type(self, chain: Dict[str, Any],
                             name: str = None) -> str:
        """
        Convert chain to OrcaFlex line type YAML (in-memory).

        Args:
            chain: Chain specification dict
            name: Line type name (default: Chain_{grade}_{diameter}mm)

        Returns:
            OrcaFlex line type YAML string (in-memory, not saved)

        Example:
            chain = client.get_chain(grade='R4S', diameter=127)
            yaml = client.to_orcaflex_line_type(chain)
            # Pass directly to OrcaFlex API (no file I/O)
        """
        import yaml

        from digitalmodel.common.yaml_dump import NoAliasDumper

        # Generate line type name
        if name is None:
            name = f"Chain_{chain['grade']}_{chain['diameter']}mm"

        # Build OrcaFlex line type definition
        orcaflex_line = {
            'Name': name,
            'Category': 'GeneralLineType',

            # OrcaFlex SI units system: m, te, s, kN. Masses kg/m to te/m
            # (six decimals, 1 g/m); forces stay in kN.
            'Mass per unit length': round(chain['mass_per_meter'] / 1000, 6),
            'Submerged mass per unit length': round(chain['submerged_mass_per_meter'] / 1000, 6),
            'Outside diameter': chain['diameter'] / 1000,  # Convert to meters

            # Stiffness properties
            'EA': chain['axial_stiffness_ea'],  # kN
            'EI': 0.0,  # Chain has no bending stiffness
            'GJ': 0.0,  # Chain has no torsional stiffness

            # Properties
            'Proof load': chain['proof_load'],  # kN
            'Minimum breaking load': chain['minimum_breaking_load'],  # kN

            # Metadata
            'Grade': chain['grade'],
            'Standards': ', '.join(chain['standards']),
            'Description': f"Mooring chain {chain['grade']} diameter {chain['diameter']}mm {chain['stud_type']}"
        }

        # Convert to YAML
        return yaml.dump({'LineType': orcaflex_line},
                        Dumper=NoAliasDumper,
                        default_flow_style=False,
                        sort_keys=False)

    def stream_chains(self, grade: str = None,
                     min_diameter: float = None,
                     max_diameter: float = None) -> Iterator[Dict[str, Any]]:
        """
        Stream chains matching criteria (in-memory).

        Args:
            grade: Filter by grade (optional)
            min_diameter: Minimum diameter (optional)
            max_diameter: Maximum diameter (optional)

        Yields:
            Chain specifications (streaming, not stored)

        Example:
            # Stream all R4S chains
            for chain in client.stream_chains(grade='R4S'):
                print(f"{chain['diameter']}mm: {chain['minimum_breaking_load']}kN")
        """
        for chain in self.chain_database:
            # Apply filters
            if grade and chain['grade'] != grade:
                continue

            if min_diameter and chain['diameter'] < min_diameter:
                continue

            if max_diameter and chain['diameter'] > max_diameter:
                continue

            yield chain.copy()

    def query_by_date(self, start_date, end_date, location: Dict[str, float] = None,
                     **kwargs) -> Iterator[Dict[str, Any]]:
        """
        Query chains (compatibility method).

        Chains don't change with time, so this returns all chains.

        Args:
            start_date: Not used (chains don't change)
            end_date: Not used (chains don't change)
            location: Not used
            **kwargs: Additional filters (grade, min_diameter, max_diameter)

        Yields:
            Chain specifications (streaming)
        """
        yield from self.stream_chains(
            grade=kwargs.get('grade'),
            min_diameter=kwargs.get('min_diameter'),
            max_diameter=kwargs.get('max_diameter')
        )
