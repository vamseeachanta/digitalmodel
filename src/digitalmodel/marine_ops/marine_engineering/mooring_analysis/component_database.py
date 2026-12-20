"""Mooring component CSV loader and historical property helpers.

The default public seed contains source-qualified computed examples with a
provenance sidecar. Coverage and engineering-readiness gaps accompany the data.
Historical Excel formula helpers remain separate from that source-qualified
seed and are not used to generate it.
"""

from dataclasses import dataclass
from enum import Enum
from pathlib import Path
from typing import Optional, List
import pandas as pd
import numpy as np

from digitalmodel.data.mooring_component_schema import load_tables, find_provenance
from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    chain_mbl_kn,
)


class ChainGrade(Enum):
    """Chain grades per offshore standards."""
    R3 = "R3"      # Grade 3 (basic offshore)
    R3S = "R3S"    # Grade 3 Stud Link
    R4 = "R4"      # Grade 4 (high strength)
    R4S = "R4S"    # Grade 4 Stud Link
    R5 = "R5"      # Grade 5 (ultra high strength)


class LinkType(Enum):
    """Chain link construction."""
    STUD_LINK = "Stud Link"
    STUDLESS = "Studless"


@dataclass
class ChainProperties:
    """
    Chain component specification.

    Extracted from Excel "Chain Data" (60 components, 473 formulas)

    Attributes
    ----------
    diameter : float
        Nominal chain diameter [mm]
    grade : str
        Material grade (R3, R3S, R4, R4S, R5)
    link_type : str
        Stud link or studless construction
    mbl : float
        Minimum Breaking Load [kN]
    stiffness : float
        EA axial stiffness [kN]
    weight_air : float
        Weight in air [kg/m]
    weight_water : float
        Submerged weight in seawater [kg/m]
    bend_radius : float
        Minimum bend radius [m]
    fatigue_category : str
        Fatigue design category (e.g., T-curve)
    certification : str
        ABS/DNV/etc certification
    manufacturer : str
        Manufacturer name
    part_number : str
        Manufacturer part number
    notes : str
        Additional notes
    """
    diameter: float
    grade: str
    link_type: str
    mbl: float
    stiffness: float
    weight_air: float
    weight_water: float
    bend_radius: float
    fatigue_category: str
    certification: str
    manufacturer: str
    part_number: str
    notes: str = ""

    @classmethod
    def from_excel_formula(
        cls,
        diameter: float,
        grade: ChainGrade,
        link_type: LinkType
    ) -> 'ChainProperties':
        """
        Calculate properties using Excel formulas.

        - MBL [kN] = c d^2 (44 - 0.08 d), d in mm, with the grade
          coefficient c of ``chain_db_client.CHAIN_MBL_COEFFICIENTS`` (R3
          0.0223, R3S 0.0249, R4 0.0274, R4S 0.0304, R5 0.0320), for stud
          link and studless alike (#5432). The former "Chain Data" sheet
          values 21.9 d^2/1000 (stud link) and 19.9 d^2/1000 (studless) with
          grade factors 1.0/1.12/1.25 are mass coefficients (kg/m) used as a
          strength: 141.7 kN for 76 mm R4 against 6001.3 kN.
        - EA = 64,000,000 kN for stud link, 54,400,000 kN for studless
          (historical "Chain Data" sheet values, unchanged)

        Parameters
        ----------
        diameter : float
            Nominal diameter [mm]
        grade : ChainGrade
            Chain grade
        link_type : LinkType
            Link construction type

        Returns
        -------
        chain : ChainProperties
            Calculated chain properties

        Examples
        --------
        >>> chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUD_LINK)
        >>> print(f"MBL: {chain.mbl:.1f} kN")
        MBL: 6001.3 kN
        """
        # The fits depend on diameter squared, so -D would return the +D chain.
        if not np.isfinite(diameter) or diameter <= 0:
            raise ValueError(f"Chain diameter must be finite and positive, got {diameter} mm")

        # Base MBL calculation (diameter in mm)
        if link_type == LinkType.STUD_LINK:
            ea = 64_000_000  # kN (64 GPa)
            link_factor = 5.0  # Volume factor for weight calc
        else:
            ea = 54_400_000  # kN (54.4 GPa)
            link_factor = 4.5

        # Grade formula of #5426 (#5432): 21.9 d^2 is a mass coefficient.
        mbl = chain_mbl_kn(ChainGrade(grade).value, diameter)

        # Weight calculations (steel density = 7850 kg/m³)
        # Approximate volume per meter based on link geometry
        volume_per_meter = np.pi * (diameter/1000)**2 / 4 * link_factor
        weight_air = volume_per_meter * 7850  # kg/m

        # Submerged weight (seawater density = 1025 kg/m³)
        weight_water = weight_air * (1 - 1025/7850)  # kg/m

        # Minimum bend radius (typically 4-6× diameter)
        bend_radius = 5.0 * diameter / 1000  # m

        return cls(
            diameter=diameter,
            grade=grade.value,
            link_type=link_type.value,
            mbl=mbl,
            stiffness=ea,
            weight_air=weight_air,
            weight_water=weight_water,
            bend_radius=bend_radius,
            fatigue_category="T-curve",  # Typical for offshore chain
            certification="not specified",
            manufacturer="Generic",
            part_number=f"{diameter}mm-{grade.value}-{link_type.value.replace(' ', '')}",
            notes="MBL from the grade formula c d^2 (44 - 0.08 d); EA and weight from the historical sheet"
        )

    @property
    def weight_force_water(self) -> float:
        """
        Submerged weight force per meter [N/m].

        Returns
        -------
        force : float
            Submerged weight force [N/m]
        """
        return self.weight_water * 9.8065


@dataclass
class WireRopeProperties:
    """
    Wire rope specification from Excel "Wire Data".

    Attributes
    ----------
    diameter : float
        Nominal diameter [mm]
    construction : str
        Construction type (e.g., "6x36 IWRC")
    grade : str
        Wire grade (e.g., "1960 MPa")
    mbl : float
        Minimum Breaking Load [kN]
    stiffness : float
        EA effective modulus [kN]
    weight_air : float
        Weight in air [kg/m]
    weight_water : float
        Submerged weight [kg/m]
    """
    diameter: float
    construction: str
    grade: str
    mbl: float
    stiffness: float
    weight_air: float
    weight_water: float

    @classmethod
    def from_excel_formula(
        cls,
        diameter: float,
        construction: str = "6x36 IWRC",
        grade: str = "1960 MPa"
    ) -> 'WireRopeProperties':
        """
        Calculate properties from Excel formulas.

        Parameters
        ----------
        diameter : float
            Nominal diameter [mm]
        construction : str
            Wire rope construction type
        grade : str
            Wire material grade

        Returns
        -------
        wire : WireRopeProperties
            Calculated wire rope properties
        """
        # MBL formulas by construction (from Excel)
        construction_mbl_factors = {
            "6x36 IWRC": 1770,  # kN/mm²
            "6x19 Seale": 1570,
            "8x19 Warrington": 1420,
            "Spiral Strand": 1650
        }

        if construction not in construction_mbl_factors:
            raise ValueError(
                f"Unknown wire rope construction {construction!r}; "
                f"no MBL or EA rule is defined. Available: "
                f"{sorted(construction_mbl_factors)}"
            )
        factor = construction_mbl_factors[construction]
        mbl = factor * (diameter ** 2) / 1000  # kN

        # Effective modulus (lower than steel due to rope construction)
        construction_ea_factors = {
            "6x36 IWRC": 80_000_000,  # kN (80 GPa effective)
            "6x19 Seale": 72_000_000,
            "8x19 Warrington": 70_000_000,
            "Spiral Strand": 85_000_000
        }
        ea = construction_ea_factors[construction]

        # Weight (slightly less than solid steel due to voids)
        # Metallic area ≈ 0.55 * nominal area for 6x36
        metal_fill_factor = 0.55
        volume_per_meter = np.pi * (diameter/1000)**2 / 4 * metal_fill_factor
        weight_air = volume_per_meter * 7850  # kg/m
        weight_water = weight_air * (1 - 1025/7850)

        return cls(
            diameter=diameter,
            construction=construction,
            grade=grade,
            mbl=mbl,
            stiffness=ea,
            weight_air=weight_air,
            weight_water=weight_water
        )


class ComponentDatabase:
    """Load chain, wire and synthetic-line libraries from CSV files.

    Default public data and provenance live under
    data/marine_engineering/mooring_components. Coverage is source-qualified
    and partial; see the accompanying schema/gap document before selection.
    Historical custom directories without a sidecar remain unverified.
    """

    def __init__(self, data_dir: Optional[Path] = None):
        """
        Initialize component database.

        Parameters
        ----------
        data_dir : Path, optional
            Directory containing CSV database files.
            Defaults to data/marine_engineering/mooring_components/
        """
        if data_dir is None:
            # Default to module data directory
            module_dir = Path(__file__).parent.parent.parent.parent
            data_dir = module_dir / "data" / "marine_engineering" / "mooring_components"

        self.data_dir = Path(data_dir)

        # Check if data directory exists
        if not self.data_dir.exists():
            raise FileNotFoundError(
                f"Data directory not found: {self.data_dir}\n"
                f"Please ensure CSV files are in: {self.data_dir}"
            )

        tables, self.provenance = load_tables(self.data_dir)
        self.chain_db = tables['chain']
        self.wire_db = tables['wire']
        self.line_db = tables['line']

    def get_provenance(self, component_type: str, diameter: float, **specification):
        """Return a copy of the unique row's source and derivation.

        Component types are chain, wire and line. Additional identity fields
        narrow the lookup; absent or ambiguous evidence raises ValueError.
        Legacy libraries without a sidecar remain explicitly unverified.
        """
        return find_provenance(self.provenance, component_type, diameter, specification)

    def get_chain(
        self,
        diameter: float,
        grade: str = "R3",
        link_type: str = "Stud Link"
    ) -> ChainProperties:
        """
        Query chain database by specification.

        Parameters
        ----------
        diameter : float
            Nominal chain diameter [mm]
        grade : str
            Chain grade: R3, R3S, R4, R4S, R5
        link_type : str
            "Stud Link" or "Studless"

        Returns
        -------
        chain : ChainProperties
            Chain component specification

        Raises
        ------
        ValueError
            If component not found in database

        Examples
        --------
        >>> db = ComponentDatabase()
        >>> chain = db.get_chain(76, "R4", "Stud Link")
        >>> print(chain.mbl)
        141.8
        """
        if self.chain_db.empty:
            raise ValueError("Chain database is empty. Please load CSV data.")

        query = (
            (self.chain_db['diameter'] == diameter) &
            (self.chain_db['grade'] == grade) &
            (self.chain_db['link_type'] == link_type)
        )

        matches = self.chain_db[query]

        if len(matches) == 0:
            raise ValueError(
                f"Chain not found: {diameter}mm {grade} {link_type}\n"
                f"Available sizes: {sorted(self.chain_db['diameter'].unique())}"
            )

        if len(matches) > 1:
            print(f"Warning: Multiple matches found, using first result")

        row = matches.iloc[0]
        return ChainProperties(**row.to_dict())

    def find_chain_by_mbl(
        self,
        required_mbl: float,
        grade: str = "R4",
        link_type: str = "Stud Link",
        safety_factor: float = 1.0
    ) -> ChainProperties:
        """
        Find smallest chain meeting MBL requirement.

        Parameters
        ----------
        required_mbl : float
            Required minimum breaking load [kN]
        grade : str
            Desired chain grade
        link_type : str
            "Stud Link" or "Studless"
        safety_factor : float
            Safety factor to apply (default 1.0 = no extra margin)

        Returns
        -------
        chain : ChainProperties
            Smallest chain meeting requirement

        Raises
        ------
        ValueError
            If no suitable chain found

        Examples
        --------
        >>> db = ComponentDatabase()
        >>> chain = db.find_chain_by_mbl(required_mbl=1000, grade="R4")
        >>> print(f"Selected: {chain.diameter}mm, MBL={chain.mbl:.1f} kN")
        """
        if self.chain_db.empty:
            raise ValueError("Chain database is empty. Please load CSV data.")

        target_mbl = required_mbl * safety_factor

        # Filter by grade and link type
        candidates = self.chain_db[
            (self.chain_db['grade'] == grade) &
            (self.chain_db['link_type'] == link_type)
        ]

        # Filter by MBL
        suitable = candidates[candidates['mbl'] >= target_mbl]

        if len(suitable) == 0:
            raise ValueError(
                f"No {grade} {link_type} chain found with MBL >= {target_mbl:.0f} kN\n"
                f"Maximum available: {candidates['mbl'].max():.0f} kN"
            )

        # Return smallest (by diameter)
        best = suitable.loc[suitable['diameter'].idxmin()]
        return ChainProperties(**best.to_dict())

    def list_available_chains(
        self,
        grade: Optional[str] = None,
        link_type: Optional[str] = None
    ) -> pd.DataFrame:
        """
        List all available chain sizes.

        Parameters
        ----------
        grade : str, optional
            Filter by grade (R3, R4, R5)
        link_type : str, optional
            Filter by link type ("Stud Link" or "Studless")

        Returns
        -------
        chains : pd.DataFrame
            Available chain specifications

        Examples
        --------
        >>> db = ComponentDatabase()
        >>> r4_chains = db.list_available_chains(grade="R4")
        >>> print(r4_chains[['diameter', 'mbl', 'weight_air']])
        """
        df = self.chain_db.copy()

        if grade:
            df = df[df['grade'] == grade]
        if link_type:
            df = df[df['link_type'] == link_type]

        return df

    def get_wire_rope(
        self,
        diameter: float,
        construction: str = "6x36 IWRC"
    ) -> WireRopeProperties:
        """
        Query wire rope database.

        Parameters
        ----------
        diameter : float
            Nominal diameter [mm]
        construction : str
            Construction type

        Returns
        -------
        wire : WireRopeProperties
            Wire rope specification
        """
        if self.wire_db.empty:
            raise ValueError("Wire rope database is empty. Please load CSV data.")

        query = (
            (self.wire_db['diameter'] == diameter) &
            (self.wire_db['construction'] == construction)
        )

        matches = self.wire_db[query]

        if len(matches) == 0:
            raise ValueError(
                f"Wire rope not found: {diameter}mm {construction}"
            )

        row = matches.iloc[0]
        return WireRopeProperties(**row.to_dict())
