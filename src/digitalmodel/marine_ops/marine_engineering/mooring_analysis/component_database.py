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

from digitalmodel.common.validate import positive
from digitalmodel.common import validate

from digitalmodel.data.mooring_component_schema import load_tables, find_provenance
from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    CHAIN_SUBMERGED_FACTOR,
    chain_ea_kn,
    chain_mass_kg_per_m,
    chain_mbl_kn,
)

# Wire rope rows held in this repository (#5434, PRO-118): the 6x36ws IWRC
# series of data/marine_engineering/aqwa/wire.csv (MBL, EA and mass per row).
_AQWA_WIRE_CSV = Path(__file__).resolve().parents[3] / "data" / "marine_engineering" / "aqwa" / "wire.csv"
_WIRE_TABLE_SERIES = {"6x36 IWRC": "6x36ws_iwrc"}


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

        - MBL [kN] = c d^2 (44 - 0.08 d), d in mm, the break load of
          DNV-OS-E302 (Oct 2008) Ch.2 Sec.2 Table C1 with the grade
          coefficient c of ``chain_db_client.CHAIN_MBL_COEFFICIENTS`` (R3
          0.0223, R3S 0.0249, R4 0.0274, R4S 0.0304, R5 0.0320), for stud
          link and studless alike (#5432, #4363). The former "Chain Data" sheet
          values 21.9 d^2/1000 (stud link) and 19.9 d^2/1000 (studless) with
          grade factors 1.0/1.12/1.25 are mass coefficients (kg/m) used as a
          strength: 141.7 kN for 76 mm R4 against 6001.3 kN.
        - EA [kN] = 101.0 d^2 (stud link) or 85.4 d^2 (studless), d in mm
          (``chain_db_client.chain_ea_kn``, Orcina "Chain" line type data;
          #4363). Before #4363 both constructions used 85.4 d^2 (#5434). The former 64,000,000 / 54,400,000 "kN" of the "Chain
          Data" sheet are moduli (kN/m^2 for 64 / 54.4 GPa), not stiffnesses:
          44x the 1,229,760 kN of R4 120 mm.
        - Mass in air [kg/m] = 0.0219 d^2 (stud link) or 0.0199 d^2
          (studless), d in mm (``chain_db_client.chain_mass_kg_per_m``,
          Orcina "Chain" line type data from Scana Ramnas catalogues; #4363),
          submerged mass = mass x (1 - 1025/7850). The former volume
          pi/4 d^2 x link factor 5.0 / 4.5 x 7850 kg/m^3 (0.0308 / 0.0277 d^2)
          had no source and was 41 % / 39 % above these values.

        Parameters
        ----------
        diameter : float
            Nominal diameter [mm], a finite real scalar in (0, 550). Booleans,
            None, text, complex, NaN and inf raise.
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
        # Keep the checked float: a Decimal or 0-d array must not reach the
        # formulas or ChainProperties.diameter. The part number keeps the
        # caller's text (76 -> "76mm").
        label = diameter
        diameter = validate.positive("Chain diameter", diameter)

        stud_type = "studlink" if link_type == LinkType.STUD_LINK else "studless"
        # Check the break-load domain before squaring the diameter for EA.
        mbl = chain_mbl_kn(ChainGrade(grade).value, diameter)
        ea = chain_ea_kn(diameter, stud_type)

        # Mass per metre in air and submerged (#4363), kg/m
        weight_air = chain_mass_kg_per_m(diameter, stud_type)
        weight_water = validate.positive("Submerged chain mass", weight_air * CHAIN_SUBMERGED_FACTOR)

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
            part_number=f"{label}mm-{grade.value}-{link_type.value.replace(' ', '')}",
            notes="MBL from the grade formula c d^2 (44 - 0.08 d); EA = 101.0 / 85.4 d^2 kN; mass 0.0219 / 0.0199 d^2 kg/m (stud link / studless)"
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
        EA axial stiffness [kN]
    weight_air : float
        Weight in air [kg/m]
    weight_water : float
        Submerged weight [kg/m]
    source : str
        Table row the values come from
    """
    diameter: float
    construction: str
    grade: str
    mbl: float
    stiffness: float
    weight_air: float
    weight_water: float
    source: str = ""

    @classmethod
    def from_excel_formula(
        cls,
        diameter: float,
        construction: str = "6x36 IWRC",
        grade: str = "1960 MPa"
    ) -> 'WireRopeProperties':
        """
        Wire rope properties from the repository's wire table.

        MBL, EA and mass come from the row of
        ``data/marine_engineering/aqwa/wire.csv`` (6x36ws IWRC series,
        status "estimate") with this nominal diameter. Any other construction
        or diameter is refused: no breaking-force factor K is held in this
        repository (#5434, PRO-118).

        The former formula MBL = grade (N/mm^2) x d^2 / 1000 omitted K and
        returned 10,224 kN for 76 mm 6x36 IWRC (about 2.8x the 3,640 kN with
        K = 0.356); its EA of 80,000,000 "kN" was a modulus for every
        diameter. 64 mm now reads MBL 2,860 kN and EA 122,248 kN (was
        7,250 kN and 80,000,000 kN).

        Parameters
        ----------
        diameter : float
            Nominal diameter [mm]; must equal a table row
        construction : str
            Wire rope construction type; only "6x36 IWRC" has table rows
        grade : str
            Wire material grade, recorded only; the table row sets the MBL

        Returns
        -------
        wire : WireRopeProperties
            Wire rope properties of the table row
        """
        if not np.isfinite(diameter) or diameter <= 0:
            raise ValueError(f"Wire rope diameter must be finite and positive, got {diameter} mm")
        series = _WIRE_TABLE_SERIES.get(construction)
        if series is None:
            raise ValueError(
                f"Unknown wire rope construction {construction!r}; "
                f"no MBL or EA rule is defined. Available: "
                f"{sorted(_WIRE_TABLE_SERIES)} (rows of {_AQWA_WIRE_CSV.name}); "
                "no breaking-force factor K is held in this repository"
            )
        table = pd.read_csv(_AQWA_WIRE_CSV)
        rows = table[table["series"] == series]
        row = rows[np.isclose(rows["diameter_mm"].astype(float), float(diameter))]
        if row.empty:
            raise ValueError(
                f"No {construction} row for {diameter} mm in {_AQWA_WIRE_CSV.name}; "
                f"available diameters: {sorted(rows['diameter_mm'].astype(float).tolist())}. "
                "No breaking-force factor K is held in this repository to compute "
                "another diameter"
            )
        r = row.iloc[0]
        weight_air = float(r["mass_kg_km"]) / 1000.0  # kg/m
        weight_water = weight_air * (1 - 1025 / float(r["density_kg_m3"]))

        return cls(
            diameter=diameter,
            construction=construction,
            grade=grade,
            mbl=float(r["mbl_kN"]),
            stiffness=float(r["ea_kN"]),
            weight_air=weight_air,
            weight_water=weight_water,
            source=f"{_AQWA_WIRE_CSV.name} {series} {diameter:g} mm ({r['source']}, {r['status']})",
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
        The default public seed has no chain rows, so with
        ``ComponentDatabase()`` this raises ValueError("Chain database is
        empty. Please load CSV data."); pass ``data_dir`` pointing at a
        directory whose chain_properties.csv has rows.

        >>> db = ComponentDatabase(data_dir=chain_dir)
        >>> chain = db.get_chain(76, "R4", "Stud Link")
        >>> print(chain.mbl)  # kN, from the loaded CSV row
        """
        if self.chain_db.empty:
            raise ValueError("Chain database is empty. Please load CSV data.")

        try:
            diameter = positive("diameter", diameter)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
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
            Positive finite minimum breaking load [kN]
        grade : str
            Desired chain grade
        link_type : str
            "Stud Link" or "Studless"
        safety_factor : float
            Finite safety factor of at least 1.0 (default 1.0 = no extra margin)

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
        >>> db = ComponentDatabase(data_dir=chain_dir)  # default seed: no chain rows
        >>> chain = db.find_chain_by_mbl(required_mbl=1000, grade="R4")
        >>> print(f"Selected: {chain.diameter}mm, MBL={chain.mbl:.1f} kN")
        """
        if self.chain_db.empty:
            raise ValueError("Chain database is empty. Please load CSV data.")

        try:
            demand = positive("required_mbl", required_mbl)
            factor = positive("safety_factor", safety_factor)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if factor < 1.0:
            raise ValueError("safety_factor must be at least 1 to preserve required_mbl")
        target_mbl = positive("required_mbl * safety_factor", demand * factor)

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
        >>> db = ComponentDatabase(data_dir=chain_dir)  # default seed: empty frame
        >>> r4_chains = db.list_available_chains(grade="R4")
        >>> print(r4_chains[['diameter', 'mbl', 'weight_air']])
        """
        df = self.chain_db.copy()

        for column, value in (("grade", grade), ("link_type", link_type)):
            if value is None:
                continue
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"{column} must be nonempty text or None")
            df = df[df[column] == value]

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
