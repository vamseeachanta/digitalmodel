"""
Vessel Scraper Base Class

Base class for all vessel-related scrapers (FPSOs, drilling rigs, pipelay vessels).
Provides common vessel data extraction and cleaning functionality.
"""

import re

import pandas as pd
from typing import Optional, Dict, Any
from pathlib import Path
from digitalmodel.common.validate import in_range, positive
from digitalmodel.units import Q_
from .base_scraper import BaseScraper
from .measurements import NUMBER, number


def parse_imo(value: object) -> str | None:
    """Accept a seven-digit integral scalar or digits with an optional IMO prefix.

    The check digit is assumed to be the weighted sum of the first six
    digits modulo 10, with weights 7 through 2 from left to right.
    Return None for invalid input. Registry assignment is unverified.
    """
    if isinstance(value, str):
        match = re.fullmatch(r"(?:IMO\s*)?([1-9][0-9]{6})", value.strip(), re.I)
        if not match:
            return None
        digits = match[1]
    else:
        try:
            identifier = in_range("IMO", value, 1_000_000, 9_999_999)
        except (TypeError, ValueError):
            return None
        if not identifier.is_integer():
            return None
        digits = str(int(identifier))
    check = sum(int(digit) * weight for digit, weight in zip(digits[:6], range(7, 1, -1)))
    return digits if check % 10 == int(digits[-1]) else None


class VesselScraper(BaseScraper):
    """Base class for vessel-specific scrapers."""

    DIMENSIONS = ("length_m", "beam_m", "depth_m", "draft_m", "water_depth_m")

    # Standard vessel data fields
    STANDARD_FIELDS = [
        'vessel_name',
        'vessel_type',
        'year_built',
        'owner',
        'operator',
        'flag',
        'classification_society',
        'length_m',
        'beam_m',
        'depth_m',
        'draft_m',
        'displacement_tonnes',
        'deadweight_tonnes',
        'water_depth_m',
        'deck_space_m2',
        'accommodation_capacity',
        'positioning_system',
        'propulsion',
        'notes'
    ]

    def __init__(self, *args, **kwargs):
        """Initialize vessel scraper."""
        super().__init__(*args, **kwargs)
        self.vessel_type = "Generic Vessel"

    def clean_vessel_name(self, name: str) -> str:
        """
        Clean and standardize vessel name.

        Args:
            name: Raw vessel name

        Returns:
            Cleaned vessel name
        """
        if pd.isna(name):
            return ""

        # Remove extra whitespace
        name = " ".join(str(name).split())

        # Remove special characters except hyphens and apostrophes
        # name = re.sub(r'[^\w\s\-\']', '', name)

        return name.strip()

    def parse_year(self, year_str: str) -> Optional[int]:
        """
        Parse year from various formats.

        Args:
            year_str: Year as string (e.g., '2018', 'Built 2018', '2018-01-15')

        Returns:
            Year as integer or None
        """
        if pd.isna(year_str):
            return None

        try:
            # Extract first 4-digit number
            match = re.search(r'\b(19|20)\d{2}\b', str(year_str))
            if match:
                return int(match.group())
        except:
            pass

        return None

    def parse_dimension(self, dim_str: object) -> Optional[float]:
        """Return a positive finite length in metres, or None for invalid input.

        Accept real scalars in metres or a single decimal measurement with
        an optional length unit, LOA or overall label, and footnote marker.
        """
        try:
            if not isinstance(dim_str, str):
                return positive("dimension", dim_str)

            match = re.fullmatch(
                rf"({NUMBER})\s*(mm|cm|m|metres?|meters?|ft|feet|in|')?"
                r"(?:\s*\((?:LOA|overall)\))?(?:\s*(?:\[\d+\]|\*))?",
                dim_str.strip(), re.I,
            )
            if not match:
                return None
            value = positive("dimension", number(match[1]))
            unit = (match[2] or "m").lower()
            metres = Q_(value, "ft" if unit in ("'", "feet") else unit).to("m")
            return positive("dimension", metres.magnitude)
        except (TypeError, ValueError):
            return None

    def standardize_columns(self, df: pd.DataFrame) -> pd.DataFrame:
        """
        Standardize DataFrame columns to match template.

        Args:
            df: Raw DataFrame

        Returns:
            DataFrame with standardized columns
        """
        # Create mapping for common column name variations
        column_mapping = {
            'name': 'vessel_name',
            'vessel': 'vessel_name',
            'ship_name': 'vessel_name',
            'unit_name': 'vessel_name',
            'type': 'vessel_type',
            'built': 'year_built',
            'year': 'year_built',
            'delivered': 'year_built',
            'loa': 'length_m',
            'length': 'length_m',
            'length_oa': 'length_m',
            'breadth': 'beam_m',
            'width': 'beam_m',
            'draught': 'draft_m',
            'draft': 'draft_m',
            'dwt': 'deadweight_tonnes',
            'deadweight': 'deadweight_tonnes',
            'imo number': 'imo',
            'imo_number': 'imo',
            'draft (m)': 'draft_m',
            'length (m)': 'length_m',
            'beam': 'beam_m',
            'displacement': 'displacement_tonnes',
            'water_depth': 'water_depth_m',
            'max_water_depth': 'water_depth_m',
            'deck_area': 'deck_space_m2',
            'accommodation': 'accommodation_capacity',
            'pob': 'accommodation_capacity',
            'dp_system': 'positioning_system',
            'positioning': 'positioning_system',
        }

        # Rename columns (case-insensitive)
        df_copy = df.copy()
        # Convert to strings first (handles integer/tuple columns from multi-level headers)
        df_copy.columns = df_copy.columns.astype(str).str.lower().str.strip()

        for old_col, new_col in column_mapping.items():
            if old_col in df_copy.columns and new_col not in df_copy.columns:
                df_copy.rename(columns={old_col: new_col}, inplace=True)

        return df_copy

    def validate_vessel_data(self, df: pd.DataFrame) -> pd.DataFrame:
        """
        Validate and clean vessel data.

        Args:
            df: Vessel rows with optional IMO identifiers. Only checksum-valid
                identifiers establish identity. Other rows must match in full.
                Dimensions accept positive finite scalars in metres or single
                measurements as in parse_dimension. Invalid cells become missing.

        Returns:
            Validated and cleaned DataFrame
        """
        df_clean = df.copy()

        # Clean vessel names
        if 'vessel_name' in df_clean.columns:
            df_clean['vessel_name'] = df_clean['vessel_name'].apply(self.clean_vessel_name)

        # Parse years
        if 'year_built' in df_clean.columns:
            df_clean['year_built'] = df_clean['year_built'].apply(self.parse_year)

        # Parse dimensions
        for col in self.DIMENSIONS:
            if col in df_clean.columns:
                df_clean[col] = df_clean[col].apply(self.parse_dimension)

        # Remove rows with no vessel name
        if 'vessel_name' in df_clean.columns:
            df_clean = df_clean[df_clean['vessel_name'].str.strip() != '']

        # Keep namesakes when their identities or measurements differ.
        if 'vessel_name' in df_clean.columns:
            if 'imo' in df_clean:
                # Masked cells are arrays. Never hash them or expose their hidden digits.
                df_clean['imo'] = df_clean['imo'].where(df_clean['imo'].map(pd.api.types.is_scalar))
                identifiers = df_clean['imo'].map(parse_imo)
                df_clean = df_clean[identifiers.isna() | ~identifiers.duplicated()]
            df_clean = df_clean.drop_duplicates()

        self.logger.info(f"Validation: {len(df)} → {len(df_clean)} rows after cleaning")

        return df_clean

    def add_vessel_type(self, df: pd.DataFrame) -> pd.DataFrame:
        """
        Add vessel_type column if missing.

        Args:
            df: DataFrame

        Returns:
            DataFrame with vessel_type column
        """
        if 'vessel_type' not in df.columns:
            df['vessel_type'] = self.vessel_type

        return df

    def save_vessel_data(
        self,
        df: pd.DataFrame,
        filename: str,
        source_url: str,
        description: str
    ) -> Optional[Path]:
        """
        Save vessel data with metadata.

        Args:
            df: Vessel DataFrame
            filename: Output filename
            source_url: Source URL
            description: Dataset description

        Returns:
            Path to saved CSV file, or None if no usable rows remain
        """
        path, _ = self._save_scrape(df, filename, source_url, description)
        return path

    def _save_scrape(self, df, filename, source_url, description):
        """Save a vessel frame with a CSV filename, source URL and description.

        A replacement must have complete values for all supplied dimensions.
        Return the path and cleaned rows, or (None, None) if publication fails.
        """
        # Standardize and validate
        df = self.standardize_columns(df)
        df = self.add_vessel_type(df)
        df = self.validate_vessel_data(df)

        if df.empty:
            self.logger.error("No usable vessels after cleaning")
            return None, None

        target = self.output_dir / "vessels" / "raw" / filename
        if target.exists() and any(df[col].isna().any() for col in self.DIMENSIONS if col in df):
            self.logger.error("Incomplete vessel dimensions, preserving %s", target)
            return None, None

        # Save CSV
        filepath = self.save_csv(df, filename, domain='vessels', subdomain='raw')

        # Save metadata
        additional_info = {
            "total_records": len(df),
            "vessel_type": self.vessel_type,
            "fields": list(df.columns),
            "year_range": {
                "min": int(df['year_built'].min()) if 'year_built' in df.columns and df['year_built'].notna().any() else None,
                "max": int(df['year_built'].max()) if 'year_built' in df.columns and df['year_built'].notna().any() else None
            } if 'year_built' in df.columns else None
        }

        self.save_metadata(filepath, source_url, description, additional_info)

        return filepath, df
