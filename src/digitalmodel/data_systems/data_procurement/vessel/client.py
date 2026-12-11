# ABOUTME: Unified vessel data procurement client across multiple FREE APIs and databases
# ABOUTME: Automatic provider selection, fallbacks, and streaming vessel-based queries

"""
Vessel Client
=============

Unified interface for vessel data procurement from multiple FREE sources.

Features:
- Automatic provider selection (MarineTraffic, ShipXplorer, Generic RAO DB)
- Fallback mechanism (if primary fails, try fallback)
- Provider-agnostic vessel queries (IMO/MMSI/name → data)
- Streaming architecture with zero storage
- Configuration-driven (YAML)

Example:
    # Initialize from config
    client = VesselClient.from_config("path/to/config.yml")

    # Get vessel data by IMO
    vessel = client.get_vessel("9321483")
    print(f"{vessel['name']}: {vessel['length']}m × {vessel['beam']}m")

    # Get RAOs for vessel
    raos = client.get_vessel_raos("VLCC", draft=20.0)

    # Stream to OrcaFlex vessel YAML
    yaml_output = client.to_orcaflex_vessel(vessel, raos)

Configuration:
    Uses tests/fixtures/data_procurement/vessel_example_config.yml
    Supports primary API + fallbacks for resilience
"""

import logging
import warnings
from typing import Dict, Any, Iterator, Optional, List
from datetime import datetime
from pathlib import Path
import numpy as np

from ..common.config_loader import ConfigLoader
from ..common.stream_handler import StreamHandler
from .api_clients import MarineTrafficClient, ShipXplorerClient, GenericRAOClient


def morrish_kb(draft: float, cb: float, cwp: float) -> float:
    """Vertical centre of buoyancy above keel, Morrish's (Normand's) approximation.

    KB = T (5/6 - Cb / (3 Cwp)). It is exact for wall-sided prisms: a rectangular
    section (Cb = Cwp = 1) gives T/2 and a triangular section (Cb = 0.5, Cwp = 1)
    gives 2T/3.
    """
    return draft * (5.0 / 6.0 - cb / (3.0 * cwp))


def longitudinal_gm(length: float, beam: float, volume: float, kb: float, kg: float) -> float:
    """GML = KB + BML - KG, with BML = (B L^3 / 12) / volume.

    The waterplane is taken as rectangular, the same simplification the client
    uses for the transverse BM.
    """
    return kb + (beam * length**3 / 12) / volume - kg


def _plain_yaml_value(value: Any) -> Any:
    """Return ``value`` with numpy scalars and arrays as built-in Python values.

    yaml.dump writes numpy scalars as ``!!python/object`` tags, which
    yaml.safe_load rejects. Containers are copied; other values pass through.
    """
    if isinstance(value, dict):
        return {key: _plain_yaml_value(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [_plain_yaml_value(item) for item in value]
    if isinstance(value, np.ndarray):
        return value.tolist()
    if isinstance(value, np.generic):
        return value.item()
    return value

logger = logging.getLogger(__name__)


class VesselClient:
    """
    Unified vessel data procurement client.

    Automatically selects appropriate API/database based on configuration and data type.
    Falls back to alternative providers if primary fails.

    Architecture:
    - Vessel-based queries (IMO/MMSI/name → vessel data)
    - Streaming processing (zero storage footprint)
    - Direct consumption (OrcaFlex vessel YAML, AQWA)
    """

    def __init__(self, config: Dict[str, Any]):
        """
        Initialize vessel client from configuration.

        Args:
            config: Configuration dictionary (typically loaded from YAML)
        """
        self.config = config

        # Initialize API clients based on configuration
        self.clients: Dict[str, Any] = {}
        self._initialize_clients()

        # Initialize stream handler for processing
        self.stream_handler = StreamHandler()

        logger.info("Initialized VesselClient")

    @classmethod
    def from_config(cls, config_path: str) -> 'VesselClient':
        """
        Create client from YAML configuration file.

        Args:
            config_path: Path to YAML config file

        Returns:
            Initialized VesselClient

        Example:
            client = VesselClient.from_config(
                "tests/fixtures/data_procurement/vessel_example_config.yml"
            )
        """
        config_loader = ConfigLoader(config_path)

        if not config_loader.validate_schema():
            raise ValueError(f"Invalid configuration: {config_path}")

        return cls(config_loader.to_dict())

    def _initialize_clients(self) -> None:
        """Initialize API clients based on configuration."""
        apis = self.config.get('apis', {})

        # MarineTraffic
        if 'MarineTraffic' in apis and apis['MarineTraffic'].get('enabled', False):
            api_config = apis['MarineTraffic']
            auth_config = api_config.get('authentication', {})

            if auth_config.get('key'):
                self.clients['MarineTraffic'] = MarineTrafficClient(
                    api_key=auth_config['key']
                )
                logger.info("Initialized MarineTraffic client")

        # ShipXplorer
        if 'ShipXplorer' in apis and apis['ShipXplorer'].get('enabled', False):
            api_config = apis['ShipXplorer']
            auth_config = api_config.get('authentication', {})

            self.clients['ShipXplorer'] = ShipXplorerClient(
                api_key=auth_config.get('key')
            )
            logger.info("Initialized ShipXplorer client")

        # Generic RAO Database
        if 'GenericRAO' in apis and apis['GenericRAO'].get('enabled', True):
            rao_config = apis['GenericRAO']
            rao_path = rao_config.get('path')

            self.clients['GenericRAO'] = GenericRAOClient(
                rao_database_path=rao_path
            )
            logger.info("Initialized GenericRAO client")

    def get_vessel(self, identifier: str,
                  identifier_type: str = 'auto') -> Dict[str, Any]:
        """
        Get vessel data by identifier with automatic provider selection.

        Args:
            identifier: Vessel identifier (IMO, MMSI, or name)
            identifier_type: Type of identifier:
                - 'auto': Automatically detect (default)
                - 'imo': IMO number
                - 'mmsi': MMSI number
                - 'name': Vessel name

        Returns:
            Vessel data dict

        Example:
            vessel = client.get_vessel("9321483")  # Auto-detects IMO
            vessel = client.get_vessel("Front Altair", identifier_type='name')
        """
        # Auto-detect identifier type
        if identifier_type == 'auto':
            identifier_type = self._detect_identifier_type(identifier)

        # Try providers in sequence
        providers = ['MarineTraffic', 'ShipXplorer']
        last_error = None

        for provider_name in providers:
            if provider_name not in self.clients:
                continue

            try:
                client = self.clients[provider_name]

                if identifier_type == 'imo':
                    return client.get_vessel_by_imo(identifier)
                elif identifier_type == 'mmsi':
                    return client.get_vessel_by_mmsi(identifier)
                elif identifier_type == 'name':
                    results = list(client.search_vessels_by_name(identifier))
                    if results:
                        return results[0]  # Return first match
                    raise ValueError(f"No vessel found for name: {identifier}")

            except Exception as e:
                last_error = e
                logger.warning(f"{provider_name} failed: {e}")
                continue

        # All providers failed
        raise RuntimeError(f"Failed to retrieve vessel data. Last error: {last_error}")

    def get_vessel_raos(self, vessel_type: str = None,
                       vessel_imo: str = None,
                       draft: float = None,
                       wave_directions: List[float] = None,
                       frequencies: np.ndarray = None) -> Dict[str, Any]:
        """
        Get vessel RAOs (Response Amplitude Operators).

        Args:
            vessel_type: Generic vessel type (e.g., "VLCC", "FPSO")
            vessel_imo: Specific vessel IMO (for custom RAOs if available)
            draft: Operating draft in meters
            wave_directions: Wave directions in degrees
            frequencies: Wave frequencies in rad/s

        Returns:
            RAO data dict

        Example:
            # Get RAOs for generic VLCC
            raos = client.get_vessel_raos(vessel_type="VLCC", draft=20.0)

            # Get RAOs for specific vessel (if custom RAOs available)
            raos = client.get_vessel_raos(vessel_imo="9321483", draft=20.0)
        """
        if 'GenericRAO' not in self.clients:
            raise RuntimeError("Generic RAO client not initialized")

        rao_client = self.clients['GenericRAO']

        # If specific vessel requested, try to get vessel type
        if vessel_imo and not vessel_type:
            try:
                vessel = self.get_vessel(vessel_imo)
                vessel_type = self._map_vessel_type(vessel.get('type'))
            except Exception as e:
                logger.warning(f"Could not get vessel type for IMO {vessel_imo}: {e}")
                vessel_type = "VLCC"  # Default fallback

        # Get RAOs
        return rao_client.get_raos(
            vessel_type=vessel_type,
            draft=draft,
            wave_directions=wave_directions,
            frequencies=frequencies
        )

    def calculate_hydrostatics(self, vessel: Dict[str, Any],
                              draft: float = None) -> Dict[str, Any]:
        """
        Calculate hydrostatic properties for vessel.

        Args:
            vessel: Vessel data dict (from get_vessel)
            draft: Operating draft (uses vessel draft if not specified)

        Displacement basis (#4349, team call, reversible): DWT / 0.85 is the
        displacement at the design (DWT) draft only. The design draft is the
        deepest of ``vessel['drafts']`` when listed, else the larger of the
        stored ``vessel['draft']`` (when above 0; parsers store a missing
        draft as 0.0) and the operating draft. Cb is taken at the design draft and the
        submerged volume at the operating draft T is Cb L B T, so displacement
        falls with draft. Cwp = min(Cb + 0.06, 1). ValueError is raised when
        Cb is still above 1.

        Returns:
            Hydrostatic properties dict:
                - displacement: tonnes
                - block_coefficient: Cb
                - waterplane_coefficient: Cwp
                - gm_metacentric_height: m
                - gml_longitudinal_metacentric_height: m
                - bml_longitudinal_metacentric_radius: m
                - kb_center_buoyancy: m from keel
                - kg_center_gravity: m from keel
                - radii_of_gyration: dict (roll, pitch, yaw)

        Example:
            vessel = client.get_vessel("9321483")
            hydro = client.calculate_hydrostatics(vessel, draft=20.0)
            print(f"GM: {hydro['gm_metacentric_height']:.2f} m")
        """
        draft = draft or vessel.get('draft', 20.0)
        if not draft > 0:
            # Parsers store a missing draft as 0.0; with no operating draft the
            # submerged volume would be 0 (ZeroDivisionError in BM).
            raise ValueError(
                f"{vessel.get('name', 'vessel')}: operating draft {draft!r} m is not positive; "
                "pass draft= or set vessel['draft'] above 0"
            )
        loa = vessel['length']
        beam = vessel['beam']
        depth = vessel.get('depth', draft * 1.5)  # Estimate if not available
        dwt = vessel.get('dwt', 0)

        if dwt > 0:
            # Displacement ≈ DWT / 0.85 at the design (DWT) draft only (#4349).
            drafts = vessel.get('drafts')
            if drafts:
                design_draft = max(drafts)
            else:
                # A stored draft of 0 or less is missing (parsers store 0.0).
                stored = vessel.get('draft') or 0.0
                design_draft = max(stored, draft) if stored > 0 else draft
            box = loa * beam * design_draft
            cb = (dwt / 0.85 / 1.025) / box if box > 0 else 0.8
            submerged_volume = cb * loa * beam * draft  # m³, scales with draft
            displacement = submerged_volume * 1.025  # tonnes (seawater density)
        else:
            design_draft = draft
            displacement = loa * beam * draft * 0.85 * 1.025
            submerged_volume = displacement / 1.025  # m³ (seawater density)
            cb = submerged_volume / (loa * beam * draft) if loa * beam * draft > 0 else 0.8

        # Waterplane coefficient (typical relationship to Cb), at most 1
        cwp = min(cb + 0.06, 1.0)
        if cb > 1:
            raise ValueError(
                f"{vessel.get('name', 'vessel')}: design draft {float(design_draft):.1f} m gives "
                f"Cb {cb:.4f} and Cwp {cwp:.4f}; Cb above 1 is not a hull "
                "(DWT too large for L x B x design draft)"
            )

        # Vertical center of buoyancy (Morrish / Normand approximation)
        kb = morrish_kb(draft, cb, cwp)

        # Vertical center of gravity (estimated)
        kg = draft + (depth - draft) * 0.3  # Typical for cargo vessels

        # Metacentric height
        i_t = (loa * beam**3) / 12  # Transverse moment of inertia (simplified)
        bm = i_t / submerged_volume  # Metacentric radius
        gm = kb + bm - kg

        # Longitudinal metacentric radius and height (rectangular waterplane, as BM)
        bml = (beam * loa**3 / 12) / submerged_volume
        gml = longitudinal_gm(loa, beam, submerged_volume, kb, kg)

        # Radii of gyration (as fraction of dimensions)
        kxx = 0.38 * beam  # Roll
        kyy = 0.25 * loa   # Pitch
        kzz = 0.25 * loa   # Yaw

        return {
            'displacement': displacement,  # tonnes
            'block_coefficient': cb,
            'waterplane_coefficient': cwp,
            'midship_coefficient': cb / cwp if cwp > 0 else 0.98,
            'gm_metacentric_height': gm,
            'kb_center_buoyancy': kb,
            'kg_center_gravity': kg,
            'bm_metacentric_radius': bm,
            'bml_longitudinal_metacentric_radius': bml,
            'gml_longitudinal_metacentric_height': gml,
            'radii_of_gyration': {
                'roll': kxx,
                'pitch': kyy,
                'yaw': kzz
            }
        }

    def calculate_natural_periods(self, vessel: Dict[str, Any],
                                  hydrostatics: Dict[str, Any]) -> Dict[str, float]:
        """
        Calculate natural periods for vessel.

        Args:
            vessel: Vessel data dict
            hydrostatics: Hydrostatic properties (from calculate_hydrostatics)

        Returns:
            Natural periods dict (seconds):
                - roll: Roll period
                - pitch: Pitch period
                - heave: Heave period
                - roll_period_is_fallback: True when GM <= 0 and roll is the
                  12.0 s placeholder (a RuntimeWarning is also issued)

        Example:
            periods = client.calculate_natural_periods(vessel, hydro)
            print(f"Roll period: {periods['roll']:.1f} s")
        """
        gm = hydrostatics['gm_metacentric_height']
        kxx = hydrostatics['radii_of_gyration']['roll']
        kyy = hydrostatics['radii_of_gyration']['pitch']
        draft = vessel.get('draft', 20.0)

        # Natural periods (simplified formulas)
        # Roll: T = 2π * Kxx / sqrt(g * GM), with Kxx the roll radius of gyration.
        # GM <= 0 has no restoring moment and no roll period; a 12.0 s placeholder is
        # returned, flagged in the result and warned.
        roll_fallback = not gm > 0
        if roll_fallback:
            warnings.warn(
                f"GM {gm:.4f} m is not positive; roll period set to the 12.0 s placeholder",
                RuntimeWarning, stacklevel=2,
            )
            t_roll = 12.0
        else:
            t_roll = 2 * np.pi * kxx / np.sqrt(9.81 * gm)

        # Pitch: T = 2π * Kyy / sqrt(g * GML), on the same basis as roll (uncoupled,
        # no added inertia). GML is derived when caller-supplied hydrostatics omit it.
        gml = hydrostatics.get('gml_longitudinal_metacentric_height')
        if gml is None:
            gml = longitudinal_gm(vessel['length'], vessel['beam'],
                                  hydrostatics['displacement'] / 1.025,
                                  hydrostatics['kb_center_buoyancy'],
                                  hydrostatics['kg_center_gravity'])
        if not gml > 0:
            raise ValueError(f"GML {gml} m is not positive; no pitch period can be computed")
        t_pitch = 2 * np.pi * kyy / np.sqrt(9.81 * gml)

        # Heave: T = 2π * sqrt(draft / (g * 0.5))
        t_heave = 2 * np.pi * np.sqrt(draft / (9.81 * 0.5))

        return {
            'roll': t_roll,
            'pitch': t_pitch,
            'heave': t_heave,
            'roll_period_is_fallback': roll_fallback,
        }

    def to_orcaflex_vessel(self, vessel: Dict[str, Any],
                          raos: Dict[str, Any] = None,
                          hydrostatics: Dict[str, Any] = None,
                          draft: float = None) -> str:
        """
        Convert vessel data to OrcaFlex vessel YAML (in-memory).

        Args:
            vessel: Vessel data dict
            raos: RAO data (optional)
            hydrostatics: Hydrostatic properties (optional, calculated if not provided)
            draft: Operating draft

        Returns:
            OrcaFlex vessel YAML string (in-memory, not saved)

        Example:
            vessel = client.get_vessel("9321483")
            raos = client.get_vessel_raos("VLCC", draft=20.0)
            yaml = client.to_orcaflex_vessel(vessel, raos)
            # Pass directly to OrcaFlex API (no file I/O)
        """
        import yaml

        draft = draft or vessel.get('draft', 20.0)

        # Calculate hydrostatics if not provided
        if hydrostatics is None:
            hydrostatics = self.calculate_hydrostatics(vessel, draft)

        # Calculate natural periods
        periods = self.calculate_natural_periods(vessel, hydrostatics)

        # Build OrcaFlex vessel definition
        orcaflex_vessel = {
            'Vessel': {
                'Name': vessel.get('name', 'Vessel'),
                'Type': 'Vessel',
                'Length': vessel['length'],
                'Breadth': vessel['beam'],
                'Draft': draft,
                'Displacement': hydrostatics['displacement'],
                'DistributedMass': 'Auto',
                'Xcg': vessel['length'] / 2,  # Midship
                'Ycg': 0.0,
                'Zcg': hydrostatics['kg_center_gravity'],
                'RadiusOfGyrationAboutX': hydrostatics['radii_of_gyration']['roll'],
                'RadiusOfGyrationAboutY': hydrostatics['radii_of_gyration']['pitch'],
                'RadiusOfGyrationAboutZ': hydrostatics['radii_of_gyration']['yaw'],
                'GM': hydrostatics['gm_metacentric_height'],
                'NaturalRollPeriod': periods['roll'],
                'NaturalPitchPeriod': periods['pitch'],
                'NaturalHeavePeriod': periods['heave'],
            }
        }

        # Add RAOs if provided
        if raos:
            orcaflex_vessel['VesselRAOs'] = {
                'Direction': 'TowardsVessel',
                'RAOType': 'Frequency',
                'RAOData': []
            }

            # Convert RAOs to OrcaFlex format
            for record in self.clients['GenericRAO'].stream_raos_orcaflex(raos):
                orcaflex_vessel['VesselRAOs']['RAOData'].append({
                    'Motion': record['motion'].capitalize(),
                    'WaveDirection': record['wave_direction'],
                    'Frequency': record['frequency'],
                    'Amplitude': float(record['amplitude']),
                    'Phase': float(record['phase'])
                })

        # Convert to YAML
        return yaml.dump(_plain_yaml_value(orcaflex_vessel),
                         default_flow_style=False, sort_keys=False)

    def _detect_identifier_type(self, identifier: str) -> str:
        """
        Automatically detect identifier type.

        Args:
            identifier: Vessel identifier

        Returns:
            Identifier type ('imo', 'mmsi', or 'name')
        """
        # IMO: 7 digits starting with specific prefixes
        if identifier.isdigit() and len(identifier) == 7:
            return 'imo'

        # MMSI: 9 digits
        if identifier.isdigit() and len(identifier) == 9:
            return 'mmsi'

        # Otherwise assume name
        return 'name'

    def _map_vessel_type(self, vessel_type_str: str) -> str:
        """
        Map API vessel type to generic RAO database type.

        Args:
            vessel_type_str: Vessel type from API (e.g., "Crude Oil Tanker")

        Returns:
            Generic vessel type (e.g., "VLCC")
        """
        vessel_type_str = vessel_type_str.upper() if vessel_type_str else ""

        # Simple mapping (can be extended)
        if 'VLCC' in vessel_type_str or 'VERY LARGE' in vessel_type_str:
            return 'VLCC'
        elif 'SUEZMAX' in vessel_type_str:
            return 'Suezmax'
        elif 'AFRAMAX' in vessel_type_str:
            return 'Aframax'
        elif 'FPSO' in vessel_type_str or 'PRODUCTION' in vessel_type_str:
            return 'FPSO'
        elif 'SEMI' in vessel_type_str or 'SUBMERSIBLE' in vessel_type_str:
            return 'Semi-sub'
        elif 'DRILL' in vessel_type_str:
            return 'Drillship'
        elif 'LNG' in vessel_type_str:
            return 'LNG'
        elif 'TANKER' in vessel_type_str or 'CRUDE' in vessel_type_str:
            return 'VLCC'  # Default tanker to VLCC
        else:
            return 'VLCC'  # Default fallback
