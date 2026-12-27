"""
Loading Condition Decoder

Extracts loading conditions from OrcaFlex filenames and data.
Decodes: hwl/lwl, 125km3/180km3, pb/sb, environmental conditions.
"""

import re
import logging
from typing import Dict, List, Optional, Tuple, Union
from dataclasses import dataclass, field
from pathlib import Path
import pandas as pd
from enum import Enum

from digitalmodel.common.validate import finite

logger = logging.getLogger(__name__)


class WaterLevel(Enum):
    """Water level conditions"""
    HWL = "hwl"  # High Water Level
    LWL = "lwl"  # Low Water Level
    UNKNOWN = "unknown"


class VolumeCondition(Enum):
    """LNG volume conditions"""
    FULL_125 = "125km3"      # 125,000 m³ (partial load)
    FULL_180 = "180km3"      # 180,000 m³ (full load)
    BALLAST = "ballast"      # Ballast condition
    UNKNOWN = "unknown"


class SideConfiguration(Enum):
    """Side configuration"""
    PORT = "pb"              # Port side
    STARBOARD = "sb"         # Starboard side
    BOTH = "both"            # Both sides
    UNKNOWN = "unknown"


class LoadingPhase(Enum):
    """Loading operation phase"""
    CONNECTED = "connected"   # Vessel connected
    APPROACH = "approach"     # Approach phase
    DEPARTURE = "departure"   # Departure phase
    TRANSFER = "transfer"     # Transfer operation
    EMERGENCY = "emergency"   # Emergency disconnect
    UNKNOWN = "unknown"


@dataclass
class EnvironmentalConditions:
    """Environmental loading conditions"""
    wave_height: Optional[float] = None      # Significant wave height (m)
    wave_period: Optional[float] = None      # Wave period (s)
    wind_speed: Optional[float] = None       # Wind speed (m/s)
    current_speed: Optional[float] = None    # Current speed (m/s)
    wave_direction: Optional[float] = None   # Wave direction (degrees)
    wind_direction: Optional[float] = None   # Wind direction (degrees)
    current_direction: Optional[float] = None # Current direction (degrees)
    # Headings found without a wave, wind or current name in front (degrees)
    unassigned_directions: List[float] = field(default_factory=list)


@dataclass
class LoadingConditions:
    """Complete loading condition specification"""
    water_level: WaterLevel
    volume_condition: VolumeCondition
    side_config: SideConfiguration
    loading_phase: LoadingPhase
    environmental: Optional[EnvironmentalConditions] = None
    additional_info: Dict[str, any] = None
    confidence_score: float = 0.0
    source: str = "filename"  # filename, data, manual
    
    def __post_init__(self):
        if self.additional_info is None:
            self.additional_info = {}


class LoadingDecoder:
    """
    Decodes loading conditions from OrcaFlex analysis files.
    
    Extracts loading conditions from:
    - Filenames using pattern matching
    - Column headers and data values
    - File metadata and directory structure
    """
    
    # Filename patterns for loading conditions
    FILENAME_PATTERNS = {
        'water_level': {
            WaterLevel.HWL: [r'\bhwl\b', r'high.*water', r'hwl_', r'_hwl'],
            WaterLevel.LWL: [r'\blwl\b', r'low.*water', r'lwl_', r'_lwl']
        },
        'volume': {
            VolumeCondition.FULL_125: [
                r'(?<![a-z0-9])(?<!\d\.)125(?:\s*k(?:m3)?|000\s*m3)(?![a-z0-9])'
            ],
            VolumeCondition.FULL_180: [
                r'(?<![a-z0-9])(?<!\d\.)180(?:\s*k(?:m3)?|000\s*m3)(?![a-z0-9])'
            ],
            VolumeCondition.BALLAST: [
                r'(?<![a-z0-9])(?<!\d\.)(?:ballast|bal|empty|0\s*km3)(?![a-z0-9])'
            ]
        },
        'side': {
            SideConfiguration.PORT: [r'\bpb\b', r'\bport\b', r'portside', r'_pb_', r'_pb$'],
            SideConfiguration.STARBOARD: [r'\bsb\b', r'\bstbd\b', r'starboard', r'_sb_', r'_sb$']
        },
        'phase': {
            LoadingPhase.EMERGENCY: [r'(?<![a-z0-9])(?:emergency|emerg|disconnect(?:ed)?|esd)(?![a-z0-9])'],
            LoadingPhase.TRANSFER: [r'(?<![a-z0-9])transfer(?![a-z0-9])'],
            LoadingPhase.CONNECTED: [r'(?<![a-z0-9])(?:connected|conn|loading)(?![a-z0-9])'],
            LoadingPhase.APPROACH: [r'(?<![a-z0-9])(?:approach|appr|incoming)(?![a-z0-9])'],
            LoadingPhase.DEPARTURE: [r'(?<![a-z0-9])(?:departure|dept|leaving)(?![a-z0-9])'],
        }
    }
    
    # Environmental condition patterns (#4958). A token starts after a
    # non-letter, so the "t1" inside "fst1" is not a period and the "h" in
    # "path2" is not a wave height. Numbers are captured whole, so
    # "wave_2.5m" gives 2.5 (a greedy ".*" used to leave only "5").
    _B = r'(?<![a-z])'                       # token start
    _NUM = r'(\d+(?:\.\d+)?)(?![\d.]*\d)'    # whole number
    _END = r'(?![a-z0-9])'                   # token end
    ENV_PATTERNS = {
        'wave_height': [
            _B + r'hs[_\s-]?' + _NUM + r'\s*m?' + _END,    # Hs 2.5m, hs2.5
            _B + r'h[_\s]?' + _NUM + r'\s*m?' + _END,      # H 2.5
            _B + r'wave[_\s-]*' + _NUM + r'\s*m' + _END,   # wave 2.5m
        ],
        'wave_period': [
            _B + r'tp[_\s-]?' + _NUM + r'\s*s?' + _END,    # Tp 8.0s, tp8
            _B + r't[_\s]?' + _NUM + r'\s*s?' + _END,      # T 8.0
            _B + r'period[_\s-]*' + _NUM + r'\s*s' + _END, # period 8.0s
        ],
        'wind_speed': [
            _B + r'w[_\s]?' + _NUM + r'\s*m/?s' + _END,          # W 15 m/s
            _B + r'wind[_\s-]*' + _NUM + r'\s*m(?:/?s)?' + _END,  # wind 15m/s
        ],
        'current': [
            _B + r'curr?(?:ent)?[_\s-]*' + _NUM + r'\s*m/?s' + _END,  # curr 1.5 m/s
            _B + r'c[_\s]?' + _NUM + _END,                             # C 1.5
        ],
    }
    
    # A heading belongs to the name written directly in front of it, as in
    # "wave dir 180deg" or "wind_270deg". A heading without a name is kept in
    # ``unassigned_directions``; the order of headings in a file name does not
    # say which one is the wind (#4958).
    DIRECTION_PATTERN = (
        r'(?:(?<![a-z])(?P<name>waves?|swell|wind|curr(?:ent)?)(?:[_\s]|-(?!\d))*)?'
        r'(?P<dir>(?<![a-z])(?:dir(?:ection)?|heading|hdg)[_\s]*)?'
        r'(?<![\d.])(?P<value>[+-]?\d+(?:\.\d+)?)(?![\d.]*\d)'
        r'(?P<unit>\s*(?:deg(?![a-z])|degrees?(?![a-z])|°))?'
    )

    # Whole-word names used to read environmental columns (#4958): "output"
    # holds no "tp", and a wind direction or force is not a wind speed.
    COLUMN_NAMES = {
        'wave_height': re.compile(r'(?<![a-z])(hs|(wave|sig(nificant)?)[_\s-]*(wave[_\s-]*)?(height|hs))(?![a-z])'),
        'wave_period': re.compile(r'(?<![a-z])(tp|(wave|peak)[_\s-]*(wave[_\s-]*)?(period|tp))(?![a-z])'),
        'wind_speed': re.compile(r'(?<![a-z])wind(?![a-z])'),
        'current_speed': re.compile(r'(?<![a-z])(current|curr)(?![a-z])'),
    }
    NOT_A_SPEED = re.compile(
        r'(?<![a-z])(dir(ection)?|heading|hdg|deg(rees?)?|angle|forces?|loads?|moments?|'
        r'x|y|z|component|tension|drag|pressure|area|coeff(icient)?|factor|height|period|gust|k?n|k?nm)(?![a-z])|°')

    def __init__(self):
        """Initialize loading decoder"""
        self.logger = logging.getLogger(f"{__name__}.{self.__class__.__name__}")
        self._compile_patterns()
    
    def _compile_patterns(self):
        """Compile regex patterns for performance"""
        self.compiled_patterns = {}
        
        for category, conditions in self.FILENAME_PATTERNS.items():
            self.compiled_patterns[category] = {}
            for condition, patterns in conditions.items():
                self.compiled_patterns[category][condition] = [
                    re.compile(pattern, re.IGNORECASE) for pattern in patterns
                ]
        
        self.compiled_direction = re.compile(self.DIRECTION_PATTERN, re.IGNORECASE)
        self.compiled_env_patterns = {}
        for env_type, patterns in self.ENV_PATTERNS.items():
            self.compiled_env_patterns[env_type] = [
                re.compile(pattern, re.IGNORECASE) for pattern in patterns
            ]
    
    def decode_from_filename(self, file_path: Path) -> LoadingConditions:
        """
        Decode loading conditions from filename.
        
        Args:
            file_path: Path to the file
            
        Returns:
            LoadingConditions object with decoded information
        """
        filename = file_path.name.lower()
        directory = file_path.parent.name.lower()
        
        # Initialize conditions
        water_level = WaterLevel.UNKNOWN
        volume_condition = VolumeCondition.UNKNOWN
        side_config = SideConfiguration.UNKNOWN
        loading_phase = LoadingPhase.UNKNOWN
        
        confidence_scores = []
        
        # Decode water level
        for level, patterns in self.compiled_patterns['water_level'].items():
            for pattern in patterns:
                if pattern.search(filename) or pattern.search(directory):
                    water_level = level
                    confidence_scores.append(0.9)
                    break
            if water_level != WaterLevel.UNKNOWN:
                break
        
        # Decode volume condition
        for volume, patterns in self.compiled_patterns['volume'].items():
            for pattern in patterns:
                if pattern.search(filename) or pattern.search(directory):
                    volume_condition = volume
                    confidence_scores.append(0.9)
                    break
            if volume_condition != VolumeCondition.UNKNOWN:
                break
        
        # Decode side configuration
        for side, patterns in self.compiled_patterns['side'].items():
            for pattern in patterns:
                if pattern.search(filename) or pattern.search(directory):
                    side_config = side
                    confidence_scores.append(0.8)
                    break
            if side_config != SideConfiguration.UNKNOWN:
                break
        
        # Decode loading phase
        for phase, patterns in self.compiled_patterns['phase'].items():
            for pattern in patterns:
                if pattern.search(filename) or pattern.search(directory):
                    loading_phase = phase
                    confidence_scores.append(0.7)
                    break
            if loading_phase != LoadingPhase.UNKNOWN:
                break
        
        # Extract environmental conditions
        # Only the file name and its own directory are decoded; higher path
        # components (e.g. a checkout or temporary folder) are not (#4958).
        environmental = self._extract_environmental_conditions(f"{directory}/{filename}")
        if any(getattr(environmental, attr) is not None 
               for attr in ['wave_height', 'wave_period', 'wind_speed', 'current_speed']):
            confidence_scores.append(0.8)
        
        # Calculate overall confidence
        overall_confidence = np.mean(confidence_scores) if confidence_scores else 0.0
        
        # Add heuristic adjustments
        if water_level != WaterLevel.UNKNOWN and volume_condition != VolumeCondition.UNKNOWN:
            overall_confidence += 0.1  # Bonus for multiple conditions found
        
        loading_conditions = LoadingConditions(
            water_level=water_level,
            volume_condition=volume_condition,
            side_config=side_config,
            loading_phase=loading_phase,
            environmental=environmental,
            confidence_score=min(1.0, overall_confidence),
            source="filename"
        )
        
        self.logger.debug(f"Decoded from filename {file_path.name}: "
                         f"{water_level.value}/{volume_condition.value}/{side_config.value} "
                         f"(confidence: {overall_confidence:.2f})")
        
        return loading_conditions
    
    def _extract_environmental_conditions(self, text: str) -> EnvironmentalConditions:
        """Extract environmental conditions from text"""
        env_conditions = EnvironmentalConditions()
        
        try:
            # Extract wave height
            for pattern in self.compiled_env_patterns['wave_height']:
                match = pattern.search(text)
                if match:
                    env_conditions.wave_height = float(match.group(1))
                    break
            
            # Extract wave period
            for pattern in self.compiled_env_patterns['wave_period']:
                match = pattern.search(text)
                if match:
                    env_conditions.wave_period = float(match.group(1))
                    break
            
            # Extract wind speed
            for pattern in self.compiled_env_patterns['wind_speed']:
                match = pattern.search(text)
                if match:
                    env_conditions.wind_speed = float(match.group(1))
                    break
            
            # Extract current speed
            for pattern in self.compiled_env_patterns['current']:
                match = pattern.search(text)
                if match:
                    env_conditions.current_speed = float(match.group(1))
                    break
            
            for match in self.compiled_direction.finditer(text):
                if not (match['dir'] or match['unit']):
                    continue  # a number that is not a heading
                value = float(match['value']) % 360
                name = (match['name'] or '').lower()
                attr = ('wind_direction' if name == 'wind'
                        else 'current_direction' if name.startswith('curr')
                        else 'wave_direction' if name else None)
                if attr is None or getattr(env_conditions, attr) is not None:
                    env_conditions.unassigned_directions.append(value)
                else:
                    setattr(env_conditions, attr, value)
        
        except (ValueError, AttributeError) as e:
            self.logger.debug(f"Error extracting environmental conditions: {e}")
        
        return env_conditions
    
    def decode_from_data(self, df: pd.DataFrame) -> LoadingConditions:
        """
        Decode loading conditions from DataFrame column names and values.
        
        Args:
            df: DataFrame to analyze
            
        Returns:
            LoadingConditions object with decoded information
        """
        # Initialize conditions
        water_level = WaterLevel.UNKNOWN
        volume_condition = VolumeCondition.UNKNOWN
        side_config = SideConfiguration.UNKNOWN
        loading_phase = LoadingPhase.UNKNOWN  # Column data does not state the phase (#4958)
        
        column_text = ' '.join(df.columns).lower()
        confidence_scores = []
        
        # Check column names for loading conditions
        for level, patterns in self.compiled_patterns['water_level'].items():
            for pattern in patterns:
                if pattern.search(column_text):
                    water_level = level
                    confidence_scores.append(0.6)
                    break
            if water_level != WaterLevel.UNKNOWN:
                break
        
        for volume, patterns in self.compiled_patterns['volume'].items():
            for pattern in patterns:
                if pattern.search(column_text):
                    volume_condition = volume
                    confidence_scores.append(0.6)
                    break
            if volume_condition != VolumeCondition.UNKNOWN:
                break
        
        for side, patterns in self.compiled_patterns['side'].items():
            for pattern in patterns:
                if pattern.search(column_text):
                    side_config = side
                    confidence_scores.append(0.5)
                    break
            if side_config != SideConfiguration.UNKNOWN:
                break
        
        # Try to infer from data ranges (heuristic)
        env_conditions = self._infer_environmental_from_data(df)
        if any(getattr(env_conditions, attr) is not None 
               for attr in ['wave_height', 'wave_period', 'wind_speed']):
            confidence_scores.append(0.4)
        
        overall_confidence = np.mean(confidence_scores) if confidence_scores else 0.0
        
        loading_conditions = LoadingConditions(
            water_level=water_level,
            volume_condition=volume_condition,
            side_config=side_config,
            loading_phase=loading_phase,
            environmental=env_conditions,
            confidence_score=overall_confidence,
            source="data"
        )
        
        return loading_conditions
    
    # Exact factors to m/s: 1 kn = 1852 m/h, 1 mph = 0.44704 m/s (NIST
    # SP 811, appendix B.8).  Spellings are matched in lower case.
    _SPEED_FACTORS = {'m/s': 1, 'km/h': 1 / 3.6, 'cm/s': .01, 'ft/s': .3048,
                      'kt': 1852 / 3600, 'kts': 1852 / 3600, 'knot': 1852 / 3600,
                      'knots': 1852 / 3600, 'mph': .44704,
                      'kph': 1 / 3.6, 'kmh': 1 / 3.6, 'kmph': 1 / 3.6}
    _ENV_FACTORS = {
        'wave_height': {'m': 1, 'ft': .3048, 'cm': .01},
        'wave_period': {'s': 1},
        'wind_speed': _SPEED_FACTORS,
        'current_speed': _SPEED_FACTORS,
    }

    def _infer_environmental_from_data(self, df: pd.DataFrame) -> EnvironmentalConditions:
        """Read environmental conditions from columns that name them.

        A value is the mean, converted to m, s or m/s, of the first column
        whose name is a whole-word match and whose mean lies in the plausible
        range below. Columns that state a supported unit come first, then
        those with no unit read (taken as m, s or m/s); a stated unit
        that is not supported is refused. Columns with a direction, force
        or other quantity in the name are not speeds. Cells must be real and
        finite (``digitalmodel.common.validate.finite``); NaN marks a missing
        cell and is dropped.
        """
        env_conditions = EnvironmentalConditions()
        from .component_classifier import extract_unit

        plausible = {'wave_height': (0, 10), 'wave_period': (0, 20),
                     'wind_speed': (0, 50), 'current_speed': (0, 5)}
        for attr, (low, high) in plausible.items():
            factors = self._ENV_FACTORS[attr]
            candidates = []
            for col in df.columns:
                name = str(col).lower()
                if not self.COLUMN_NAMES[attr].search(name):
                    continue
                if attr.endswith('_speed') and self.NOT_A_SPEED.search(name.replace('_', ' ')):
                    continue
                unit = extract_unit(str(col))
                if unit is None:
                    # A unit may sit before a qualifier ("Wind speed km/h
                    # Mean"), so every token after the first is checked.
                    tokens = [t for t in re.split(r'[\s_]+', str(col).strip()) if t][1:]
                    unit = next((t for t in tokens if t.lower() in factors),
                                next((t for t in tokens if '/' in t), None))
                if unit is not None and unit.lower() in factors:
                    unit = unit.lower()
                if unit is not None and unit not in factors:
                    raise ValueError(f"Unsupported {attr} unit {unit}")
                candidates.append((col, unit))
            # A column that states a unit is converted, so it is used before
            # one whose unit is not read (#9060 r4); among those, a named
            # speed is used before a velocity.
            candidates.sort(key=lambda c: (c[1] is None, 'speed' not in str(c[0]).lower()))
            for col, unit in candidates:
                data = df[col].dropna()
                if data.empty:
                    continue
                try:
                    values = [finite(attr, v) * factors.get(unit, 1) for v in data]
                except TypeError as exc:
                    raise ValueError(f"Invalid {attr} measurement") from exc
                if min(values) < low or (attr == 'wave_period' and min(values) == 0):
                    raise ValueError(f"Invalid {attr} measurement")
                mean = float(np.mean(values))
                if mean <= high:
                    setattr(env_conditions, attr, mean)
                    break
        
        return env_conditions
    
    def decode_loading_conditions(self, file_path: Path, 
                                 df: Optional[pd.DataFrame] = None) -> LoadingConditions:
        """
        Decode loading conditions using all available sources.
        
        Args:
            file_path: Path to the file
            df: Optional DataFrame for data-based decoding
            
        Returns:
            LoadingConditions with best available information
        """
        # Start with filename decoding
        filename_conditions = self.decode_from_filename(file_path)
        
        # If DataFrame provided, try data-based decoding
        if df is not None:
            data_conditions = self.decode_from_data(df)
            
            # Combine results, preferring filename over data when available
            combined_conditions = self._combine_conditions(filename_conditions, data_conditions)
        else:
            combined_conditions = filename_conditions
        
        # Add additional metadata
        combined_conditions.additional_info = {
            'file_name': file_path.name,
            'file_size': file_path.stat().st_size if file_path.exists() else 0,
            'analysis_timestamp': file_path.stat().st_mtime if file_path.exists() else None
        }
        
        return combined_conditions
    
    def _combine_conditions(self, filename_cond: LoadingConditions, 
                          data_cond: LoadingConditions) -> LoadingConditions:
        """Combine loading conditions from multiple sources"""
        
        # Use filename conditions as base (usually more reliable)
        combined = LoadingConditions(
            water_level=filename_cond.water_level if filename_cond.water_level != WaterLevel.UNKNOWN 
                       else data_cond.water_level,
            volume_condition=filename_cond.volume_condition if filename_cond.volume_condition != VolumeCondition.UNKNOWN 
                           else data_cond.volume_condition,
            side_config=filename_cond.side_config if filename_cond.side_config != SideConfiguration.UNKNOWN 
                       else data_cond.side_config,
            loading_phase=filename_cond.loading_phase if filename_cond.loading_phase != LoadingPhase.UNKNOWN 
                         else data_cond.loading_phase,
            confidence_score=max(filename_cond.confidence_score, data_cond.confidence_score),
            source="combined"
        )
        
        # Combine environmental conditions
        if filename_cond.environmental and data_cond.environmental:
            # A value of zero in the file name is a value, not a gap (#4958)
            def first(attr):
                value = getattr(filename_cond.environmental, attr)
                return value if value is not None else getattr(data_cond.environmental, attr)

            combined.environmental = EnvironmentalConditions(
                **{attr: first(attr) for attr in (
                    'wave_height', 'wave_period', 'wind_speed', 'current_speed',
                    'wave_direction', 'wind_direction', 'current_direction')},
                unassigned_directions=(
                    filename_cond.environmental.unassigned_directions
                    + data_cond.environmental.unassigned_directions),
            )
        elif filename_cond.environmental:
            combined.environmental = filename_cond.environmental
        elif data_cond.environmental:
            combined.environmental = data_cond.environmental
        
        # Combine additional info
        combined.additional_info = {}
        if filename_cond.additional_info:
            combined.additional_info.update(filename_cond.additional_info)
        if data_cond.additional_info:
            combined.additional_info.update(data_cond.additional_info)
        
        return combined
    
    def validate_conditions(self, conditions: LoadingConditions) -> Dict[str, any]:
        """
        Validate decoded loading conditions for completeness and consistency.
        
        Args:
            conditions: LoadingConditions to validate
            
        Returns:
            Dictionary with validation results
        """
        validation = {
            'is_valid': True,
            'completeness_score': 0.0,
            'issues': [],
            'warnings': []
        }
        
        env = conditions.environmental
        if env:
            for attr, value in vars(env).items():
                if value is None or attr == 'unassigned_directions':
                    continue
                try:
                    number = finite(attr, value)
                    if number < 0 or (attr.endswith('_direction') and number >= 360):
                        raise ValueError
                    if attr == 'wave_period' and number == 0 and env.wave_height:
                        raise ValueError
                except (TypeError, ValueError):
                    validation['issues'].append(f"Invalid {attr}")
                    validation['is_valid'] = False
            if not validation['is_valid']:
                return validation

        # Check completeness
        completeness_factors = []
        
        if conditions.water_level != WaterLevel.UNKNOWN:
            completeness_factors.append(1.0)
        else:
            validation['issues'].append("Water level not identified")
            completeness_factors.append(0.0)
        
        if conditions.volume_condition != VolumeCondition.UNKNOWN:
            completeness_factors.append(1.0)
        else:
            validation['warnings'].append("Volume condition not identified")
            completeness_factors.append(0.0)
        
        if conditions.side_config != SideConfiguration.UNKNOWN:
            completeness_factors.append(1.0)
        else:
            validation['warnings'].append("Side configuration not identified")
            completeness_factors.append(0.0)
        
        # Environmental conditions are optional but add to completeness
        if conditions.environmental:
            env_completeness = sum([
                1 if getattr(conditions.environmental, attr) is not None else 0
                for attr in ['wave_height', 'wave_period', 'wind_speed', 'current_speed']
            ]) / 4.0
            completeness_factors.append(env_completeness)
        
        validation['completeness_score'] = np.mean(completeness_factors)
        
        # Check for inconsistencies
        if conditions.volume_condition == VolumeCondition.BALLAST and conditions.loading_phase == LoadingPhase.TRANSFER:
            validation['issues'].append("Inconsistent: ballast condition with transfer phase")
            validation['is_valid'] = False
        
        # Check environmental consistency
        if conditions.environmental:
            env = conditions.environmental
            if env.wave_height and env.wave_height > 10:
                validation['warnings'].append(f"Very high wave height: {env.wave_height}m")
            
            if env.wind_speed and env.wind_speed > 25:
                validation['warnings'].append(f"Very high wind speed: {env.wind_speed}m/s")
        
        # Overall validity check
        if validation['completeness_score'] < 0.3:
            validation['is_valid'] = False
            validation['issues'].append("Insufficient loading condition information")
        
        return validation
    
    def get_condition_summary(self, conditions: LoadingConditions) -> str:
        """
        Generate human-readable summary of loading conditions.
        
        Args:
            conditions: LoadingConditions to summarize
            
        Returns:
            String summary
        """
        parts = []
        
        if conditions.water_level != WaterLevel.UNKNOWN:
            parts.append(conditions.water_level.value.upper())
        
        if conditions.volume_condition != VolumeCondition.UNKNOWN:
            parts.append(conditions.volume_condition.value)
        
        if conditions.side_config != SideConfiguration.UNKNOWN:
            parts.append(conditions.side_config.value.upper())
        
        if conditions.loading_phase != LoadingPhase.UNKNOWN:
            parts.append(conditions.loading_phase.value)
        
        base_summary = " / ".join(parts) if parts else "Unknown conditions"
        
        # Add environmental info if available
        if conditions.environmental:
            env_parts = []
            env = conditions.environmental
            
            if env.wave_height:
                env_parts.append(f"Hs={env.wave_height}m")
            if env.wave_period:
                env_parts.append(f"Tp={env.wave_period}s")
            if env.wind_speed:
                env_parts.append(f"Wind={env.wind_speed}m/s")
            if env.current_speed:
                env_parts.append(f"Current={env.current_speed}m/s")
            
            if env_parts:
                base_summary += f" ({', '.join(env_parts)})"
        
        return base_summary


# Utility functions
def quick_decode(file_path: Union[str, Path]) -> LoadingConditions:
    """Quick decode with default settings"""
    decoder = LoadingDecoder()
    return decoder.decode_loading_conditions(Path(file_path))


def batch_decode(file_paths: List[Union[str, Path]]) -> List[LoadingConditions]:
    """Decode multiple files in batch"""
    decoder = LoadingDecoder()
    return [decoder.decode_loading_conditions(Path(fp)) for fp in file_paths]


# Import numpy at module level to avoid issues
import numpy as np