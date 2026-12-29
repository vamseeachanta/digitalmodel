"""Context extraction module using pattern matching."""

from pathlib import Path
from typing import Dict, Optional
import re
import logging

from digitalmodel.common.validate import positive

from .models import ContextInfo

logger = logging.getLogger(__name__)


class ContextExtractor:
    """Extracts context from filenames and content."""
    
    def __init__(self, use_llm: bool = False):
        """Initialize context extractor.
        
        Args:
            use_llm: Must be False. LLM extraction is not implemented; it
                returned the pattern result with a raised confidence (#1630).
        """
        if use_llm:
            raise NotImplementedError(
                "ContextExtractor LLM extraction is not implemented; use "
                "use_llm=False. See issue #1630."
            )
        self.use_llm = use_llm
        self.patterns = {
            'vessel': r'(?P<vessel>lngc|fsru|fpso|fso)',
            # A number token starts after neither a digit nor a point, so
            # the fraction of 100.5yr is never read as a separate 5yr.
            'depth': r'(?<![\d.])(?P<depth>\d+(?:\.\d+)?)km(?![a-z0-9])',
            'condition': r'(?P<condition>ballast|loaded|pb|sb)',
            'environment': r'(?P<env>(?<![\d.])\d+(?:\.\d+)?yr|survival|operational)',
            'analysis': r'(?P<analysis>static|dynamic|statics|dynamics)',
            'return_period': r'(?<![\d.])(?P<return>\d+(?:\.\d+)?)yr(?![a-z0-9])',
        }
    
    def extract_from_filename(self, filename: str) -> ContextInfo:
        """Extract context from filename.
        
        Args:
            filename: Filename to analyze
            
        Returns:
            Extracted context information
        """
        context_dict = {}
        confidence = 0.0
        
        # Try pattern matching first
        for key, pattern in self.patterns.items():
            match = re.search(pattern, filename.lower())
            if match:
                groups = match.groupdict()
                for group_key, value in groups.items():
                    if value:
                        context_dict[group_key] = value
                        confidence += 0.15
        
        # Parse specific values
        context = ContextInfo(
            vessel_type=context_dict.get('vessel'),
            water_depth=self._parse_depth(context_dict.get('depth')),
            environment=context_dict.get('env'),
            loading_condition=context_dict.get('condition'),
            return_period=self._parse_return_period(context_dict.get('return')),
            analysis_type=context_dict.get('analysis'),
            confidence_score=min(confidence, 1.0)
        )
        
        return context
    
    def _parse_depth(self, depth_str: Optional[str]) -> Optional[float]:
        """Parse water depth from string."""
        if not depth_str:
            return None
        try:
            return float(depth_str) * 1000.0  # km to m
        except ValueError:
            return None
    
    def _parse_return_period(self, period_str: Optional[str]) -> Optional[int]:
        """Whole positive years from a decimal token such as ``100`` or ``100.0``.

        A fractional (``100.5``), zero or malformed period gives None.
        """
        if not period_str:
            return None
        try:
            years = positive("return period", float(period_str))
        except ValueError:
            return None
        return int(years) if years.is_integer() else None
    
    def apply_standards(self, context: ContextInfo) -> Dict:
        """Name the standards usually consulted for the context.

        No numeric criterion is returned. The safety factors and tension limits
        given here before had no edition, clause or source (#1630); take them
        from the governing standard.

        Args:
            context: Context information

        Returns:
            ``primary`` and ``secondary`` standard names
        """
        secondary = {
            'lngc': ['SIGTTO Guidelines'],
            'fsru': ['API RP 2SK'],
        }.get(context.vessel_type, [])
        return {'primary': 'DNV-OS-E301', 'secondary': secondary}
