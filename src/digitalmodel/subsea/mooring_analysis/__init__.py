#!/usr/bin/env python3
"""
ABOUTME: Mooring Analysis Module - Design and analyze mooring systems including
CALM/SALM buoys, spread mooring, catenary analysis, and safety factor verification.

MooringDesigner uses ABS scalar factors from the Guide for Position Mooring
Systems, April 2022, Section 3/7.7, Table 3 (#4278 item 15). The separate
screening module evaluates selected API RP 2SK (2005) and DNV-OS-E301
(July 2021) criteria with caller-supplied design loads.
"""

__version__ = '1.0.0'

# Data models
from .models import (
    # Enumerations
    MooringType,
    LineType,
    ConditionType,

    # Core data structures
    MooringLineProperties,
    AnchorProperties,
    MooringLine,
    EnvironmentalConditions,
    VesselParticulars,
    MooringSystem,

    # Results
    CatenaryResult,
    StiffnessResult,
    EnvironmentalLoads,
    DesignLoadCase,
    MooringDesignResult,

    # Material library
    CHAIN_R3_84MM,
    CHAIN_R3_102MM,
    CHAIN_R4_84MM,
    WIRE_76MM,
    POLYESTER_140MM,
    POLYESTER_180MM,
    MOORING_MATERIALS,
    get_material,
)

# Analysis classes
from .catenary import CatenaryAnalyzer
from .designer import MooringDesigner
from .orcaflex_generator import OrcaFlexModelGenerator

__all__ = [
    # Version
    '__version__',

    # Enumerations
    'MooringType',
    'LineType',
    'ConditionType',

    # Models
    'MooringLineProperties',
    'AnchorProperties',
    'MooringLine',
    'EnvironmentalConditions',
    'VesselParticulars',
    'MooringSystem',

    # Results
    'CatenaryResult',
    'StiffnessResult',
    'EnvironmentalLoads',
    'DesignLoadCase',
    'MooringDesignResult',

    # Analyzers
    'CatenaryAnalyzer',
    'MooringDesigner',
    'OrcaFlexModelGenerator',

    # Material library
    'CHAIN_R3_84MM',
    'CHAIN_R3_102MM',
    'CHAIN_R4_84MM',
    'WIRE_76MM',
    'POLYESTER_140MM',
    'POLYESTER_180MM',
    'MOORING_MATERIALS',
    'get_material',
]
