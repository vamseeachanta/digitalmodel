"""Schema and provenance validation for curated mooring component CSVs.

Legacy custom directories without a sidecar remain explicitly unverified.
"""
import copy
import hashlib
import json
import math
import re
from collections.abc import Mapping
from datetime import date, datetime, timedelta
from io import BytesIO

import numpy as np
import pandas as pd

TABLE_COLUMNS = {
    'chain': ['diameter', 'grade', 'link_type', 'mbl', 'stiffness',
              'weight_air', 'weight_water', 'bend_radius', 'fatigue_category',
              'certification', 'manufacturer', 'part_number', 'notes'],
    'wire': ['diameter', 'construction', 'grade', 'mbl', 'stiffness',
             'weight_air', 'weight_water'],
    'line': ['diameter', 'material', 'mbl', 'stiffness', 'weight_air', 'weight_water'],
}
IDENTITY_FIELDS = {
    'chain': ['diameter', 'grade', 'link_type'],
    'wire': ['diameter', 'construction', 'grade'],
    'line': ['diameter', 'material'],
}
UNITS = {'diameter': 'mm', 'mbl': 'kN', 'stiffness': 'kN',
         'weight_air': 'kg/m', 'weight_water': 'kg/m', 'bend_radius': 'm'}
SOURCE_FIELDS = ['source_id', 'name', 'url', 'commit', 'file', 'locator',
                 'retrieved_at', 'license', 'terms', 'terms_url', 'sha256']


FORMULA = (
    'd = diameter / mm_per_m [m]; mass = mass_d2 * d**2 [kg/m]; '
    'MBL_N = MBL_d2 * d**2 + MBL_d3 * d**3; '
    'EA_N = EA_d2 * d**2 + EA_MBL * MBL_N; '
    'mbl = MBL_N / n_per_kn [kN]; stiffness = EA_N / n_per_kn [kN]; '
    'weight_water = mass * (1 - water_density / density) for fibre, '
    'or mass - pi/4 * (dvol_dnom * d)**2 * water_density for wire [kg/m]. '
    'Unprovided polynomial coefficients are zero, per loadLineProps.'
)


def properties(diameter, coefficients, source):
    """Evaluate only licensed, non-standard-derived property coefficients."""
    d = diameter / source['mm_per_m']
    mass = coefficients['mass_d2'] * d**2
    mbl = coefficients['MBL_d2'] * d**2 + coefficients.get('MBL_d3', 0) * d**3
    stiffness = (coefficients.get('EA_d2', 0) * d**2
                 + coefficients.get('EA_MBL', 0) * mbl)
    rho = source['water_density']
    if 'density' in coefficients:
        wet = mass * (1 - rho / coefficients['density'])
    else:
        wet = mass - math.pi / 4 * (coefficients['dvol_dnom'] * d)**2 * rho
    return {'diameter': diameter, 'mbl': mbl / source['n_per_kn'],
            'stiffness': stiffness / source['n_per_kn'],
            'weight_air': mass, 'weight_water': wet}


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def row_identity(kind, row):
    return {key: float(row[key]) if key == 'diameter' else row[key]
            for key in IDENTITY_FIELDS[kind]}


def validate_table(kind, table):
    """Reject malformed properties before returning a curated table."""
    filename = f'{kind}_properties.csv'
    expected = set(TABLE_COLUMNS[kind])
    if set(table.columns) != expected:
        raise ValueError(f'{filename}: column schema mismatch; '
                         f'missing {sorted(expected - set(table.columns))}; '
                         f'extra {sorted(set(table.columns) - expected)}')
    for column in table.columns:
        if column in UNITS:
            invalid = (bool, np.bool_, date, timedelta, np.datetime64, np.timedelta64)
            if any(isinstance(value, invalid) for value in table[column]):
                raise ValueError(f'{filename}: column {column} requires numeric values')
            values = pd.to_numeric(table[column], errors='coerce').astype(float)
            bad = ~np.isfinite(values) | (values <= 0)
        else:
            values = table[column].astype('string')
            if column in IDENTITY_FIELDS[kind]:
                values = values.str.strip()
            bad = values.isna()
            if column != 'notes':
                bad |= values.str.strip().eq('')
        if bad.any():
            raise ValueError(f'{filename}: row {bad[bad].index[0]} column '
                             f'{column} requires a finite positive number '
                             'or a nonempty schema string')
        table[column] = values
    if (table['weight_water'] >= table['weight_air']).any():
        raise ValueError(f'{filename}: weight_water must be less than weight_air')
    if table.duplicated(IDENTITY_FIELDS[kind]).any():
        raise ValueError(f'{filename}: duplicate component identity')
    families = IDENTITY_FIELDS[kind][1:]
    for _, rows in table.groupby(families):
        rows = rows.sort_values('diameter')
        for column in ['mbl', 'weight_air']:
            if (rows[column].diff().dropna() <= 0).any():
                raise ValueError(f'{filename}: {column} must increase with '
                                 'diameter within each family')


def _validate_sources(sources, fields=None):
    fields = SOURCE_FIELDS if fields is None else fields
    if not isinstance(sources, dict) or not sources:
        raise ValueError('provenance: missing sources')
    for source in sources.values():
        if any(not isinstance(source.get(key), str) or not source[key].strip()
               for key in fields):
            raise ValueError('provenance: incomplete source or reuse terms')
        if source['terms'].strip().lower() == 'terms not stated':
            raise ValueError('provenance: terms not stated denies reuse')
        if not re.fullmatch(r'[a-f0-9]{40}', source['commit']):
            raise ValueError('provenance: invalid source commit')
        if not re.fullmatch(r'[a-f0-9]{64}', source['sha256']):
            raise ValueError('provenance: invalid source digest')
        date = datetime.fromisoformat(source['retrieved_at'].replace('Z', '+00:00'))
        if date.utcoffset() is None or date.utcoffset().total_seconds() != 0:
            raise ValueError('provenance: retrieval timestamp must use UTC')


def _curated_table(kind, data):
    text = {name: str for name in TABLE_COLUMNS[kind] if name not in UNITS}
    table = pd.read_csv(BytesIO(data), keep_default_na=False, dtype=text)
    validate_table(kind, table)
    return table


def _validate_computed(kind, row, record, source):
    family = row[IDENTITY_FIELDS[kind][1]]
    coefficients = source[kind][family]
    if (record['source'] != 'moorpy' or record['formula'] != FORMULA
            or record['coefficients'] != coefficients
            or record['water_density_kg_m3'] != source['water_density']
            or any(record[key] != source[key] for key in ('mm_per_m', 'n_per_kn'))):
        raise ValueError(f'provenance: {kind} derivation differs from source excerpt')
    expected = properties(row['diameter'], coefficients, source)
    for name, value in expected.items():
        if not math.isclose(row[name], value, rel_tol=1e-12):
            raise ValueError(f'provenance: {kind} computed {name} mismatch')


def validate_provenance(data_dir, tables, provenance):
    """Bind every curated row, its units and local source excerpt to bytes."""
    try:
        if provenance['schema_version'] != 1 or provenance['units'] != UNITS:
            raise ValueError('provenance: unsupported schema or units')
        _validate_sources(provenance['sources'])
        sampling_fields = ['owner_repo'] + [
            key for key in SOURCE_FIELDS if key not in ['source_id', 'name']]
        _validate_sources({'sampling': provenance['diameter_source']}, sampling_fields)
        excerpt = data_dir / 'sources' / 'moorpy_coefficients.json'
        raw = excerpt.read_bytes()
        if hashlib.sha256(raw).hexdigest() != provenance['excerpt_sha256']:
            raise ValueError('provenance: source excerpt digest mismatch')
        source = json.loads(raw)
        if 'moorpy' in provenance['sources'] and (
                provenance['sources']['moorpy'] != source['source']
                or provenance['diameter_source'] != source['diameter_source']):
            raise ValueError('provenance: source differs from retained excerpt')
        for kind, table in tables.items():
            entry = provenance['tables'][kind]
            if entry['row_count'] != len(table):
                raise ValueError(f'provenance: {kind} manifest row count mismatch')
            data = (data_dir / f'{kind}_properties.csv').read_bytes()
            if entry['sha256'] != hashlib.sha256(data).hexdigest():
                raise ValueError(f'provenance: {kind} CSV digest mismatch')
            if not table.equals(_curated_table(kind, data)):
                raise ValueError(f'provenance: {kind} table differs from verified CSV')
            records = provenance['rows'][kind]
            if len(records) != len(table):
                raise ValueError(f'provenance: {kind} row coverage mismatch')
            for record, (_, row) in zip(records, table.iterrows()):
                if record['identity'] != row_identity(kind, row):
                    raise ValueError(f'provenance: {kind} identity mismatch')
                if record['source'] not in provenance['sources']:
                    raise ValueError('provenance: unknown row source')
                if record['kind'] not in ['computed', 'catalogue', 'reference-model']:
                    raise ValueError('provenance: invalid row kind')
                if record['kind'] == 'computed':
                    _validate_computed(kind, row, record, source)
    except (KeyError, TypeError, AttributeError, OSError) as exc:
        raise ValueError(f'provenance: incomplete sidecar: {exc}') from exc


def load_tables(data_dir):
    """Load historical CSVs or a fail-closed curated library with a sidecar."""
    sidecar = data_dir / 'provenance.json'
    provenance = None
    if sidecar.exists():
        try:
            provenance = json.loads(sidecar.read_text(encoding='utf-8'))
        except json.JSONDecodeError as exc:
            raise ValueError(f'provenance: malformed JSON: {exc.msg}') from exc
        if not isinstance(provenance, dict):
            raise ValueError('provenance: expected a JSON object')
    elif sidecar.is_symlink():
        raise ValueError(f'provenance: dangling symlink at {sidecar}')
    tables = {}
    for kind in TABLE_COLUMNS:
        path = data_dir / f'{kind}_properties.csv'
        if path.exists():
            table = (pd.read_csv(path) if provenance is None
                     else _curated_table(kind, path.read_bytes()))
        elif provenance is not None:
            raise ValueError(f'provenance: required {path.name} is missing')
        else:
            table = pd.DataFrame()
        tables[kind] = table
    if provenance is not None:
        validate_provenance(data_dir, tables, provenance)
    return tables, provenance


def find_provenance(provenance, kind, diameter, specification):
    if provenance is None:
        raise ValueError('No provenance sidecar; this library is unverified')
    if (not isinstance(specification, Mapping)
            or not specification.keys() <= set(IDENTITY_FIELDS.get(kind, ()))):
        raise ValueError('Invalid provenance specification')
    matches = [record for record in provenance['rows'].get(kind, [])
               if record['identity']['diameter'] == diameter
               and all(record['identity'][key] == value
                       for key, value in specification.items())]
    if len(matches) != 1:
        raise ValueError('Provenance not found or ambiguous for specification')
    result = copy.deepcopy(matches[0])
    result['source'] = copy.deepcopy(provenance['sources'][result['source']])
    result['diameter_source'] = copy.deepcopy(provenance.get('diameter_source'))
    return result
