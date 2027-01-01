#!/usr/bin/env python3
"""
OrcaFlex Data Server - Backend for reading actual CSV files
Enhanced with Excel collation file support for dynamic UI configuration
"""

import os
import json
import glob
import numpy as np
import pandas as pd
from flask import Flask, jsonify, request, send_from_directory
from flask_cors import CORS
from pathlib import Path
import re
from excel_reader import ExcelCollationReader, get_excel_config, DEFAULT_CONFIG
from concurrent.futures import ProcessPoolExecutor, as_completed
import multiprocessing
import time

from digitalmodel.common import validate
from digitalmodel.solvers.orcaflex.results_analysis.component_classifier import UNIT_TABLE, extract_unit

app = Flask(__name__)

# Cross-origin requests are accepted only from pages served by this machine
# (#4957: CORS used to be open to every origin).
LOCAL_ORIGINS = [r"^https?://(localhost|127\.0\.0\.1|\[::1\])(:\d+)?$"]
CORS(app, origins=LOCAL_ORIGINS)

# Base directories for OrcaFlex data
PARENT_DIR = r"<project-root>"  # Parent directory with .dat files
BASE_DIR = r"<project-root>"  # CSV output directory



def _resolve_subfolder(subfolder):
    """Absolute path of ``subfolder`` if it lies inside BASE_DIR, else None.

    #4957: the requested folder used to be joined to BASE_DIR unchecked, so
    '../other' or an absolute path served CSV files from anywhere.
    """
    if not subfolder:
        return None
    base = os.path.realpath(BASE_DIR)
    candidate = os.path.realpath(os.path.join(base, subfolder))
    if candidate != base and not candidate.startswith(base + os.sep):
        return None
    return candidate


def _files_for_request(files, args):
    """Files whose names agree with every request argument, and the arguments
    that the file names do not state.

    #4957: the best partial match used to be returned, so a file for another
    tide or heading could be shown as the requested case.
    """
    def token(text, name):
        return re.search(r'(?<![A-Z0-9])' + text + r'(?![A-Z0-9])', name) is not None

    names = {f: os.path.basename(f).upper().rsplit('.', 1)[0] for f in files}
    checks = []
    not_checked = [key for key in ('mooring', 'capacity', 'loading', 'berthing') if args.get(key)]
    for key in ('fst1', 'fst2'):
        if args.get(key) and args.get('vesselType', 'FST') == 'FST':
            # 15 % and 95 % fill are written E and F; other fills have no code
            code = {'15': 'E', '95': 'F'}.get(args[key])
            checks.append(lambda n, k=key.upper(), c=code: c is not None and token(f'{k}_{c}', n))
    if args.get('vesselType') == 'LNGC':
        checks.append(lambda n: 'LNGC' in n)
    if args.get('tide'):
        checks.append(lambda n: token(re.escape(args['tide'].upper()), n))
    if args.get('heading'):
        heading = re.escape(args['heading'].zfill(3))
        checks.append(lambda n: token(f'(?:HDG|H){heading}|{heading}DEG', n))
    matched = sorted(f for f, n in names.items() if all(check(n) for check in checks))
    env_type = args.get('envType')
    if env_type:
        def kind(name):
            if token('(?:NON|NCL)', name) or 'NON-COLINEAR' in name or 'NONCOLINEAR' in name:
                return 'non-colinear'
            return 'colinear' if 'COLINEAR' in name or token('COL', name) else None

        matched = [f for f in matched if kind(names[f]) in (
            (env_type,) if env_type == 'non-colinear' else (env_type, None))]
        if matched and kind(names[matched[0]]) is None:
            not_checked.append('envType')
    return matched, not_checked


def _outside_data_dir(subfolder):
    return jsonify({'error': f'Folder is outside the data directory: {subfolder}'}), 403


# Initialize Excel reader
excel_reader = ExcelCollationReader(PARENT_DIR)

@app.route('/')
def index():
    """Serve the HTML dashboard"""
    return send_from_directory('.', 'orcaflex-data-browser-v6-clean.html')

@app.route('/v5')
def index_v5():
    """Serve the previous version of the dashboard"""
    return send_from_directory('.', 'orcaflex-data-browser-v5-enhanced.html')

@app.route('/debug')
def debug():
    """Serve the debug dashboard"""
    return send_from_directory('.', 'debug-dashboard.html')

@app.route('/debug-enhanced')
def debug_enhanced():
    """Serve the enhanced debug dashboard"""
    return send_from_directory('.', 'debug-dashboard-enhanced.html')

@app.route('/api/subfolders')
def get_subfolders():
    """Get list of actual subfolders in the base directory"""
    try:
        if not os.path.exists(BASE_DIR):
            return jsonify({'error': f'Base directory not found: {BASE_DIR}'}), 404
        
        # Get all subdirectories
        subfolders = []
        for item in os.listdir(BASE_DIR):
            item_path = os.path.join(BASE_DIR, item)
            if os.path.isdir(item_path):
                subfolders.append(item)
        
        subfolders.sort()
        
        # Get base names from parent directory (looking for .dat or .yml files)
        base_names = set()
        if os.path.exists(PARENT_DIR):
            for file in os.listdir(PARENT_DIR):
                if file.endswith(('.dat', '.yml', '.yaml')):
                    # Remove extension and add to base names
                    base_name = os.path.splitext(file)[0]
                    base_names.add(base_name)
        
        return jsonify({
            'base_dir': BASE_DIR,
            'parent_dir': PARENT_DIR,
            'subfolders': subfolders,
            'base_names': sorted(list(base_names))
        })
    except Exception as e:
        return jsonify({'error': str(e)}), 500

@app.route('/api/files/<subfolder>')
def get_files(subfolder):
    """Get list of CSV files in a subfolder and extract available parameters"""
    try:
        folder_path = _resolve_subfolder(subfolder)
        if folder_path is None:
            return _outside_data_dir(subfolder)
        if not os.path.exists(folder_path):
            return jsonify({'error': f'Subfolder not found: {subfolder}'}), 404
        
        # Get all CSV files
        csv_files = glob.glob(os.path.join(folder_path, "*.csv"))
        
        # Extract unique parameters from filenames
        fst_configs = set()
        tide_levels = set()
        env_types = set()
        headings = set()
        base_names = set()
        
        file_info = []
        for csv_file in csv_files:
            filename = os.path.basename(csv_file)
            
            # Try to parse filename patterns
            # Example: FST1_E_FST2_E_HWL_colinear_000deg.csv
            parts = filename.replace('.csv', '').split('_')
            
            file_data = {
                'filename': filename,
                'path': csv_file,
                'size': os.path.getsize(csv_file)
            }
            
            # Extract FST configuration (FST1_E_FST2_E pattern)
            if 'FST1' in filename and 'FST2' in filename:
                fst_match = re.search(r'(FST1_[EF])_(FST2_[EF])', filename)
                if fst_match:
                    fst_config = fst_match.group(0)
                    fst_configs.add(fst_config)
                    file_data['fst_config'] = fst_config
            
            # Extract tide level (HWL, MWL, LWL)
            for tide in ['HWL', 'MWL', 'LWL']:
                if tide in filename:
                    tide_levels.add(tide)
                    file_data['tide_level'] = tide
                    break
            
            # Extract environment type (colinear, non-colinear)
            if 'colinear' in filename.lower():
                if 'non' in filename.lower():
                    env_types.add('non-colinear')
                    file_data['env_type'] = 'non-colinear'
                else:
                    env_types.add('colinear')
                    file_data['env_type'] = 'colinear'
            
            # Extract heading (000deg, 045deg, etc.)
            heading_match = re.search(r'(\d{3})deg', filename)
            if heading_match:
                heading = heading_match.group(0)
                headings.add(heading)
                file_data['heading'] = heading
            
            # Extract base name - match with parent directory .dat files
            # Try to match with known base names from parent dir
            possible_base = filename.split('_')[0] if '_' in filename else filename.replace('.csv', '')
            
            # Check if this matches any .dat file in parent directory
            parent_files = []
            if os.path.exists(PARENT_DIR):
                parent_files = [os.path.splitext(f)[0] for f in os.listdir(PARENT_DIR) 
                               if f.endswith(('.dat', '.yml', '.yaml'))]
            
            # Find best matching base name
            base_name = possible_base
            for parent_base in parent_files:
                if filename.startswith(parent_base):
                    base_name = parent_base
                    break
            
            base_names.add(base_name)
            file_data['base_name'] = base_name
            
            file_info.append(file_data)
        
        return jsonify({
            'folder': folder_path,
            'files': file_info,
            'parameters': {
                'fst_configs': sorted(list(fst_configs)),
                'tide_levels': sorted(list(tide_levels)),
                'env_types': sorted(list(env_types)),
                'headings': sorted(list(headings)),
                'base_names': sorted(list(base_names))
            }
        })
    except Exception as e:
        return jsonify({'error': str(e)}), 500

@app.route('/api/load_csv')
def load_csv():
    """Load actual CSV data from a file"""
    try:
        subfolder = request.args.get('subfolder')
        fst_config = request.args.get('fst_config')
        tide_level = request.args.get('tide_level')
        env_type = request.args.get('env_type')
        heading = request.args.get('heading')
        base_name = request.args.get('base_name', '')
        
        if not all([subfolder]):
            return jsonify({'error': 'Missing required parameters'}), 400
        
        folder_path = _resolve_subfolder(subfolder)
        if folder_path is None:
            return _outside_data_dir(subfolder)
        
        # Find matching CSV file
        csv_files = glob.glob(os.path.join(folder_path, "*.csv"))
        
        matching_file = None
        for csv_file in csv_files:
            filename = os.path.basename(csv_file)
            
            # Check if file matches all criteria
            matches = True
            if base_name and not filename.startswith(base_name):
                matches = False
            if fst_config and fst_config not in filename:
                matches = False
            if tide_level and tide_level not in filename:
                matches = False
            if env_type:
                if env_type == 'non-colinear' and 'non' not in filename.lower():
                    matches = False
                elif env_type == 'colinear' and ('non' in filename.lower() or 'colinear' not in filename.lower()):
                    matches = False
            if heading and heading not in filename:
                matches = False
            
            if matches:
                matching_file = csv_file
                break
        
        if not matching_file:
            # #4957: no fallback to the first CSV in the folder; showing a
            # file that does not match the request presents the wrong case.
            return jsonify({'error': 'No matching CSV file found for the requested case'}), 404
        
        # Read CSV file
        df = pd.read_csv(matching_file)
        
        # Prepare data for frontend
        data = {
            'filename': os.path.basename(matching_file),
            'columns': df.columns.tolist(),
            'time': None,
            'lines': {},
            'struts': {},
            'jacket': {},
            'raw_data': {}
        }
        
        # Identify time column
        time_cols = [col for col in df.columns if 'time' in col.lower()]
        if time_cols:
            data['time'] = df[time_cols[0]].tolist()
        elif df.columns[0].lower() in ['t', 'time', 'seconds']:
            data['time'] = df.iloc[:, 0].tolist()
        else:
            # Assume first column is time
            data['time'] = df.iloc[:, 0].tolist()
        
        # Extract mooring line data
        line_cols = [col for col in df.columns if 'line' in col.lower() or 'mooring' in col.lower()]
        for col in line_cols:
            data['lines'][col] = df[col].tolist()
        
        # Extract strut data
        strut_cols = [col for col in df.columns if 'strut' in col.lower()]
        for col in strut_cols:
            data['struts'][col] = df[col].tolist()
        
        # Extract jacket data
        jacket_cols = [col for col in df.columns if 'jacket' in col.lower()]
        for col in jacket_cols:
            data['jacket'][col] = df[col].tolist()
        
        # If no specific categorization found, include all numeric columns as raw data
        if not (line_cols or strut_cols or jacket_cols):
            for col in df.columns:
                if df[col].dtype in ['float64', 'int64']:
                    data['raw_data'][col] = df[col].tolist()
        
        # Add metadata
        data['metadata'] = {
            'rows': len(df),
            'duration': data['time'][-1] - data['time'][0] if data['time'] else 0,
            'dt': data['time'][1] - data['time'][0] if len(data['time']) > 1 else None
        }
        
        return jsonify(data)
    except Exception as e:
        return jsonify({'error': str(e)}), 500

@app.route('/api/data')
def get_data():
    """Load data based on vessel type and configuration"""
    try:
        subfolder = request.args.get('subfolder')
        vessel_type = request.args.get('vesselType', 'FST')
        
        if not subfolder:
            return jsonify({'error': 'Missing subfolder parameter'}), 400
        
        folder_path = _resolve_subfolder(subfolder)
        if folder_path is None:
            return _outside_data_dir(subfolder)
        if not os.path.exists(folder_path):
            return jsonify({'error': f'Folder not found: {subfolder}'}), 404
        
        # Find matching CSV file - prioritize time series over summary files
        csv_files = glob.glob(os.path.join(folder_path, "*.csv"))
        
        # Separate time series from summary files
        time_series_files = [f for f in csv_files if not os.path.basename(f).startswith('dm_')]
        summary_files = [f for f in csv_files if os.path.basename(f).startswith('dm_')]
        
        # Prefer time series files
        search_files = time_series_files if time_series_files else summary_files
        
        # A file must hold every requested value that file names can state
        matches, not_checked = _files_for_request(search_files, request.args)
        matching_file = matches[0] if matches else None
        
        # #4957: no fallback to the first CSV in the folder.
        if not matching_file:
            return jsonify({'error': 'No matching CSV file found for the requested case'}), 404
        
        # Read CSV file
        df = pd.read_csv(matching_file)
        filename = os.path.basename(matching_file)
        
        # Determine if this is a summary file or time series
        is_summary = filename.startswith('dm_')
        
        # Determine data category from filename
        filename_lower = filename.lower()
        file_category = None
        if 'jacket' in filename_lower:
            file_category = 'jacket'
        elif 'strut' in filename_lower:
            file_category = 'strut'
        elif 'mooring' in filename_lower or 'line' in filename_lower:
            file_category = 'mooring'
        elif 'fst1' in filename_lower:
            file_category = 'fst1'
        elif 'fst2' in filename_lower:
            file_category = 'fst2'
        
        # Prepare response data
        data = {
            'filename': filename,
            'columns': df.columns.tolist(),
            'data_type': 'summary' if is_summary else 'time_series',
            'time': None,
            'lines': {},
            'struts': {},
            'jacket': {},
            'summary_data': {},
            'metadata': {
                'rows': len(df),
                'vessel_type': vessel_type,
                'parameters': request.args.to_dict(),
                'is_summary': is_summary,
                'requested_but_not_in_file_name': not_checked,
                'other_matching_files': [os.path.basename(f) for f in matches[1:]]
            }
        }
        
        if is_summary:
            # Handle summary data - extract all numeric columns
            # For summary files, we'll send all the data organized by category
            data['summary_data'] = {}
            
            # Convert DataFrame to dictionary for easier access in frontend
            for col in df.columns:
                col_lower = col.lower()
                
                # Skip non-numeric columns
                if df[col].dtype in ['object', 'string']:
                    continue
                    
                # Categorize columns
                if 'fst1' in col_lower:
                    if 'fst1' not in data['summary_data']:
                        data['summary_data']['fst1'] = {}
                    data['summary_data']['fst1'][col] = df[col].tolist()
                elif 'fst2' in col_lower:
                    if 'fst2' not in data['summary_data']:
                        data['summary_data']['fst2'] = {}
                    data['summary_data']['fst2'][col] = df[col].tolist()
                elif 'mooring' in col_lower or 'line' in col_lower:
                    if 'mooring' not in data['summary_data']:
                        data['summary_data']['mooring'] = {}
                    data['summary_data']['mooring'][col] = df[col].tolist()
                elif 'strut' in col_lower:
                    if 'struts' not in data['summary_data']:
                        data['summary_data']['struts'] = {}
                    data['summary_data']['struts'][col] = df[col].tolist()
                elif 'jacket' in col_lower or 'jkt' in col_lower:
                    if 'jacket' not in data['summary_data']:
                        data['summary_data']['jacket'] = {}
                    data['summary_data']['jacket'][col] = df[col].tolist()
                elif 'lngc' in col_lower:
                    if 'lngc' not in data['summary_data']:
                        data['summary_data']['lngc'] = {}
                    data['summary_data']['lngc'][col] = df[col].tolist()
                else:
                    if 'other' not in data['summary_data']:
                        data['summary_data']['other'] = {}
                    data['summary_data']['other'][col] = df[col].tolist()
            
            # For summary data, create synthetic time axis if needed
            data['time'] = list(range(len(df)))
            data['metadata']['duration'] = len(df)
            data['metadata']['summary_categories'] = list(data['summary_data'].keys())
            
        else:
            # Handle time series data
            # Find time column
            time_cols = [col for col in df.columns if 'time' in col.lower()]
            if time_cols:
                data['time'] = df[time_cols[0]].tolist()
            elif df.columns[0].lower() in ['t', 'time', 'seconds']:
                data['time'] = df.iloc[:, 0].tolist()
            else:
                data['time'] = df.iloc[:, 0].tolist()
            
            # If we know the file category from the filename, put all data in that category
            if file_category:
                # Skip time column and put all other columns in the appropriate category
                data_cols = [col for col in df.columns if col.lower() not in ['time', 't', 'seconds']]
                
                if file_category == 'jacket':
                    for col in data_cols:
                        data['jacket'][col] = df[col].tolist()
                elif file_category == 'strut':
                    for col in data_cols:
                        data['struts'][col] = df[col].tolist()
                elif file_category == 'mooring':
                    for col in data_cols:
                        data['lines'][col] = df[col].tolist()
                elif file_category in ['fst1', 'fst2']:
                    # For FST files, categorize by data type
                    for col in data_cols:
                        col_lower = col.lower()
                        if 'force' in col_lower or 'fx' in col_lower or 'fy' in col_lower or 'fz' in col_lower:
                            if 'forces' not in data:
                                data['forces'] = {}
                            data['forces'][col] = df[col].tolist()
                        elif 'displace' in col_lower or 'velocity' in col_lower or 'position' in col_lower:
                            if 'motion' not in data:
                                data['motion'] = {}
                            data['motion'][col] = df[col].tolist()
                        else:
                            if 'other' not in data:
                                data['other'] = {}
                            data['other'][col] = df[col].tolist()
            else:
                # Original logic for files without clear category in filename
                # Extract mooring line data
                line_cols = [col for col in df.columns if 'line' in col.lower() or 'mooring' in col.lower()]
                for col in line_cols:
                    data['lines'][col] = df[col].tolist()
                
                # Extract strut data  
                strut_cols = [col for col in df.columns if 'strut' in col.lower()]
                for col in strut_cols:
                    data['struts'][col] = df[col].tolist()
                
                # Extract jacket data
                jacket_cols = [col for col in df.columns if 'jacket' in col.lower()]
                for col in jacket_cols:
                    data['jacket'][col] = df[col].tolist()
                
                # Extract force data
                force_cols = [col for col in df.columns if 'force' in col.lower() or 'fx' in col.lower() or 'fy' in col.lower() or 'fz' in col.lower()]
                if force_cols:
                    data['forces'] = {}
                    for col in force_cols:
                        data['forces'][col] = df[col].tolist()
                
                # Extract displacement/motion data
                motion_cols = [col for col in df.columns if 'displace' in col.lower() or 'velocity' in col.lower() or 'position' in col.lower()]
                if motion_cols:
                    data['motion'] = {}
                    for col in motion_cols:
                        data['motion'][col] = df[col].tolist()
                
                # If we still don't have categorized data, put all numeric columns in 'other'
                if not any([data['lines'], data['struts'], data['jacket'], data.get('forces'), data.get('motion')]):
                    data['other'] = {}
                    for col in df.columns:
                        if col not in ['time', time_cols[0] if time_cols else ''] and df[col].dtype in ['float64', 'int64']:
                            data['other'][col] = df[col].tolist()
            
            # Add metadata about data duration
            if data['time']:
                data['metadata']['duration'] = data['time'][-1] - data['time'][0] if data['time'] else 0
                data['metadata']['dt'] = data['time'][1] - data['time'][0] if len(data['time']) > 1 else None
        
        return jsonify(data)
        
    except Exception as e:
        print(f"Error in /api/data: {e}")
        import traceback
        traceback.print_exc()
        return jsonify({'error': str(e)}), 500

@app.route('/api/test')
def test():
    """Test endpoint to verify server is running"""
    return jsonify({'status': 'Server is running', 'base_dir': BASE_DIR})

@app.route('/api/excel_config')
def get_excel_configuration():
    """Get complete Excel-based configuration for UI"""
    try:
        config = excel_reader.get_all_configurations()
        return jsonify(config)
    except Exception as e:
        print(f"Error reading Excel config: {e}")
        return jsonify(DEFAULT_CONFIG)

@app.route('/api/vessel_types')
def get_vessel_types():
    """Get available vessel types from Excel files"""
    try:
        vessel_types = excel_reader.get_vessel_types()
        if not vessel_types:
            # Fallback to default vessel types
            vessel_types = DEFAULT_CONFIG['vessel_types']
        return jsonify(vessel_types)
    except Exception as e:
        print(f"Error getting vessel types: {e}")
        return jsonify(DEFAULT_CONFIG['vessel_types'])

@app.route('/api/vessel_config/<vessel_type>')
def get_vessel_configuration(vessel_type):
    """Get configuration for specific vessel type"""
    try:
        config = excel_reader.get_configuration_for_vessel(vessel_type.upper())
        if not config:
            # Return appropriate default based on vessel type
            if vessel_type.upper() == 'FST':
                config = DEFAULT_CONFIG.get('fst', {})
            elif vessel_type.upper() == 'LNGC':
                config = DEFAULT_CONFIG.get('lngc', {})
            else:
                config = {}
        return jsonify(config)
    except Exception as e:
        print(f"Error getting vessel config: {e}")
        return jsonify({})

@app.route('/api/refresh_config', methods=['POST'])
def refresh_configuration():
    """Refresh Excel configuration cache"""
    try:
        excel_reader.refresh_cache()
        return jsonify({'status': 'success', 'message': 'Configuration refreshed'})
    except Exception as e:
        print(f"Error refreshing config: {e}")
        return jsonify({'status': 'error', 'message': str(e)}), 500

@app.route('/api/file_patterns/<vessel_type>')
def get_file_patterns(vessel_type):
    """Get file patterns for specific vessel type"""
    try:
        config = excel_reader.get_configuration_for_vessel(vessel_type.upper())
        patterns = config.get('file_patterns', [])
        return jsonify({'vessel_type': vessel_type, 'patterns': patterns})
    except Exception as e:
        print(f"Error getting file patterns: {e}")
        return jsonify({'vessel_type': vessel_type, 'patterns': []})

def process_single_strut_file(file_path):
    """Read a strut CSV path and return the largest force magnitude in N.

    Each force channel needs finite real observations in N, kN (also KN)
    or MN. Bare component and statistic labels default to N, as does a
    separate N token followed only by statistic tokens. Unknown unit
    suffixes and missing observations invalidate the entire scan.
    """
    try:
        df = pd.read_csv(file_path)
        filename = os.path.basename(file_path)

        # Check if this is a summary file (dm* prefix) - particularly *strut_dyn.csv files
        is_summary = filename.lower().startswith('dm')
        is_strut_dyn = 'strut_dyn' in filename.lower()

        # The dashboard reports N. Legacy unlabelled channels use N.
        max_force = -1
        max_col = None
        fe_filename = None
        named = r"force|tension|f[xyz]" + (r"|strut" if is_summary else "")
        # A separate upper-case N token may sit among the statistic tokens
        # (strut_force_N_max); extract_unit reads N only as the last token.
        bare_label = (rf"(?i:{named})[a-zA-Z0-9]*"
                      r"(?:[\s_]+(?:(?i:min|max|global|local|[xyz])|\d+|N))*$")
        for col in df:
            label = col.lower()
            # Component names can carry descriptors on either side (GlobalFx, FxLocal).
            if not re.search(named, label):
                continue
            if re.search(r"time|stress|moment", label):
                continue
            if is_summary and not re.search(r"min|max", label):
                continue
            symbol = extract_unit(col)
            if symbol is None and re.search(bare_label, col.strip()):
                symbol = "N"
            # Preserve the distinction between MN and mN before looking up the factor.
            if symbol not in {"N", "kN", "KN", "MN"}:
                raise ValueError(f"Unknown force unit in {col}")
            scale = UNIT_TABLE[symbol.lower()][1]
            values = validate.finite_values(col, df[col])
            if not values.size:
                raise ValueError(f"Incomplete force data in {col}")
            index = np.abs(values).argmax()
            peak = validate.finite(col, abs(float(values[index])) * scale)
            if peak > max_force:
                max_force = peak
                max_col = col
                if is_strut_dyn and 'fe_filename' in df:
                    fe_filename = df['fe_filename'].iloc[index]

        if max_col is not None:
            # Extract configuration from filename
            parts = filename.upper().replace('.CSV', '').split('_')
            config = {
                'filename': filename,
                'basename': filename.split('_')[0] if '_' in filename else filename.replace('.csv', ''),
                'max_force': float(max_force),
                'force_column': max_col,
                'file_path': file_path
            }
            
            # Add fe_filename if available (from strut_dyn files)
            if pd.notna(fe_filename) and fe_filename:
                config['fe_filename'] = fe_filename
                config['sim_basename'] = os.path.splitext(fe_filename)[0] if fe_filename else None
                print(f"Configuration includes sim basename: {config['sim_basename']}")
            
            # Special handling for dm* summary files
            # Example: dm_fsts_03c_0100yr_l015_hwl_strut_dyn.csv
            if is_summary and filename.lower().startswith('dm'):
                # Parse dm* filename pattern
                # Pattern: dm_fsts_XXc_YYYYyr_lZZZ_TTT_...
                
                # Extract loading configuration (l015 = 15% LNG, l095 = 95% LNG)
                loading_match = re.search(r'_l(\d{3})_', filename.lower())
                if loading_match:
                    loading = loading_match.group(1)
                    if loading == '015':
                        config['fst1'] = '15'
                        config['fst2'] = '15'
                    elif loading == '095':
                        config['fst1'] = '95'
                        config['fst2'] = '95'
                    
                    # Build the base configuration identifier
                    # This will be used to find matching time series files
                    config['base_config'] = f"l{loading}"
                
                # For dm files, extract configuration elements
                if '_hwl_' in filename.lower():
                    config['tide'] = 'hwl'
                elif '_mwl_' in filename.lower():
                    config['tide'] = 'mwl'
                elif '_lwl_' in filename.lower():
                    config['tide'] = 'lwl'
                
                # Extract environment details
                if '_ncl_' in filename.lower() or 'non' in filename.lower():
                    config['envType'] = 'non-colinear'
                elif '_col_' in filename.lower() or 'colinear' in filename.lower():
                    config['envType'] = 'colinear'
                
                # Extract heading if present
                heading_match = re.search(r'_(\d{3})deg', filename.lower())
                if heading_match:
                    config['heading'] = heading_match.group(1).lstrip('0') or '0'
                
                config['vesselType'] = 'FST'
                
            else:
                # Original parsing for non-dm files
                # Extract FST configuration
                if 'FST1' in filename.upper():
                    fst1_match = re.search(r'FST1_([EF])', filename.upper())
                    fst2_match = re.search(r'FST2_([EF])', filename.upper())
                    if fst1_match:
                        config['fst1'] = '15' if fst1_match.group(1) == 'E' else '95'
                    if fst2_match:
                        config['fst2'] = '15' if fst2_match.group(1) == 'E' else '95'
                
                # Extract tide level
                for tide in ['HWL', 'MWL', 'LWL']:
                    if tide in filename.upper():
                        config['tide'] = tide.lower()
                        break
                
                # Extract heading
                heading_match = re.search(r'(\d{3})deg', filename, re.IGNORECASE)
                if heading_match:
                    config['heading'] = heading_match.group(1).lstrip('0') or '0'
                
                # Extract environment type
                if 'non' in filename.lower() and 'colinear' in filename.lower():
                    config['envType'] = 'non-colinear'
                elif 'colinear' in filename.lower():
                    config['envType'] = 'colinear'
                
                # Detect vessel type from filename
                if 'FST' in filename.upper():
                    config['vesselType'] = 'FST'
                elif 'LNGC' in filename.upper():
                    config['vesselType'] = 'LNGC'
            
            return config
        
        return None
        
    except (OSError, ValueError) as exc:
        raise ValueError(f"Incomplete force scan in {os.path.basename(file_path)}") from exc

@app.route('/api/max_strut_force')
def get_max_strut_force_config():
    """Find the configuration with maximum absolute strut force using parallel processing"""
    try:
        start_time = time.time()
        
        subfolder = request.args.get('subfolder')
        if not subfolder:
            return jsonify({'error': 'Missing subfolder parameter'}), 400
        
        folder_path = _resolve_subfolder(subfolder)
        if folder_path is None:
            return _outside_data_dir(subfolder)
        if not os.path.exists(folder_path):
            return jsonify({'error': f'Folder not found: {subfolder}'}), 404
        
        # Find all strut force files (including summary files dm*strut*.csv)
        csv_files = glob.glob(os.path.join(folder_path, "*.csv"))
        
        # Look for strut files - including dm* summary files
        strut_files = [f for f in csv_files if 'strut' in os.path.basename(f).lower()]
        
        # Also specifically look for dm*strut* pattern (summary files with max/min values)
        dm_strut_files = [f for f in csv_files if os.path.basename(f).lower().startswith('dm') and 'strut' in os.path.basename(f).lower()]
        
        # Prioritize dm*strut* files as they contain summary statistics
        if dm_strut_files:
            print(f"Found {len(dm_strut_files)} summary strut files (dm*strut*.csv)")
            strut_files = dm_strut_files + [f for f in strut_files if f not in dm_strut_files]
        
        if not strut_files:
            # No strut files, find any jacket files as fallback
            strut_files = [f for f in csv_files if 'jacket' in os.path.basename(f).lower()]
            
            # Also check for dm*jacket* files
            dm_jacket_files = [f for f in csv_files if os.path.basename(f).lower().startswith('dm') and 'jacket' in os.path.basename(f).lower()]
            if dm_jacket_files:
                print(f"Found {len(dm_jacket_files)} summary jacket files (dm*jacket*.csv)")
                strut_files = dm_jacket_files + [f for f in strut_files if f not in dm_jacket_files]
        
        if not strut_files:
            return jsonify({'error': 'No strut or jacket force files found in folder'}), 404
        
        # Count summary vs time series files
        summary_count = len([f for f in strut_files if os.path.basename(f).lower().startswith('dm')])
        timeseries_count = len(strut_files) - summary_count
        
        print(f"Processing {len(strut_files)} files in parallel...")
        print(f"  Summary files (dm*): {summary_count} (fast processing)")
        print(f"  Time series files: {timeseries_count} (full scan required)")
        
        # Use parallel processing to scan all files simultaneously
        # Use up to 20 cores for maximum performance
        max_workers = min(20, len(strut_files))
        max_config = None
        max_force = -1
        
        print(f"Using {max_workers} parallel workers (available cores: {multiprocessing.cpu_count()})")
        
        with ProcessPoolExecutor(max_workers=max_workers) as executor:
            # Submit all files for processing
            future_to_file = {executor.submit(process_single_strut_file, file_path): file_path 
                             for file_path in strut_files}
            
            # Collect results as they complete
            for future in as_completed(future_to_file):
                file_path = future_to_file[future]
                try:
                    result = future.result()
                    if result and result['max_force'] > max_force:
                        max_force = result['max_force']
                        max_config = result
                except Exception:
                    return jsonify({"error": f"Incomplete force scan in {os.path.basename(file_path)}"}), 422
        
        if max_config:
            # Now find all related files with the same configuration
            related_files = []
            base_pattern = max_config.get('basename', '')
            
            # Build pattern from extracted config
            pattern_parts = []
            
            # Check if we have a sim_basename from fe_filename column
            if 'sim_basename' in max_config and max_config['sim_basename']:
                # Use the sim_basename to find exact matching files
                sim_base = max_config['sim_basename']
                print(f"Looking for files matching sim basename: {sim_base}")
                
                for csv_file in csv_files:
                    filename = os.path.basename(csv_file)
                    # Check if this file starts with the sim_basename
                    if filename.lower().startswith(sim_base.lower()):
                        related_files.append({
                            'filename': filename,
                            'path': csv_file,
                            'category': 'jacket' if 'jacket' in filename.lower() else
                                       'strut' if 'strut' in filename.lower() else
                                       'mooring' if 'mooring' in filename.lower() or 'line' in filename.lower() else
                                       'fst' if 'fst' in filename.lower() else 'other'
                        })
                        
            # Fallback to configuration-based matching if no sim_basename or no files found
            elif 'base_config' in max_config:
                # For dm* files, look for files with the loading configuration (l015 or l095)
                base_cfg = max_config['base_config']
                
                # Find all files matching this loading configuration
                for csv_file in csv_files:
                    filename = os.path.basename(csv_file).lower()
                    matches = False
                    
                    # Check for loading configuration in filename
                    if base_cfg in filename:
                        matches = True
                    # Also check for FST1_E/F pattern for backward compatibility
                    elif base_cfg == 'l015' and ('fst1_e' in filename.lower() or 'fsts_l015' in filename.lower()):
                        matches = True
                    elif base_cfg == 'l095' and ('fst1_f' in filename.lower() or 'fsts_l095' in filename.lower()):
                        matches = True
                    
                    # Additional checks for tide and heading if specified
                    if matches and 'tide' in max_config:
                        if max_config['tide'] not in filename:
                            matches = False
                    
                    if matches and 'heading' in max_config:
                        heading_pattern = f"{max_config['heading'].zfill(3)}deg"
                        if heading_pattern not in filename:
                            matches = False
                    
                    if matches:
                        related_files.append({
                            'filename': os.path.basename(csv_file),
                            'path': csv_file,
                            'category': 'jacket' if 'jacket' in filename else
                                       'strut' if 'strut' in filename else
                                       'mooring' if 'mooring' in filename or 'line' in filename else
                                       'fst' if 'fst' in filename else 'other'
                        })
            else:
                # Original pattern matching for non-dm files
                if 'fst1' in max_config and 'fst2' in max_config:
                    fst1_code = 'E' if max_config['fst1'] == '15' else 'F'
                    fst2_code = 'E' if max_config['fst2'] == '15' else 'F'
                    pattern_parts.extend([f'FST1_{fst1_code}', f'FST2_{fst2_code}'])
                
                # Find all files matching this configuration
                for csv_file in csv_files:
                    filename = os.path.basename(csv_file)
                    matches = True
                    
                    for part in pattern_parts:
                        if part not in filename.upper():
                            matches = False
                            break
                    
                    if 'tide' in max_config and max_config['tide'].upper() not in filename.upper():
                        matches = False
                    
                    if 'heading' in max_config:
                        heading_pattern = f"{max_config['heading'].zfill(3)}deg"
                        if heading_pattern not in filename.lower():
                            matches = False
                    
                    if matches:
                        related_files.append({
                            'filename': filename,
                            'path': csv_file,
                            'category': 'jacket' if 'jacket' in filename.lower() else
                                       'strut' if 'strut' in filename.lower() else
                                       'mooring' if 'mooring' in filename.lower() or 'line' in filename.lower() else
                                       'fst' if 'fst' in filename.lower() else 'other'
                        })
            
            max_config['related_files'] = related_files
            max_config['total_files'] = len(related_files)
            
            # Add processing time
            processing_time = time.time() - start_time
            max_config['processing_time'] = f"{processing_time:.2f} seconds"
            
            # Add information about the identified configuration
            print(f"Parallel processing completed in {processing_time:.2f} seconds")
            print(f"Max force found in: {max_config['filename']}")
            if 'fe_filename' in max_config:
                print(f"FE filename from strut_dyn: {max_config['fe_filename']}")
                print(f"Will load data from sim basename: {max_config.get('sim_basename', 'N/A')}")
            print(f"Configuration: FST1={max_config.get('fst1', 'N/A')}%, FST2={max_config.get('fst2', 'N/A')}%")
            print(f"Tide: {max_config.get('tide', 'N/A')}, Heading: {max_config.get('heading', 'N/A')}°")
            print(f"Found {len(related_files)} related files with this configuration")
            
            # Add source file indicator
            max_config['source_type'] = 'summary' if max_config['filename'].lower().startswith('dm') else 'time_series'
            max_config['configuration_summary'] = {
                'loading': f"{max_config.get('fst1', 'N/A')}% LNG",
                'tide': max_config.get('tide', 'N/A').upper(),
                'heading': f"{max_config.get('heading', '0')}°",
                'environment': max_config.get('envType', 'N/A')
            }
            
            return jsonify(max_config)
        else:
            return jsonify({'error': 'No force data found in strut files'}), 404
            
    except Exception as e:
        print(f"Error in /api/max_strut_force: {e}")
        import traceback
        traceback.print_exc()
        return jsonify({'error': str(e)}), 500

def run_server(host="127.0.0.1", debug=False):
    """Launch the development server with explicit host and debug settings."""
    if debug and host not in ("127.0.0.1", "localhost", "::1"):
        import warnings

        warnings.warn(
            "Debug mode exposes the interactive debugger beyond loopback.",
            RuntimeWarning,
            stacklevel=2,
        )
    app.run(host=host, debug=debug, port=5000)


if __name__ == '__main__':
    import argparse

    parser = argparse.ArgumentParser(description="Development data server")
    parser.add_argument("--host", default="127.0.0.1", help="Bind address")
    parser.add_argument("--debug", action="store_true", help="Enable debug mode")
    args = parser.parse_args()
    print(f"Starting OrcaFlex Data Server...")
    print(f"Base directory: {BASE_DIR}")
    print(f"Server running at http://{args.host}:5000")
    print(f"Dashboard available at http://{args.host}:5000/")
    run_server(host=args.host, debug=args.debug)
