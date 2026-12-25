- data/regional_metocean (#7311): region `nw_australia_pilbara_pil100` holds the
  measured current profile of the IMOS ANMN PIL100 mooring (2012-2014, CC BY 4.0;
  9 bins of 8 m, 18-82 m; mean, P50, P90, P99, max). `scripts/data/imos_current_profile.py`
  gains `--first-edge` so each 8 m bin holds one ADCP cell.
  Rebuild: `python scripts/data/imos_current_profile.py <PIL100 file> --bin-size 8 --first-edge 6 --top 86`.
