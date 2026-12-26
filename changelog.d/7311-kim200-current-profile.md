- data/regional_metocean (#7311): region `nw_australia_kimberley_kim200` holds the
  measured current profile of the IMOS ANMN KIM200 mooring (Kimberley shelf, 200 m;
  2012-2014, CC BY 4.0; 16 bins of 10 m, 28-178 m; mean, P50, P90, P99, max).
  Rebuild: `python scripts/data/imos_current_profile.py <KIM200 file> --bin-size 10 --first-edge 3 --top 183`.
  The input-database register counts 14 regional metocean regions after this profile.
