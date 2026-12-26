#!/usr/bin/env bash
# Generate one structured hex O-grid for the ONERA M6 wing (sharp TE, rounded tip)
# with NASA TMR's hcf_wing generator (wing_release_072319), formatted .ugrid output.
# Usage: make_grid.sh <hcf_wing binary> <airfoil .dat> <outdir> <nr_gs> <n_span> <n_radial> <y_plus>
# Elements around the section = 6*nr_gs. Root chord = 1 (TMR normalisation).
set -euo pipefail
exe=$1 foil=$2 out=$3 nrgs=$4 nspan=$5 nre=$6 yp=$7
if [[ $exe == */* ]]; then exe=$(realpath "$exe"); fi
mkdir -p "$out"; cp "$foil" "$out/"
cat > "$out/input.nml" <<NML
&input_parameters
          target_reynolds_number = 14.6e6
                   target_y_plus = $yp
                      igrid_type = ${IGRID:-5}
                    airfoil_type = 0
               airfoil_data_file = "$(basename "$foil")"
                              tr = 0.5625159852668158
                            beta = 29.9990
                         R_outer = 100
           nnodes_cylinder_input = $nspan
                               b = 1.476017976219800
                           nr_gs = $nrgs
                             nre = $nre
                       wing_side = 2
                       root_le_x = 0.0
    stretching_tanh_towards_lete = 4.5
             generate_ugrid_file = T
          ugrid_file_unformatted = F
          generate_p3d_ufmt_file = F
           generate_su2grid_file = F
                 generate_k_file = F
           generate_line_file_nc = F
           generate_line_file_cc = F
             generate_tec_file_b = F
             generate_tec_file_v = F
/
NML
cd "$out" && "$exe" > hcf_wing.log 2>&1
tail -5 hcf_wing.log
