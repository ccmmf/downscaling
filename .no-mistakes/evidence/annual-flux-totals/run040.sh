#!/bin/bash
# usage: run040.sh <script> <fixture_dir> <mode> <log>
S=$1; F=$2; M=$3; L=$4
T=$(cat /tmp/nm-test-dir-01MB)
cd {run-worktree}
R_LIBS=$T/lib timeout 600 Rscript "$S" --run_dir $F/run --mode $M --n_cores 2 \
  --ensemble_output_csv $F/ensemble_output.csv --ca_fields_gpkg $F/ca_fields.gpkg \
  --ca_field_attributes_csv $F/field_attributes.csv --covariates_csv $F/covariates.csv \
  --data_dir $F/data --model_outdir $F/model_out --downscale_dir $F/downscale --cache_dir $F/cache > "$L" 2>&1
echo "exit=$?" >> "$L"
