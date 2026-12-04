#!/bin/bash
#SBATCH --job-name=hpc_test
#SBATCH --partition='cpu(all)'
#SBATCH --time 00:01:00
#SBATCH --nodes=1
#SBATCH --output=test_outputs/rf_test1_out.txt
#SBATCH --error=test_outputs/rf_test1_err.txt

apptainer exec container.sif Rscript test_scripts/rf_test1.R
