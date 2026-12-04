#!/bin/bash
#SBATCH --job-name=hpc_test
#SBATCH --partition='cpu(all)'
#SBATCH --time 00:01:00
#SBATCH --nodes=1
#SBATCH --output=test_outputs/hello_out.txt
#SBATCH --error=test_outputs/hello_err.txt

apptainer exec container.sif Rscript test_scripts/hello_test.R
