#!/bin/bash
#SBATCH --mail-type=BEGIN,END,FAIL,TIME_LIMIT_90
#SBATCH --mail-user=sp258446@umconnect.umt.edu
#SBATCH --job-name=rf_run
#SBATCH --partition='cpu(all)'
#SBATCH --time=1-06 # 30 hours
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=16
#SBATCH --output=rf_out.txt
#SBATCH --error=err_out.txt

export OMP_NUM_THREADS=$SLURM_CPUS_PER_TASK
apptainer exec container.sif Rscript scripts/08_fit_rf.R
