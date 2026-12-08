#!/bin/bash
#SBATCH --mail-type=BEGIN,END,FAIL,TIME_LIMIT_90
#SBATCH --mail-user=sp258446@umconnect.umt.edu
#SBATCH --job-name=rf_benchmark
#SBATCH --partition='cpu(all)'
#SBATCH --time=06:00:00 #6 hr
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=8
#SBATCH --output=benchmark_out.txt
#SBATCH --error=benchmark_err.txt

apptainer exec container.sif Rscript scripts/benchmark_rf_fit.R


