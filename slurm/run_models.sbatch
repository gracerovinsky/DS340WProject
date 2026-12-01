#!/bin/bash
# Fit and evaluate all models (scripts/04_models.R) on an NCSA Delta CPU node.
# Needs <DS340_DATA_DIR>/processed/connections.rds (made by script 03 on your laptop or on Delta).
# Submit from the repo root:   mkdir -p logs && sbatch slurm/run_models.sbatch
#SBATCH --job-name=ds340_models
#SBATCH --account=CHANGE_ME-delta-cpu        # <-- your allocation; run `accounts` on Delta to see it
#SBATCH --partition=cpu
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=8
#SBATCH --mem=32G
#SBATCH --time=00:45:00
#SBATCH --output=logs/models_%j.out

module load r                                 # if this fails: `module avail r` and use the name it shows
export DS340_DATA_DIR=${DS340_DATA_DIR:-$HOME/ds340_data}
echo "Start $(date)  node $(hostname)  cpus $SLURM_CPUS_PER_TASK"
set -e
Rscript scripts/04_models.R
echo "End $(date)"
sacct -j "$SLURM_JOB_ID" --format=JobID,Elapsed,MaxRSS,AllocCPUS,State | tee results/delta_job_${SLURM_JOB_ID}.txt
