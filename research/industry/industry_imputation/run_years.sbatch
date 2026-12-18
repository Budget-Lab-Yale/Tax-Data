#!/bin/bash
#SBATCH --job-name=industry_impute
#SBATCH --account=pi_nrs36
#SBATCH --partition=day
#SBATCH --array=2015-2075
#SBATCH --cpus-per-task=2
#SBATCH --mem=8G
#SBATCH --time=01:00:00
#SBATCH --output=logs/industry_%a.out
# One tax year per array task; run from output/industry_imputation. After all tasks finish:
#   python3 -P -s -c "import sys; sys.path.insert(0,'.'); import impute_industry as i; i.combine_summaries()"
module purge
module load Arrow/17.0.0-gfbf-2024a
module load matplotlib/3.9.2-gfbf-2024a
python3 -P -s impute_industry.py "$SLURM_ARRAY_TASK_ID"
