#!/bin/bash
#SBATCH --job-name=draw_noise
#SBATCH --account=pi_nrs36
#SBATCH --partition=day
#SBATCH --cpus-per-task=2
#SBATCH --mem=20G
#SBATCH --time=01:00:00
#SBATCH --output=draw_noise_%j.out
cd /nfs/roberts/project/pi_nrs36/mh2892/repositories/industries_stuff/output/draw_noise
module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
python3 -P -s draw_noise.py
