#!/bin/bash
#SBATCH --job-name=ind_summary
#SBATCH --account=pi_nrs36
#SBATCH --partition=day
#SBATCH --cpus-per-task=1
#SBATCH --mem=16G
#SBATCH --time=00:45:00
#SBATCH --output=build_%j.out
cd /nfs/roberts/project/pi_nrs36/mh2892/repositories/industries_stuff/output/summary_doc
module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
python3 -P -s make_summary_doc.py || exit 1
module --force purge; module load StdEnv; module load texlive/20240312-GCC-13.3.0
pdflatex -interaction=nonstopmode industry_summary_2023.tex > /dev/null
pdflatex -interaction=nonstopmode industry_summary_2023.tex > build.log
grep -E "^!|Overfull|Output written" build.log
