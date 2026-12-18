#!/bin/bash
#SBATCH --job-name="run krome all"
#SBATCH --time=14-00:00:00
#SBATCH --cpus-per-task=1
#SBATCH --ntasks=1
#SBATCH --mem=30G
#SBATCH --partition=ivs-long
#SBATCH --qos=normal

set -e
for input in models/inputChemistry*.txt; do
  model="${input#models/inputChemistry_}"
  model="${model%.txt}"
  ./benchmark_single.sh "$input"
done