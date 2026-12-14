set -e
for input in models/inputChemistry*.txt; do
  model="${input#models/inputChemistry_}"
  model="${model%.txt}"
  ./benchmark_runs_1D.sh "$input"
  python plot.py "models/$model"
done