set -e
for input in models/inputChemistry*.txt; do
  model="${input#models/inputChemistry_}"
  model="${model%.txt}"
  ./benchmark_krome_single.sh "$input"
  python plot.py "models/$model"
done