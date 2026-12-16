set -e
for input in models/inputChemistry*.txt; do
  model="${input#models/inputChemistry_}"
  model="${model%.txt}"
  ./benchmark_rate22_single.sh "$input"
done