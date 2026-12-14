set -e
(cd rate22_cse_code && ./my_makefile)
for input in models/inputChemistry*.txt; do
  model="${input#models/inputChemistry_}"
  model="${model%.txt}"
  mkdir -p "models/$model"
  (cd models && ../rate22_cse_code/csmodel inputChemistry_"$model".txt)
done