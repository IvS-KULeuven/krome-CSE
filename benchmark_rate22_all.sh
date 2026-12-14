#!/usr/bin/env bash
set -euo pipefail
shopt -s nullglob
(cd rate22_cse_code && ./my_makefile)

threads=${1:-${THREADS:-$(nproc)}}
if [[ ! "$threads" =~ ^[1-9][0-9][0-9]*$ ]]; then
  echo "Thread count must be a positive integer: $threads" >&2
  exit 2
fi

printf '%s\0' models/inputChemistry*.txt |
  xargs -0 -r -n 1 -P "$threads" bash -c '
    set -e
    input=$1
    model="${input#models/inputChemistry_}"
    model="${model%.txt}"
    mkdir -p "models/$model"
    (cd models && ../rate22_cse_code/csmodel "inputChemistry_${model}.txt")
  ' bash