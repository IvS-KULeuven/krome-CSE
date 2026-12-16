#!/usr/bin/env bash
set -euo pipefail

repo_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
cd "$repo_dir"

input_file=${1:-models/inputChemistry_model_2025-09-11h09-55-22.txt}
if [[ "$input_file" != /* ]]; then
	input_file="$repo_dir/$input_file"
fi
if [[ ! -f "$input_file" ]]; then
	echo "Chemistry input not found: $input_file" >&2
	exit 1
fi

read_parameter() {
	local key=$1
	awk -F= -v key="$key" '
		{
			sub(/!.*/, "")
			name = $1
			gsub(/^[[:space:]]+|[[:space:]]+$/, "", name)
			if (name == key) {
				value = $2
				gsub(/^[[:space:]]+|[[:space:]]+$/, "", value)
				print value
				found = 1
				exit
			}
		}
		END { if (!found) exit 1 }
	' "$input_file"
}

ISTELLAR=$(read_parameter ISTELLAR) || {
	echo "ISTELLAR is missing from $input_file" >&2
	exit 1
}
IBIN=$(read_parameter IBIN) || {
	echo "IBIN is missing from $input_file" >&2
	exit 1
}
if [[ ! "$ISTELLAR" =~ ^[01]$ || ! "$IBIN" =~ ^[01]$ ]]; then
	echo "ISTELLAR and IBIN must each be 0 or 1 (got $ISTELLAR and $IBIN)." >&2
	exit 1
fi

build_args=()
model_name=${input_file##*/}
model_name=${model_name#inputChemistry_}
model_name=${model_name%.txt}
if [[ "$model_name" == Crich* ]]; then
	build_args+=(-Crich)
fi
if [[ "$ISTELLAR" == 1 ]]; then
	build_args+=(-IP)
fi
if [[ "$IBIN" == 1 ]]; then
	TBIN=$(read_parameter TBIN) || {
		echo "TBIN is required when IBIN=1 in $input_file" >&2
		exit 1
	}
	if [[ ! "$TBIN" =~ ^(4000|6000|10000)$ ]]; then
		echo "Unsupported TBIN=$TBIN; available AP networks are 4000, 6000, and 10000 K." >&2
		exit 1
	fi
	build_args+=("-AP=$TBIN")
fi

echo "Input: $input_file"
echo "ISTELLAR=$ISTELLAR, IBIN=$IBIN"
printf 'Building UMIST rate22 with:'
printf ' %q' "${build_args[@]}"
printf '\n'

./build_UMIST_rate22.sh umist_rate22 "${build_args[@]}"
mkdir -p "models/$model_name"
(cd models && ../rate22_cse_code/csmodel "$input_file")

./build_UMIST_krome.sh umist_rate22 "${build_args[@]}"

cp CSE_run_krome_1D.f90 krome/build
cp Makefile krome/build/Makefile
(cd krome/build && make gfortran)
echo "Running CSE with the built KROME executable"
(cd krome/build && ./run_CSE_krome_1D "$input_file")

python plot.py "models/$model_name"