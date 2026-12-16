#!/usr/bin/env bash

set -euo pipefail

readonly SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

usage() {
    cat <<'EOF'
Usage: ./build_UMIST_rate22.sh umist_rate22 [-Crich] [-AP=<temperature>] [-IP]

Options:
  -Crich             TODO: add carbon-rich network support.
  -AP=<temperature>  Activate accretion photons (4000, 6000 or 10000 K).
  -IP                Activate internal photons from the AGB star.
EOF
}

die() {
    echo "Error: $*" >&2
    exit 1
}

main() {
    if (($# == 0)); then
        usage
        die "No chemical network specified."
    fi

    if [[ "$1" == "-h" || "$1" == "--help" ]]; then
        usage
        exit 0
    fi

    local network="$1"
    shift

    [[ "$network" == "umist_rate22" ]] ||
        die "Unsupported chemical network: $network"

    local ap_temperature=""
    local include_ip=false
    local chemistry=""

    local option
    for option in "$@"; do
        case "$option" in
            -O|-Orich|-ORICH)
                if [[ -n "$chemistry" && "$chemistry" != "O" ]]; then
                    die "Select only one of -Orich or -Crich."
                fi
                chemistry="O"
                ;;
            -C|-Crich|-CRICH)
                if [[ -n "$chemistry" && "$chemistry" != "C" ]]; then
                    die "Select only one of -Orich or -Crich."
                fi
                chemistry="C"
                ;;
            -AP=*)
                ap_temperature="${option#-AP=}"
                [[ "$ap_temperature" =~ ^(4000|6000|10000)$ ]] ||
                    die "Invalid AP temperature: ${ap_temperature:-<empty>} K. Expected 4000, 6000 or 10000."
                ;;
            -IP)
                include_ip=true
                ;;
            *)
                die "Unknown option: $option"
                ;;
        esac
    done

    local network_suffix=""

    if [[ "$include_ip" == true ]]; then
        network_suffix="_IP"
    fi
    if [[ -n "$ap_temperature" ]]; then
        network_suffix="${network_suffix}_AP_${ap_temperature}K"
    fi

    local network_name="umist_rate22${network_suffix}.rates"
    local network_file="$SCRIPT_DIR/umist_network/$network_name"

    if [[ ! -f "$network_file" ]]; then
        die "Network file not found: $network_file"
    fi

    echo "Using $network_name"
    (cd "$SCRIPT_DIR/rate22_cse_code" &&
        ./rate12cse.pl "$network_file" -o code/acodes.f)
    (cd "$SCRIPT_DIR/rate22_cse_code" &&
        ./my_makefile)

    local chemistry_suffix=""
    local species_old_name="$SCRIPT_DIR/umist_network/umist_rate22${network_suffix}.specs"
    if [[ "$chemistry" == "C" ]]; then
        chemistry_suffix="_C"
        echo "Using -Crich chemistry." >&2
        echo "Rewriting species file for -Crich chemistry." >&2
        # Keep everything above the line containing " 9999 Parents:".
        awk '/ 9999 Parents:/ {exit} {print}' "$species_old_name" > "$species_old_name.tmp" && mv "$species_old_name.tmp" "$species_old_name"
        # add the lines " 9999 Parents:" and the parent species
        echo " 9999 Parents:" >> "$species_old_name"
        echo "He    0.85E-1"  >> "$species_old_name"
        echo "CO    4.00E-04" >> "$species_old_name"
        echo "C2H2  2.19e-5"  >> "$species_old_name"
        echo "HCN   2.045e-5" >> "$species_old_name"
        echo "SiC2  9.35e-6"  >> "$species_old_name"
        echo "CS    5.3e-6"   >> "$species_old_name"
        echo "SiS   2.99e-6"  >> "$species_old_name"
        echo "SiO   2.51e-6"  >> "$species_old_name"
        echo "CH4   1.75e-6"  >> "$species_old_name"
        echo "H2O   1.275e-6" >> "$species_old_name"
        echo "HCl   1.625e-7" >> "$species_old_name"
        echo "C2H4  3.425e-8" >> "$species_old_name"
        echo "NH3   3e-8"     >> "$species_old_name"
        echo "HCP   1.25e-8"  >> "$species_old_name"
        echo "HF    8.5e-9"   >> "$species_old_name"
        echo "H2S   2e-9"     >> "$species_old_name"
    else
        chemistry_suffix="_O"
        echo "Using -Orich chemistry." >&2
    fi
    local species_new_name="$SCRIPT_DIR/umist_network/umist_rate22${chemistry_suffix}${network_suffix}.specs"
    mv -- "$species_old_name" "$species_new_name"
}

main "$@"
