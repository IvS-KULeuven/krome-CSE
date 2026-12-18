# KROME-CSE

This repository provides a framework for comparing one-dimensional circumstellar-envelope (CSE) chemistry calculations produced by:

- the [UDfA Rate22](https://umistdatabase.net/) Fortran model in `rate22_cse_code/`; and
- [KROME](https://kromepackage.org/) in `krome/`.

It converts the UMIST Rate22 network to KROME format, builds both implementations, runs matching model inputs, and compares their abundance profiles.

## Contents

- `CSE_run_krome_1D.f90`: 1-D KROME CSE driver.
- `benchmark_single.sh`: run the Rate22 and KROME models for one input and plot the comparison.
- `benchmark_all.sh`: SLURM entry point for running all model inputs.
- `benchmark_krome_single.sh` / `benchmark_krome_all.sh`: run KROME benchmarks only.
- `benchmark_rate22_single.sh` / `benchmark_rate22_all.sh`: run UDfA Rate22 benchmarks only.
- `build_UMIST_krome.sh`: convert a UMIST network and build KROME.
- `build_UMIST_rate22.sh`: build UDfA Rate22 with a selected chemistry/network variant.
- `models/`: model input files and generated result folders.
- `umist_network/`: UMIST reaction and species files plus the KROME converter.
- `plot.py`: align radial grids and plot abundance comparisons.

## Requirements

- Linux or macOS
- GNU Fortran (`gfortran`)
- `make`
- Perl
- Python 3 with `numpy`, `pandas`, and `matplotlib`
- LAPACK if required by the selected build

On Debian or Ubuntu, the system packages can be installed with:

```bash
sudo apt update
sudo apt install gfortran make perl python3-numpy python3-pandas python3-matplotlib
```

## Setup

Clone the repository and initialize both submodules:

```bash
git clone --recurse-submodules git@github.com:IvS-KULeuven/krome-CSE.git
cd krome-CSE
```

If the repository was already cloned, initialize the submodules with:

```bash
git submodule update --init --recursive
```

The submodules contain the upstream KROME and Rate22 source trees.

## Quick start

Run both implementations for one model input:

```bash
./benchmark_single.sh models/inputChemistry_Crich_M1e-05v15-nodust.txt
```

The script:

1. selects the UMIST network options from `ISTELLAR` and `IBIN`;
2. builds UDfA Rate22;
3. builds KROME;
4. runs each implementation;
5. writes the KROME-vs-reference comparison plot.

For the example above, results are stored in:

```text
models/Crich_M1e-05v15-nodust/
```

## Network and photon options

The benchmark scripts infer the carbon/oxygen-rich species set and photon options from the input filename and parameters:

- `Crich` in the filename selects carbon-rich initial abundances for the Rate22 build.
- `ISTELLAR = 1` adds photons from the central AGB star.
- `IBIN = 1` adds photons from a binary companion.
- `TBIN` selects the companion network:
  - `4000 K`: red-dwarf companion
  - `6000 K`: solar-like companion
  - `10000 K`: white-dwarf companion

Build the Rate22 network directly with e.g.:

```bash
./build_UMIST_rate22.sh umist_rate22 -Orich
./build_UMIST_rate22.sh umist_rate22 -Crich
./build_UMIST_rate22.sh umist_rate22 -Crich -IP
./build_UMIST_rate22.sh umist_rate22 -Crich -IP -AP=4000
```

Build the KROME network directly with e.g.:

```bash
./build_UMIST_krome.sh umist_rate22
./build_UMIST_krome.sh umist_rate22 -IP
./build_UMIST_krome.sh umist_rate22 -IP -AP=4000
```

Supported network variants require the matching files in `umist_network/`.

## Running benchmarks

Run one implementation for a specific input:

```bash
./benchmark_single.sh models/inputChemistry_model.txt
./benchmark_rate22_single.sh models/inputChemistry_model.txt
./benchmark_krome_single.sh models/inputChemistry_model.txt
```

Run all matching `models/inputChemistry*.txt` files:

```bash
./benchmark_krome_all.sh
./benchmark_rate22_all.sh
./benchmark_all.sh
```

`benchmark_all.sh` is the combined workflow and includes SLURM options for an IVS cluster. For another cluster or a local workstation, use `benchmark_single.sh` or `benchmark_krome_all.sh` / `benchmark_rate22_all.sh` directly.

## Model input files

Input files must be named:

```text
models/inputChemistry_<model-name>.txt
```

They contain physical envelope parameters, radius/profile settings, clumping parameters, and inner-photon switches. Key fields include:

| Parameter | Purpose |
| --- | --- |
| `MLOSS` | Mass-loss rate |
| `VELOCITY` | Outflow velocity |
| `R_INNER_CHEM` | Inner chemical radius |
| `R_OUTER_CHEM` | Outer chemical radius |
| `RESOLUTION` | Radial resolution |
| `CLUMPMODE` | `SMOOTH` or `POROSITY` |
| `ISTELLAR` | Enable/disable central-star photons |
| `IBIN` | Enable/disable companion photons |
| `TBIN`, `RBIN` | Companion temperature and radius |
| `RDUST` | Dust condensation radius, in units of `R_STAR` |
| `SPECIES_FILE` | Species and parent-abundance file |
| `OUTPUT_FOLDER` | Reference-model output folder |

The benchmark scripts require `ISTELLAR` and `IBIN` to be `0` or `1`. Companion binaries require a supported `TBIN` value.

## Generated output

A model folder may contain:

- `csfrac_smooth.out`: UDfA Rate22 fractional abundances
- `csfrac_krome.out`: KROME fractional abundances
- `csnum_smooth.out`: UDfA Rate22 number densities
- `csphyspar_smooth.out`: radial physical profile
- `cscoldens_smooth.out`: UDfA Rate22 column densities
- `output_krome_1D.png`: abundance and log-error comparison plot

The plot aligns the two radial grids by interpolation and compares species shared by both models. The electron names `E-` and `E` are treated as the same species.

## Plotting manually

After both outputs exist in a model folder, regenerate the plot with:

```bash
python plot.py models/Crich_M1e-05v15-nodust
```

The script requires `csfrac_smooth.out` and `csfrac_krome.out` in the supplied folder.

## Cleaning builds

Generated object files and executables can be removed from the KROME build directory with:

```bash
make -C krome/build clean
```

The benchmark scripts intentionally leave submodule build products and model outputs available for inspection.

## Citation

If you use this code or the included implementations in a publication, cite the relevant upstream work:

- KROME: Grassi et al. (2014), MNRAS, 439, 2386
- UDfA Rate22: Millar et al. (2023), Rate22 release
- Porosity/clumping: Van de Sande et al. (2018), A&A, 616, A106 (not used in KROME)
- Central-star photons: Van de Sande & Millar (2019), ApJ, 873, 36
- Companion photons: Van de Sande & Millar (2022), MNRAS, 510, 1204

See `krome/README.md` and `rate22_cse_code/README.md` for upstream documentation and additional citation details.

## Important Notes

- As rate22 is a 1D chemical network, it will interpolate the physical profile to its own radial grid before performing chemical calculations. As KROME is a 0D network, it uses the physical conditions directly at each radial point without interpolation. This makes a difference for internal and accretion photons. Therefore to get consistent results, the rate22 steps are subdevided in 10 substeps to run KROME. Thus be aware of the timesteps when using KROME.
- In the rate22 rates files of the github repository, there are a few typos (missing exponents, typos in the messages handling the different rates, ...). These were fixed in the `.rates` files included with this code.
- In the 1D benchmark scripts, the companion is placed at the location of the AGB star due to the lack of another dimension in the model. The KROME network already splits the reactions using `user_Auv_star` and `user_Auv_comp` for the central star and companion photons, respectively.
- The rate22 code includes the effect of hydrogen accretion onto dust grains. An attempt was made to implement this in KROME as well without succes. The attempt is commented out in `umist2krome.py`.