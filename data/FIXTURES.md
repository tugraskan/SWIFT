# SWIFT regression fixtures

These fixtures are small and synthetic. They were written for the restructuring
work and contain no third-party data, so they can be shared freely.

| Case | Contents | Checked by |
| --- | --- | --- |
| `hru_outlet` | One 100 ha HRU routed as total flow to one outlet. Uses the one-line `hru_exco.swf` layout read by main. | CTest (`ctest -R hru_outlet`) |
| `hru_outlet_paper` | The same case with `hru_exco.swf` in the paper-code layout (an ID record followed by five process records). Main does not read this layout. | Manual check against the paper-code build (see below) |
| `split_channel_reservoir` | One HRU splits between a direct outlet and a channel with a diversion, then a reservoir and a second outlet. | CTest |

Each case has an `input/` folder with the model inputs, `testfiles.txt` listing the outputs to compare, and `expect.txt` with checks computed by hand. The two CTest cases also have `ref/`, the outputs written by the baseline build.

## Independent check (expect.txt)

The total-flow export coefficients are a 0.25 water-yield ratio, 2 mg/L soluble P,
5 mg/L NO3-N, 0.1 mg/L NH3-N and 0.05 mg/L NO2-N. Precipitation is 800 mm.

- Water: 100 ha × 800 mm × 0.25 × 10 m³/(ha·mm) = 200,000 m³/yr
- Soluble P: 2 g/m³ × 200,000 m³ / 1000 = 400 kg/yr
- NO3-N at the outlet: (5 + 0.1 + 0.05) × 200,000 / 1000 = 1030 kg/yr. SWIFT folds NH3 and NO2 into NO3 before routing.

For the split case, 25% of the annual flow goes directly to outlet 1. The
channel receives the other 75% and diverts 10% of its outflow. The 1 ha reservoir
adds 2,000 m³/yr from precipitation minus evaporation. The expected outlet
volumes are 50,000 and 137,000 m³/yr, and soluble P loads are 100 and 270 kg/yr.
The channel's phosphorus transformation rate is zero in this fixture. Its
synthetic channel coefficients exercise the bed-erosion threshold and diversion
diagnostics. They are not calibration values.

## Provenance of ref/

The reference files for both CTest fixtures came from the untouched baseline,
GitHub main `78e42cbc4dc2d0f9da403e5f91e7a4848cc22111`, built with Intel ifx
2026.1.1 (Windows, Ninja, `CMAKE_BUILD_TYPE=Release`) using:

    python test/regress.py bless <baseline-exe> data/<case> <run-dir>

`ref/manifest.txt` lists every file the run creates. The check fails when a file is added or goes missing.

## Commands

    cmake -B build -DCMAKE_Fortran_COMPILER=ifx -DCMAKE_BUILD_TYPE=Release
    cmake --build build
    ctest --test-dir build --output-on-failure

The paper-layout comparison uses the build of commit `2579ea1`:

    python test/regress.py check <paper-exe> data/hru_outlet_paper <run-dir> --ref data/hru_outlet/ref


## Maintainer notes

SWIFT still builds one executable. The input sequence in `src/main.f90.in`
loads the watershed and its parameters. The HRU calculation in
`hru_stage_module` takes coefficients, precipitation, and area. `command`
routes the resulting loads in the existing object order. The channel and
reservoir steps take explicit inputs and return loads and report values. Their
controllers still write object-specific diagnostics at the routing step.
The entry point writes the routing and summary reports in their original order.
That order matters because `output_hru` converts HRU loads to per-hectare values
that the later reports use.

The channel bed report now gives zero for critical bed velocity when sediment
transport capacity is too low for the model to evaluate the erosion threshold.
The old code wrote an unassigned local variable on that path. This diagnostic
does not change the erosion or routing calculation.

The HRU BMP and delivery-ratio readers and the channel delivery ratios are
legacy behavior documented in `swift-io-mapping/input-files.md`. The fixtures
do not enable the optional HRU files, and the refactor makes no scientific
changes to delivery ratios. The fixtures establish regression behavior for
the synthetic networks. Field validation and larger watershed comparisons
remain outside these checks.
