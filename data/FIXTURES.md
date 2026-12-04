# SWIFT regression fixtures

These fixtures are small and synthetic. They were written for the restructuring
work and contain no third-party data, so they can be shared freely.

| Case | Contents | Checked by |
| --- | --- | --- |
| `hru_outlet` | One 100 ha HRU routed as total flow to one outlet. Uses the one-line `hru_exco.swf` layout read by main. | CTest (`ctest -R hru_outlet`) |
| `hru_outlet_paper` | The same case with `hru_exco.swf` in the paper-code layout (an ID record followed by five process records). Main does not read this layout. | Manual check against the paper-code build (see below) |

Each case has an `input/` folder with the model inputs, `testfiles.txt` listing the outputs to compare, and `expect.txt` with checks computed by hand. `hru_outlet` also has `ref/`, the outputs written by the baseline build.

## Independent check (expect.txt)

The total-flow export coefficients are a 0.25 water-yield ratio, 2 mg/L soluble P,
5 mg/L NO3-N, 0.1 mg/L NH3-N and 0.05 mg/L NO2-N. Precipitation is 800 mm.

- Water: 100 ha × 800 mm × 0.25 × 10 m³/(ha·mm) = 200,000 m³/yr
- Soluble P: 2 g/m³ × 200,000 m³ / 1000 = 400 kg/yr
- NO3-N at the outlet: (5 + 0.1 + 0.05) × 200,000 / 1000 = 1030 kg/yr. SWIFT folds NH3 and NO2 into NO3 before routing.

## Provenance of ref/

The files in `hru_outlet/ref/` were written by the untouched baseline,
GitHub main `78e42cbc4dc2d0f9da403e5f91e7a4848cc22111`, built with Intel ifx
2026.1.1 (Windows, Ninja, `CMAKE_BUILD_TYPE=Release`) using:

    python test/regress.py bless <baseline-exe> data/hru_outlet <run-dir>

`ref/manifest.txt` lists every file the run creates. The check fails when a file is added or goes missing.

## Commands

    cmake -B build -DCMAKE_Fortran_COMPILER=ifx -DCMAKE_BUILD_TYPE=Release
    cmake --build build
    ctest --test-dir build --output-on-failure

The paper-layout comparison uses the build of commit `2579ea1`:

    python test/regress.py check <paper-exe> data/hru_outlet_paper <run-dir> --ref data/hru_outlet/ref
