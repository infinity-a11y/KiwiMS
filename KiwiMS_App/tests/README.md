# Tests

```
tests/
  testthat/        the automated tests (testthat)
  edge_cases/      the edge-case kit: test files for the conversion's guards,
                   generated on request, with manual and automated tests
  reference_data/  manifests, parameters and expected results of the two
                   reference datasets, which live outside the repository
```

## Running

From `KiwiMS_App`:

```
# Everything
Rscript -e "testthat::test_dir('tests/testthat')"

# Without the deconvolution runs (unit, edge-case and digest tests only)
KIWIMS_SKIP_DECON_RUN=1 Rscript -e "testthat::test_dir('tests/testthat')"

# One file
Rscript -e "testthat::test_file('tests/testthat/test-edge-replicates.R')"
```

In PowerShell, set the variable first: `$env:KIWIMS_SKIP_DECON_RUN = "1"`.

The tests need every package of `renv.lock`, `logr` among them:
`renv::restore()` installs them. The run stops with a list of what is missing,
as testthat would otherwise skip the files that need it and pass. They also
need a UTF-8 locale; in another one (`LC_ALL=C`) they switch to one themselves,
or stop when the system has none.

`dbplyr` is in `ignored.packages` of `renv/settings.json` on purpose: renv
assumes it wherever a project uses both dplyr and a database package. KiwiMS
queries its databases through DBI alone, so without that entry
`renv::status()` would always report `dbplyr` as used but not installed.

## What runs where

| Layer | Files | Needs | Time |
|---|---|---|---|
| Unit | `test-conversion-unit.R`, `test-deconvolution-unit.R`, `test-logging.R`, `test-ms-formats.R`, `test-palette.R`, `test-sample-inclusion.R`, `test-support-bundle.R`, `test-update-check.R`, `test-user-settings.R` | nothing | < 1 min |
| Edge cases | `test-edge-*.R` ([edge_cases](edge_cases/README.md)) | nothing: they run on the committed MLKL peak list | < 1 min |
| Reference datasets | `test-reference-data.R` ([reference_data](reference_data/README.md)) | the datasets; a converter for vendor files | ~1 min |
| Vendor files | `test-raw-converter.R` (stand-in converter), `test-raw-files.R` (real files) | none; `KIWIMS_RAW_FIXTURES` | 30 s |
| Deconvolution pipeline | `test-deconvolution-run.R`, `test-ms-vendor-formats.R` | kinact_MLKL_3, a converter for vendor files | ~3.5 min |

Without the reference datasets or the vendor readers the last two layers skip, so
the suite passes on any machine and tests what it can. A dataset that is
present but differs from its manifest fails the tests that need it.

## Test data

Two datasets, both outside the repository and both pinned by an MD5 manifest
of every file: **kinact_MLKL_3** (122 Waters samples, 5.8 GB) and
**thermo_intact** (2 Thermo files, 55 MB). Where to put them, how a copy is
checked and what each test takes from them:
[reference_data/README.md](reference_data/README.md).

Nothing else is read from outside the repository. The files the edge-case kit
uploads in the app are generated (`edge_cases/generate_all.R`) and
git-ignored; the automated tests write their own copy to a temporary folder.

## Environment variables

| Variable | Default | Effect |
|---|---|---|
| `KIWIMS_REFERENCE_DATA` | `E:/KF_Testing/Test-Data` | directory holding the reference datasets |
| `KIWIMS_REFERENCE_REHASH` | unset | `1`: hash every dataset file again instead of trusting a remembered check |
| `KIWIMS_SKIP_DECON_RUN` | unset | `1`: skip every test that deconvolves |
| `KIWIMS_TEST_REFERENCE_FULL` | unset | `1`: also deconvolve all 122 MLKL samples (~4 min) |
| `KIWIMS_CONVERTER` | `resources/converter/rawbridge.exe` | the converter shipped with KiwiMS |
| `KIWIMS_MSCONVERT` | the ProteoWizard install folders, then `PATH` | msconvert.exe, used where the shipped converter is missing or fails |
| `KIWIMS_RAW_FIXTURES` | none, tests skipped | `pwiz/data/vendor_readers` of a ProteoWizard checkout, for `test-raw-files.R` |
| `KIWIMS_RSCRIPT` | `R-Portable`, then the running R | Rscript the deconvolution subprocess runs on |

## Writing tests

- Helpers shared by every file are in `testthat/helper-*.R`. The edge-case
  kit's are in `testthat/setup-edge-cases.R` and `edge_cases/_shared.R`.
- A test that needs real data takes it from a reference dataset,
  `waters_samples(n)` or `thermo_samples(n)`. These skip or fail the test as
  described above. Don't read other folders on the test drive.
- A test that only needs peak lists runs on synthetic peaks or on the MLKL
  peak list, not on a deconvolution.
