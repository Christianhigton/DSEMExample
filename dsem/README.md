# dsem jamovi module

This package contains a jamovi module called `dsem` for dynamic structural equation modelling of intensive longitudinal data.

## What is included

- `jamovi/dsem.a.yaml`
- `jamovi/dsem.u.yaml`
- `jamovi/dsem.r.yaml`
- `R/dsem.b.R`
- `R/dsem.h.R`
- `inst/extdata/dsem_sample_long.csv`
- `inst/assets/mermaid.min.js`

## Build the module

From the package root:

```r
jmvtools::prepare("path/to/dsem", home = "C:/Program Files/jamovi 2.6.44.0")
```

For the current Windows jamovi 2.6 build, `jmvtools::install()` may fail because the bundled compiler still tries a legacy `--install` flag. The working build path used here is the local compiler invocation in `tools/jamovi-compiler`, which produces:

- `../dsem_0.1.0.jmo`

## Install into jamovi

Use jamovi's sideload flow:

1. Open jamovi.
2. Open the modules/library panel.
3. Choose the local module install option.
4. Select `dsem_0.1.0.jmo`.

## Runtime test

The package includes a direct R-side smoke test:

```r
source("test_runtime.R")
```

This installs and runs the generated analysis against the bundled sample data and confirms that:

- fit measures are returned
- autoregressive and cross-lagged tables populate
- random intercept summaries populate
- Mermaid code is generated

## Example data

Generate the bundled long-format example data from the package root:

```r
source("data-raw/generate_example_data.R")
```

This writes:

- `inst/extdata/dsem_sample_long.csv`

The example contains 50 participants, 30 time points, and the variables:

- `id`
- `time`
- `phq2`
- `socialMedia`
