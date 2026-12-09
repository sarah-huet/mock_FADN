# mock_FADN
Functions to create mock data from FADN

## Installation

Install the package from GitHub with [pak](https://pak.r-lib.org/):

```r
pak::pak("sarah-huet/mock_FADN")
library(mockFADN)
```

The GitHub installation requires these package files to be committed and
pushed to the repository.

The installed package contains the summary and generation functions. The
repository also contains scripts for rebuilding the archived EU-FADN and
French-RICA mock workbooks; those scripts and workbooks are not included in the
installed package.

## Rebuild the archived EU and French mocks

Run the scripts from the repository root. By default, `mock_data.R` rebuilds
both formats and writes the workbooks to `data/mock_FADN_EU/` (one workbook
per country and year) and `data/mock_FADN_FRA/` (one folder per year and one
workbook per RICA table: `rica`, `veg`, `ani` and `pan`). To run only one
format, set `MOCK_FORMAT` to `EU` or `FRA` before sourcing the script:

```r
Sys.setenv(MOCK_FORMAT = "FRA")
source("scripts/mock_data.R")
```

The reusable package functions stay in `R/helpers.R` so that `mockFADN` can
still be built and installed. `scripts/helpers.R` is the script entry-point
and sources the package helper implementation.

The script uses the descriptive-statistics workbooks in `data/` as inputs:
`EU_FADN_2016_2018_desc_stats.xlsx` and `French_FADN_desc_stats.xlsx`. It
preserves the original EU flat format and the French multi-table format; it
does not convert French variable names or tables into the EU schema. The
generation seed is fixed at 42.

These descriptive-statistics workbooks are used as supplied; this repository
does not contain the source microdata or the extraction workflow needed to
recalculate them. Keep these input files alongside the scripts when cloning or
distributing the repository if you need to rebuild the mock workbooks.

The RICA conversion and aggregation uses
[`FADN2Footprint`](https://github.com/sarah-huet/FADN2Footprint): its
`h_stack_yearly_tables()` stacks the four annual RICA tables,
`h_read_dictionary()` reads the French-to-EU conversion dictionary, and
`h_pivot_national_fadn()` applies that dictionary to aggregate/pivot the
tables into one farm-year EU-format table. This converted table is used to
select farms that pass `infer_practices()`; the exported French mocks remain
in the original `rica`, `veg`, `ani` and `pan` tables and are not converted
to the EU layout.

The generation script also needs
`data/mock_dependence_stats_EU_17_21.RData` and `FADN2Footprint` with its
`dict_FADN` dataset. The dependence file is expected to be present in `data/`;
it can be regenerated only when the confidential source files are available
at `data_raw/raw_FADN_EU_17_21.RData` and `data_raw/FADN_EU_16_18.RData`, by
running `Rscript scripts/mock_data_dependence_stats.R`. Those raw files are
not distributed.

The French conversion workbook is currently kept in the
`FADN2Footprint` source repository's `vignettes/` directory, not in the
installed package. Install the package and clone its repository if needed:

```r
pak::pak("sarah-huet/FADN2Footprint")
Sys.setenv(
  FADN_CONVERSION_DICTIONARY =
    "../FADN2Footprint/vignettes/dictionary_conversion_filled_FRA.xlsx"
)
```

By default, the script looks for a sibling clone at
`../FADN2Footprint/vignettes/dictionary_conversion_filled_FRA.xlsx`, then
for the same file under this repository's `vignettes/`. Otherwise set
`FADN_CONVERSION_DICTIONARY` to its full path before sourcing
`scripts/mock_data.R`.

The two descriptive-statistics workbooks are aggregate inputs, not enough to
reconstruct the confidential microdata or the dependence parameters. Thus,
the scripts reproduce the archived mock workbooks only when the same
statistics, dependence file, conversion dictionary, package versions and
inference workflow are available. With different or missing inputs, the seed
still makes a run deterministic, but it does not make the resulting rows
identical to the archived workbooks. The scripts overwrite workbooks at their
expected output paths but no longer delete other `.xlsx` files from those
folders.

## Summarise and generate a custom mock

Load `mockFADN`, then pass a data frame of FADN records to
`h_summarise_fadn()`. Numeric columns are treated as continuous by default;
character, factor and logical columns are categorical. Supply numeric category
columns explicitly in `categorical`. Group columns are retained in the output
and their retained frequencies determine how many mock records are allocated
to each group. For mock generation, a farm identifier is required for
disclosure checks, including for cross-sections; `ID` is detected
automatically when present.

### Observed descriptive statistics

For ordinary descriptive statistics, without an identifier or a panel:

```r
stats <- h_summarise_fadn(real_fadn, group_cols = c("COUNTRY", "YEAR"),
                          descriptive_only = TRUE)
stats$continuous_stats
stats$categorical_stats
```

Continuous statistics include the observed minimum, quartiles, maximum, mean,
standard deviation, nonzero share and number of finite observations.
Non-finite numeric values are excluded and counted in `missing_rate`.
Categorical statistics include counts and an `NA` level for missing values.
Groups are optional and can include missing values. No correlations or panel
statistics are calculated.

**These results have no disclosure controls**, can contain rare labels or
observed extremes, and must not be shared without the data provider's approval.
The function emits a warning and returns a plain list that cannot be passed to
`h_generate_mock_fadn()`. Use the default mode below for mock generation.

### Summary for mock generation

For mock-ready statistics without between-variable correlations, use
`compute_correlations = FALSE`:

```r
fadn_stats <- h_summarise_fadn(real_fadn, compute_correlations = FALSE)
```

This skips the quadratic correlation matrix and its calculations. Mock
generation then draws continuous variables independently within each group
unless a separate dependence model is supplied; group differences and area
links can still produce relationships.
If `year_col` is supplied, panel retention and temporal dependence are still
estimated. Correlations remain enabled by default. For wide datasets, also
select only the variables needed for the mock.

For representative country-by-year cross-sections, include both columns in
`group_cols`:

```r
fadn_summary <- h_summarise_fadn(
  real_fadn,
  variables = c("SE025", "ORGANIC"),
  categorical = "ORGANIC",
  group_cols = c("COUNTRY", "YEAR"),
  id_col = "ID",
  year_col = "YEAR",
  min_farms = 3
)
mock_cross_section <- h_generate_mock_fadn(
  fadn_summary,
  n = 1000,
  seed = 42
)
```

For a rotating panel, summarise with the farm and year columns but use only
time-invariant strata (for example, `COUNTRY`) in `group_cols`. The years in
the source data are used by default; panel retention, continuous-variable
autocorrelation and categorical persistence are estimated from observed
farm-year transitions.

```r
panel_summary <- h_summarise_fadn(
  real_fadn,
  variables = c("SE025", "ORGANIC"),
  categorical = "ORGANIC",
  group_cols = "COUNTRY",
  id_col = "ID",
  year_col = "YEAR"
)
mock_panel <- h_generate_mock_fadn(
  panel_summary,
  n = 1000,
  panel = TRUE,
  years = 2010:2020,
  seed = 42
)
```

Panel output is a flat data frame with one row per farm-year and generated
`ID`/`YEAR` columns, matching the EU mock files in `data/mock_FADN_EU`.
Cross-sections may group by `YEAR` to preserve the retained country-year
composition. To include every retained group, the requested `n` must be at
least the number of positive-weight groups. The generated panel reproduces
marginal distributions and persistence, not a causal treatment effect.

## Confidentiality controls

In its default mode, `h_summarise_fadn()` applies these controls before
returning its summary; they do not apply with `descriptive_only = TRUE`:

- Farm IDs are used locally to count **distinct farms**, never exported as
  values. Known ID-named columns are excluded automatically and cannot be
  selected or grouped. Explicitly select `variables` to exclude other
  identifiers, addresses, free text or sensitive classification columns.
- Groups with fewer than `min_farms` distinct farms are removed (minimum and
  default: 3). If the removed farms together number fewer than this threshold,
  an additional group is removed to avoid revealing the small residual by
  subtraction. No summary is returned if no groups remain.
- Continuous distributions require enough distinct farms among observed,
  missing, zero and nonzero subsets whenever those subsets exist. Unsafe
  distributions are suppressed in full. Observed minima, maxima and quartiles
  are not released: sampling uses mean/SD-based bounds (zero lower bound for
  nonnegative variables, otherwise mean minus three SD; upper bound mean plus
  three SD), so these are **not observed extrema**.
- Categorical distributions are suppressed in full if any observed level or
  missingness subset is too small. Rare labels are not included in the output.
  Suppressed variables generate `NA` within the affected group; warnings report
  suppression without exposing the values or small counts.
- Correlations and panel transitions also require sufficient distinct-farm
  support. Unsupported correlations use independence; unsupported temporal
  parameters are omitted (`NA`) and generation uses its default dynamics.
  Sparse panel-year counts cause an error rather than releasing those years.
  All counts and default sample sizes refer only to retained groups.

These are statistical disclosure controls, **not a guarantee of anonymity or
differential privacy**. Three farms may not be sufficient under your data
provider's rules. Dominant contributors, external knowledge, intersections of
different categorical variables, and comparisons across overlapping releases
can still disclose information. Use a higher threshold where required and obtain
the data provider's approval before publishing; do not treat successful
execution as clearance for an unedited public release. The controls above apply
to the default mode of `h_summarise_fadn()`, not descriptive-only mode or the
separate legacy export scripts.

## Coherent synthetic variables

By default, both cross-sections and panels draw continuous variables using
aggregate within-group rank correlations, rather than independent marginal draws.
Farm IDs are newly generated (`FARM_0001`, etc.), never sampled from real IDs.

For crop families, production and related quantities (`_PRQ`, `_SQ`, `_SV`,
`_TO`, `_FUV`) are linked automatically to the corresponding `_A` area (or
`_TA` when `_A` is not selected), provided both are selected as continuous
variables. When the area is not selected, the quantity is generated without
an area constraint. To enforce the link, include both in the summary and mock:

```r
wheat_summary <- h_summarise_fadn(
  real_fadn,
  variables = c("CWHTC_A", "CWHTC_PRQ"),
  group_cols = "COUNTRY",
  id_col = "ID"
)
wheat_mock <- h_generate_mock_fadn(wheat_summary, n = 1000)
```

Non-positive area forces non-missing linked quantities to zero; missing or
suppressed area forces them to `NA`. Suppressed quantities remain `NA`.
Thus positive wheat production requires positive wheat
area. This enforcement can change the marginal production mean. Custom names
can use `area_links = c(wheat_output = "wheat_area")` in the summary call.
These constraints do not imply that all accounting identities, yields or
categorical relationships are reproduced.

After installing the package, run the dependency-free synthetic regression
tests from the repository root with `Rscript tests/test_helpers.R`.
