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

The package contains the summary and generation functions. The existing Excel
mock datasets and legacy generation scripts remain in the repository but are
not included in the installed package.

## Summarise and generate a custom mock

Load `mockFADN`, then pass a data frame of FADN records to
`h_summarise_fadn()`. Numeric columns are treated as continuous by default;
character, factor and logical columns are categorical. Supply numeric category
columns explicitly in `categorical`. Group columns are retained in the output
and their retained frequencies determine how many mock records are allocated
to each group. A farm identifier is required for disclosure checks, including
for cross-sections; `ID` is detected automatically when present.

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

`h_summarise_fadn()` applies these controls before returning its summary:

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
to `h_summarise_fadn()`, not the separate legacy export scripts.

## Coherent synthetic variables

Both cross-sections and panels draw continuous variables using aggregate
within-group rank correlations, rather than independent marginal draws.
Farm IDs are newly generated (`FARM_0001`, etc.), never sampled from real IDs.

For crop families, production and related quantities (`_PRQ`, `_SQ`, `_SV`,
`_TO`, `_FUV`) are linked automatically to the corresponding `_A` area (or
`_TA` when `_A` is absent). Include both variables in the summary and mock:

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
