# itapop 0.2.0

## Breaking changes and revised interface

* `get_itapop()` now accepts a dataset object produced by an `istat_*()`
  constructor that carries dataset-specific options. For example,
  `get_itapop(2024, by_citizenship = FALSE, by_age = FALSE)` becomes
  `get_itapop(istat_population(by = "sex"), years = 2024)`. Datasets return
  totals unless `by` requests specific breakdowns, except `istat_origin()` and
  `istat_marital_status()`, which keep countries and marital statuses by
  default.
* `download` replaces `force_download` and `overwrite`. Cached files that are
  outdated or damaged are detected and downloaded again.
* `download_itapop()` replaces `download_itapop_data()`, and
  `clear_itapop_cache()` deletes all cached data files.
* The column `resident_population_jan_1` has been renamed to `population_jan_1`.
* The lookup tables `municipality_code`, `province_code` and `region_code` have
  been renamed to `municipalities`, `provinces` and `regions`.

## New datasets and updated data (release `v0.2.0-data`)

* Added `istat_balance()` for the annual demographic balance (2002-2025).
* Added `istat_origin()` for residents by country of citizenship or birth
  (2002-2026), accompanied by the `countries` lookup table. The column `incomplete`
  marks the municipalities that are missing from the source (Castegnero and Nanto in
  2026) or have unreliable figures (four municipalities in 2019), and the totals that
  contain them.
* Added `istat_marital_status()` for residents by marital status, sex and age
  (2019-2026).
* Added `istat_households()` for households and institutional households
  (2019-2025).
* Added `istat_education()` for residents by educational attainment, sex and age
  group (2018-2025), and `istat_employment()` for residents by activity status, sex
  and age group (2018-2019 and 2021-2025), from the permanent census.
* Added `istat_fragility()` for residents by class of the ISTAT municipal fragility
  index (2021-2023, or 2018, 2019, 2021 and 2022 in the series with base 2018), with the
  value of the index recomputed from its 12 indicators.
* Added `mef_income()` for taxpayers and income by income class or source
  (2002-2024), from the tax returns published by the Ministry of Economy and Finance.
  The column `incomplete` marks sums that leave out values hidden for confidentiality.
  Each amount comes with the number of taxpayers who have it (`total_income_taxpayers`,
  `taxable_income_taxpayers` and `net_tax_taxpayers`), which gives the averages
  published by the MEF. From 2023 the income classes have the category `"undisclosed"`,
  with the taxpayers and the income of the classes hidden by the source, so that the
  categories add up to `total_income`.
* Added `eligendo_elections()` for votes by party, list and candidate and for turnout in
  the elections of the Chamber and the Senate (2006-2022), of the European Parliament
  (2004-2024) and of the regions (1995-2025), with the lookup tables `parties` and
  `election_lists`. In 2018 and 2022 the votes given only to the candidate of a
  single-member district are shared out among the lists of the candidate, as in the
  official results.
* Updated the 2026 population figures to the ISTAT release of 17 December 2026,
  replacing the earlier estimate.
* Added ISTAT SITUAS classifications to `municipalities`: `altitude_zone`,
  `altitude`, `area_km2`, `coastal`, `island`, `degurba` (degree of
  urbanisation 2021) and `inner_area` (SNAI inner areas 2020), using the
  official Italian labels.

## Additional features

* Added the full attribution of the ISTAT data (CC BY 4.0), with the list of sources
  and changes, in `inst/COPYRIGHTS`, `?itapop` and the README.
* Added a vignette with a guide to the main functions and five worked questions.
* Added `age_breaks` to aggregate single years of age into custom age groups.
* Added `region`, `province` and `municipality` filters to `get_itapop()`,
  accepting codes, names and two-letter province abbreviations. Names are accepted
  without accents, hyphens or apostrophes, together with a few common variants such
  as "Reggio Emilia", and codes can also be strings, such as "015146". `province` and
  `region` resolve municipality names shared across provinces, such as Castro.
* `get_itapop()` gives a message when a filter on `municipality` selects only some of
  the municipalities of a split and the result is above municipality level, because
  the figures are then estimated or refer to the boundaries before the split.
* Options changed after a dataset object is created are checked as in its constructor.
* `municipalities` has the names of 1 January 2026 (Murisengo Monferrato,
  Tripi - Abakainon, Jonadi).
* Added the codes of the new Sardinian provinces (112 to 119), in use by ISTAT
  from 1 January 2026, to `harmonize_codes()` and `municipality_crosswalk`.

# itapop 0.1.0

* Initial release of `{itapop}`.
* Provides resident population data for Italian municipalities from 2002 to
  2026 by sex, citizenship and single year of age, harmonized to the
  municipalities of 1 January 2026 (data release `v0.1.0-data`).
* Adds `get_itapop()` to load and aggregate data by municipality, province,
  region or Italy, and `download_itapop_data()` to load a single year with
  local caching.
* Adds `harmonize_codes()` and `municipality_crosswalk` to map historical
  ISTAT municipality codes from 1991 onward to 2026 municipalities.
* Includes scripts in `data-raw/` to rebuild all datasets from the ISTAT
  sources.
* Baranzate, Mappano and Misiliscemi, which were split off from other
  municipalities, have estimated counts for the years before they existed.
  These rows and the matching rows for their parent municipalities are flagged
  in the `estimated` column.
