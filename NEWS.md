# itapop 0.2.0

## New interface

* `get_itapop()` now takes a dataset object, created by an `istat_*()` function
  that also holds the options of that dataset. For example,
  `get_itapop(2024, by_citizenship = FALSE, by_age = FALSE)` becomes
  `get_itapop(istat_population(by = "sex"), years = 2024)`. Datasets return totals
  unless `by` asks for breakdowns, except that `istat_origin()` and
  `istat_marital_status()` keep countries and marital statuses.
* `download` replaces `force_download` and `overwrite`. Outdated and damaged files
  in the cache are recognised and downloaded again.
* `download_itapop()` replaces `download_itapop_data()`, and
  `clear_itapop_cache()` deletes the downloaded files.
* The column `resident_population_jan_1` is now `population_jan_1`.
* The tables `municipality_code`, `province_code` and `region_code` are now
  `municipalities`, `provinces` and `regions`.

## New data (release `v0.2.0-data`)

* `istat_balance()`: demographic balance, 2002-2025.
* `istat_origin()`: residents by country of citizenship or birth, 2002-2026, with the
  new table `countries`.
* `istat_marital_status()`: residents by marital status, sex and age, 2019-2026.
* `istat_households()`: households and institutional households, 2019-2025.
* The 2026 population uses the figures released by ISTAT on 17 December 2026, which
  replaced the earlier estimate.
* `municipalities` includes ISTAT classifications from SITUAS: `altitude_zone`,
  `altitude`, `area_km2`, `coastal`, `island`, `degurba` (degree of urbanisation
  2021) and `inner_area` (SNAI inner areas 2020), with the official Italian labels.

## Other changes

* `age_breaks` sums single years of age into groups.
* `region`, `province` and `municipality` in `get_itapop()` keep only the selected
  areas. They accept codes, names and province abbreviations.
* `harmonize_codes()` and `municipality_crosswalk` include the codes of the new
  Sardinian provinces (112 to 119), used by ISTAT from 1 January 2026.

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
