# itapop 0.1.0

* Initial release of `{itapop}`.
* Provides resident population data for Italian municipalities from 2002 to
  2026 by sex, citizenship and single year of age, harmonized to the
  municipalities of 1 January 2026 (data release `v0.1.0-data`).
* Adds `get_itapop()` to load and aggregate data by municipality, province,
  region or Italy, and `download_itapop_data()` to load a single year with
  local caching.
* Adds `harmonize_codes()` and `municipality_crosswalk` to map historical
  ISTAT municipality codes from 1991 onward to 2026 municipalities, including
  the codes of the new Sardinian provinces (112 to 119) used by ISTAT from
  1 January 2026.
* `get_itapop()` sums single years of age into groups with `age_breaks`,
  returning an ordered `age_group` column.
* `get_itapop()` keeps only selected municipalities with `region`,
  `province` and `municipality`, which accept codes, names and province
  abbreviations, and are applied to each year before aggregation.
  `municipality` also accepts the new Sardinian codes used by ISTAT from
  1 January 2026.
* `municipality_code` includes ISTAT classifications of the 2026
  municipalities from SITUAS: `altitude_zone`, `altitude`, `area_km2`,
  `coastal`, `island`, `degurba` (degree of urbanisation 2021) and
  `inner_area` (SNAI inner areas 2020). Classes keep the official Italian
  labels.
* Includes scripts in `data-raw/` to rebuild all datasets from the ISTAT
  sources.
* Baranzate, Mappano and Misiliscemi, which were split off from other
  municipalities, have estimated counts for the years before they existed.
  These rows and the matching rows for their parent municipalities are flagged
  in the `estimated` column.
