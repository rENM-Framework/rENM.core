# rENM.core 0.2.0.9000

# rENM.core 0.2.0
* `get_species_info()` and `check_species()` read the v0.1.0 species-table
  schema as well as the current one. Both required a `COMMENT` column, which
  the datasets published on Zenodo for Framework v0.1.0 do not have, so both
  stopped with "Missing expected column(s) in species table: COMMENT" against
  either the example or the extended dataset. `get_species_info()` is called
  by `get_ebird_occurrences()`, the first step of the pipeline, so `rENM()`
  failed immediately rather than part way through. The changelog's claim that
  "Framework v0.2.0 runs against the v0.1.0 example and extended datasets"
  was not true.
  `COMMENT` is now optional and `get_species_info()` returns it blank when
  absent, so the result has the same five columns whichever schema the table
  uses. `check_species()` also measures completeness against the five columns
  that decide whether a species can run -- `COMMON.NAME`, `SCIENTIFIC.NAME`,
  `ALPHA.CODE`, `EBD.RECORDS`, `GAP.RANGE` -- rather than against every column
  present. On a current table those are the same columns and nothing changes;
  on a v0.1.0 table the old rule reported every row incomplete, because that
  schema carries `EBD.RANGE` and `rENM` columns which are empty in every row
  and an `SGCN.STATE` column empty in several, none of which the pipeline
  reads. The species table ships inside the dataset rather than with the
  software, so the reader has to accept both schemas for a v0.2.0 install to
  run v0.1.0 data at all.

- Added `check_species()`, which audits `data/_species.csv` for complete records (all columns except `COMMENT` populated) and, among complete records, validates that `EBD.RECORDS` and `GAP.RANGE` entries correspond exactly to directory names under `data/ebird` and `data/shapefiles`, respectively. Prints a console report and invisibly returns the annotated table along with the `ebird`/`shapefiles` directory names not yet referenced by any complete record.
- `get_species_info()` no longer requires or returns an `EBD.RANGE` column, matching the current `data/_species.csv` layout (`COMMON.NAME`, `SCIENTIFIC.NAME`, `ALPHA.CODE`, `EBD.RECORDS`, `GAP.RANGE`, `COMMENT`). The returned data frame now has columns `COMMON.NAME`, `SCIENTIFIC.NAME`, `EBD.RECORDS`, `GAP.RANGE`, and `COMMENT`.
- `get_species_info()` output now prints left-justified at the console, matching `show_species()`, via a new `print.renm_species_info()` S3 method. The returned object still behaves as a plain data frame for programmatic use (`$`, `[[`, subsetting, etc.).

# rENM.core 0.1.0

- Initial release.
- Added `rENM_project_dir()`, which resolves the rENM project root from an explicit argument, R option, or environment variable.
- Added `get_species_info()` to retrieve standardized metadata for a species by alpha code.
- Added `show_species()` to inspect the species metadata table for a project.
- Added `show_variables()` to inspect the environmental variables metadata table for a project.
