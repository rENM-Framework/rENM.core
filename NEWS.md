# rENM.core 0.2.0.9000

- Added `check_species()`, which audits `data/_species.csv` for complete records (all columns except `COMMENT` populated) and, among complete records, validates that `EBD.RECORDS` and `GAP.RANGE` entries correspond exactly to directory names under `data/ebird` and `data/shapefiles`, respectively. Prints a console report and invisibly returns the annotated table along with the `ebird`/`shapefiles` directory names not yet referenced by any complete record.
- `get_species_info()` no longer requires or returns an `EBD.RANGE` column, matching the current `data/_species.csv` layout (`COMMON.NAME`, `SCIENTIFIC.NAME`, `ALPHA.CODE`, `EBD.RECORDS`, `GAP.RANGE`, `COMMENT`). The returned data frame now has columns `COMMON.NAME`, `SCIENTIFIC.NAME`, `EBD.RECORDS`, `GAP.RANGE`, and `COMMENT`.
- `get_species_info()` output now prints left-justified at the console, matching `show_species()`, via a new `print.renm_species_info()` S3 method. The returned object still behaves as a plain data frame for programmatic use (`$`, `[[`, subsetting, etc.).

# rENM.core 0.1.0

- Initial release.
- Added `rENM_project_dir()`, which resolves the rENM project root from an explicit argument, R option, or environment variable.
- Added `get_species_info()` to retrieve standardized metadata for a species by alpha code.
- Added `show_species()` to inspect the species metadata table for a project.
- Added `show_variables()` to inspect the environmental variables metadata table for a project.
