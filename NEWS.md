# SSGBM.VRI.BEM 1.0.0.9000 (hybrid-rrm-2026)

* Added out-of-core DuckDB spatial pipeline (`init_db`, `init_conn`, `filter_views_aoi`, `merge_vri_bem_duckdb`, `amend_large_polygons_duckdb`, `correct_small_lakes_duckdb`, `merge_geometry_duckdb`, `merge_fire_perimeters_duckdb`, `vribem_corrections_view`, `vri_bem_wetlands_corrections_view`, `vribem_beu_rules_update`, `calc_forest_age_class_duckdb`, `merge_unique_ecosystem_fields_duckdb`, `find_crown_area_dominant_values_duckdb`).
* Added optional PEM integration (`merge_vri_pem_duckdb`, `apply_pem_beu_duckdb`) with BEM fallback for non-forested units.
* Added single-pass 25m DEM + river-buffer terrain-bin architecture (`merge_elevation_duckdb`, `expand_vribem_to_terrain_cells_duckdb`, `apply_cell_group_terrain_rules_duckdb`, `merge_rrm_on_cells_duckdb`, `aggregate_rrm_cells_to_polygons_duckdb`, `write_rrm_rasters`).
* Implemented 2026 categorical terrain variables (`ELEV_BAND`, `ASPECT_CAT`, `SLOPE_CAT`) across both DuckDB and `sf` pipelines, replacing `ABOVE_ELEV_THOLD` and `SLOPE_MOD` in RRM lookups (and removing `Salmon` from bear RRM) while preserving `SLOPE_MOD` for upstream cliff and forested BEU rules.
* Added configurable `river_buffer_m` parameter (default `100` m; `NULL` for legacy whole-polygon river touch) restricting `SITE_M3A = 'a'` and flat (`< 10%` slope) riparian floodplain BEU reclassifications to 25m pixels inside the river buffer.
* Added `load_fdl_duckdb()` and `calc_rrm_species_ratings()` helpers and exported all workflow functions required for the simplified runner script `scripts/SkWERM_hybrid_25m_run_example.R`.

# SSGBM.VRI.BEM 0.2.3

* Address misassigned BEUs and structural stage 
* Added `calc_hem_fields`
* Added `create_hem_rasters`
* `create_unique_ecosystem_dt` now accept an existing csv to verify if it already covers all cases
* `merge_ccb_on_vri` now return intersection + difference
* Added `merge_salmon_on_vri`

# SSGBM.VRI.BEM 0.2.2

* added new argument `animal` to  `format_rrm_output` to handle moose data
* added change to rrm data in  `format_rrm_output` to handle moose data
* fix mean_slope calculation so that the result is in percentage (x100)


# SSGBM.VRI.BEM 0.2.1

* Added suffixes for rating variables
* New argument `animal` in `calc_capability_rating` to differentiate moose and bear
* Fix weighted average in `merge_rrm_on_vri` to handle missing decile or ratings


# SSGBM.VRI.BEM 0.2.0

* added `merge_rrm_on_vri` function
* added error message for incorrect input in rule file
* added `create_RRM_ecosystem_bear` function
* fix bug in creation of RRM so that we don't filter ecosystem that are not projections

# SSGBM.VRI.BEM 0.1.0

* added `update_beu_from_rule_dt` function

# SSGBM.VRI.BEM 0.0.2

* `read_vri`, `read_wetlands`, `read_rivers` and `read_ccb` functions will now fetch the information from the BC data catalog using the `bcdata` package when the `dsn` parameter is not provided. 

# SSGBM.VRI.BEM 0.0.1

* Create package
