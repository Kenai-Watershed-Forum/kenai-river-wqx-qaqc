# format_wqx.R
#
# Applies all lookup table joins (coordinates, result sample fraction, detection
# condition, preservative, container), constructs WQX-formatted column names,
# builds Activity IDs, saves dat_raw for downstream QA/QC use, and writes the
# provisional WQX intermediate CSV.
#
# Requires in global env:
#   dat         -- standardized field results (see dat column contract in AGENTS.md); may also
#                  carry qc_status and qc_fail_reason from assign_qc_status()
#   cfg         -- list with keys: templates_dir, wqx_template_file, wqx_intermediate_path,
#                  activity_media_name, activity_media_subdivision_name, thermal_preservative,
#                  activity_depth_measure, activity_depth_unit, activity_relative_depth_name
#   year        -- integer data year (also used for Activity ID)
#   spring_sample_date -- character "M/D/YYYY"
#
# Produces in global env:
#   dat      (WQX-formatted columns, reduced to template column set; raw cols restored)
#   dat_raw  (pre-WQX snapshot with original column names for downstream QA/QC)
#   all_dat  (full-width WQX-formatted dat before column reduction)
#
# Also writes:
#   cfg$wqx_intermediate_path  (provisional WQX CSV, not yet flagged)


############### Miscellaneous Steps for Overall Field Results Dataframe #################

############ a.) filter out lab blanks and positive lab controls ##################
# (Already filtered upstream in Part A -- this is a safety note only)
# dat <- dat |>
#   filter(!sample_condition %in% c("Lab Blank","Positive Control"))


# Row key carried to the intermediate CSV so QC results trace back to dat rows.
# qc_status and qc_fail_reason (assign_qc_status()) ride along the same way.
if (!"dat_row" %in% names(dat)) dat$dat_row <- seq_len(nrow(dat))


############ b.) match latitude and longitude coordinates to sites ##################
# reference/baseline_sites.csv is the single source of site coordinates: the locations and
# coordinates registered in CDX. Results are submitted under them (new locations would need a
# re-approved QAPP). Places actually sampled that differ are recorded in
# year_files/sampled_locations.csv and reported in qaqc.qmd Q28; they are never uploaded.
registered_sites <- utils::read.csv(here::here("reference/baseline_sites.csv"),
                                    colClasses = "character") |>
  transmute(monitoring_location_id = sub("^KENAI_WQX-", "", MonitoringLocationIdentifier),
            reg_latitude = as.numeric(latitude), reg_longitude = as.numeric(longitude))
unregistered <- setdiff(unique(as.character(dat$monitoring_location_id)),
                        registered_sites$monitoring_location_id)
if (length(unregistered) > 0) {
  stop("format_wqx: location(s) not in reference/baseline_sites.csv (registered CDX sites): ",
       paste(unregistered, collapse = ", "), call. = FALSE)
}
dat <- dat |>
  mutate(monitoring_location_id = as.character(monitoring_location_id)) |>
  left_join(registered_sites, by = "monitoring_location_id") |>
  mutate(latitude = reg_latitude, longitude = reg_longitude) |>
  select(-reg_latitude, -reg_longitude)

# Site code (KBL_*) prefixes every Activity ID. The `adec_site_names` column
# `MonitoringLocationIdentifier` holds this code, not a WQP identifier.
site_codes <- read_excel(
  file.path(cfg$templates_dir, "wqx_template_matching_table.xlsx"),
  sheet = "adec_site_names"
) |>
  remove_empty() |>
  transmute(monitoring_location_id = as.character(monitoring_location_id),
            site_code = MonitoringLocationIdentifier)
dat <- left_join(dat, site_codes, by = "monitoring_location_id")
rm(site_codes)


############ c.) assign "result sample fraction" (e.g. filtered, dissolved, etc.) ############
# If Part A already set result_sample_fraction (e.g., to distinguish dissolved from total
# for EP200.8), preserve those values and use the lookup table only as a fallback.
rsf_part_a <- dat[["result_sample_fraction"]]

result_sample_fraction_lkp <- read_excel(
  file.path(cfg$templates_dir, "wqx_template_matching_table.xlsx"),
  sheet = "result_sample_fraction"
) |>
  filter(!is.na(analytical_method)) |>
  select(-description) |>
  rename(rsf_lookup = result_sample_fraction)

# Drop any existing result_sample_fraction before join to avoid column conflict
dat[["result_sample_fraction"]] <- NULL
dat <- left_join(dat, result_sample_fraction_lkp)

# Restore Part A values where present; fall back to lookup table otherwise
dat <- dat |>
  mutate(result_sample_fraction = dplyr::coalesce(rsf_part_a, rsf_lookup)) |>
  select(-rsf_lookup)

# TSS and FC overrides (applied after lookup and Part A values are reconciled):
# - TSS (SM 2540-D): "Suspended"
# - Fecal Coliform (9222D): "None"
dat <- dat |>
  mutate(result_sample_fraction = case_when(
    grepl("2540", analytical_method, ignore.case = TRUE) ~ "Suspended",
    grepl("9222", analytical_method, ignore.case = TRUE) ~ "None",
    TRUE ~ result_sample_fraction
  ))

rm(rsf_part_a, result_sample_fraction_lkp)


############ d.) assign "result detection condition" ##############
# Left join approach was unreliable; define programmatically instead.
dat <- dat |>
  mutate(result_detection_condition = case_when(
    resultflag == "U" | resultflag == "ND" ~ "Not Detected",
    resultflag == "J"                       ~ "Present Below Quantification Limit"
  ))


############ e.) assign chemical preservative type ################
chemical_preservative <- read_excel(
  file.path(cfg$templates_dir, "wqx_template_matching_table.xlsx"),
  sheet = "chemical_preservative"
) |>
  filter(!is.na(preservative)) |>
  select(-description)
dat <- left_join(dat, chemical_preservative)


############ f.) assign bottle type and color ######################
bottle_type_color <- read_excel(
  file.path(cfg$templates_dir, "wqx_template_matching_table.xlsx"),
  sheet = "sample_container_type_color"
) |>
  select(-description) |>
  filter(!is.na(sample_container_type))
dat <- left_join(dat, bottle_type_color)

rm(site_coords, result_sample_fraction, chemical_preservative, bottle_type_color)

# In-situ methods (YSI/Hach meters) have no container or preservative; their lookup
# misses are intentional and thermal preservative is blanked below.
in_situ_methods <- read.csv(file.path(cfg$templates_dir, "in_situ_methods.csv"),
                            colClasses = "character")$analytical_method


############ g.) assign "Statistical Base Code" column ##############
dat <- dat |>
  mutate(stat_base_code = case_when(
    analyte == "Fecal Coliform" ~ "Count"
  ))


########### h.) "Activity ID" code shortening ######################
# Activity ID = concatenation of site code (KBL_*), date, analyte abbreviation,
# and (if present) sample_condition. Max 55 characters. This is the final form
# uploaded to CDX (no KENAI_WQX- prefix; WQX Web adds it). generate_cdx_export.R
# uses it unchanged and check_cdx_ids() validates it.

## a.) analyte abbreviations
# Abbreviations are manually assigned in "analytes_list_manual_edit.csv"
analyte_abbrev <- read.csv(file.path(cfg$templates_dir, "analytes_list_manual_edit.csv"))
# wqx_characteristic_name is the EPA WQX domain-list name written to the upload (checked in Q33);
# `analyte` keeps the project name used in reports and Activity IDs.
analyte_abbrev <- analyte_abbrev |> select(analyte, analyte_abbreviation, wqx_characteristic_name)

# An analyte without an abbreviation would produce a broken Activity ID
new_analytes <- setdiff(unique(dat$analyte), analyte_abbrev$analyte)
if (length(new_analytes) > 0) {
  stop("format_wqx: no abbreviation in analytes_list_manual_edit.csv for: ",
       paste(new_analytes, collapse = ", "), call. = FALSE)
}
# A blank WQX name would upload an empty Characteristic Name
no_wqx_name <- analyte_abbrev |> filter(analyte %in% dat$analyte, is.na(wqx_characteristic_name) | wqx_characteristic_name == "")
if (nrow(no_wqx_name) > 0) {
  stop("format_wqx: no wqx_characteristic_name in analytes_list_manual_edit.csv for: ",
       paste(no_wqx_name$analyte, collapse = ", "), call. = FALSE)
}
dat <- dat |> left_join(analyte_abbrev, by = "analyte")

## b.) sample_condition abbreviations
source(here::here("functions/activity_coding.R"))
dat <- dat |> mutate(sample_condition_abbrv = condition_abbrev(sample_condition))

############ i.) prepare final WQX column format ###############################
# Create column structure from the WQX template. Column names must match exactly.
# Save raw-column-name dat before WQX renaming so downstream QA/QC chunks
# (which expect original column names like analyte, collect_date, etc.) work correctly.
dat_raw <- dat

dat <- dat |>
  mutate(
    `Monitoring Location ID`              = monitoring_location_id,
    `Activity Media Name`                 = cfg$activity_media_name,
    `Activity Media Subdivision Name`     = cfg$activity_media_subdivision_name,
    # create Activity ID conditionally on sample_condition presence
    `Activity ID` = case_when(
      is.na(sample_condition) ~ paste0(site_code, "-",
                                        collect_date, "-", analyte_abbreviation),
      !is.na(sample_condition) ~ paste0(site_code, "-",
                                         collect_date, "-", analyte_abbreviation,
                                         "-", sample_condition_abbrv)
    ),
    `Activity Start Date`                 = collect_date,
    `Activity Start Time`                 = collect_time,
    `Activity End Date`                   = "",
    `Activity End Time`                   = "",
    `Activity Latitude`                   = latitude,
    `Activity Longitude`                  = longitude,
    `Activity Source Map Scale`           = "",
    `Activity Type`                       = activity_type(sample_condition, sample_type),
    # All samples are surface grab samples taken just below the surface; values from config.yml wqx:
    `Activity Depth/Height Measure`       = cfg$activity_depth_measure,
    `Activity Depth/Height Unit`          = cfg$activity_depth_unit,
    `Activity Top Depth/Height Measure`   = "",
    `Activity Top Depth/Height Unit`      = "",
    `Activity Bottom Depth/Height Measure` = "",
    `Activity Bottom Depth/Height Unit`   = "",
    `Activity Relative Depth Name`        = cfg$activity_relative_depth_name,
    `Activity Comment`                    = note,
    `Characteristic Name`                 = wqx_characteristic_name,
    `Result Analytical Method ID`         = epa_analysis_id,
    `Result Analytical Method Context`    = context_code,
    `Method Speciation`                   = "",
    # Non-detects upload with a blank value; the detection condition and limits carry the information.
    # (SGS delivers 0 for non-detects; SWWTP delivers blank.)
    `Result Value`                        = if_else(result_detection_condition %in% "Not Detected", NA_real_, result),
    `Result Unit`                         = units,
    `Result Qualifier`                    = resultflag,
    `Result Weight Basis`                 = "Sampled",
    `Statistical Base Code`               = stat_base_code,
    `Result Sample Fraction`              = result_sample_fraction,
    `Result Value Type`                   = "Actual",
    `Result Comment`                      = "",
    `Sample Collection Method ID`         = "",
    `Equipment ID`                        = if_else(analytical_method %in% in_situ_methods, "Probe/Sensor", "Water Bottle"),
    `Result Detection Condition`          = result_detection_condition,
    `Result Detection Limit Type 1`       = cfg$loq_limit_type,
    `Result Detection Limit Value 1`      = loq,
    `Result Detection Limit Unit 1`       = units,
    # dl = lab detection limit (SGS DL) = WQX method detection level; lod is not exported.
    # Type 2 and its unit are blank when dl is NA (WQX requires a value with a type).
    `Result Detection Limit Type 2`       = if_else(is.na(dl), NA_character_, cfg$mdl_limit_type),
    `Result Detection Limit Value 2`      = dl,
    `Result Detection Limit Unit 2`       = if_else(is.na(dl), NA_character_, units),
    `Laboratory Accreditation Indicator`  = "",
    `Laboratory Name`                     = lab_name,
    `Laboratory Sample ID`                = lab_sample,
    `Analysis Start Date`                 = run_date,
    `Analysis Start Time`                 = run_time,
    `Biological Intent`                   = "",
    `Subject Taxonomic Name`              = "",
    `Thermal Preservative`                = if_else(analytical_method %in% in_situ_methods, "", cfg$thermal_preservative),
    `Sample Container Type`               = sample_container_type,
    `Sample Container Color`              = sample_container_color,
    `Chemical Preservative`               = preservative,
    .keep = "unused"
  )

# Save a full-width copy before reducing to template columns (used in QA/QC analyses)
all_dat <- dat

# A lookup join that multiplies rows would break the dat_row key
if (anyDuplicated(dat$dat_row) > 0) {
  stop("format_wqx: a lookup join duplicated dat rows (dat_row not unique)", call. = FALSE)
}

# Reduce to just those columns listed in the WQX template (plus the QC key columns)
wqx_colnames <- read_excel(cfg$wqx_template_file,
                             sheet = "KWF Baseline AWQMS Template") |>
  colnames()
dat <- dat |> select(one_of(wqx_colnames), any_of(c("dat_row", "qc_status", "qc_fail_reason")))

# Export provisional WQX-formatted results
write.csv(dat, cfg$wqx_intermediate_path, row.names = FALSE)

# Restore dat with raw column names so downstream QA/QC chunks work correctly.
dat <- dat_raw
rm(dat_raw)
