# generate_cdx_export.R
#
# Finalizes results_activities.csv for CDX upload by:
#   - Assigning Result Status ID (Accepted/Rejected) from qc_status; QCF qualifier and QC FAIL comment on Rejected rows
#   - Reformatting columns to match CDX import configuration
#   - Writing results_activities.csv, project.csv, and station.csv
# 
# This script reads export_dat from the global environment. The results file carries no time
# zone columns: the WQX Web import configuration adds Activity Start and Analysis Start Time
# Zone as constants (config.yml cdx: import_config_time_zone), and Q32 checks that every
# date falls in that zone.
#
# Monitoring Location ID and Activity ID are NOT rebuilt here: format_wqx.R builds
# them in their final upload form (bare numeric location ID; Activity ID starting
# with the KBL_* site code). check_cdx_ids() validates them before any ID-bearing
# file is written.
#
# REVIEW: This script contains a filter that excludes Phosphorus results from
# EPA Method 200.8. This filter was valid for 2021 because Method 200.8 was not
# in the QAPP for phosphorus that year. Confirm whether this filter applies to
# the current year before running. If not needed, comment it out.
#
# Requires in global env:
#   export_dat  (from apply_qaqc_flags.R, refreshed in Q32 timezone chunk)
#   cfg         -- list with keys:
#     cfg$templates_dir      (for wqx_template_matching_table.xlsx and analytes_list_manual_edit.csv)
#     cfg$wqx_template_file  (for WQX column order)
#
# Produces: nothing in the global env when sourced with local = new.env() (as qaqc.qmd does);
# all output is written to disk
#
# Writes:
#   output/cdx/results_activities.csv
#   output/cdx/project.csv
#   output/cdx/station.csv


source(here::here("functions/check_cdx_ids.R"))
source(here::here("functions/check_cdx_fractions.R"))

# ── Results and Activities ──────────────────────────────────────────────────────

# Result Status ID is only Accepted or Rejected (QC pass or fail). Rejected results are
# still uploaded and stay public: the failure is carried in Result Qualifier (project code
# QCF, appended to the lab flag) and in Result Comment ("QC FAIL: <reason>").
# "=" is not a lab qualifier, so a Rejected row with "=" gets QCF alone.
# UNVERIFIED: whether WQX accepts QCF in Result Qualifier (needs a trial import).
if (!all(c("qc_status", "qc_fail_reason") %in% names(export_dat)) ||
    !all(export_dat$qc_status %in% c("Accepted", "Rejected"))) {
  stop("generate_cdx_export: export_dat needs qc_status (Accepted/Rejected) and ",
       "qc_fail_reason; run apply_qaqc_flags.R first.", call. = FALSE)
}
export_dat <- export_dat |>
  mutate(
    `Result Status ID` = qc_status,
    result_qualifier = case_when(
      qc_status != "Rejected" ~ as.character(result_qualifier),
      is.na(result_qualifier) | result_qualifier %in% c("", "=") ~ "QCF",
      TRUE ~ paste0(result_qualifier, ", QCF")
    ),
    # Result Comment holds up to 4000 characters
    result_comment = if_else(
      qc_status == "Rejected",
      substr(paste0("QC FAIL: ", qc_fail_reason), 1, 4000),
      as.character(result_comment))
  )

# REVIEW: Exclude Phosphorus results from EPA Method 200.8 (Dissolved Metals by ICP/MS).
# This method was not part of the 2021 QAPP; only Total Phosphorus via SM21 4500-P-E
# was planned and approved. These results are retained in the flagged intermediate
# file but are not submitted to CDX.
# Confirm this applies for the current year before keeping this filter.
export_dat <- export_dat |>
  filter(!(characteristic_name == "Phosphorus" & result_analytical_method_id == "200.8"))

# Valid site IDs and codes come from the adec_site_names sheet
known_sites <- read_excel(
  file.path(cfg$templates_dir, "wqx_template_matching_table.xlsx"),
  sheet = "adec_site_names"
) |>
  remove_empty() |>
  transmute(monitoring_location_id = as.character(monitoring_location_id),
            site_code = MonitoringLocationIdentifier)

# Finalize column structure to match CDX import configuration
export_dat <- export_dat |>
  mutate(
    `Project ID`                           = config$cdx$project_id,
    # Defensive strip; check_cdx_ids() still stops on any leftover prefix elsewhere
    `Monitoring Location ID`               = sub("^KENAI_WQX-", "", as.character(monitoring_location_id)),
    `Activity Media Name`                  = activity_media_name,
    `Activity Media Subdivision Name`      = activity_media_subdivision_name,
    `Activity ID`                          = activity_id,
    `Activity Start Date`                  = activity_start_date,
    `Activity Start Time`                  = activity_start_time,
    `Activity End Date`                    = activity_end_date,
    `Activity End Time`                    = activity_end_time,
    `Activity Latitude`                    = activity_latitude,
    `Activity Longitude`                   = activity_longitude,
    `Activity Source Map Scale`            = activity_source_map_scale,
    `Activity Type`                        = activity_type,
    `Activity Depth/Height Measure`        = activity_depth_height_measure,
    `Activity Depth/Height Unit`           = activity_depth_height_unit,
    `Activity Top Depth/Height Measure`    = activity_top_depth_height_measure,
    `Activity Top Depth/Height Unit`       = activity_top_depth_height_unit,
    `Activity Bottom Depth/Height Measure` = activity_bottom_depth_height_measure,
    `Activity Bottom Depth/Height Unit`    = activity_bottom_depth_height_unit,
    `Activity Relative Depth Name`         = activity_relative_depth_name,
    `Activity Comment`                     = activity_comment,
    `Characteristic Name`                  = characteristic_name,
    `Result Analytical Method ID`          = result_analytical_method_id,
    `Result Analytical Method Context`     = result_analytical_method_context,
    `Method Speciation`                    = method_speciation,
    `Result Value`                         = result_value,
    `Result Unit`                          = result_unit,
    `Result Qualifier`                     = result_qualifier,
    `Result Weight Basis`                  = result_weight_basis,
    `Statistical Base Code`                = statistical_base_code,
    `Result Sample Fraction`               = result_sample_fraction,
    `Result Value Type`                    = result_value_type,
    `Result Comment`                       = result_comment,
    `Sample Collection Method ID`          = sample_collection_method_id,
    `Equipment ID`                         = equipment_id,
    `Result Detection Condition`           = result_detection_condition,
    `Result Detection Limit Type 1`        = result_detection_limit_type_1,
    `Result Detection Limit Value 1`       = result_detection_limit_value_1,
    `Result Detection Limit Unit 1`        = result_detection_limit_unit_1,
    `Result Detection Limit Type 2`        = result_detection_limit_type_2,
    `Result Detection Limit Value 2`       = result_detection_limit_value_2,
    `Result Detection Limit Unit 2`        = result_detection_limit_unit_2,
    `Laboratory Accreditation Indicator`   = laboratory_accreditation_indicator,
    `Laboratory Name`                      = laboratory_name,
    `Laboratory Sample ID`                 = laboratory_sample_id,
    `Analysis Start Date`                  = analysis_start_date,
    `Analysis Start Time`                  = analysis_start_time,
    `Biological Intent`                    = biological_intent,
    `Subject Taxonomic Name`               = subject_taxonomic_name,
    `Thermal Preservative`                 = thermal_preservative,
    `Sample Container Type`                = sample_container_type,
    `Sample Container Color`               = sample_container_color,
    `Chemical Preservative`                = chemical_preservative,
    .keep = "unused"
  )

# Reduce to template column set
wqx_colnames <- read_excel(cfg$wqx_template_file,
                             sheet = "KWF Baseline AWQMS Template") |>
  colnames()
export_dat <- export_dat |> select(one_of(wqx_colnames))

# results_activities.csv is written at the end of this script, after the ID check.


# ── Project CSV ──────────────────────────────────────────────────────────────────
# Built entirely from config.yml (cdx:), so no WQP download is needed: the project ID and name
# do not change between years.
#   - Project ID and name, QAPP approval status and approving agency
#   - ProjectDescriptionText is the project home page URL
#   - Attach the QAPP PDF filename and type
#
# The attachment filename comes from config.yml (cdx: qapp_filename); `config` is the
# parsed config.yml in the calling environment.
stopifnot(is.character(config$cdx$qapp_filename), nzchar(config$cdx$qapp_filename))
stopifnot(!is.null(config$cdx$project_id), nzchar(as.character(config$cdx$project_id)),
          is.character(config$cdx$project_name), nzchar(config$cdx$project_name))
project_upload <- tibble::tibble(
  ProjectIdentifier         = as.character(config$cdx$project_id),
  ProjectName               = config$cdx$project_name,
  ProjectDescriptionText    = config$cdx$project_description_url,
  QAPPApprovedIndicator     = config$cdx$qapp_approved,
  QAPPApprovalAgencyName    = config$cdx$qapp_approval_agency,
  ProjectAttachmentFileName = config$cdx$qapp_filename,
  ProjectAttachmentType     = "QAPP"
)

# na = "" is required: WQX Web's CSV importer expects blank fields for nulls, not
# literal "NA" text, which can trigger an unhandled parser error on import.
dir.create(here::here("output/cdx"), recursive = TRUE, showWarnings = FALSE)
write.csv(project_upload, here::here("output/cdx/project.csv"), row.names = FALSE, na = "")


# ── Station CSV ──────────────────────────────────────────────────────────────────
# Read from the committed snapshot of the WQX station list (reference/wqx_station_snapshot.csv):
# the baseline sites do not change between years, so no per-year WQP download is needed.
# The snapshot already holds bare IDs and only the columns the import configuration needs.
# Refresh it only if a station attribute changes in WQX (see cdx_upload.qmd).
station_upload <- read.csv(
  here::here("reference/wqx_station_snapshot.csv"), colClasses = "character"
) |>
  dplyr::filter(grepl("KBL", MonitoringLocationName)) |>
  # Safety net: "Interpolation-Satellite" and "Unknown" are not valid WQX domain values;
  # "GPS-Unspecified" is correct for satellite-based coordinates (what ADEC uses).
  dplyr::mutate(HorizontalCollectionMethodName = dplyr::case_when(
    HorizontalCollectionMethodName %in% c("Interpolation-Satellite", "Unknown") ~ "GPS-Unspecified",
    TRUE ~ HorizontalCollectionMethodName
  ))

# ── ID check, then write ID-bearing files ────────────────────────────────────────
# Stops before writing if any ID would be rejected or misfiled by WQX Web.
check_cdx_ids(export_dat, station_upload, known_sites)

# Missing or invalid Result Sample Fraction would be rejected on import (2021 lesson).
check_cdx_fractions(
  export_dat,
  utils::read.csv(here::here("reference/wqx_templates/wqx_sample_fraction_codes.csv"),
                  colClasses = "character")$sample_fraction
)

write.csv(export_dat, here::here("output/cdx/results_activities.csv"), row.names = FALSE, na = "")
write.csv(station_upload, here::here("output/cdx/station.csv"), row.names = FALSE, na = "")
