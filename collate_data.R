# Collate virus eye-tracking exports into analysis-ready CSVs.
#
# Usage:
#   Rscript collate_data.R [input_dir] [output_dir] [--include-pilot]
#
# Session: CALIBRATION (one part, not eye-tracked), then MANUAL / AUTOMATION1 /
# AUTOMATION2, each run as consecutive parts (n_parts in
# analysis/design_constants.json) with their own session index (block_idx), trial
# file and EDF. Rows carry block (the condition name), part, trial (within the
# part) and block_trial_idx (within the condition).
#
# Inputs, per task launch (python/virus_task.py refreshes the b00 files after
# every part, so a launch that ended early still leaves complete exports for
# its finished parts; a partly run part is never exported):
#   results_pNNN_<ts>_b00_ALL.csv                     all trials            (required)
#   results_pNNN_<ts>_b00_POSTBLOCK_SLIDERS_ALL.csv   percentage sliders    (required if the launch ran a block's last part)
#   results_pNNN_<ts>_b00_POSTBLOCK_ALL.csv           trust questionnaire   (required if it ran an aided block's last part)
#   delta_pNNN_<ts>_bNN_CALIBRATION.csv               staircase summary     (required if the launch had CALIBRATION)
#   results_pNNN_<ts>_DISPLAY_CHECK.csv               vsync check, 1 row    (required)
#   results_pNNN_<ts>_EYETRACKING.csv                 eye tracker, 1 row per eye-tracked part started
#                                                     (required if the launch had an eye-tracked part)
# The EDF files themselves (results_pNNN_<ts>_bNN_<BLOCK>.edf, one per part of a
# condition, or .asc after edf2asc / from the simulated tracker) are listed in
# input_manifest.csv when present; tests/validate_collated_data.R checks the
# transfer status.
#
# A participant may have several launches (a session resumed with --block
# [--part] after a hard quit), but each part of a block may appear only once per
# participant: move an unwanted export out of the input folder to resolve a
# duplicate. Pilot launches
# (_PILOT) are skipped unless --include-pilot is given. Values are copied as
# text, so timing precision is preserved exactly; only the logical columns are
# recoded from Python's True/False to TRUE/FALSE.
#
# Outputs (output_dir): data_virus_all.csv (every column), data_virus.csv
# (analysis subset), data_virus_postblock_all.csv, data_virus_sliders_all.csv,
# data_virus_calibration.csv, data_virus_display_checks.csv,
# data_virus_tracker_blocks.csv, input_manifest.csv, source_checksums.csv.

suppressPackageStartupMessages({
  library("dplyr")
  library("readr")
  library("jsonlite")
})

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
DESIGN_PATH <- file.path(dirname(normalizePath(script)), "analysis", "design_constants.json")
DESIGN <- fromJSON(DESIGN_PATH)
N_PARTS <- unlist(DESIGN$n_parts)                  # parts per block (CALIBRATION 1)
EYE_TRACKED <- DESIGN$eye_tracked_blocks           # the conditions; CALIBRATION is not eye-tracked
args <- commandArgs(trailingOnly = TRUE)
include_pilot <- "--include-pilot" %in% args
args <- setdiff(args, "--include-pilot")
if (length(args) > 2L) stop("Usage: Rscript collate_data.R [input_dir] [output_dir] [--include-pilot]", call. = FALSE)

INPUT_DIR <- if (length(args) >= 1) args[[1]] else "output"
OUTPUT_DIR <- if (length(args) >= 2) args[[2]] else "data"
if (!dir.exists(INPUT_DIR)) stop("Input directory does not exist: ", INPUT_DIR, call. = FALSE)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

DESIGN_COLUMNS <- c(
  "participant_id", "run_timestamp", "key_black", "key_white", "keymap_flip", "pilot",
  "counterbalance_row", "condition_order_idx", "block_order", "block", "block_idx", "part", "trial",
  "block_trial_idx", "global_trial",
  "trial_deadline_s", "difficulty_mode", "delta_fixed_mean", "delta_fixed_sd", "delta_stair_realised",
  "delta_stair_mean", "delta_step_down_used", "delta_step_up_used", "vblack_prop", "n_vblack", "n_vwhite",
  "auto_on", "aid_accuracy_setting", "aid_transparency_level", "stimulus", "aid_label", "aid_correct",
  "aid_onset_ms", "aid_onset_ms_rel", "response", "correct", "feedback", "rt_s", "rt_ms"
)
TIMING_COLUMNS <- c(
  "rt_timing_version", "rt_backend_version", "stimulus_onset_s", "response_timestamp_s",
  "n_ignored_pre_onset_keydowns", "response_readout_delay_s",
  "display_sync", "display_refresh_hz", "n_late_flips", "max_flip_interval_s", "n_motion_steps"
)
# Pupil-ready display: the trial's measured luminance (dish and whole frame) vs the 50/50 reference.
LUMINANCE_COLUMNS <- c("stim_mean_lum", "stim_lum_diff_pct", "screen_lum_diff_pct", "lum_ref_5050",
                       "brightness_disc_grey")
# Eye tracking (python/eyetracker.py): per-trial keys into the EDF, clock pair, message timing.
ET_COLUMNS <- c(
  "fixation_onset_s", "feedback_onset_s", "et_mode", "edf_file", "et_trialid", "et_clock_getsecs_s",
  "et_clock_tracker_ms", "et_clock_gap_ms", "et_onset_tracker_ms", "et_msg_max_send_ms", "et_n_msgs_in_window"
)
# Screen geometry and padded AOIs (x, y, w, h = bounding box px; pad px). STIM is a circle.
AOI_NAMES <- c("aid", "stim", "timer", "progress", "resp_d", "resp_j")
GEOMETRY_COLUMNS <- c(
  "screen_width_px", "screen_height_px", "screen_width_cm", "view_distance_cm", "px_per_deg", "aoi_pad_deg",
  as.vector(t(outer(paste0("aoi_", AOI_NAMES, "_"), c("x", "y", "w", "h", "pad"), paste0)))
)
TRIAL_COLUMNS <- c(DESIGN_COLUMNS, TIMING_COLUMNS, LUMINANCE_COLUMNS, ET_COLUMNS, GEOMETRY_COLUMNS)

SUMMARY_COLUMNS <- c(
  "participant_id", "run_timestamp", "block", "block_idx", "part", "trial", "block_trial_idx", "global_trial",
  "counterbalance_row",
  "vblack_prop", "stimulus", "auto_on", "aid_accuracy_setting", "aid_label", "aid_correct",
  "response", "rt_s", "correct", "feedback",
  TIMING_COLUMNS, "stim_lum_diff_pct", "et_mode", "edf_file", "et_trialid", "et_onset_tracker_ms"
)
LOGICAL_COLUMNS <- c("keymap_flip", "aid_correct", "correct")

LAUNCH_COLUMNS <- c("pilot", "counterbalance_row", "condition_order_idx", "block_order")
SLIDER_COLUMNS <- c("participant_id", "run_timestamp", "block", "block_idx", "question_idx", "question_key",
                    "question", "response_percent")
POSTBLOCK_COLUMNS <- c("participant_id", "run_timestamp", "block", "block_idx", "question_idx", "question",
                       "left_anchor", "right_anchor", "response", "scale_min", "scale_max")
CALIBRATION_COLUMNS <- c("participant_id", "run_timestamp", "block", "block_idx", "n_trials_total",
                         "burnin_trials_excluded", "n_trials_post_burnin", "summary_last_n_setting",
                         "n_trials_summarised", "delta_init", "delta_block_mean", "delta_block_sd",
                         "delta_mean_final")
DISPLAY_CHECK_COLUMNS <- c(
  "participant_id", "run_timestamp", "sync_mode", "refresh_hz", "median_interval_s",
  "sd_interval_s", "n_frames", "frac_within_tolerance", "min_interval_s", "max_interval_s",
  "driver", "window_size", "desktop_size", "fullscreen", "allow_no_vsync",
  "pygame_version", "sdl_version", "platform", "message"
)
TRACKER_COLUMNS <- c(
  "participant_id", "run_timestamp", "pilot", "block", "block_idx", "part", "et_mode", "edf_host_name",
  "edf_local_path", "edf_transfer_status", "edf_bytes", "calibration_done", "calibration_result",
  "validation_avg_err_deg", "validation_max_err_deg", "drift_check_status", "n_trials_recorded",
  "blocking_calls_in_window"
)

read_text_csv <- function(path) {
  read_csv(path, col_types = cols(.default = col_character()), na = "", progress = FALSE)
}

recode_logicals <- function(x, path) {
  for (column in intersect(LOGICAL_COLUMNS, names(x))) {
    bad <- setdiff(unique(na.omit(x[[column]])), c("True", "False", "TRUE", "FALSE"))
    if (length(bad)) stop("Unexpected ", column, " values in ", path, ": ", paste(bad, collapse = ", "), call. = FALSE)
    x[[column]] <- toupper(x[[column]])
  }
  x
}

require_columns <- function(x, columns, path) {
  missing <- setdiff(columns, names(x))
  if (length(missing)) stop("Missing columns in ", path, ": ", paste(missing, collapse = ", "), call. = FALSE)
}

run_ids <- function(x) as.data.frame(distinct(x, participant_id, run_timestamp))

check_same_run <- function(part, expected, path) {
  ids <- run_ids(part)
  if (nrow(ids) != 1 || !identical(ids, expected)) stop("Mismatched run: ", path, call. = FALSE)
}

manifest_row <- function(kind, ids, path, n_rows) {
  tibble(participant_id = ids$participant_id, run_timestamp = ids$run_timestamp, kind = kind,
         path = normalizePath(path), md5 = unname(tools::md5sum(path)), n_rows = n_rows)
}

files <- sort(list.files(INPUT_DIR, pattern = "^results_p.*_b00_ALL\\.csv$", full.names = TRUE))
is_pilot <- grepl("_PILOT_b00_ALL\\.csv$", files)
if (!include_pilot && any(is_pilot)) {
  message("Skipping ", sum(is_pilot), " pilot launch(es); pass --include-pilot to keep them")
  files <- files[!is_pilot]
}
if (!length(files)) stop("No complete trial exports found in ", INPUT_DIR, call. = FALSE)

trials <- list()
sliders <- list()
postblock <- list()
calibration <- list()
display_checks <- list()
tracker_blocks <- list()
manifest <- list()
add_manifest <- function(...) manifest[[length(manifest) + 1L]] <<- manifest_row(...)
header <- NULL

for (path in files) {
  tr <- read_text_csv(path)
  require_columns(tr, TRIAL_COLUMNS, path)
  if (is.null(header)) header <- names(tr)
  if (!identical(names(tr), header)) stop("Columns differ from the first launch's export: ", path, call. = FALSE)
  ids <- run_ids(tr)
  if (nrow(ids) != 1) stop("Mismatched run: ", path, call. = FALSE)
  prefix <- sub("_b00_ALL\\.csv$", "", path)
  trials[[path]] <- recode_logicals(tr, path)
  add_manifest("trials", ids, path, nrow(tr))
  launch <- distinct(tr, participant_id, run_timestamp, across(all_of(LAUNCH_COLUMNS)))
  if (nrow(launch) != 1) stop("Launch-level columns vary within ", path, call. = FALSE)

  display_path <- paste0(prefix, "_DISPLAY_CHECK.csv")
  if (!file.exists(display_path)) stop("Missing same-run display check: ", display_path, call. = FALSE)
  dc <- read_text_csv(display_path)
  require_columns(dc, DISPLAY_CHECK_COLUMNS, display_path)
  check_same_run(dc, ids, display_path)
  if (nrow(dc) != 1) stop("Display check must have one row: ", display_path, call. = FALSE)
  display_checks[[path]] <- dc
  add_manifest("display_check", ids, display_path, nrow(dc))

  # The post-block measures follow a block's last part: a launch that ran only
  # part 1 of a condition (it ended at the break, or ran --part 1) has none.
  unknown <- setdiff(unique(tr$block), names(N_PARTS))
  if (length(unknown)) stop("Unknown block(s) in ", path, ": ", paste(unknown, collapse = ", "), call. = FALSE)
  last_part <- as.integer(tr$part) == unname(N_PARTS[tr$block])
  slider_path <- paste0(prefix, "_b00_POSTBLOCK_SLIDERS_ALL.csv")
  if (file.exists(slider_path)) {
    sl <- read_text_csv(slider_path)
    require_columns(sl, SLIDER_COLUMNS, slider_path)
    check_same_run(sl, ids, slider_path)
    sliders[[path]] <- left_join(sl, launch, by = c("participant_id", "run_timestamp"))
    add_manifest("sliders", ids, slider_path, nrow(sl))
  } else if (any(last_part, na.rm = TRUE)) {
    stop("Missing same-run sliders export: ", slider_path, call. = FALSE)
  }

  postblock_path <- paste0(prefix, "_b00_POSTBLOCK_ALL.csv")
  if (file.exists(postblock_path)) {
    pq <- read_text_csv(postblock_path)
    require_columns(pq, POSTBLOCK_COLUMNS, postblock_path)
    check_same_run(pq, ids, postblock_path)
    postblock[[path]] <- left_join(pq, launch, by = c("participant_id", "run_timestamp"))
    add_manifest("postblock", ids, postblock_path, nrow(pq))
  } else if (any(tr$auto_on == "1" & last_part, na.rm = TRUE)) {
    stop("Missing same-run trust questionnaire export: ", postblock_path, call. = FALSE)
  }

  if (any(tr$block == "CALIBRATION", na.rm = TRUE)) {
    cal_path <- list.files(dirname(path), full.names = TRUE,
                           pattern = paste0("^", sub("^results_", "delta_", basename(prefix)),
                                            "_b[0-9]{2}_CALIBRATION\\.csv$"))
    if (length(cal_path) != 1) stop("Expected one staircase summary delta_..._CALIBRATION.csv for ", path, call. = FALSE)
    cal <- read_text_csv(cal_path)
    require_columns(cal, CALIBRATION_COLUMNS, cal_path)
    check_same_run(cal, ids, cal_path)
    calibration[[path]] <- left_join(cal, launch, by = c("participant_id", "run_timestamp"))
    add_manifest("calibration", ids, cal_path, nrow(cal))
  }

  # One tracker row per eye-tracked part started (CALIBRATION has none).
  et_path <- paste0(prefix, "_EYETRACKING.csv")
  if (file.exists(et_path)) {
    et <- read_text_csv(et_path)
    require_columns(et, TRACKER_COLUMNS, et_path)
    check_same_run(et, ids, et_path)
    tracker_blocks[[path]] <- et
    add_manifest("tracker_blocks", ids, et_path, nrow(et))
    for (edf in unique(na.omit(et$edf_local_path))) {
      found <- file.path(dirname(path), basename(edf))
      for (candidate in unique(c(found, sub("\\.edf$", ".asc", found, ignore.case = TRUE)))) {
        if (file.exists(candidate)) add_manifest("eye_data", ids, candidate, NA_integer_)
      }
    }
  } else if (any(tr$block %in% EYE_TRACKED)) {
    stop("Missing same-run eye-tracker log: ", et_path, call. = FALSE)
  }
}

all_trials <- bind_rows(trials)
duplicates <- all_trials |>
  distinct(participant_id, block, part, run_timestamp) |>
  count(participant_id, block, part) |>
  filter(n > 1)
if (nrow(duplicates)) {
  stop("Block part recorded in more than one launch (move the unwanted export out of ", INPUT_DIR, "): ",
       paste0("p", duplicates$participant_id, " ", duplicates$block, " part ", duplicates$part, collapse = ", "),
       call. = FALSE)
}
all_trials <- all_trials |>
  arrange(as.integer(participant_id), as.integer(global_trial))

write_csv(all_trials, file.path(OUTPUT_DIR, "data_virus_all.csv"), na = "")
write_csv(select(all_trials, all_of(SUMMARY_COLUMNS)), file.path(OUTPUT_DIR, "data_virus.csv"), na = "")
write_csv(bind_rows(sliders), file.path(OUTPUT_DIR, "data_virus_sliders_all.csv"), na = "")
if (length(postblock)) {
  write_csv(bind_rows(postblock), file.path(OUTPUT_DIR, "data_virus_postblock_all.csv"), na = "")
}
if (length(calibration)) {
  write_csv(bind_rows(calibration), file.path(OUTPUT_DIR, "data_virus_calibration.csv"), na = "")
}
write_csv(select(bind_rows(display_checks), all_of(DISPLAY_CHECK_COLUMNS)),
          file.path(OUTPUT_DIR, "data_virus_display_checks.csv"), na = "")
write_csv(bind_rows(tracker_blocks), file.path(OUTPUT_DIR, "data_virus_tracker_blocks.csv"), na = "")
write_csv(bind_rows(manifest), file.path(OUTPUT_DIR, "input_manifest.csv"), na = "")
sources <- c(normalizePath(script), normalizePath(DESIGN_PATH))
write_csv(tibble(path = sources, md5 = unname(tools::md5sum(sources))),
          file.path(OUTPUT_DIR, "source_checksums.csv"))

message("trials: ", n_distinct(all_trials$participant_id), " participants, ", nrow(all_trials), " rows, ",
        length(files), " launch(es)")
message("sliders: ", nrow(bind_rows(sliders)), " rows; trust questionnaire: ", nrow(bind_rows(postblock)),
        " rows; calibrations: ", length(calibration), "; display checks: ", length(display_checks),
        "; tracker parts: ", nrow(bind_rows(tracker_blocks)))
sync <- table(bind_rows(display_checks)$sync_mode)
message("display sync per launch: ", paste(names(sync), sync, sep = "=", collapse = ", "))
modes <- table(all_trials$et_mode)
message("eye-tracker mode per trial: ", paste(names(modes), modes, sep = "=", collapse = ", "))
