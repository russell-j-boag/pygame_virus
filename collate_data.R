# Collate complementarity-task exports into analysis-ready CSVs.
#
# Usage:
#   Rscript collate_data.R [input_dir] [output_dir] [--include-pilot]
#
# Inputs (python/virus_task.py refreshes the b00 files after every block, so a
# crashed launch still leaves complete exports for its finished blocks):
#   results_pNNN_<ts>_b00_ALL.csv                     all trials            (required)
#   results_pNNN_<ts>_b00_POSTBLOCK_SLIDERS_ALL.csv   percentage sliders    (required)
#   results_pNNN_<ts>_b00_POSTBLOCK_ALL.csv           trust questionnaire   (required if the launch had aided blocks)
#   calibration_pNNN_<ts>_PF.csv                      QUEST+ fit            (required if the launch had CALIBRATION)
#   results_pNNN_<ts>_DISPLAY_CHECK.csv               vsync check, 1 row    (required)
#   results_pNNN_<ts>_PROPENSITY.csv                  propensity to trust   (one per participant; its <ts> is
#                                                     usually that of the separate run_propensity() launch)
#
# A participant may have several launches (e.g. resumed with --start-block),
# but each block may appear only once per participant: move an unwanted export
# out of the input folder to resolve a duplicate. If a participant answered the
# propensity items more than once, the most recent file is used. A missing one is
# a warning here and a failure in tests/validate_collated_data.R. A block file of
# an aborted launch (results_pNNN_<ts>_bXX_<BLOCK>.csv) keeps the block's finished
# runs but is not collated. Pilot launches (_PILOT) are
# skipped unless --include-pilot is given. Values are copied as text, so timing
# precision is preserved exactly; only the logical columns are recoded from
# Python's True/False to TRUE/FALSE.

suppressPackageStartupMessages({
  library("dplyr")
  library("readr")
})

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
args <- commandArgs(trailingOnly = TRUE)
include_pilot <- "--include-pilot" %in% args
args <- setdiff(args, "--include-pilot")

INPUT_DIR <- if (length(args) >= 1) args[[1]] else "output"
OUTPUT_DIR <- if (length(args) >= 2) args[[2]] else "data"

if (!dir.exists(INPUT_DIR)) {
  stop("Input directory does not exist: ", INPUT_DIR, call. = FALSE)
}
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

BLOCK_COLUMNS <- c(
  "participant_id", "run_timestamp", "block", "block_idx",
  "pilot", "block_type", "condition", "counterbalance_row", "condition_order_idx", "block_order",
  "colour_mapping_idx", "start_difficulty",
  "aid_acc_hard_setting", "aid_acc_easy_setting", "trial_deadline_s"
)

TRIAL_COLUMNS <- c(
  BLOCK_COLUMNS,
  "key_black", "key_white", "keymap_flip",
  "run_idx", "border_colour", "trial", "global_trial",
  "difficulty", "delta_used", "delta_hard", "delta_easy", "easy_capped", "calibration_source",
  "qp_is_warmup", "qp_delta_chosen",
  "vblack_prop", "n_vblack", "n_vwhite",
  "auto_on", "aid_correct_planned", "stimulus", "aid_label", "aid_correct",
  "aid_onset_ms", "aid_onset_ms_rel",
  "response", "correct", "feedback", "rt_s"
)

TIMING_COLUMNS <- c(
  "rt_timing_version", "rt_backend_version", "stimulus_onset_s",
  "response_timestamp_s", "n_ignored_pre_onset_keydowns",
  "response_readout_delay_s",
  "display_sync", "display_refresh_hz", "n_late_flips", "max_flip_interval_s", "n_motion_steps"
)

LOGICAL_COLUMNS <- c("keymap_flip", "aid_correct_planned", "aid_correct", "correct")

DISPLAY_CHECK_COLUMNS <- c(
  "participant_id", "run_timestamp", "sync_mode", "refresh_hz", "median_interval_s",
  "sd_interval_s", "n_frames", "frac_within_tolerance", "min_interval_s", "max_interval_s",
  "driver", "window_size", "desktop_size", "fullscreen", "allow_no_vsync",
  "pygame_version", "sdl_version", "platform", "message"
)

TRIAL_SUMMARY_COLUMNS <- c(
  "participant_id", "run_timestamp", "block", "block_idx", "block_type", "condition",
  "run_idx", "border_colour", "start_difficulty", "counterbalance_row", "trial",
  "difficulty", "delta_used", "easy_capped", "calibration_source", "qp_is_warmup",
  "stimulus", "auto_on", "aid_correct_planned", "aid_label", "aid_correct",
  "response", "rt_s", "correct", "feedback"
)

TRUST_COLUMNS <- c(
  BLOCK_COLUMNS,
  "question_idx", "question", "left_anchor", "right_anchor",
  "response", "scale_min", "scale_max"
)

SLIDER_COLUMNS <- c(
  BLOCK_COLUMNS,
  "question_idx", "question_key", "question", "border_colour", "difficulty", "response_percent"
)

PROPENSITY_COLUMNS <- c(
  "participant_id", "run_timestamp", "pilot", "item_idx", "item_key", "question",
  "response", "reverse_scored", "response_scored"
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
  if (length(missing)) {
    stop("Missing columns in ", path, ": ", paste(missing, collapse = ", "), call. = FALSE)
  }
}

run_ids <- function(x) as.data.frame(distinct(x, participant_id, run_timestamp))

check_same_run <- function(part, expected, path) {
  ids <- run_ids(part)
  if (nrow(ids) != 1 || !identical(ids, expected)) stop("Mismatched run: ", path, call. = FALSE)
}

manifest_row <- function(kind, ids, path, part) {
  mutate(as_tibble(ids), kind = kind, path = normalizePath(path),
         md5 = unname(tools::md5sum(path)), n_rows = nrow(part))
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
display_checks <- list()
trust <- list()
calibration <- list()
manifest <- list()

for (path in files) {
  tr <- read_text_csv(path)
  require_columns(tr, c(TRIAL_COLUMNS, TIMING_COLUMNS), path)
  ids <- run_ids(tr)
  if (nrow(ids) != 1) stop("Mismatched run: ", path, call. = FALSE)
  trials[[path]] <- recode_logicals(tr, path)
  manifest[[length(manifest) + 1L]] <- manifest_row("trials", ids, path, tr)

  display_path <- sub("_b00_ALL\\.csv$", "_DISPLAY_CHECK.csv", path)
  if (!file.exists(display_path)) stop("Missing same-run display check: ", display_path, call. = FALSE)
  dc <- read_text_csv(display_path)
  require_columns(dc, DISPLAY_CHECK_COLUMNS, display_path)
  check_same_run(dc, ids, display_path)
  if (nrow(dc) != 1) stop("Display check must have one row: ", display_path, call. = FALSE)
  display_checks[[path]] <- dc
  manifest[[length(manifest) + 1L]] <- manifest_row("display_check", ids, display_path, dc)

  slider_path <- sub("_ALL\\.csv$", "_POSTBLOCK_SLIDERS_ALL.csv", path)
  if (!file.exists(slider_path)) stop("Missing same-run sliders export: ", slider_path, call. = FALSE)
  sl <- read_text_csv(slider_path)
  require_columns(sl, SLIDER_COLUMNS, slider_path)
  check_same_run(sl, ids, slider_path)
  sliders[[path]] <- sl
  manifest[[length(manifest) + 1L]] <- manifest_row("sliders", ids, slider_path, sl)

  trust_path <- sub("_ALL\\.csv$", "_POSTBLOCK_ALL.csv", path)
  if (file.exists(trust_path)) {
    tq <- read_text_csv(trust_path)
    require_columns(tq, TRUST_COLUMNS, trust_path)
    check_same_run(tq, ids, trust_path)
    trust[[path]] <- tq
    manifest[[length(manifest) + 1L]] <- manifest_row("trust", ids, trust_path, tq)
  } else if (any(tr$block_type == "AIDED", na.rm = TRUE)) {
    stop("Missing same-run trust export: ", trust_path, call. = FALSE)
  }

  if (any(tr$block_type == "CALIBRATION", na.rm = TRUE)) {
    cal_path <- file.path(dirname(path), sprintf("calibration_p%03d_%s_PF.csv",
                                                 as.integer(ids$participant_id), ids$run_timestamp))
    if (!file.exists(cal_path)) stop("Missing calibration export: ", cal_path, call. = FALSE)
    cal <- read_text_csv(cal_path)
    check_same_run(cal, ids, cal_path)
    calibration[[path]] <- cal
    manifest[[length(manifest) + 1L]] <- manifest_row("calibration", ids, cal_path, cal)
  }
}

all_trials <- bind_rows(trials)

# Propensity to trust: the most recent file of each collated participant.
propensity <- list()
propensity_files <- list.files(INPUT_DIR, pattern = "^results_p.*_PROPENSITY\\.csv$", full.names = TRUE)
if (!include_pilot) propensity_files <- propensity_files[!grepl("_PILOT_PROPENSITY\\.csv$", propensity_files)]
propensity_files <- propensity_files[order(basename(propensity_files))]   # timestamps sort chronologically
for (pid in unique(all_trials$participant_id)) {
  prefix <- sprintf("results_p%03d_", as.integer(pid))
  path <- propensity_files[startsWith(basename(propensity_files), prefix)]
  if (!length(path)) {
    warning("No propensity-to-trust answers for participant ", pid, call. = FALSE, immediate. = TRUE)
    next
  }
  if (length(path) > 1) message("Participant ", pid, " has ", length(path), " propensity files; using the latest")
  path <- tail(path, 1)
  pt <- read_text_csv(path)
  require_columns(pt, PROPENSITY_COLUMNS, path)
  if (!identical(unique(pt$participant_id), pid)) stop("Mismatched participant: ", path, call. = FALSE)
  propensity[[path]] <- pt
  manifest[[length(manifest) + 1L]] <- manifest_row("propensity", run_ids(pt), path, pt)
}

duplicates <- all_trials |>
  distinct(participant_id, block, run_timestamp) |>
  count(participant_id, block) |>
  filter(n > 1)
if (nrow(duplicates)) {
  stop("Block recorded in more than one launch (move the unwanted export out of ", INPUT_DIR, "): ",
       paste0("p", duplicates$participant_id, " ", duplicates$block, collapse = ", "), call. = FALSE)
}

write_csv(select(all_trials, all_of(c(TRIAL_COLUMNS, TIMING_COLUMNS))),
          file.path(OUTPUT_DIR, "data_complementarity_all.csv"))
write_csv(select(all_trials, all_of(c(TRIAL_SUMMARY_COLUMNS, TIMING_COLUMNS))),
          file.path(OUTPUT_DIR, "data_complementarity.csv"))
write_csv(select(bind_rows(sliders), all_of(SLIDER_COLUMNS)),
          file.path(OUTPUT_DIR, "data_complementarity_sliders_all.csv"))
if (length(trust)) {
  write_csv(select(bind_rows(trust), all_of(TRUST_COLUMNS)),
            file.path(OUTPUT_DIR, "data_complementarity_trust_all.csv"))
}
if (length(propensity)) {
  write_csv(select(bind_rows(propensity), all_of(PROPENSITY_COLUMNS)),
            file.path(OUTPUT_DIR, "data_complementarity_propensity.csv"))
}
if (length(calibration)) {
  write_csv(bind_rows(calibration), file.path(OUTPUT_DIR, "data_complementarity_calibration.csv"))
}
write_csv(select(bind_rows(display_checks), all_of(DISPLAY_CHECK_COLUMNS)),
          file.path(OUTPUT_DIR, "data_complementarity_display_checks.csv"))
write_csv(bind_rows(manifest), file.path(OUTPUT_DIR, "input_manifest.csv"))
sources <- normalizePath(script)
write_csv(tibble(path = sources, md5 = unname(tools::md5sum(sources))),
          file.path(OUTPUT_DIR, "source_checksums.csv"))

message("trials: ", n_distinct(all_trials$participant_id), " participants, ", nrow(all_trials), " rows")
message("sliders: ", nrow(bind_rows(sliders)), " rows; trust: ", nrow(bind_rows(trust)),
        " rows; calibrations: ", length(calibration), "; display checks: ", length(display_checks),
        "; propensity sets: ", length(propensity))
sync <- table(bind_rows(display_checks)$sync_mode)
message("display sync per launch: ", paste(names(sync), sync, sep = "=", collapse = ", "))
