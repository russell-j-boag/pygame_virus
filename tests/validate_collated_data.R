#!/usr/bin/env Rscript
# Collated-data contract for the virus eye-tracking experiment (CALIBRATION
# staircase, not eye-tracked, then MANUAL / 95% aid / 65% aid in counterbalanced
# order, each condition as two consecutive 200-trial parts with its own EDF:
# 300 + 3 x 2 x 200 trials; EyeLink; pupil-ready greyscale display).
#
# Usage:
#   Rscript tests/validate_collated_data.R <data_dir> [--allow-dummy-display] [--expect-pilot]
#                                          [--allow-no-eyetracker] [--expect-participants N]
#
# <data_dir> is the output directory of collate_data.R. Design constants and the
# counterbalance table come from analysis/ (exported from python/virus_task.py
# by analysis/export_design_tables.py); the rules themselves (schedules,
# staircase, padding, counterbalancing) are re-derived here independently of
# the task code. Prints a report; exits with status 1 if any check fails.
#
# Real (non-pilot) data must have et_mode == eyelink on every condition row and
# an EDF that transferred for every part of every condition; CALIBRATION rows
# are never eye-tracked (et_mode none, tracker columns blank, no EDF).
# --expect-pilot or --allow-no-eyetracker accept the simulated / dummy / none
# modes on the condition rows (Mac pilots, simulations).
#
# Coding: `correct` is TRUE/FALSE (timeouts FALSE); `aid_correct` TRUE/FALSE on
# aided trials; auto_on and pilot are 1/0. block is the condition name, part
# its part (1..n_parts), trial the index within the part and block_trial_idx the
# index within the condition. A hard quit (Option/Alt+Q) ends the launch; its
# unfinished part is never exported and is run again with --block [--part], so
# every exported part must be complete.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(jsonlite)
})

argv <- commandArgs(trailingOnly = TRUE)
flag <- function(name) name %in% argv
opt_value <- function(name) {
  i <- match(name, argv)
  if (is.na(i) || i == length(argv)) return(NULL)
  argv[[i + 1L]]
}
allow_dummy <- flag("--allow-dummy-display")
expect_pilot <- flag("--expect-pilot")
allow_no_et <- flag("--allow-no-eyetracker")
expect_n <- opt_value("--expect-participants")
positional <- setdiff(argv, c("--allow-dummy-display", "--expect-pilot", "--allow-no-eyetracker",
                              "--expect-participants", expect_n))
if (length(positional) != 1L) {
  stop("Usage: Rscript tests/validate_collated_data.R <data_dir> [--allow-dummy-display] ",
       "[--expect-pilot] [--allow-no-eyetracker] [--expect-participants N]")
}
data_dir <- positional[[1L]]

file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
script_dir <- if (length(file_arg)) dirname(normalizePath(sub("^--file=", "", file_arg[[1L]]))) else "tests"
root <- normalizePath(file.path(script_dir, ".."))
design <- fromJSON(file.path(root, "analysis", "design_constants.json"))
cb_table <- read_csv(file.path(root, "analysis", "counterbalance_table.csv"),
                     col_types = cols(.default = col_character()))

failures <- character()
warns <- character()
section <- function(title) cat("\n== ", title, " ==\n", sep = "")
check <- function(ok, msg, detail = NULL) {
  ok <- isTRUE(all(ok))
  cat(if (ok) "  PASS  " else "  FAIL  ", msg, "\n", sep = "")
  if (!ok) {
    if (!is.null(detail) && length(detail)) cat("        ", paste(head(detail, 8), collapse = "\n         "), "\n")
    failures <<- c(failures, msg)
  }
  invisible(ok)
}
check_rows <- function(ok, msg, d = NULL) {
  bad <- which(is.na(ok) | !ok)
  detail <- NULL
  if (length(bad) && !is.null(d)) {
    detail <- sprintf("participant %s %s trial %s", d$participant_id[bad], d$block[bad], d$trial[bad])
  }
  check(length(bad) == 0L, sprintf("%s (%d bad rows)", msg, length(bad)), detail)
}
warn <- function(msg) {
  cat("  WARN  ", msg, "\n", sep = "")
  warns <<- c(warns, msg)
}
info <- function(...) cat("  INFO  ", sprintf(...), "\n", sep = "")
num <- function(x) suppressWarnings(as.numeric(x))
same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
read_text <- function(path) read_csv(path, col_types = cols(.default = col_character()), na = c("", "NA"),
                                     progress = FALSE)

# ---------------------------------------------------------------------------
section("Files and columns")
trials_path <- file.path(data_dir, "data_virus_all.csv")
check(file.exists(trials_path), "data_virus_all.csv exists")
if (!file.exists(trials_path)) quit(status = 1)
d <- read_text(trials_path)

aoi_lower <- tolower(design$aoi_names)
aoi_cols <- as.vector(outer(paste0("aoi_", aoi_lower, "_"), c("x", "y", "w", "h", "pad"), paste0))
audit_cols <- c("rt_timing_version", "rt_backend_version", "stimulus_onset_s", "response_timestamp_s",
                "n_ignored_pre_onset_keydowns", "response_readout_delay_s")
display_cols <- c("display_sync", "display_refresh_hz", "n_late_flips", "max_flip_interval_s", "n_motion_steps")
lum_cols <- c("stim_mean_lum", "stim_lum_diff_pct", "screen_lum_diff_pct", "lum_ref_5050", "brightness_disc_grey")
et_cols <- c("fixation_onset_s", "feedback_onset_s", "et_mode", "edf_file", "et_trialid", "et_onset_tracker_ms",
             "et_msg_max_send_ms", "et_n_msgs_in_window", "et_clock_getsecs_s", "et_clock_tracker_ms",
             "et_clock_gap_ms")
geom_cols <- c("screen_width_px", "screen_height_px", "screen_width_cm", "view_distance_cm", "px_per_deg",
               "aoi_pad_deg")
num_cols <- c("block_idx", "part", "trial", "block_trial_idx", "global_trial", "trial_deadline_s", "delta_fixed_mean", "delta_fixed_sd",
              "delta_stair_realised", "delta_stair_mean", "delta_step_down_used", "delta_step_up_used",
              "vblack_prop", "n_vblack", "n_vwhite", "auto_on", "aid_accuracy_setting", "aid_onset_ms",
              "aid_onset_ms_rel", "rt_s", "rt_ms", "counterbalance_row", "condition_order_idx", "pilot",
              "stimulus_onset_s", "response_timestamp_s", "n_ignored_pre_onset_keydowns", "response_readout_delay_s",
              "display_refresh_hz", "n_late_flips", "max_flip_interval_s", "n_motion_steps", lum_cols,
              "fixation_onset_s", "feedback_onset_s", "et_onset_tracker_ms", "et_msg_max_send_ms",
              "et_n_msgs_in_window", "et_clock_getsecs_s", "et_clock_tracker_ms", "et_clock_gap_ms",
              geom_cols, aoi_cols)
required <- unique(c("participant_id", "run_timestamp", "block", "key_black", "key_white", "keymap_flip",
                     "block_order", "difficulty_mode", "aid_transparency_level", "stimulus", "aid_label",
                     "aid_correct", "response", "correct", "feedback", audit_cols, display_cols, et_cols, num_cols))
missing <- setdiff(required, names(d))
check(length(missing) == 0L, "all required columns present", missing)
if (length(missing)) quit(status = 1)
check(nrow(d) > 0L, sprintf("%d trial rows", nrow(d)))
for (col in num_cols) d[[col]] <- num(d[[col]])
d$participant_id <- as.integer(d$participant_id)
d <- d %>% arrange(participant_id, global_trial)

acc_by_block <- unlist(design$aid_accuracy_by_block)
n_parts <- unlist(design$n_parts)
deadline_s <- design$deadline_s
n_dots <- design$n_dots
timeout <- d$response == "TIMEOUT"
aided <- d$block %in% names(acc_by_block)
calib <- d$block == design$calibration_block
et_blocks <- d$block %in% design$eye_tracked_blocks

# ---------------------------------------------------------------------------
section("Codings")
check_rows(d$block %in% design$session_blocks, "block in {CALIBRATION, MANUAL, AUTOMATION1, AUTOMATION2}", d)
check_rows(!is.na(d$part) & d$part >= 1 & d$part <= n_parts[d$block] & d$part == round(d$part),
           sprintf("part in 1..n_parts (CALIBRATION 1, each condition %s)",
                   paste(unique(n_parts[design$main_blocks]), collapse = "/")), d)
check_rows(d$response %in% c(design$responses, "TIMEOUT"), "response in {BLACK, WHITE, TIMEOUT}", d)
check_rows(d$stimulus %in% design$responses, "stimulus in {BLACK, WHITE}", d)
check_rows(d$correct %in% c("TRUE", "FALSE"), "correct is TRUE/FALSE (timeouts FALSE)", d)
check_rows(d$correct == ifelse(d$response == d$stimulus, "TRUE", "FALSE"), "correct == (response == stimulus)", d)
exp_fb <- ifelse(timeout, "TOO SLOW", ifelse(d$response == d$stimulus, "CORRECT", "INCORRECT"))
check_rows(d$feedback == exp_fb, "feedback text matches response / stimulus / timeout", d)
check_rows(aided == (d$auto_on == 1), "auto_on == 1 exactly on AUTOMATION1 / AUTOMATION2 trials", d)
check_rows(!aided | (d$aid_label %in% design$responses), "aid_label in {BLACK, WHITE} on aided trials", d)
check_rows(!aided | same(d$aid_correct, ifelse(d$aid_label == d$stimulus, "TRUE", "FALSE")),
           "aid_correct == (aid_label == stimulus) on aided trials", d)
check_rows(!aided | same(d$aid_accuracy_setting, unname(acc_by_block[d$block])),
           "aid_accuracy_setting == 0.95 (AUTOMATION1) / 0.65 (AUTOMATION2)", d)
check_rows(!aided | (d$aid_transparency_level == design$aid_transparency & d$aid_onset_ms == design$aid_onset_ms &
                       d$aid_onset_ms_rel == 0),
           "aid transparency 'none' and aid onset 0 ms (with the samples) on aided trials", d)
check_rows(aided | (is.na(d$aid_label) & is.na(d$aid_correct) & is.na(d$aid_accuracy_setting) &
                      is.na(d$aid_transparency_level)),
           "aid fields empty on CALIBRATION and MANUAL trials (MANUAL shows the masked ##### banner)", d)

# ---------------------------------------------------------------------------
section("Samples and difficulty (staircase replayed; fixed delta from the calibration summary)")
signed <- d$vblack_prop - 0.5
check_rows(d$n_vblack + d$n_vwhite == n_dots, sprintf("n_vblack + n_vwhite == %d", n_dots), d)
check_rows(abs(d$n_vblack - n_dots * d$vblack_prop) <= 0.5 + 1e-9, sprintf("n_vblack == round(%d * vblack_prop)", n_dots), d)
check_rows((d$n_vblack > d$n_vwhite) == (d$stimulus == "BLACK"), "stimulus is BLACK iff n_vblack > n_vwhite", d)
st <- design$staircase
check_rows(abs(signed) >= st$delta_min - 1e-12 & abs(signed) <= st$delta_max + 1e-12,
           "|vblack_prop - 0.5| within [delta_min, delta_max]", d)
check_rows(ifelse(calib, d$difficulty_mode == "staircase", d$difficulty_mode == "fixed_delta"),
           "difficulty_mode staircase on CALIBRATION, fixed_delta otherwise", d)
check_rows(!calib | abs(abs(signed) - d$delta_stair_realised) < 1e-9, "CALIBRATION: |vblack_prop - .5| == delta_stair_realised", d)
check_rows(calib | (is.na(d$delta_stair_realised) & is.na(d$delta_stair_mean) & is.na(d$delta_step_down_used)),
           "staircase fields empty outside CALIBRATION", d)
size <- if (expect_pilot) "pilot" else "full"
burnin <- st[[size]]$burnin_trials
summary_n <- st[[size]]$summary_last_n
step_down_at <- function(t) ifelse(t >= burnin, st$delta_step_down_min,
                                   st$delta_step_down + (t - 1) / (burnin - 1) * (st$delta_step_down_min - st$delta_step_down))
ratio <- st$target_acc / (1 - st$target_acc)
cal_path <- file.path(data_dir, "data_virus_calibration.csv")
cal <- if (file.exists(cal_path)) read_text(cal_path) else tibble()
if (nrow(cal)) cal$participant_id <- as.integer(cal$participant_id)
for (pid in sort(unique(d$participant_id[calib]))) {
  x <- d[calib & d$participant_id == pid, ]
  tag <- sprintf("participant %d CALIBRATION", pid)
  prev <- c(st$delta_init, head(x$delta_stair_mean, -1))
  down <- step_down_at(x$trial)
  expected <- ifelse(x$correct == "TRUE", pmax(st$delta_min, prev - down), pmin(st$delta_max, prev + down * ratio))
  check(all(abs(x$delta_step_down_used - down) < 1e-12) && all(abs(x$delta_step_up_used - down * ratio) < 1e-12),
        sprintf("%s: step sizes follow the burn-in schedule (%g -> %g by trial %d; up = %g x down)",
                tag, st$delta_step_down, st$delta_step_down_min, burnin, ratio))
  check(all(abs(x$delta_stair_mean - expected) < 1e-9),
        sprintf("%s: staircase replayed exactly (down after correct, up after error or timeout)", tag))
  cr <- cal[cal$participant_id == pid, ]
  if (check(nrow(cr) == 1L, sprintf("%s: one staircase summary", tag))) {
    last <- tail(x$delta_stair_realised[x$trial > burnin], summary_n)
    check(abs(num(cr$delta_block_mean) - mean(last)) < 1e-12 && abs(num(cr$delta_block_sd) - sd(last)) < 1e-12 &&
            num(cr$n_trials_summarised) == length(last) && abs(num(cr$delta_mean_final) - tail(x$delta_stair_mean, 1)) < 1e-12,
          sprintf("%s: summary = mean / sd of the last %d post-burn-in realised deltas", tag, length(last)))
    main <- d[!calib & d$participant_id == pid, ]
    check(all(abs(main$delta_fixed_mean - num(cr$delta_block_mean)) < 1e-15) &&
            all(abs(main$delta_fixed_sd - num(cr$delta_block_sd)) < 1e-15),
          sprintf("participant %d main blocks: delta_fixed_mean / sd == the calibration summary", pid))
  }
}

# ---------------------------------------------------------------------------
section("RT and timeout coding (ptb_queue_flip_v1)")
check_rows(is.na(d$rt_s) == timeout, "rt_s NA iff TIMEOUT", d)
check_rows(is.na(d$rt_ms) == timeout, "rt_ms NA iff TIMEOUT", d)
check_rows(is.na(d$response_timestamp_s) == timeout, "response_timestamp_s NA iff TIMEOUT", d)
check_rows(is.na(d$response_readout_delay_s) == timeout, "response_readout_delay_s NA iff TIMEOUT", d)
check_rows(is.finite(d$stimulus_onset_s), "stimulus_onset_s finite on every trial", d)
check_rows(timeout | abs(d$rt_s - (d$response_timestamp_s - d$stimulus_onset_s)) < 1e-9,
           "rt_s == response_timestamp_s - stimulus_onset_s (|diff| < 1e-9 s)", d)
check_rows(timeout | (d$rt_s >= 0 & d$rt_s < d$trial_deadline_s), "0 <= rt_s < trial_deadline_s", d)
check_rows(timeout | abs(d$rt_ms - 1000 * d$rt_s) < 1e-6, "rt_ms == 1000 * rt_s", d)
check_rows(d$trial_deadline_s == deadline_s, sprintf("trial_deadline_s == %g", deadline_s), d)
check_rows(d$rt_timing_version == "ptb_queue_flip_v1", "rt_timing_version == ptb_queue_flip_v1", d)
check_rows(d$rt_backend_version == "3.0.22.2", "rt_backend_version == 3.0.22.2", d)
check_rows(!is.na(d$n_ignored_pre_onset_keydowns) & d$n_ignored_pre_onset_keydowns >= 0 &
             d$n_ignored_pre_onset_keydowns == round(d$n_ignored_pre_onset_keydowns),
           "n_ignored_pre_onset_keydowns is a non-negative integer", d)
check_rows(timeout | d$response_readout_delay_s >= 0, "response_readout_delay_s >= 0", d)
check_rows(d$fixation_onset_s < d$stimulus_onset_s & d$feedback_onset_s > d$stimulus_onset_s,
           "fixation onset < stimulus onset < feedback onset", d)
check_rows(timeout | d$feedback_onset_s >= d$response_timestamp_s, "feedback after the response", d)
onset_increasing <- d %>% group_by(participant_id, run_timestamp) %>%
  summarise(ok = all(diff(stimulus_onset_s) > 0), .groups = "drop")
check(all(onset_increasing$ok), "stimulus onsets strictly increase within each launch")

# ---------------------------------------------------------------------------
section("Display sync")
allowed_sync <- c("vsync_verified", if (allow_dummy) "dummy_driver")
check_rows(d$display_sync %in% allowed_sync,
           sprintf("display_sync in {%s}", paste(allowed_sync, collapse = ", ")), d)
vs <- d$display_sync == "vsync_verified"
check_rows(!vs | (is.finite(d$display_refresh_hz) & d$display_refresh_hz >= 24 & d$display_refresh_hz <= 250),
           "display_refresh_hz in [24, 250] Hz on vsync_verified trials", d)
check_rows(!is.na(d$n_late_flips) & d$n_late_flips >= 0, "n_late_flips is a non-negative count", d)
check_rows(is.na(d$max_flip_interval_s) | d$max_flip_interval_s > 0, "max_flip_interval_s > 0 when present", d)
check_rows(d$n_motion_steps >= 1, "n_motion_steps >= 1", d)
late <- d %>% group_by(participant_id) %>%
  summarise(sync = paste(unique(display_sync), collapse = "/"),
            refresh_hz = round(median(display_refresh_hz, na.rm = TRUE), 2),
            trials_with_late_flips = sum(n_late_flips > 0), late_flips = sum(n_late_flips),
            max_flip_interval_ms = round(1000 * suppressWarnings(max(max_flip_interval_s, na.rm = TRUE)), 2),
            .groups = "drop")
print(as.data.frame(late), row.names = FALSE)
dc_path <- file.path(data_dir, "data_virus_display_checks.csv")
if (check(file.exists(dc_path), "data_virus_display_checks.csv exists")) {
  dc <- read_text(dc_path)
  dc$participant_id <- as.integer(dc$participant_id)
  per_launch <- d %>% distinct(participant_id, run_timestamp, display_sync, display_refresh_hz)
  joined <- per_launch %>% left_join(dc %>% select(participant_id, run_timestamp, sync_mode, refresh_hz),
                                     by = c("participant_id", "run_timestamp"))
  check(nrow(per_launch) == nrow(distinct(d, participant_id, run_timestamp)) &&
          all(!is.na(joined$sync_mode) & joined$sync_mode == joined$display_sync) &&
          all(same(round(joined$display_refresh_hz, 6), round(num(joined$refresh_hz), 6))),
        "one display check per launch; sync mode and refresh rate match the trial rows")
}

# ---------------------------------------------------------------------------
section("Session structure and counterbalancing")
n_design <- unlist(design$n_trials[[size]])            # per block (condition) total
part_n <- unlist(design$part_n_trials[[size]])        # per part
participants <- sort(unique(d$participant_id))
info("%d participant(s): %s; %d launch(es); expected session size: %s", length(participants),
     paste(participants, collapse = ", "), nrow(distinct(d, participant_id, run_timestamp)), size)
if (!is.null(expect_n)) {
  check(length(participants) == as.integer(expect_n), sprintf("expected %s participants", expect_n))
}
check_rows(d$pilot == as.numeric(expect_pilot), sprintf("pilot == %d on every row", as.integer(expect_pilot)), d)
check_rows(grepl("_PILOT$", d$run_timestamp) == (d$pilot == 1), "run_timestamp carries _PILOT iff pilot == 1", d)
for (pid in participants) {
  x <- d[d$participant_id == pid, ]
  tag <- sprintf("participant %d", pid)
  row <- cb_table[cb_table$counterbalance_row == as.character(((pid - 1L) %% design$cycle_n) + 1L), ]
  order <- c(design$calibration_block, strsplit(row$block_order, "|", fixed = TRUE)[[1]])
  n_total <- sum(n_design[order])
  check(identical(as.integer(x$global_trial), seq_len(n_total)),
        sprintf("%s global_trial contiguous 1..%d (complete session)", tag, n_total),
        sprintf("seen %d rows", nrow(x)))
  # The session's parts in global_trial order: CALIBRATION, then each condition's parts 1..n back to back;
  # block_idx = the block's position in the session (the same for all of its parts).
  exp_block <- rep(order, n_parts[order])
  exp_part <- unlist(lapply(order, function(b) seq_len(n_parts[[b]])))
  exp_idx <- rep(seq_along(order), n_parts[order])
  blocks_seen <- x %>% group_by(block_idx, part) %>%
    summarise(block = first(block), nb = n_distinct(block), launches = n_distinct(run_timestamp), n = n(),
              first_gt = min(global_trial), last_gt = max(global_trial), .groups = "drop") %>%
    arrange(first_gt)
  check(all(blocks_seen$nb == 1L) && identical(blocks_seen$block, unname(exp_block)) &&
          identical(as.integer(blocks_seen$part), as.integer(exp_part)) &&
          identical(as.integer(blocks_seen$block_idx), as.integer(exp_idx)),
        paste(tag, "part sequence", paste(sprintf("%d %s/%d", exp_idx, exp_block, exp_part), collapse = " > ")),
        paste("seen:", paste(sprintf("%s %s/%s", blocks_seen$block_idx, blocks_seen$block, blocks_seen$part),
                             collapse = " > ")))
  check(all(head(blocks_seen$last_gt, -1) + 1 == tail(blocks_seen$first_gt, -1)) &&
          all(blocks_seen$last_gt - blocks_seen$first_gt + 1 == blocks_seen$n),
        paste(tag, "each part's trials consecutive, and each condition's parts consecutive and in order"))
  check(all(blocks_seen$launches == 1L), paste(tag, "each part recorded in one launch"))
  launches <- unique(x$run_timestamp)
  if (length(launches) > 1L) info("%s: %d launches (%s)", tag, length(launches), paste(launches, collapse = ", "))
  check(all(x$counterbalance_row == as.numeric(row$counterbalance_row)) &&
          all(x$condition_order_idx == as.numeric(row$condition_order_idx)) &&
          all(x$block_order == row$block_order) &&
          all(x$key_black == row$key_black) && all(x$key_white == row$key_white) &&
          all(x$keymap_flip == ifelse(row$key_flip == "1", "TRUE", "FALSE")),
        sprintf("%s counterbalance row %s (order %s, %s = V-BLACK) matches the table", tag,
                row$counterbalance_row, row$condition_order_idx, row$key_black))
  for (b in unique(x$block)) {
    xb <- x[x$block == b, ]
    check(identical(as.integer(xb$block_trial_idx), seq_len(n_design[[b]])) &&
            all(xb$trial == xb$block_trial_idx - (xb$part - 1) * part_n[[b]]) &&
            all(tapply(xb$trial, xb$part, function(t) identical(as.integer(t), seq_len(part_n[[b]])))),
          sprintf("%s %s: %d part(s) of trials 1..%d; block_trial_idx 1..%d", tag, b, n_parts[[b]], part_n[[b]],
                  n_design[[b]]), sprintf("seen %d", nrow(xb)))
  }
}

# ---------------------------------------------------------------------------
section("Exact schedules per part and per condition (recomputed from trial rows)")
round_half_up <- function(x) floor(x + 0.5)
# k = number of parts summed in a cell (1 for a part, n_parts for a condition total): each part's schedule is exact
# (build_block_schedule), so a condition's counts are the sums of its parts' exact counts. Class split of the aid
# errors: within 0.5 of proportional per part (exact for the full design: 5 + 5 / 35 + 35 per part).
schedule_checks <- function(cells, unit, k) {
  pn <- cells$n / k
  bad_class <- with(cells, !(n_black >= k * floor(pn / 2) & n_black <= k * ceiling(pn / 2)))
  check(!any(bad_class), sprintf("half V-BLACK samples in every %s (%d)", unit, nrow(cells)),
        with(cells[bad_class, ], sprintf("participant %d %s %s: %d/%d", participant_id, block, label, n_black, n)))
  ac <- cells[cells$block %in% names(acc_by_block), ]
  if (!nrow(ac)) return(invisible(ac))
  acc <- unname(acc_by_block[ac$block])
  k_ac <- if (length(k) > 1) k[cells$block %in% names(acc_by_block)] else k
  n_correct <- k_ac * round_half_up(ac$n / k_ac * acc)
  n_err <- ac$n - n_correct
  ok_n <- ac$n_aid_correct == n_correct
  check(all(ok_n), sprintf("aid-correct count == %s in every aided %s", if (all(k_ac == 1)) "round(n x accuracy)"
                           else "the sum of its parts' round(n x accuracy)", unit),
        with(ac[!ok_n, ], sprintf("participant %d %s %s: %d/%d", participant_id, block, label, n_aid_correct, n)))
  prop <- n_err * ac$n_black / ac$n
  ok_split <- abs(ac$n_err_black - prop) <= 0.5 * k_ac + 1e-9
  check(all(ok_split), sprintf("aid errors split across V-BLACK / V-WHITE in proportion to class size in every %s", unit),
        with(ac[!ok_split, ], sprintf("participant %d %s %s: %d / %d", participant_id, block, label, n_err_black,
                                      n_err_white)))
  invisible(ac)
}
cell_summary <- function(x) summarise(x, n = n(), n_black = sum(stimulus == "BLACK"),
                                      n_aid_correct = sum(aid_correct == "TRUE"),
                                      n_err_black = sum(aid_correct == "FALSE" & stimulus == "BLACK"),
                                      n_err_white = sum(aid_correct == "FALSE" & stimulus == "WHITE"), .groups = "drop")
part_cells <- d %>% group_by(participant_id, block, part) %>% cell_summary() %>% mutate(label = paste("part", part))
check(all(part_cells$n == part_n[part_cells$block]), sprintf("every part has its designed size (%s)",
      paste(sprintf("%s %d", names(part_n), part_n), collapse = ", ")))
ac_part <- schedule_checks(part_cells, "part", 1)
cond_cells <- d %>% group_by(participant_id, block) %>% cell_summary() %>% mutate(label = "total")
ac_cond <- schedule_checks(cond_cells, "condition (sum of its exact parts)", unname(n_parts[cond_cells$block]))
if (nrow(ac_part)) {
  print(as.data.frame(ac_part %>% group_by(block, part) %>%
                        summarise(parts = n(), n = first(n), aid_correct = paste(unique(n_aid_correct), collapse = "/"),
                                  errors_black_white = paste(unique(paste0(n_err_black, "/", n_err_white)), collapse = " "),
                                  .groups = "drop")), row.names = FALSE)
  print(as.data.frame(ac_cond %>% group_by(block) %>%
                        summarise(conditions = n(), n = first(n), aid_correct = paste(unique(n_aid_correct), collapse = "/"),
                                  errors_black_white = paste(unique(paste0(n_err_black, "/", n_err_white)), collapse = " "),
                                  .groups = "drop")), row.names = FALSE)
}

# ---------------------------------------------------------------------------
section("Post-block sliders and questionnaire (once per block, after its last part)")
# The launch of each block's last part: the post-block measures follow it (block_idx = the block's).
last_parts <- d %>% filter(part == n_parts[block]) %>%
  distinct(participant_id, run_timestamp, block, last_idx = block_idx)
sl_path <- file.path(data_dir, "data_virus_sliders_all.csv")
if (check(file.exists(sl_path), "data_virus_sliders_all.csv exists")) {
  sl <- read_text(sl_path)
  sl$participant_id <- as.integer(sl$participant_id)
  got <- sl %>% group_by(participant_id, run_timestamp, block) %>%
    summarise(keys = paste(sort(question_key), collapse = ","), idx = paste(unique(block_idx), collapse = "/"),
              .groups = "drop")
  exp_keys <- vapply(design$slider_keys_by_block, paste, "", collapse = ",")
  j <- last_parts %>% left_join(got, by = c("participant_id", "run_timestamp", "block"))
  check(all(!is.na(j$keys) & j$keys == exp_keys[j$block] & j$idx == as.character(j$last_idx)) &&
          nrow(got) == nrow(last_parts),
        "one slider set per block, after its last part (own accuracy; plus the aid's accuracy after aided blocks)")
  r <- num(sl$response_percent)
  check(all(!is.na(r) & r >= 0 & r <= 100 & r == round(r)), "slider responses are whole percentages 0-100")
}
q <- design$questionnaire
pq_path <- file.path(data_dir, "data_virus_postblock_all.csv")
if (any(aided) && check(file.exists(pq_path), "data_virus_postblock_all.csv exists")) {
  pq <- read_text(pq_path)
  pq$participant_id <- as.integer(pq$participant_id)
  got <- pq %>% group_by(participant_id, run_timestamp, block) %>%
    summarise(n = n(), idx = paste(unique(block_idx), collapse = "/"), .groups = "drop")
  blocks_run <- last_parts %>% filter(block %in% q$blocks)
  j <- blocks_run %>% left_join(got, by = c("participant_id", "run_timestamp", "block"))
  check(all(!is.na(j$n) & j$n == q$n_items & j$idx == as.character(j$last_idx)) && nrow(got) == nrow(blocks_run),
        sprintf("%d trust items after each aided block's last part, none after the others", q$n_items))
  r <- num(pq$response)
  check(all(!is.na(r) & r >= q$scale_min & r <= q$scale_max & r == round(r)),
        sprintf("questionnaire responses are integers %d-%d", q$scale_min, q$scale_max))
}

# ---------------------------------------------------------------------------
section("Pupil-ready display: brightness disc and per-trial luminance")
check_rows(is.finite(d$stim_mean_lum) & d$stim_mean_lum > 0 & d$stim_mean_lum < 1 & is.finite(d$lum_ref_5050),
           "stim_mean_lum and lum_ref_5050 recorded (relative luminance in (0, 1))", d)
check_rows(abs(d$stim_lum_diff_pct - 100 * (d$stim_mean_lum / d$lum_ref_5050 - 1)) < 2e-3,
           "stim_lum_diff_pct == 100 x (stim_mean_lum / lum_ref_5050 - 1)", d)
check_rows(is.finite(d$screen_lum_diff_pct), "screen_lum_diff_pct recorded", d)
check_rows(d$brightness_disc_grey >= 0 & d$brightness_disc_grey <= 255 &
             d$brightness_disc_grey == round(d$brightness_disc_grey), "brightness_disc_grey is a grey level 0-255", d)
per_launch <- d %>% group_by(participant_id, run_timestamp) %>%
  summarise(n_disc = n_distinct(brightness_disc_grey), n_ref = n_distinct(lum_ref_5050), .groups = "drop")
check(all(per_launch$n_disc == 1L & per_launch$n_ref == 1L), "one disc grey and one 50/50 reference per launch")
big <- abs(signed) >= 0.02
check_rows(!big | sign(d$stim_lum_diff_pct) == ifelse(d$stimulus == "BLACK", -1, 1),
           "V-BLACK samples darker / V-WHITE lighter than the 50/50 reference (|delta| >= 0.02)", d)
lum <- d %>% group_by(stimulus) %>%
  summarise(n = n(), mean_pct = round(mean(stim_lum_diff_pct), 3), min_pct = round(min(stim_lum_diff_pct), 3),
            max_pct = round(max(stim_lum_diff_pct), 3), screen_mean_pct = round(mean(screen_lum_diff_pct), 3),
            .groups = "drop")
print(as.data.frame(lum), row.names = FALSE)
if (nrow(d) > 2) {
  slope <- unname(coef(lm(stim_lum_diff_pct ~ signed, data = data.frame(stim_lum_diff_pct = d$stim_lum_diff_pct,
                                                                         signed = -signed)))[2])
  info("dish luminance change per unit V-WHITE excess: %.1f %% per 1.0 (i.e. %.2f %% per 0.01 delta)", slope, slope / 100)
}

# ---------------------------------------------------------------------------
section("Eye tracking (every part of a condition; never CALIBRATION)")
modes <- sort(unique(d$et_mode))
info("et_mode: %s", paste(sprintf("%s (%d rows)", modes, as.integer(table(d$et_mode)[modes])), collapse = ", "))
check_rows(d$et_mode %in% design$eyetracker_modes, "et_mode is a known mode", d)
check_rows(et_blocks | (d$et_mode == "none" & is.na(d$edf_file) & is.na(d$et_trialid) & is.na(d$et_onset_tracker_ms) &
                          is.na(d$et_clock_getsecs_s) & is.na(d$et_clock_tracker_ms) & is.na(d$et_clock_gap_ms) &
                          is.na(d$et_msg_max_send_ms) & is.na(d$et_n_msgs_in_window)),
           "CALIBRATION not eye-tracked: et_mode none, every other tracker column blank", d)
if (expect_pilot || allow_no_et) {
  info("et_mode other than eyelink accepted on condition rows (%s)",
       if (expect_pilot) "--expect-pilot" else "--allow-no-eyetracker")
} else {
  check_rows(!et_blocks | d$et_mode == "eyelink", "et_mode == eyelink on every non-pilot condition row", d)
}
per_session_mode <- d %>% filter(block %in% design$eye_tracked_blocks) %>% group_by(participant_id) %>%
  summarise(n = n_distinct(et_mode), .groups = "drop")
check(all(per_session_mode$n == 1L), "one eye-tracker mode per participant (condition rows)")
tracked <- et_blocks & d$et_mode != "none"
check_rows(!tracked | (!is.na(d$edf_file) & nzchar(d$edf_file)), "edf_file recorded on tracked rows", d)
check_rows(!tracked | same(d$et_trialid, sprintf("B%dP%dT%d", as.integer(d$block_idx), as.integer(d$part),
                                                 as.integer(d$trial))),
           "et_trialid == B<block_idx>P<part>T<trial> on tracked rows", d)
check_rows(!tracked | same(basename(sub("\\.(edf|asc)$", "", d$edf_file, ignore.case = TRUE)),
                           sprintf("results_p%03d_%s_b%02d_%s_P%d", as.integer(d$participant_id), d$run_timestamp,
                                   as.integer(d$block_idx), d$block, as.integer(d$part))),
           "edf_file == results_pNNN_<ts>_bNN_<BLOCK>_P<part> (one EDF per part) on tracked rows", d)
check_rows(!tracked | (d$et_n_msgs_in_window == 1 & is.finite(d$et_msg_max_send_ms) & d$et_msg_max_send_ms >= 0),
           "one message (STIM_ONSET) inside each response window, send time logged", d)
clocked <- d$et_mode %in% c("eyelink", "simulated")
check_rows(!clocked | (is.finite(d$et_onset_tracker_ms) & is.finite(d$et_clock_gap_ms) & d$et_clock_gap_ms >= 0),
           "tracker-clock onset and clock-pair gap on eyelink/simulated rows", d)
if (any(clocked)) {
  inc <- d %>% filter(clocked) %>% group_by(participant_id, run_timestamp) %>%
    summarise(ok = all(diff(et_onset_tracker_ms) > 0), .groups = "drop")
  check(all(inc$ok), "et_onset_tracker_ms strictly increases within each launch")
  slope <- d %>% filter(clocked) %>% group_by(participant_id, run_timestamp) %>%
    summarise(ms_per_s = if (n() > 1) unname(coef(lm(et_onset_tracker_ms ~ stimulus_onset_s))[2]) else NA_real_,
              max_gap_ms = round(max(et_clock_gap_ms), 4), max_msg_ms = round(max(et_msg_max_send_ms), 4),
              .groups = "drop")
  check(all(is.na(slope$ms_per_s) | abs(slope$ms_per_s - 1000) < 1),
        "tracker clock runs at 1000 ms per GetSecs s (+/- 0.1%)")
  print(as.data.frame(slope), row.names = FALSE)
}
tb_path <- file.path(data_dir, "data_virus_tracker_blocks.csv")
if (check(file.exists(tb_path), "data_virus_tracker_blocks.csv exists")) {
  tb <- read_text(tb_path)
  blocks <- d %>% filter(block %in% design$eye_tracked_blocks) %>%
    group_by(participant_id, run_timestamp, block_idx, block, part) %>%
    summarise(n_rows = n(), mode = first(et_mode), edf = first(edf_file), n_edf = n_distinct(edf_file),
              .groups = "drop")
  check(all(blocks$n_edf == 1L), "one EDF file per part of every condition")
  if (nrow(tb)) {
    tb$participant_id <- as.integer(tb$participant_id)
    tb$block_idx <- as.integer(tb$block_idx)
    tb$part <- as.integer(tb$part)
    check(!any(tb$block %in% design$calibration_block), "no tracker-block row (EDF) for CALIBRATION")
    dup <- tb %>% count(participant_id, run_timestamp, block_idx, part) %>% filter(n > 1)
    check(nrow(dup) == 0L, "no duplicate tracker-block rows (one per part)")
    j <- blocks %>% left_join(tb, by = c("participant_id", "run_timestamp", "block_idx", "part"), suffix = c("", ".tb"))
    tag <- sprintf("participant %s block %s %s part %s", j$participant_id, j$block_idx, j$block, j$part)
    check(all(!is.na(j$block.tb)) && all(j$block.tb == j$block, na.rm = TRUE),
          "one tracker-block row (EDF) per exported part of every condition (same block name)",
          tag[is.na(j$block.tb) | j$block.tb != j$block])
    tracked_blocks <- j$mode != "none"
    exp_status <- unname(unlist(design$edf_transfer_ok)[j$mode])
    check(all(!tracked_blocks | (!is.na(j$edf_transfer_status) & j$edf_transfer_status == exp_status)),
          "EDF transfer OK for every tracked block (eyelink: ok)",
          paste(tag, j$edf_transfer_status)[tracked_blocks & (is.na(j$edf_transfer_status) | j$edf_transfer_status != exp_status)])
    has_file <- j$mode %in% c("eyelink", "simulated")
    check(all(!has_file | (num(j$edf_bytes) > 0)), "EDF (or simulated ASC) file has bytes",
          tag[has_file & !(num(j$edf_bytes) > 0)])
    check(all(!tracked_blocks | (!is.na(j$edf_local_path) & basename(j$edf_local_path) == j$edf)),
          "trial rows name the block's EDF file",
          tag[tracked_blocks & (is.na(j$edf_local_path) | basename(j$edf_local_path) != j$edf)])
    check(all(!tracked_blocks | num(j$n_trials_recorded) == j$n_rows), "trials recorded == trial rows per part",
          tag[tracked_blocks & num(j$n_trials_recorded) != j$n_rows])
    hosts <- tb %>% filter(!is.na(edf_host_name) & edf_host_name != "")
    check(all(grepl("^[A-Za-z0-9_]{1,8}$", hosts$edf_host_name)), "Host PC EDF names <= 8 characters [A-Za-z0-9_]")
    check(!anyDuplicated(hosts$edf_host_name), "Host PC EDF names unique (reruns never overwrite)")
    check(all(num(tb$blocking_calls_in_window) == 0), "no blocking tracker call inside a response window")
    first_of_launch <- tb %>% arrange(block_idx, part) %>% group_by(participant_id, run_timestamp) %>%
      slice_head(n = 1) %>% ungroup()
    check(all(first_of_launch$calibration_done == "1" | first_of_launch$et_mode %in% c("dummy", "none")),
          "calibration + validation at the first eye-tracked part of every launch (part 1 of the first condition)")
    extra <- tb %>% anti_join(blocks, by = c("participant_id", "run_timestamp", "block_idx", "part"))
    if (nrow(extra)) {
      info("%d part(s) started but not exported (launch ended early; run again with --block [--part]): %s",
           nrow(extra),
           paste(sprintf("p%d %s %s part %s (%s trials recorded, EDF %s)", extra$participant_id, extra$run_timestamp,
                         extra$block, extra$part, extra$n_trials_recorded, extra$edf_transfer_status),
                 collapse = "; "))
      rerun <- extra %>% semi_join(d, by = c("participant_id", "block", "part"))
      check(nrow(rerun) == nrow(extra), "every unexported part was run again in a later launch")
    }
    val <- tb %>% filter(!is.na(validation_avg_err_deg)) %>%
      transmute(participant_id, run_timestamp, block_idx, block, part, avg = num(validation_avg_err_deg),
                max = num(validation_max_err_deg), drift = drift_check_status)
    if (nrow(val)) {
      print(as.data.frame(val), row.names = FALSE)
      bad <- val %>% filter(!(avg < 0.5 & max < 1.0))
      if (nrow(bad)) warn(sprintf("%d validation(s) above the recommended avg < 0.5 / max < 1.0 deg (not enforced)", nrow(bad)))
    }
  } else {
    check(nrow(blocks) == 0L, "tracker-block rows present for the condition parts")
  }
}

# ---------------------------------------------------------------------------
section("Screen geometry and AOIs (padded; never overlap; STIM is a circle)")
ppd <- d$screen_width_px / d$screen_width_cm * 2 * d$view_distance_cm * tan(pi / 360)
check_rows(abs(d$px_per_deg - ppd) < 1e-3, "px_per_deg == width_px / width_cm * 2 * distance * tan(0.5 deg)", d)
check_rows(d$aoi_pad_deg == design$aoi_pad_deg, sprintf("aoi_pad_deg == %g", design$aoi_pad_deg), d)
geom <- d %>% group_by(participant_id, run_timestamp) %>%
  summarise(screen = paste(unique(paste0(screen_width_px, "x", screen_height_px)), collapse = "/"),
            width_cm = paste(unique(screen_width_cm), collapse = "/"),
            distance_cm = paste(unique(view_distance_cm), collapse = "/"),
            px_per_deg = round(first(px_per_deg), 2),
            aoi_sets = n_distinct(do.call(paste, across(all_of(aoi_cols)))), .groups = "drop")
print(as.data.frame(geom %>% select(-aoi_sets)), row.names = FALSE)
check(all(!grepl("/", geom$screen) & !grepl("/", geom$width_cm) & !grepl("/", geom$distance_cm)),
      "one screen geometry per launch")
check(all(geom$aoi_sets == 1L), "AOIs identical on every trial of a launch (static layout)")
shape <- unlist(design$aoi_shapes)
aoi <- function(name) {
  p <- paste0("aoi_", tolower(name), "_")
  list(name = name, shape = shape[[name]], x = d[[paste0(p, "x")]], y = d[[paste0(p, "y")]],
       w = d[[paste0(p, "w")]], h = d[[paste0(p, "h")]], pad = d[[paste0(p, "pad")]])
}
all_aoi <- lapply(setNames(design$aoi_names, design$aoi_names), aoi)
check_rows(Reduce(`&`, lapply(all_aoi, function(a) is.finite(a$x) & is.finite(a$y) & a$w > 0 & a$h > 0 &
                                     a$pad > 0 & a$pad <= design$aoi_pad_deg * d$px_per_deg + 1e-3)),
           "every AOI has a finite box and a pad in (0, 1 deg]", d)
circles <- names(shape)[shape == "ELLIPSE"]
for (nm in circles) check_rows(abs(all_aoi[[nm]]$w - all_aoi[[nm]]$h) < 1e-3, sprintf("%s AOI is a circle", nm), d)
shrink <- function(a) {          # the unpadded region
  a$x <- a$x + a$pad; a$y <- a$y + a$pad; a$w <- a$w - 2 * a$pad; a$h <- a$h - 2 * a$pad; a
}
gap <- function(a, b) {          # exact shortest distance between two regions (0 if they touch / overlap)
  if (a$shape == "ELLIPSE" && b$shape == "ELLIPSE") {
    return(pmax(0, sqrt((a$x + a$w / 2 - b$x - b$w / 2)^2 + (a$y + a$h / 2 - b$y - b$h / 2)^2) - a$w / 2 - b$w / 2))
  }
  if (a$shape == "ELLIPSE" || b$shape == "ELLIPSE") {
    if (b$shape == "ELLIPSE") { tmp <- a; a <- b; b <- tmp }
    cx <- a$x + a$w / 2; cy <- a$y + a$h / 2
    nx <- pmin(pmax(cx, b$x), b$x + b$w); ny <- pmin(pmax(cy, b$y), b$y + b$h)
    return(pmax(0, sqrt((cx - nx)^2 + (cy - ny)^2) - a$w / 2))
  }
  dx <- pmax(b$x - (a$x + a$w), a$x - (b$x + b$w), 0)
  dy <- pmax(b$y - (a$y + a$h), a$y - (b$y + b$h), 0)
  sqrt(dx^2 + dy^2)
}
min_sep <- design$aoi_min_separation_px
names_ <- design$aoi_names
raw <- lapply(all_aoi, shrink)
nominal <- design$aoi_pad_deg * d$px_per_deg
inflate <- function(a, p) { a$x <- a$x - p; a$y <- a$y - p; a$w <- a$w + 2 * p; a$h <- a$h + 2 * p; a }
pair_limit <- function(a, b) {   # largest equal pad <= 1 deg keeping a and b (padded alike) >= min_sep apart
  full <- gap(inflate(a, nominal), inflate(b, nominal)) >= min_sep
  lo <- 0 * nominal; hi <- nominal
  for (i in 1:60) {                # bisection (exact shapes: near a rectangle corner the gap shrinks faster than 2p)
    mid <- (lo + hi) / 2
    ok <- gap(inflate(a, mid), inflate(b, mid)) >= min_sep
    lo <- ifelse(ok, mid, lo); hi <- ifelse(ok, hi, mid)
  }
  ifelse(full, nominal, lo)
}
for (a in names_) {
  others <- setdiff(names_, a)
  limit <- Reduce(pmin, lapply(others, function(b) pair_limit(raw[[a]], raw[[b]])), nominal)
  check_rows(abs(all_aoi[[a]]$pad - limit) < 2e-3,
             sprintf("%s pad == min(1 deg, largest pad keeping every neighbour (padded alike) >= %g px away)",
                     a, min_sep), d)
}
for (i in seq_along(names_)) for (k in seq_along(names_)) if (i < k) {
  a <- all_aoi[[names_[i]]]; b <- all_aoi[[names_[k]]]
  check_rows(gap(a, b) >= min_sep - 2e-3,
             sprintf("padded %s and %s never overlap (>= %g px apart)", names_[i], names_[k], min_sep), d)
}
pads <- d %>% group_by(screen = paste0(screen_width_px, "x", screen_height_px), width_cm = screen_width_cm,
                       distance_cm = view_distance_cm) %>%
  summarise(across(all_of(paste0("aoi_", aoi_lower, "_pad")), ~ round(first(.x) / first(px_per_deg), 3)),
            .groups = "drop")
info("AOI pads in deg (below 1 deg only where two AOIs are < 2 deg + 1 px apart):")
print(as.data.frame(pads), row.names = FALSE)
# EyeLink calibration / validation targets: the smallest area (to 0.01) whose rows reach every AOI's centre,
# capped (rounding down) so the rows stay CALIBRATION_EDGE_MARGIN_DEG (1 deg) inside the screen edge, and never
# below the EyeLink default 0.83 (virus_task.calibration_area_proportion)
if (exists("tb") && nrow(tb) && "calibration_area_proportion" %in% names(tb)) {
  content <- d %>% mutate(reach = Reduce(pmax, lapply(raw, function(a) abs(a$y + a$h / 2 - screen_height_px / 2)))) %>%
    group_by(participant_id, run_timestamp) %>%
    summarise(height = first(screen_height_px), ppd = first(px_per_deg), reach = max(reach), .groups = "drop")
  cal <- tb %>% filter(et_mode != "none") %>%
    distinct(participant_id, run_timestamp, calibration_area_proportion, validation_area_proportion) %>%
    inner_join(content, by = c("participant_id", "run_timestamp")) %>%
    mutate(y_prop = num(sub("^\\S+\\s+", "", calibration_area_proportion)), half = height / 2,
           need = ceiling(round(reach / half * 100, 6)) / 100,
           cap = floor(round((half - 1.0 * ppd) / half * 100, 6)) / 100,
           expected = pmax(0.83, pmin(need, cap)),
           target_top = half * (1 - y_prop), target_bottom = half * (1 + y_prop))
  if (nrow(cal)) {
    check(all(cal$calibration_area_proportion == cal$validation_area_proportion),
          "validation area == calibration area")
    ok <- abs(cal$y_prop - cal$expected) < 1e-9
    check(all(ok), "calibration target rows reach every AOI centre, at least 1 deg inside the screen edge",
          sprintf("p%d %s: area y %.2f, expected %.2f", cal$participant_id, cal$run_timestamp,
                  cal$y_prop, cal$expected)[!ok])
    info("calibration / validation area (x y): %s; target rows at y %s (%s deg inside the edge)",
         paste(unique(cal$calibration_area_proportion), collapse = ", "),
         paste(unique(sprintf("%.1f-%.1f", cal$target_top, cal$target_bottom)), collapse = ", "),
         paste(unique(sprintf("%.2f", cal$target_top / cal$ppd)), collapse = ", "))
  }
}

# ---------------------------------------------------------------------------
section("Report only: RT200 rule, timeouts, ignored presses, readout delay, accuracy")
rep <- d %>% group_by(participant_id, block_idx, block, part) %>%
  summarise(n = n(), timeouts = sum(response == "TIMEOUT"),
            accuracy = round(mean(correct == "TRUE"), 3),
            answered_lt_200ms = sum(!is.na(rt_s) & rt_s < 0.200),
            ignored_pre_onset = sum(n_ignored_pre_onset_keydowns),
            median_rt_s = round(median(rt_s, na.rm = TRUE), 3),
            max_readout_ms = round(1000 * suppressWarnings(max(response_readout_delay_s, na.rm = TRUE)), 2),
            .groups = "drop")
print(as.data.frame(rep), row.names = FALSE)
modelled <- d[!calib, ]
info("RT200 rule (analysis): exclude answered trials with rt_s < 0.200 (n = %d in modelled blocks); rt_s == 0.200 kept; timeouts kept (n = %d)",
     sum(!is.na(modelled$rt_s) & modelled$rt_s < 0.200), sum(modelled$response == "TIMEOUT"))

cat("\n")
if (length(warns)) cat(sprintf("%d warning(s).\n", length(warns)))
if (length(failures)) {
  cat(sprintf("VALIDATION FAIL: %d check(s) failed.\n", length(failures)))
  quit(status = 1)
}
cat("VALIDATION PASS\n")
