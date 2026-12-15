# Collated-data contract for the complementarity task (Exp 2).
#
# Usage:
#   Rscript tests/validate_collated_data.R <data_dir> [--allow-dummy-display] [--expect-pilot]
#
# Reads the files written by collate_data.R in <data_dir> (data_complementarity_all.csv,
# ..._display_checks.csv, ..._sliders_all.csv, ..._trust_all.csv and ..._propensity.csv),
# prints a report and exits with status 1 if any check fails. The design rules
# (counterbalancing, runs, aid-correct counts) are re-derived here independently
# of python/virus_task.py.
#
# --allow-dummy-display  accept display_sync == "dummy_driver" (simulations only)
# --expect-pilot         expect pilot-length sessions (pilot == 1); otherwise full sessions (pilot == 0)

suppressPackageStartupMessages({
  library("dplyr")
  library("readr")
})

args <- commandArgs(trailingOnly = TRUE)
allow_dummy <- "--allow-dummy-display" %in% args
expect_pilot <- "--expect-pilot" %in% args
args <- setdiff(args, c("--allow-dummy-display", "--expect-pilot"))
DATA_DIR <- if (length(args) >= 1) args[[1]] else "data"

failures <- character()
check <- function(ok, msg) {
  ok <- isTRUE(all(ok))
  if (!ok) failures <<- c(failures, msg)
  invisible(ok)
}
cat_line <- function(...) cat(..., "\n", sep = "")

# ---- design constants (mirror the README / task design) -------------------------------------
TOL <- 1e-9
N_DOTS <- 3600
BLOCK_NAMES <- c("MANUAL", "SHARED", "INDEPENDENT", "COMPLEMENTARY")
AIDED <- BLOCK_NAMES[-1]
AID_CORRECT_PER_200 <- list(SHARED = c(hard = 130, easy = 190), INDEPENDENT = c(hard = 160, easy = 160),
                            COMPLEMENTARY = c(hard = 190, easy = 130))
DEADLINE_S <- 5
N_RUNS <- 8
N <- if (expect_pilot) list(warmup = 10, fit = 50, run = 10) else list(warmup = 20, fit = 380, run = 50)
CYCLE <- 48
SLIDERS_MANUAL <- "perc_self_correct"
SLIDERS_AIDED <- c("perc_auto_correct", "perc_auto_correct_blue", "perc_auto_correct_orange")
SLIDER_COLOUR <- c(perc_auto_correct_blue = "skyblue", perc_auto_correct_orange = "vermillion")
N_TRUST <- 6
PROPENSITY_KEYS <- c("ptt_usually_trust", "ptt_distrust", "ptt_rely", "ptt_tendency", "ptt_easy",
                     "ptt_little_knowledge")
PROPENSITY_REVERSED <- "ptt_distrust"

# Six 4-row Latin squares: square k starts from MANUAL followed by the k-th ordering of the
# other three conditions; row r of a square swaps conditions by the bits of r.
THREE <- list(c(1, 2, 3), c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), c(3, 1, 2), c(3, 2, 1))

counterbalance <- function(pid) {
  i <- (pid - 1) %% CYCLE
  order_row <- i %% 24
  square <- order_row %/% 4
  r <- order_row %% 4
  blocks <- BLOCK_NAMES[bitwXor(c(0L, as.integer(THREE[[square + 1]])), as.integer(r)) + 1]
  # Keys alternate and reverse in the second 24 rows.
  key_flip <- xor(i %% 2 == 1, i >= 24)
  # Colours change every two rows; squares 2-4 start with mapping 2.
  colour_idx <- if (xor(r >= 2, square %in% 1:3)) 2 else 1
  # Blocks start easy-hard-hard-easy or the reverse, following the keys in squares 1-3
  # and opposing them in squares 4-6.
  start <- if (xor(key_flip, square >= 3)) c("hard", "easy", "easy", "hard") else c("easy", "hard", "hard", "easy")
  colour_of <- if (colour_idx == 1) c(hard = "skyblue", easy = "vermillion") else
    c(hard = "vermillion", easy = "skyblue")
  list(row = i + 1, order_idx = order_row + 1, blocks = blocks, label = paste(blocks, collapse = "|"),
       key_flip = key_flip, colour_idx = colour_idx, colour_of = colour_of, start = setNames(start, blocks))
}

# Aid-correct trials in the k-th run (1-4) of a difficulty: running totals are the exact rate, rounded half up.
aid_correct_count <- function(block, difficulty, k) {
  rate <- AID_CORRECT_PER_200[[block]][[difficulty]] / 200
  up <- function(x) floor(x + 0.5 + 1e-9)
  up(rate * N$run * k) - up(rate * N$run * (k - 1))
}

# ---- read --------------------------------------------------------------------------------
trials_path <- file.path(DATA_DIR, "data_complementarity_all.csv")
display_path <- file.path(DATA_DIR, "data_complementarity_display_checks.csv")
if (!file.exists(trials_path)) stop("Missing ", trials_path, call. = FALSE)
if (!file.exists(display_path)) stop("Missing ", display_path, call. = FALSE)
raw <- read_csv(trials_path, col_types = cols(.default = col_character()), progress = FALSE)
displays <- read_csv(display_path, col_types = cols(.default = col_character()), progress = FALSE)
read_optional <- function(name) {
  path <- file.path(DATA_DIR, name)
  if (!file.exists(path)) {
    failures <<- c(failures, paste("missing", name))
    return(NULL)
  }
  read_csv(path, col_types = cols(.default = col_character()), progress = FALSE)
}
sliders <- read_optional("data_complementarity_sliders_all.csv")
trust <- read_optional("data_complementarity_trust_all.csv")
propensity <- read_optional("data_complementarity_propensity.csv")

required <- c(
  "participant_id", "run_timestamp", "block", "block_idx", "pilot", "block_type", "condition",
  "counterbalance_row", "condition_order_idx", "block_order", "colour_mapping_idx", "start_difficulty",
  "run_idx", "border_colour",
  "aid_acc_hard_setting", "aid_acc_easy_setting", "trial_deadline_s", "key_black", "key_white", "keymap_flip",
  "trial", "global_trial", "difficulty", "delta_used", "delta_hard", "delta_easy", "easy_capped",
  "calibration_source", "qp_is_warmup", "qp_delta_chosen", "vblack_prop", "n_vblack", "n_vwhite", "auto_on",
  "aid_correct_planned", "stimulus", "aid_label", "aid_correct", "response", "correct", "feedback", "rt_s",
  "rt_timing_version", "rt_backend_version", "stimulus_onset_s", "response_timestamp_s",
  "n_ignored_pre_onset_keydowns", "response_readout_delay_s", "display_sync", "display_refresh_hz",
  "n_late_flips", "max_flip_interval_s", "n_motion_steps"
)
missing <- setdiff(required, names(raw))
if (length(missing)) {
  cat_line("FAIL: missing columns: ", paste(missing, collapse = ", "))
  quit(status = 1)
}

num <- function(x) suppressWarnings(as.numeric(x))
d <- raw |>
  mutate(
    pid = as.integer(participant_id), trial_n = as.integer(trial), gtrial = as.integer(global_trial),
    rt = num(rt_s), onset = num(stimulus_onset_s), ts = num(response_timestamp_s),
    readout = num(response_readout_delay_s), deadline = num(trial_deadline_s),
    nb = as.integer(n_vblack), nw = as.integer(n_vwhite), delta = num(delta_used),
    timeout = response == "TIMEOUT", aided = block_type == "AIDED"
  )

# ---- codings ------------------------------------------------------------------------------
check(d$response %in% c("BLACK", "WHITE", "TIMEOUT"), "response outside BLACK/WHITE/TIMEOUT")
check(d$stimulus %in% c("BLACK", "WHITE"), "stimulus outside BLACK/WHITE")
check(d$block_type %in% c("CALIBRATION", "MANUAL", "AIDED"), "unknown block_type")
check(ifelse(is.na(d$condition), d$block == "CALIBRATION", d$condition == tolower(d$block)),
      "condition must be the lower-case block name, and blank only for CALIBRATION")
check(d$correct %in% c("TRUE", "FALSE"), "correct is not literal TRUE/FALSE (timeouts must be FALSE)")
check(d$correct == ifelse(d$response == d$stimulus, "TRUE", "FALSE"), "correct != (response == stimulus)")
check((d$nb > d$nw) == (d$stimulus == "BLACK") & d$nb + d$nw == N_DOTS, "stimulus/dot counts inconsistent")
check(abs(abs(d$nb - N_DOTS / 2) / N_DOTS - d$delta) < TOL, "|n_vblack - 1800| / 3600 != delta_used")
a <- d[d$aided, ]
u <- d[!d$aided, ]
check(a$auto_on == "1" & a$aid_label %in% c("BLACK", "WHITE"), "aided trial without a BLACK/WHITE aid label")
check(a$aid_correct %in% c("TRUE", "FALSE") & a$aid_correct == ifelse(a$aid_label == a$stimulus, "TRUE", "FALSE"),
      "aid_correct != (aid_label == stimulus) on aided trials")
check(a$aid_correct == a$aid_correct_planned, "aid_correct differs from the planned aid accuracy")
check(u$auto_on == "0" & is.na(u$aid_label) & is.na(u$aid_correct) & is.na(u$aid_correct_planned),
      "aid fields present on unaided trials")
check(d$feedback == ifelse(d$timeout, "TOO SLOW", ifelse(d$correct == "TRUE", "CORRECT", "INCORRECT")),
      "feedback text inconsistent with the response")

# ---- timing -------------------------------------------------------------------------------
check(is.na(d$rt) == d$timeout, "rt_s must be NA exactly on TIMEOUT trials")
ans <- d[!d$timeout, ]
check(abs(ans$rt - (ans$ts - ans$onset)) < TOL, "rt_s != response_timestamp_s - stimulus_onset_s")
check(ans$rt >= 0 & ans$rt < ans$deadline, "rt_s outside [0, deadline)")
check(is.na(d$ts[d$timeout]) & is.na(d$readout[d$timeout]), "timeouts with a response timestamp/readout delay")
check(ans$readout >= 0, "negative readout delay")
check(d$rt_timing_version == "ptb_queue_flip_v1", "rt_timing_version != ptb_queue_flip_v1")
check(d$rt_backend_version == "3.0.22.2", "rt_backend_version != 3.0.22.2")
check(d$deadline == DEADLINE_S, "trial_deadline_s != 5")
check(is.finite(d$onset), "non-finite stimulus onset")
check(as.integer(d$n_ignored_pre_onset_keydowns) >= 0, "negative n_ignored_pre_onset_keydowns")
check(as.integer(d$n_motion_steps) >= 1, "n_motion_steps < 1")
ok_sync <- if (allow_dummy) c("vsync_verified", "dummy_driver") else "vsync_verified"
check(d$display_sync %in% ok_sync, paste0("display_sync not in {", paste(ok_sync, collapse = ", "), "}"))
check(displays$sync_mode %in% ok_sync, "a launch's display check is not vsync_verified")
launch_sync <- distinct(d, participant_id, run_timestamp, display_sync, display_refresh_hz)
joined <- inner_join(launch_sync, displays, by = c("participant_id", "run_timestamp"))
check(nrow(launch_sync) == n_distinct(paste(d$participant_id, d$run_timestamp)) &&
        nrow(joined) == nrow(launch_sync), "every launch needs exactly one display check")
check(joined$display_sync == joined$sync_mode, "trial display_sync differs from the launch's display check")
check(is.na(num(joined$display_refresh_hz)) == is.na(num(joined$refresh_hz)) &
        (is.na(num(joined$refresh_hz)) | abs(num(joined$display_refresh_hz) - num(joined$refresh_hz)) < 1e-6),
      "trial display_refresh_hz differs from the display check")

# ---- sessions -----------------------------------------------------------------------------
check(d$pilot == if (expect_pilot) "1" else "0", if (expect_pilot) "non-pilot rows with --expect-pilot" else
        "pilot rows found (use --expect-pilot for pilot data)")
dup <- d |> count(pid, gtrial) |> filter(n > 1)
check(nrow(dup) == 0, "duplicate global_trial within a participant")

for (p in sort(unique(d$pid))) {
  x <- d[d$pid == p, ]
  x <- x[order(x$gtrial), ]
  tag <- sprintf("p%03d: ", p)
  cb <- counterbalance(p)
  blocks <- c("CALIBRATION", cb$blocks)
  block_n <- setNames(c(N$warmup + N$fit, rep(N_RUNS * N$run, 4)), blocks)
  total <- sum(block_n)
  check(identical(x$gtrial, seq_len(total)), paste0(tag, "global_trial is not 1..", total, " (incomplete session?)"))
  blocks_seen <- unique(x$block)
  check(identical(blocks_seen, blocks), paste0(tag, "block sequence differs from the design"))
  for (b in intersect(blocks, blocks_seen)) {
    xb <- x[x$block == b, ]
    check(length(unique(xb$run_timestamp)) == 1, paste0(tag, b, " spans launches"))
    check(identical(xb$trial_n, seq_len(block_n[[b]])), paste0(tag, b, " trials are not 1..", block_n[[b]]))
    check(xb$block_idx == as.character(match(b, blocks)), paste0(tag, b, " block_idx"))
    check(xb$block_type == (if (b %in% AIDED) "AIDED" else b), paste0(tag, b, " block_type"))
  }
  check(x$counterbalance_row == cb$row & x$condition_order_idx == cb$order_idx &
          x$colour_mapping_idx == cb$colour_idx & x$block_order == cb$label,
        paste0(tag, "counterbalance fields differ from the table"))
  keys <- if (cb$key_flip) c("J", "D") else c("D", "J")
  check(x$keymap_flip == (if (cb$key_flip) "TRUE" else "FALSE") & x$key_black == keys[1] & x$key_white == keys[2],
        paste0(tag, "key mapping differs from the table"))

  # calibration
  cal <- x[x$block_type == "CALIBRATION", ]
  check(sum(cal$qp_is_warmup == "1") == N$warmup && sum(cal$qp_is_warmup == "0") == N$fit,
        paste0(tag, "calibration warm-up/fit counts"))
  check(abs(sum(cal$stimulus == "BLACK") - sum(cal$stimulus == "WHITE")) <= 1, paste0(tag, "calibration colours"))
  check(is.na(cal$run_idx) & is.na(cal$border_colour) & is.na(cal$start_difficulty),
        paste0(tag, "CALIBRATION has run/border fields"))
  fit <- cal[cal$qp_is_warmup == "0", ]
  check(abs(num(fit$qp_delta_chosen) - fit$delta) < TOL, paste0(tag, "qp_delta_chosen != delta_used"))

  # fixed levels after calibration
  post <- x[x$block_type != "CALIBRATION", ]
  check(length(unique(post$delta_hard)) == 1 && length(unique(post$delta_easy)) == 1,
        paste0(tag, "hard/easy levels change within the session"))
  check(post$difficulty %in% c("hard", "easy"), paste0(tag, "difficulty outside hard/easy"))
  check(abs(post$delta - ifelse(post$difficulty == "hard", num(post$delta_hard), num(post$delta_easy))) < TOL,
        paste0(tag, "delta_used differs from the calibrated level"))

  # conditions: 8 alternating runs, border by difficulty, exact aid-correct counts
  for (b in intersect(cb$blocks, blocks_seen)) {
    m <- x[x$block == b, ]
    start <- cb$start[[b]]
    other <- setdiff(c("hard", "easy"), start)
    check(m$start_difficulty == start, paste0(tag, b, " start_difficulty differs from the table"))
    check(identical(as.integer(m$run_idx), rep(seq_len(N_RUNS), each = N$run)), paste0(tag, b, " run_idx"))
    acc <- AID_CORRECT_PER_200[[b]]
    if (is.null(acc)) {
      check(is.na(m$aid_acc_hard_setting) & is.na(m$aid_acc_easy_setting), paste0(tag, b, " has aid settings"))
    } else {
      check(num(m$aid_acc_hard_setting) == acc[["hard"]] / 200 & num(m$aid_acc_easy_setting) == acc[["easy"]] / 200,
            paste0(tag, b, " aid accuracy settings"))
    }
    for (k in seq_len(N_RUNS)) {
      r <- m[m$run_idx %in% as.character(k), ]
      run_tag <- paste0(tag, b, " run ", k)
      level <- if (k %% 2 == 1) start else other
      check(nrow(r) == N$run && all(r$difficulty == level), paste0(run_tag, " difficulty does not alternate as designed"))
      check(r$border_colour == cb$colour_of[[level]], paste0(run_tag, " border colour differs from the mapping"))
      check(sum(r$stimulus == "BLACK") == N$run / 2, paste0(run_tag, " BLACK/WHITE balance"))
      if (b %in% AIDED) {
        check(sum(r$aid_correct == "TRUE") == aid_correct_count(b, level, (k + 1) %/% 2),
              paste0(run_tag, " aid-correct count"))
        wrong <- r$stimulus[r$aid_correct == "FALSE"]
        check(abs(sum(wrong == "BLACK") - sum(wrong == "WHITE")) <= 1,
              paste0(run_tag, " aid errors are not split evenly over BLACK and WHITE"))
      }
    }
    if (b %in% AIDED) for (level in c("hard", "easy")) {
      ml <- m[m$difficulty == level, ]
      check(200 * sum(ml$aid_correct == "TRUE") == acc[[level]] * nrow(ml),
            paste0(tag, b, " ", level, " aid accuracy over the block is not exact"))
    }
  }

  # sliders and trust: one complete set per block, in order
  for (b in blocks) {
    if (!is.null(sliders)) {
      sb <- sliders[sliders$participant_id == as.character(p) & sliders$block == b, ]
      expected <- if (b %in% AIDED) SLIDERS_AIDED else SLIDERS_MANUAL
      if (check(identical(sb$question_key, expected) && identical(as.integer(sb$question_idx), seq_along(expected)),
                paste0(tag, b, " slider items differ from the design"))) {
        check(num(sb$response_percent) >= 0 & num(sb$response_percent) <= 100, paste0(tag, b, " slider response range"))
        colour <- unname(SLIDER_COLOUR[expected])
        level <- names(cb$colour_of)[match(colour, cb$colour_of)]
        check(identical(sb$border_colour, colour) && identical(sb$difficulty, level),
              paste0(tag, b, " blue/orange sliders: colour or difficulty"))
      }
    }
    if (!is.null(trust)) {
      tb <- trust[trust$participant_id == as.character(p) & trust$block == b, ]
      check(identical(as.integer(tb$question_idx), if (b %in% AIDED) seq_len(N_TRUST) else integer()),
            paste0(tag, b, " trust items differ from the design"))
      check(num(tb$response) %in% 1:5, paste0(tag, b, " trust responses outside 1-5"))
    }
  }
  if (!is.null(propensity)) {
    pp <- propensity[propensity$participant_id == as.character(p), ]
    if (check(identical(pp$item_key, PROPENSITY_KEYS) && identical(as.integer(pp$item_idx), seq_along(PROPENSITY_KEYS)),
              paste0(tag, "propensity to trust: not exactly one complete set of items"))) {
      reversed <- pp$item_key %in% PROPENSITY_REVERSED
      check(length(unique(pp$run_timestamp)) == 1, paste0(tag, "propensity answers span launches"))
      check(num(pp$response) %in% 1:5, paste0(tag, "propensity responses outside 1-5"))
      check(num(pp$reverse_scored) == as.numeric(reversed) &
              num(pp$response_scored) == ifelse(reversed, 6 - num(pp$response), num(pp$response)),
            paste0(tag, "propensity reverse scoring"))
      check(pp$pilot == (if (expect_pilot) "1" else "0"), paste0(tag, "propensity pilot status"))
    }
  }
}
if (!is.null(propensity)) check(propensity$participant_id %in% d$participant_id, "propensity answers without trials")

# ---- report -------------------------------------------------------------------------------
cat_line("Collated data: ", trials_path)
cat_line("participants: ", n_distinct(d$pid), "; rows: ", nrow(d), "; launches: ",
         n_distinct(paste(d$participant_id, d$run_timestamp)), "; pilot expected: ", expect_pilot)
cat_line("display_sync: ", paste(names(table(d$display_sync)), table(d$display_sync), sep = "=", collapse = ", "),
         "; refresh Hz: ", paste(sort(unique(d$display_refresh_hz)), collapse = ", "))
lf <- as.integer(d$n_late_flips)
cat_line("late flips: ", sum(lf), " in ", sum(lf > 0), " of ", nrow(d), " trials (",
         sprintf("%.2f", 100 * mean(lf > 0)), "%); max flip interval ",
         sprintf("%.2f", 1000 * max(num(d$max_flip_interval_s), na.rm = TRUE)), " ms")
cat_line("pre-onset key presses ignored: ", sum(as.integer(d$n_ignored_pre_onset_keydowns)), " in ",
         sum(as.integer(d$n_ignored_pre_onset_keydowns) > 0), " trials")
modelled <- d[d$block_type != "CALIBRATION", ]
cat_line("RT200 (modelled blocks): ", sum(!modelled$timeout & modelled$rt < 0.2), " answered trials < 0.200 s ",
         "(excluded); ", sum(!modelled$timeout & modelled$rt == 0.2), " exactly 0.200 s (kept); ",
         sum(!modelled$timeout & modelled$rt == 0), " at 0.000 s")
cat_line("readout delay (answered): median ", sprintf("%.2f", 1000 * median(ans$readout)), " ms, max ",
         sprintf("%.2f", 1000 * max(ans$readout)), " ms")
to <- d |> group_by(block) |> summarise(n = n(), timeouts = sum(timeout), .groups = "drop") |>
  mutate(block = factor(block, c("CALIBRATION", BLOCK_NAMES))) |> arrange(block)
cat_line("timeouts per block: ", paste0(to$block, "=", to$timeouts, collapse = ", "))
acc <- d |> filter(block_type != "CALIBRATION") |> group_by(condition, difficulty) |>
  summarise(acc = mean(correct == "TRUE"), .groups = "drop")
cat_line("accuracy: ", paste0(acc$condition, "/", acc$difficulty, "=", sprintf("%.3f", acc$acc), collapse = ", "))
if (!is.null(propensity)) {
  scored <- tapply(num(propensity$response_scored), propensity$participant_id, mean)
  cat_line("propensity to trust (scored, 1-5): mean ", sprintf("%.2f", mean(scored)), ", range ",
           paste(sprintf("%.2f", range(scored)), collapse = "-"))
}

if (length(failures)) {
  cat_line("\nFAIL (", length(failures), " checks):")
  for (f in unique(failures)) cat_line("  - ", f)
  quit(status = 1)
}
cat_line("\nPASS: collated data meet the contract")
