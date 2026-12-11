# Collated-data contract for the complementarity task (Exp 2).
#
# Usage:
#   Rscript tests/validate_collated_data.R <data_dir> [--allow-dummy-display] [--expect-pilot]
#
# Reads <data_dir>/data_complementarity_all.csv and
# <data_dir>/data_complementarity_display_checks.csv (written by collate_data.R),
# prints a report and exits with status 1 if any check fails. The design rules
# (counterbalancing, run sequence, aid-correct counts) are re-derived here
# independently of python/virus_task.py.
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
RUN_TYPE_ORDER <- c("shared", "complementary", "independent")
COLOURS <- c("skyblue", "yellow", "vermillion")
AID_ACC <- list(shared = c(hard = .65, easy = .95), complementary = c(hard = .95, easy = .65),
                independent = c(hard = .80, easy = .80))
DEADLINE_S <- 5
N <- if (expect_pilot) {
  list(warmup = 10, fit = 50, manual = 20, run = 10)
} else {
  list(warmup = 20, fit = 400, manual = 100, run = 100)
}
BLOCKS <- c("CALIBRATION", "MANUAL_PRE", sprintf("RUN%02d", 1:12), "MANUAL_POST")
BLOCK_N <- setNames(c(N$warmup + N$fit, N$manual, rep(N$run, 12), N$manual), BLOCKS)

permutations <- list(c(1, 2, 3), c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), c(3, 1, 2), c(3, 2, 1))  # itertools order

counterbalance <- function(pid) {
  row <- (pid - 1) %% 36
  order_idx <- row %/% 6
  colour_idx <- (row %% 6) %/% 2
  base <- RUN_TYPE_ORDER[permutations[[order_idx + 1]]]
  sequence <- unlist(lapply(0:3, function(cycle) {
    shift <- cycle %% 3
    c(base[(shift + 1):3], base[seq_len(shift)])
  }))
  letters <- toupper(substr(sequence, 1, 1))
  label <- paste(vapply(split(letters, rep(1:4, each = 3)), paste, "", collapse = ""), collapse = "|")
  colour_of <- setNames(COLOURS[((seq_along(RUN_TYPE_ORDER) - 1 + colour_idx) %% 3) + 1], RUN_TYPE_ORDER)
  list(row = row + 1, order_idx = order_idx + 1, colour_idx = colour_idx + 1, key_flip = row %% 2 == 1,
       sequence = sequence, label = label, colour_of = colour_of)
}

cumulative_count <- function(rate, n, occurrence) {
  target <- rate * n
  floor(target * (occurrence + 1) + 0.5) - floor(target * occurrence + 0.5)
}

aid_correct_counts <- function(run_type, occurrence, n) {
  acc <- AID_ACC[[run_type]]
  n_hard <- n %/% 2
  n_easy <- n - n_hard
  total <- floor(0.8 * n + 0.5)
  if (acc[["hard"]] <= acc[["easy"]]) {
    hard <- cumulative_count(acc[["hard"]], n_hard, occurrence)
    easy <- total - hard
  } else {
    easy <- cumulative_count(acc[["easy"]], n_easy, occurrence)
    hard <- total - easy
  }
  c(hard = max(0, min(n_hard, hard)), easy = max(0, min(n_easy, easy)))
}

# ---- read --------------------------------------------------------------------------------
trials_path <- file.path(DATA_DIR, "data_complementarity_all.csv")
display_path <- file.path(DATA_DIR, "data_complementarity_display_checks.csv")
if (!file.exists(trials_path)) stop("Missing ", trials_path, call. = FALSE)
if (!file.exists(display_path)) stop("Missing ", display_path, call. = FALSE)
raw <- read_csv(trials_path, col_types = cols(.default = col_character()), progress = FALSE)
displays <- read_csv(display_path, col_types = cols(.default = col_character()), progress = FALSE)

required <- c(
  "participant_id", "run_timestamp", "block", "block_idx", "pilot", "block_type", "counterbalance_row",
  "run_order_idx", "colour_mapping_idx", "run_sequence", "run_idx", "run_type", "border_colour",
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
    timeout = response == "TIMEOUT", aided = block_type == "RUN"
  )

# ---- codings ------------------------------------------------------------------------------
check(d$response %in% c("BLACK", "WHITE", "TIMEOUT"), "response outside BLACK/WHITE/TIMEOUT")
check(d$stimulus %in% c("BLACK", "WHITE"), "stimulus outside BLACK/WHITE")
check(d$block_type %in% c("CALIBRATION", "MANUAL", "RUN"), "unknown block_type")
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
  total <- sum(BLOCK_N)
  check(identical(x$gtrial, seq_len(total)), paste0(tag, "global_trial is not 1..", total, " (incomplete session?)"))
  blocks_seen <- unique(x$block)
  check(identical(blocks_seen, BLOCKS), paste0(tag, "block sequence differs from the design"))
  for (b in intersect(BLOCKS, blocks_seen)) {
    xb <- x[x$block == b, ]
    check(length(unique(xb$run_timestamp)) == 1, paste0(tag, b, " spans launches"))
    check(identical(xb$trial_n, seq_len(BLOCK_N[[b]])), paste0(tag, b, " trials are not 1..", BLOCK_N[[b]]))
    check(xb$block_idx == as.character(match(b, BLOCKS)), paste0(tag, b, " block_idx"))
  }
  check(x$counterbalance_row == cb$row & x$run_order_idx == cb$order_idx &
          x$colour_mapping_idx == cb$colour_idx & x$run_sequence == cb$label,
        paste0(tag, "counterbalance fields differ from the table"))
  keys <- if (cb$key_flip) c("J", "D") else c("D", "J")
  check(x$keymap_flip == (if (cb$key_flip) "TRUE" else "FALSE") & x$key_black == keys[1] & x$key_white == keys[2],
        paste0(tag, "key mapping differs from the table"))

  # calibration
  cal <- x[x$block_type == "CALIBRATION", ]
  check(sum(cal$qp_is_warmup == "1") == N$warmup && sum(cal$qp_is_warmup == "0") == N$fit,
        paste0(tag, "calibration warm-up/fit counts"))
  check(abs(sum(cal$stimulus == "BLACK") - sum(cal$stimulus == "WHITE")) <= 1, paste0(tag, "calibration colours"))
  fit <- cal[cal$qp_is_warmup == "0", ]
  check(abs(num(fit$qp_delta_chosen) - fit$delta) < TOL, paste0(tag, "qp_delta_chosen != delta_used"))

  # fixed levels after calibration
  post <- x[x$block_type != "CALIBRATION", ]
  check(length(unique(post$delta_hard)) == 1 && length(unique(post$delta_easy)) == 1,
        paste0(tag, "hard/easy levels change within the session"))
  check(post$difficulty %in% c("hard", "easy"), paste0(tag, "difficulty outside hard/easy"))
  check(abs(post$delta - ifelse(post$difficulty == "hard", num(post$delta_hard), num(post$delta_easy))) < TOL,
        paste0(tag, "delta_used differs from the calibrated level"))

  # manual blocks
  for (b in c("MANUAL_PRE", "MANUAL_POST")) {
    m <- x[x$block == b, ]
    check(is.na(m$run_type) & is.na(m$border_colour) & is.na(m$run_idx), paste0(tag, b, " has run/border fields"))
    for (lev in c("hard", "easy")) {
      ml <- m[m$difficulty == lev, ]
      n_lev <- if (lev == "hard") N$manual %/% 2 else N$manual - N$manual %/% 2
      check(nrow(ml) == n_lev, paste0(tag, b, " ", lev, " count"))
      check(abs(sum(ml$stimulus == "BLACK") - sum(ml$stimulus == "WHITE")) <= 1, paste0(tag, b, " colour balance"))
    }
  }

  # aided runs
  occurrence <- setNames(rep(0, 3), RUN_TYPE_ORDER)
  totals <- list()
  for (i in 1:12) {
    b <- sprintf("RUN%02d", i)
    r <- x[x$block == b, ]
    if (!nrow(r)) next
    type <- cb$sequence[i]
    check(r$run_type == type & r$run_idx == as.character(i), paste0(tag, b, " run type differs from the sequence"))
    check(r$border_colour == cb$colour_of[[type]], paste0(tag, b, " border colour differs from the mapping"))
    check(num(r$aid_acc_hard_setting) == AID_ACC[[type]][["hard"]] &
            num(r$aid_acc_easy_setting) == AID_ACC[[type]][["easy"]], paste0(tag, b, " aid accuracy settings"))
    expected <- aid_correct_counts(type, occurrence[[type]], N$run)
    occurrence[[type]] <- occurrence[[type]] + 1
    for (lev in c("hard", "easy")) {
      rl <- r[r$difficulty == lev, ]
      n_lev <- if (lev == "hard") N$run %/% 2 else N$run - N$run %/% 2
      check(nrow(rl) == n_lev, paste0(tag, b, " ", lev, " count"))
      check(sum(rl$aid_correct == "TRUE") == expected[[lev]], paste0(tag, b, " ", lev, " aid-correct count"))
      check(abs(sum(rl$stimulus == "BLACK") - sum(rl$stimulus == "WHITE")) <= 1, paste0(tag, b, " colour balance"))
      key <- paste(type, lev)
      totals[[key]] <- (if (is.null(totals[[key]])) 0 else totals[[key]]) + c(sum(rl$aid_correct == "TRUE"), nrow(rl))
    }
    check(sum(r$aid_correct == "TRUE") == floor(0.8 * N$run + 0.5), paste0(tag, b, " run aid accuracy != 80%"))
  }
  if (!expect_pilot && length(totals) == 6) {
    for (key in names(totals)) {
      parts <- strsplit(key, " ")[[1]]
      check(abs(totals[[key]][1] / totals[[key]][2] - AID_ACC[[parts[1]]][[parts[2]]]) < 1e-12,
            paste0(tag, key, " aid accuracy across the 4 runs is not exact"))
    }
  }
  for (type in RUN_TYPE_ORDER) {
    check(length(unique(x$border_colour[x$run_type %in% type])) == 1, paste0(tag, type, " uses several colours"))
  }
}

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
  mutate(block = factor(block, BLOCKS)) |> arrange(block)
cat_line("timeouts per block: ", paste0(to$block, "=", to$timeouts, collapse = ", "))
acc <- d |> filter(block_type != "CALIBRATION") |> group_by(block_type, difficulty) |>
  summarise(acc = mean(correct == "TRUE"), .groups = "drop")
cat_line("accuracy: ", paste0(acc$block_type, "/", acc$difficulty, "=", sprintf("%.3f", acc$acc), collapse = ", "))

if (length(failures)) {
  cat_line("\nFAIL (", length(failures), " checks):")
  for (f in unique(failures)) cat_line("  - ", f)
  quit(status = 1)
}
cat_line("\nPASS: collated data meet the contract")
