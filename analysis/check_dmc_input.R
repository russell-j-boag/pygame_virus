# DMC2 input checks for analysis/prepare_dmc_trials.py output.
#
# Usage: Rscript analysis/check_dmc_input.R <snapshot_dir>/trials.csv
#
# Replicates (copies; does not source) the input checks of the DMC pipeline in
# aid_reliance_2026_awrl_lba: current_trials() / read_trials() in R/inference.R
# (manifest hashes, observation mask, contiguous trials), response_observed() in
# R/shared_pmdc.R, and the per-study data checks of R/time_pressure.R (tp_data)
# and R/virus_atc.R (vat_data), adapted to this design (deadline 5 s, Aid NONE on
# manual trials, one condition per block, one difficulty and border colour per run). Exit 1 on failure.

suppressPackageStartupMessages(library("jsonlite"))

args <- commandArgs(trailingOnly = TRUE)
path <- if (length(args)) args[[1]] else "analysis_outputs/dmc/trials.csv"
folder <- dirname(path)
RT_MIN_S <- 0.2
response_levels <- c("BLACK", "WHITE")
sha_file <- function(f) {
  # as R/inference.R; digest is optional here (Python's hashlib is the fallback)
  if (requireNamespace("digest", quietly = TRUE)) return(digest::digest(file = f, algo = "sha256"))
  py <- Sys.which(c("python", "python3"))
  py <- py[nzchar(py)][1]
  system2(py, c("-c", shQuote(sprintf("import hashlib,sys;print(hashlib.sha256(open(sys.argv[1],'rb').read()).hexdigest())")),
                shQuote(f)), stdout = TRUE)[[1]]
}

failures <- character()
check <- function(ok, msg) {
  if (!isTRUE(all(ok))) failures <<- c(failures, msg)
}

# current_trials(): manifest and file hashes
manifest_path <- file.path(folder, "manifest.json")
if (!file.exists(path) || !file.exists(manifest_path)) {
  cat("FAIL: missing", path, "or its manifest.json\n")
  quit(status = 1)
}
m <- fromJSON(manifest_path)
check(grepl("^[0-9a-f]{20}$", m$snapshot_id), "snapshot_id is not a 20-hex id")
for (f in names(m$files)) {
  check(basename(f) == f && sha_file(file.path(folder, f)) == m$files[[f]], paste("hash mismatch:", f))
}

# read_trials()
response_observed <- function(rt, timeout) timeout | (is.finite(rt) & rt >= RT_MIN_S)
d <- read.csv(path, na.strings = c("NA", ""), stringsAsFactors = FALSE)
check(nrow(d) == m$trials && length(unique(d$subjects)) == m$participants, "row/participant counts != manifest")
for (n in c("timeout", "observe", "feedback_available")) d[[n]] <- as.logical(d[[n]])
check(!anyNA(d$observe) && !any(d$observe & !response_observed(d$rt, d$timeout)),
      "Observation mask admits an invalid or below-threshold RT")
check(!anyDuplicated(paste(d$subjects, d$trials)) && all(d$deadline > 0), "duplicate trials or deadline <= 0")
d <- d[order(d$subjects, d$trials), ]
for (s in unique(d$subjects)) {
  check(identical(as.integer(d$trials[d$subjects == s]), seq_len(sum(d$subjects == s))),
        paste(s, "trials are not 1..N"))
}

# tp_data() / vat_data() equivalents
req <- c("subjects", "trials", "task_block", "block_trial", "population", "S", "Aid", "R", "rt", "deadline",
         "timeout", "observe", "strength", "time", "learn")
check(all(req %in% names(d)), paste("missing:", paste(setdiff(req, names(d)), collapse = ", ")))
check(!anyNA(d$subjects) && !"calibration_group" %in% names(d) && all(d$population == "ALL"),
      "subjects/population/calibration_group")
check(all(d$deadline == 5) && all(is.na(d$learn)), "deadline must be 5 and learn NA")
check(all(is.finite(d$strength)) && all(d$strength >= 0) && all(is.finite(d$time)) && all(d$time >= 0 & d$time <= 1),
      "strength/time out of range")
check(all(d$S %in% response_levels) && all(d$Aid %in% c("NONE", response_levels)), "S/Aid levels")
check(all(d$timeout | d$R %in% response_levels), "R levels on answered trials")
check(all(d$timeout | (is.finite(d$rt) & d$rt <= d$deadline)), "answered RT not finite or beyond the deadline")
check(all(d$observe == (d$timeout | d$rt >= RT_MIN_S)), "observe != timeout | rt >= 0.2")
check(all(!d$timeout | (is.infinite(d$rt) & is.na(d$R))), "timeouts must have rt Inf and R NA (right-censored)")
check(all((d$Aid == "NONE") == (d$block_type == "MANUAL")), "Aid NONE exactly on manual trials")
check(all((d$Aid == "NONE") == (d$condition == "manual")) &&
        all(d$condition %in% c("manual", "shared", "independent", "complementary")), "condition coding")
check(all(d$difficulty %in% c("hard", "easy")), "difficulty coding")
for (x in split(d, d$subjects)) {
  check(identical(as.integer(x$task_block), as.integer(cumsum(c(TRUE, diff(x$task_block) != 0)))),
        paste(x$subjects[1], "task_block not contiguous"))
  check(length(unique(x$task_block)) == 4 && length(unique(x$condition)) == 4,
        paste(x$subjects[1], "expected 4 modelled blocks, one per condition"))
  for (z in split(x, x$task_block)) {
    check(identical(as.integer(z$block_trial), seq_len(nrow(z))), paste(x$subjects[1], "block_trial order"))
    check(length(unique(z$condition)) == 1, paste(x$subjects[1], "condition changes within a block"))
    runs <- split(z, z$run_idx)
    check(length(runs) == 8 && all(vapply(runs, function(r) {
      length(unique(r$difficulty)) == 1 && length(unique(r$border_colour)) == 1
    }, logical(1))), paste(x$subjects[1], "needs 8 runs per block, each with one difficulty and border colour"))
  }
}

cat("DMC input:", path, "\n")
cat("subjects:", length(unique(d$subjects)), "; trials:", nrow(d), "; timeouts:", sum(d$timeout),
    "; masked (< 0.2 s):", sum(!d$observe), "\n")
cat("strength by difficulty:", paste(tapply(d$strength, d$difficulty, function(s) sprintf("%.4f-%.4f", min(s), max(s))),
                                     collapse = " / "), "(easy / hard)\n")
if (length(failures)) {
  cat("FAIL:\n", paste0("  - ", unique(failures), "\n"), sep = "")
  quit(status = 1)
}
cat("PASS: DMC input checks\n")
