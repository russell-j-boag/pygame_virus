# Helper function to run pre-task instructions
run_instructions <- function(
    conda_env  = "r-pygame",
    script     = "python/instructions.py",
    extra_args = NULL
) {
  
  # Pygame script must exist
  stopifnot(file.exists(script))
  
  # Load reticulate + activate env
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    stop("Package 'reticulate' is required but not installed.")
  }
  reticulate::use_condaenv(conda_env, required = TRUE)
  
  # Python binary
  py_bin <- reticulate::py_config()$python
  message("Using Python: ", py_bin)
  
  # Base args
  args <- c(script)
  
  # Optional passthrough arguments
  if (!is.null(extra_args)) {
    stopifnot(is.character(extra_args))
    args <- c(args, extra_args)
  }
  
  # Run instructions
  status <- system2(py_bin, args)
  invisible(status)
}


# Helper to validate a part number (single-block runs of a main block only)
validate_part <- function(part, block) {
  if (is.null(part)) {
    return(NULL)
  }

  # The upper bound (N_PARTS in python/virus_task.py) is checked by the task.
  stopifnot(is.numeric(part), length(part) == 1, part >= 1, part == round(part))

  if (is.null(block) || toupper(trimws(block)) == "CALIBRATION") {
    stop("`part` needs `block` set to a main block (MANUAL, AUTOMATION1 or AUTOMATION2).")
  }

  as.integer(part)
}


# Helper function to run virus task
#
# The full session (no `block`) runs CALIBRATION (300 trials, staircase, not
# eye-tracked; titled "Manual block" for participants) then MANUAL, AUTOMATION1
# (95% aid) and AUTOMATION2 (65% aid) in the participant's counterbalanced order.
# Each of these three runs as two consecutive 200-trial parts (400 trials) with
# a BREAK screen between them; each part has its own EDF and drift check. The
# participant number is typed on the first pygame screen. Part sizes (N_PARTS,
# PART_N_TRIALS) are defined in python/virus_task.py.
# `pilot = TRUE` runs a short session (40 calibration trials, 2 x 20 per main
# block) whose output files carry a _PILOT tag (collate_data.R skips them unless
# --include-pilot is given).
#
# Single-block runs (e.g. after a hard quit): `block = "MANUAL"` runs the whole
# condition (both parts, with the break); `block = "MANUAL", part = 2` runs only
# that part. Main blocks reuse the participant's newest CALIBRATION delta
# summary from output/. Either way the block's reminder, instructions and
# "Press any key to begin" come first, and its end-of-block screen, sliders and
# trust questionnaire come only when the run includes the block's last part. A
# single-block launch keeps the block's session position (block_idx, global_trial)
# and does its own camera set-up and calibration before its first part. A hard
# quit in part 2 keeps part 1's files: resume with `part = 2`, then run each
# later block whole.
# The task window is vsync-locked and verified at launch; if verification fails
# the task stops with a [DISPLAY TIMING ERROR]. `allow_no_vsync = TRUE` is for
# development only (rows then record display_sync = "unverified_override").
#
# Eye tracking: `eyetracker = "eyelink"` (default; data collection) connects to
# the EyeLink Host PC at `eyelink_ip` and stops with an [EYE TRACKER ERROR] if it
# cannot. "simulated" runs without pylink or a tracker (Mac pilots; writes a
# synthetic .asc per part), "dummy" uses pylink's dummy mode, "none" records no
# gaze. `screen_width_cm` (visible image width) and `view_distance_cm` (eye to
# screen at the chin rest) set pixels per degree for the AOI padding. The study's
# viewing distance is 90 cm (the default); the screen width default (53 cm) is a
# placeholder. MEASURE both in the lab.
run_task <- function(
    block            = NULL,
    part             = NULL,
    pilot            = FALSE,
    allow_no_vsync   = FALSE,
    eyetracker       = "eyelink",
    eyelink_ip       = "100.1.1.1",
    screen_width_cm  = 53,
    view_distance_cm = 90,
    conda_env        = "r-pygame",
    script           = "python/virus_task.py",
    extra_args       = NULL
) {

  valid_blocks <- c(
    "CALIBRATION",
    "MANUAL",
    "AUTOMATION1",
    "AUTOMATION2"
  )

  # Validate block if provided
  if (!is.null(block)) {
    stopifnot(is.character(block), length(block) == 1)
    block <- toupper(trimws(block))
    if (!block %in% valid_blocks) {
      stop(
        "Invalid block. Must be one of: ",
        paste(valid_blocks, collapse = ", ")
      )
    }
  }
  part <- validate_part(part, block)
  stopifnot(is.logical(pilot), length(pilot) == 1)
  stopifnot(is.logical(allow_no_vsync), length(allow_no_vsync) == 1)
  eyetracker <- match.arg(eyetracker, c("eyelink", "simulated", "dummy", "none"))
  stopifnot(is.character(eyelink_ip), length(eyelink_ip) == 1)
  stopifnot(is.numeric(screen_width_cm), length(screen_width_cm) == 1, screen_width_cm > 0)
  stopifnot(is.numeric(view_distance_cm), length(view_distance_cm) == 1, view_distance_cm > 0)

  # Pygame script must exist
  stopifnot(file.exists(script))

  # Load reticulate + activate env
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    stop("Package 'reticulate' is required but not installed.")
  }
  reticulate::use_condaenv(conda_env, required = TRUE)

  # Python binary
  py_bin <- reticulate::py_config()$python
  message("Using Python: ", py_bin)

  # Base args
  args <- c(script)

  # Add block argument
  if (!is.null(block)) {
    args <- c(args, "--block", block)
  }
  if (!is.null(part)) {
    args <- c(args, "--part", as.character(part))
  }

  if (isTRUE(pilot)) {
    args <- c(args, "--pilot")
  }

  if (isTRUE(allow_no_vsync)) {
    warning("allow_no_vsync = TRUE: display timing is NOT verified (development only).")
    args <- c(args, "--allow-no-vsync")
  }

  if (eyetracker != "eyelink") {
    warning("eyetracker = '", eyetracker, "': no EyeLink recording (pilot / development only).")
  }
  args <- c(args, "--eyetracker", eyetracker, "--eyelink-ip", eyelink_ip,
            "--screen-width-cm", as.character(screen_width_cm),
            "--view-distance-cm", as.character(view_distance_cm))

  # Optional passthrough arguments
  if (!is.null(extra_args)) {
    stopifnot(is.character(extra_args))
    args <- c(args, extra_args)
  }

  message("Running command:\n  ", py_bin, " ", paste(args, collapse = " "))

  # Run task
  status <- system2(py_bin, args)
  invisible(status)
}
