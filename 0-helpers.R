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


# Helper function to run virus task
#
# The full session (no `block`) runs CALIBRATION (300 trials, staircase; titled
# "Manual block" for participants) then MANUAL, AUTOMATION1 (95% aid) and
# AUTOMATION2 (65% aid), 200 trials each, in the participant's counterbalanced
# order; the participant number is typed on the first pygame screen.
# `block` runs one block (main blocks reuse the participant's newest
# CALIBRATION delta summary from output/).
# `pilot = TRUE` runs a short session (40 calibration trials, 20 per main block)
# whose output files carry a _PILOT tag (collate_data.R skips them unless
# --include-pilot is given).
# The task window is vsync-locked and verified at launch; if verification fails
# the task stops with a [DISPLAY TIMING ERROR]. `allow_no_vsync = TRUE` is for
# development only (rows then record display_sync = "unverified_override").
#
# Eye tracking: `eyetracker = "eyelink"` (default; data collection) connects to
# the EyeLink Host PC at `eyelink_ip` and stops with an [EYE TRACKER ERROR] if it
# cannot. "simulated" runs without pylink or a tracker (Mac pilots; writes a
# synthetic .asc per block), "dummy" uses pylink's dummy mode, "none" records no
# gaze. `screen_width_cm` (visible image width) and `view_distance_cm` (eye to
# screen at the chin rest) set pixels per degree for the AOI padding: MEASURE
# them in the lab; the defaults (53 / 60 cm) are placeholders.
run_task <- function(
    block            = NULL,
    pilot            = FALSE,
    allow_no_vsync   = FALSE,
    eyetracker       = "eyelink",
    eyelink_ip       = "100.1.1.1",
    screen_width_cm  = 53,
    view_distance_cm = 60,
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
