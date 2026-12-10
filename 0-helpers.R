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


# Helper function to run the virus task session
#
#   run_task()                              full session (CALIBRATION -> MANUAL_PRE -> RUN01-RUN12 -> MANUAL_POST)
#   run_task(start_block = "RUN05")         resume after a crash (reloads the saved calibration)
#   run_task(block = "MANUAL_POST")         one block only
#   run_task(pilot = TRUE)                  short end-to-end pilot; files suffixed _PILOT
#
# The task verifies vsync at start-up and stops with a [DISPLAY TIMING ERROR]
# if it cannot. allow_no_vsync = TRUE is for development only (recorded in the
# data as display_sync = "unverified_override"); never use it for collection.
run_task <- function(
    block       = NULL,
    start_block = NULL,
    pilot       = FALSE,
    allow_no_vsync = FALSE,
    conda_env   = "r-pygame",
    script      = "python/virus_task.py",
    extra_args  = NULL
) {

  session_blocks <- c("CALIBRATION", "MANUAL_PRE", sprintf("RUN%02d", 1:12), "MANUAL_POST")
  if (!is.null(block)) block <- toupper(block)
  if (!is.null(start_block)) start_block <- toupper(start_block)

  if (!is.null(block) && !is.null(start_block)) {
    stop("Use either 'block' or 'start_block', not both.")
  }
  for (value in c(block, start_block)) {
    if (!value %in% session_blocks) {
      stop("Invalid block '", value, "'. Must be one of: ", paste(session_blocks, collapse = ", "))
    }
  }
  stopifnot(is.logical(pilot), length(pilot) == 1)
  stopifnot(is.logical(allow_no_vsync), length(allow_no_vsync) == 1)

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
  if (!is.null(block)) args <- c(args, "--block", block)
  if (!is.null(start_block)) args <- c(args, "--start-block", start_block)
  if (isTRUE(pilot)) args <- c(args, "--pilot")
  if (isTRUE(allow_no_vsync)) {
    warning("allow_no_vsync = TRUE: development only; data are flagged unverified_override.")
    args <- c(args, "--allow-no-vsync")
  }

  # Optional passthrough arguments
  if (!is.null(extra_args)) {
    stopifnot(is.character(extra_args))
    args <- c(args, extra_args)
  }

  # Run task
  status <- system2(py_bin, args)
  invisible(status)
}
