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


# Helper function to ask the propensity-to-trust items (run before the
# instructions). The participant number is typed on the first screen; answers go
# to output/results_pNNN_<time>_PROPENSITY.csv. If this step is skipped, the task
# asks the items itself before the first block.
run_propensity <- function(
    pilot     = FALSE,
    conda_env = "r-pygame",
    script    = "python/virus_task.py"
) {
  stopifnot(is.logical(pilot), length(pilot) == 1)
  stopifnot(file.exists(script))

  # Load reticulate + activate env
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    stop("Package 'reticulate' is required but not installed.")
  }
  reticulate::use_condaenv(conda_env, required = TRUE)

  # Python binary
  py_bin <- reticulate::py_config()$python
  message("Using Python: ", py_bin)

  status <- system2(py_bin, c(script, "--propensity", if (isTRUE(pilot)) "--pilot"))
  invisible(status)
}


# Helper function to run the virus task session
#
#   run_task()                              full session: CALIBRATION, then MANUAL, SHARED, INDEPENDENT
#                                           and COMPLEMENTARY in the participant's counterbalanced order
#   run_task(start_block = "SHARED")        resume after a crash: that block from its first run, then the
#                                           blocks after it in the participant's order (saved calibration)
#   run_task(block = "MANUAL")              one block only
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

  session_blocks <- c("CALIBRATION", "MANUAL", "SHARED", "INDEPENDENT", "COMPLEMENTARY")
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
