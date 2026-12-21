#' Default console appender for CentroidR logging
#' @noRd
.appender_stdout <- function(lines) {
  cat(paste0(lines, "\n"), file = stdout(), sep = "")
}

#' State tracking for the internal logger
#' @noRd
.centroidr_log <- local({
  env <- new.env(parent = emptyenv())
  env$threshold <- 400L
  env$appender <- .appender_stdout
  env
})

#' Check whether the default console logger is active
#' @noRd
.is_default_logger <- function() {
  identical(.centroidr_log$appender, .appender_stdout)
}

#' Emit a formatted log line when within the active threshold
#' @noRd
.log_emit <- function(level_name, level_num, msg) {
  if (level_num <= .centroidr_log$threshold) {
    ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    .centroidr_log$appender(sprintf("%s [%s] %s", level_name, ts, msg))
  }
  invisible(NULL)
}

#' @noRd
.log_error <- function(msg) .log_emit("ERROR", 200L, msg)

#' @noRd
.log_warn <- function(msg) .log_emit("WARN", 300L, msg)

#' @noRd
.log_success <- function(msg) .log_emit("SUCCESS", 350L, msg)

#' @noRd
.log_info <- function(msg) .log_emit("INFO", 400L, msg)

#' @noRd
.log_trace <- function(msg) .log_emit("TRACE", 600L, msg)

#' Configure the logger for a centroiding run
#'
#' Raises the log threshold to TRACE and installs an appender that writes to
#' `filename` in `dir` while still echoing to the console, so the log records
#' the whole run.
#'
#' The appender is global, so `restore_logger()` puts the console appender back
#' once the run is over and the log file has been fully written.
#'
#' @param dir character(1). Directory for saving the log file.
#' @param filename character(1). Log file name. Default: "centroiding.log".
#' @return list containing the prior `appender` and `threshold`, invisibly.
#' @noRd
setup_logger <- function(dir, filename = "centroiding.log") {
  prev <- list(
    appender = .centroidr_log$appender,
    threshold = .centroidr_log$threshold
  )
  log_path <- getOption("centroidr.log_file")
  target <- if (
    is.character(log_path) && length(log_path) == 1L && nzchar(log_path)
  ) {
    log_path
  } else {
    file.path(dir, filename)
  }
  .centroidr_log$threshold <- 600L
  .centroidr_log$appender <- .log_appender(target)
  invisible(prev)
}

#' Restore a prior logger state or reset to the console appender
#'
#' `setup_logger()` installs a process-wide appender that outlives the run, so
#' callers restore the previous state (or reset to stdout at INFO when `state`
#' is `NULL`) once the run is over. That keeps a finished run from capturing
#' messages that other code logs later on, and keeps the appender from pointing
#' at a directory that may since have been removed.
#'
#' @param state list or NULL. Previous state returned by `setup_logger()`, or
#'   `NULL` to reset to the default console appender at INFO threshold.
#' @return NULL, invisibly.
#' @noRd
restore_logger <- function(state = NULL) {
  if (is.null(state)) {
    .centroidr_log$appender <- .appender_stdout
    .centroidr_log$threshold <- 400L
  } else {
    .centroidr_log$appender <- state$appender
    .centroidr_log$threshold <- state$threshold
  }
  invisible(NULL)
}

#' Build an appender that mirrors to the console and to a log file
#'
#' Writes to `stdout()` and appends to `file`, except that a log file which has
#' become unwritable is not allowed to break the caller. The failure is
#' reported once via `warning()` so it is not silently hidden.
#'
#' @param file character(1). Path of the log file.
#' @return function(lines). Appender callable with the lines to write.
#' @noRd
.log_appender <- function(file) {
  state <- new.env(parent = emptyenv())
  state$disabled <- FALSE
  log_dir <- dirname(file)
  warn_once <- function(reason) {
    state$disabled <- TRUE
    warning(
      "CentroidR cannot write its log file '",
      file,
      "': ",
      reason,
      call. = FALSE
    )
    invisible(NULL)
  }
  function(lines) {
    ## Console first, so the message is shown even if the file write fails.
    .appender_stdout(lines)
    if (state$disabled) {
      return(invisible(NULL))
    }
    if (!dir.exists(log_dir) || dir.exists(file)) {
      return(warn_once("log directory does not exist"))
    }
    tryCatch(
      cat(
        paste0(lines, "\n"),
        file = file,
        sep = "",
        append = TRUE
      ),
      error = function(e) warn_once(conditionMessage(e))
    )
    invisible(NULL)
  }
}
