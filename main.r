#!/usr/bin/env Rscript

args_full <- commandArgs(trailingOnly = FALSE)
script_indicator <- "^--file="
script_arg <- args_full[grepl(script_indicator, args_full)]
script_dir <- if (length(script_arg) == 0) {
  normalizePath(getwd())
} else {
  dirname(normalizePath(sub(script_indicator, "", script_arg[1])))
}

args <- commandArgs(trailingOnly = TRUE)
csv_arg <- if (length(args) >= 1 && nzchar(args[1])) args[1] else "movies.csv"

resolve_path <- function(path_candidate) {
  if (file.exists(path_candidate)) {
    return(normalizePath(path_candidate))
  }
  candidate <- file.path(script_dir, path_candidate)
  if (file.exists(candidate)) {
    return(normalizePath(candidate))
  }
  path_candidate
}

csv_path <- resolve_path(csv_arg)

if (!file.exists(csv_path)) {
  stop(sprintf("CSV file not found. Tried: %s", csv_path))
}

local_lib_dir <- file.path(script_dir, ".r-lib")
if (!dir.exists(local_lib_dir)) {
  dir.create(local_lib_dir, recursive = TRUE, showWarnings = FALSE)
}
Sys.setenv(R_LIBS_USER = local_lib_dir)
Sys.setenv(R_LIBS = local_lib_dir)
.libPaths(unique(c(local_lib_dir, .libPaths())))
options(repos = c(CRAN = "https://cloud.r-project.org"))

rscript_binary <- if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
rscript_cmd <- file.path(R.home("bin"), rscript_binary)
if (!file.exists(rscript_cmd)) {
  rscript_cmd <- rscript_binary
}

ensure_packages_available <- function(packages) {
  for (pkg in packages) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      message(sprintf("Installing package '%s' into %s", pkg, local_lib_dir))
      try_result <- try(
        install.packages(pkg, lib = local_lib_dir, dependencies = TRUE),
        silent = TRUE
      )
      if (inherits(try_result, "try-error") || !requireNamespace(pkg, quietly = TRUE)) {
        stop(sprintf("Failed to install required package '%s'. Please install it manually and rerun.", pkg))
      }
    }
  }
}

run_part_script <- function(part_filename) {
  part_path <- file.path(script_dir, part_filename)
  if (!file.exists(part_path)) {
    message(sprintf("❌ %s not found at %s", part_filename, part_path))
    return(FALSE)
  }

  message("\n==================================================")
  message(sprintf("▶ Running %s", part_filename))
  message("==================================================")
  start_time <- Sys.time()
  output <- tryCatch(
    system2(
      command = rscript_cmd,
      args = c("--vanilla", shQuote(part_path), shQuote(csv_path)),
      stdout = TRUE,
      stderr = TRUE
    ),
    error = function(e) {
      attr(e, "output") <- conditionMessage(e)
      e
    }
  )

  if (inherits(output, "error")) {
    message(sprintf("❌ Error while running %s: %s", part_filename, attr(output, "output")))
    return(FALSE)
  }

  exit_status <- attr(output, "status")
  if (length(output) > 0) {
    cat(paste(output, collapse = "\n"), "\n", sep = "")
  }

  if (!is.null(exit_status) && exit_status != 0) {
    message(sprintf("❌ %s exited with status %d", part_filename, exit_status))
    return(FALSE)
  }

  duration <- round(as.numeric(difftime(Sys.time(), start_time, units = "secs")), 2)
  message(sprintf("✅ Completed %s in %s seconds", part_filename, format(duration, nsmall = 2)))
  TRUE
}

ensure_packages_available(c("ggplot2", "dplyr", "stringr"))

parts <- c("part1.r", "part2.r", "part3.r")
results <- vapply(parts, run_part_script, logical(1))

if (all(results)) {
  message("\n🎉 All parts completed successfully.")
} else {
  failed_parts <- paste(parts[!results], collapse = ", ")
  stop(sprintf("Some parts failed: %s", failed_parts))
}
