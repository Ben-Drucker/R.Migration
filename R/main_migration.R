#' Collect and Log Installed R Packages
#'
#' Scans all installed user packages in the current R session and saves detailed
#' information (version, source, etc.) to a CSV log file. This file can then be
#' used by `install_in_new_R()` in a new R installation.
#'
#' @param log_dir A character string specifying the directory where the package
#'   log file should be saved. If `NULL` (the default), a hidden directory
#'   named `.R.Migration.Pkgs` will be created in the user's home directory.
#'
#' @return The full path to the created log file, invisibly. This function is
#'   called for its side effect of creating a file.
#'
#' @importFrom glue glue
#' @importFrom sessioninfo package_info os_name
#' @importFrom utils write.csv installed.packages
#'
#' @export
#' @examples
#' \dontrun{
#' # Save package log to the default location (~/.R.Migration.Pkgs)
#' collect_from_old_R()
#'
#' # Save package log to a custom directory
#' collect_from_old_R(log_dir = "path/to/my/backup")
#' }
collect_from_old_R <- function(log_dir = NULL) {
   # --- helpers for styling ---
   use_crayon <- requireNamespace("crayon", quietly = TRUE)
   ok <- function(x) if (use_crayon) crayon::green(x) else x
   info <- function(x) if (use_crayon) crayon::cyan(x) else x
   emph <- function(x) if (use_crayon) crayon::bold(x) else x
   warn <- function(x) if (use_crayon) crayon::yellow(x) else x
   fail <- function(x) if (use_crayon) crayon::red(x) else x

   # --- 1. Determine log directory ---
   if (is.null(log_dir)) {
      log_dir <- file.path(Sys.getenv("HOME", "~"), ".R.Migration.Pkgs")
   }

   if (!dir.exists(log_dir)) {
      message(info(paste0("📂 Creating log directory at: ", emph(log_dir))))
      dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
   }

   # --- 2. Gather system and R version info for the filename ---
   r_version_raw <- R.version.string
   # Sanitize to be filename friendly
   sanitize <- function(x) {
      x <- gsub("[ /:\\(\\)\\[\\]]", "-", x)
      x <- gsub("[^A-Za-z0-9._-]+", "-", x)
      x <- gsub("-+", "-", x)
      x <- gsub("(^-)|(-$)", "", x)
      x
   }
   r_version <- sanitize(r_version_raw)
   timestamp <- format(Sys.time(), "%Y-%m-%d_%H-%M-%S")
   os_info <- sanitize(sessioninfo::os_name())

   filename <- glue::glue("from_version_{r_version}_on_{timestamp}_on_{os_info}.csv")
   full_path <- file.path(log_dir, filename)

   # --- 3. Get package information ---
   message(info("ℹ️ Gathering information on all installed packages..."))
   pkg_data <- sessioninfo::package_info(pkgs = "installed", dependencies = FALSE)
   pkg_data <- as.data.frame(pkg_data, stringsAsFactors = FALSE)

   # Ensure we have a robust 'is_base' column.
   # Combine sessioninfo's is_base (if present) with Priority from installed.packages().
   inst <- as.data.frame(utils::installed.packages(), stringsAsFactors = FALSE)
   inst$.__pkgname <- rownames(inst)
   inst <- inst[, c(".__pkgname", "Priority"), drop = FALSE]

   pkg_data <- merge(
      pkg_data,
      inst,
      by.x = "package",
      by.y = ".__pkgname",
      all.x = TRUE,
      sort = FALSE
   )

   # Compute final is_base
   has_is_base <- "is_base" %in% names(pkg_data)
   pri <- pkg_data$Priority
   is_base_from_priority <- !is.na(pri) & tolower(pri) %in% c("base", "recommended")
   if (has_is_base) {
      pkg_data$is_base <- as.logical(pkg_data$is_base) | is_base_from_priority
   } else {
      pkg_data$is_base <- is_base_from_priority
   }

   # --- 4. Write to file and notify user ---
   utils::write.csv(pkg_data, file = full_path, row.names = FALSE)

   message(ok(paste0("✅🪵 Successfully saved package log to:\n", full_path)))
   invisible(full_path)
}


#' Reinstall Packages in a New R Version from a Log File
#'
#' Reads a package log file created by `collect_from_old_R()` and attempts to
#' install each package one by one. Failures are logged to a separate file
#' without stopping the entire process.
#'
#' @param log_file Path to the CSV log file. If `NULL` (the default), the
#'   function will automatically use the most recently modified CSV file from the
#'   `~/.R.Migration.Pkgs` directory.
#'
#' @return Invisibly returns `NULL`. This function is called for its side
#'   effects of installing packages and creating error logs.
#'
#' @importFrom glue glue
#' @importFrom utils read.csv write.csv install.packages
#' @export
#' @examples
#' \dontrun{
#' # Install using the most recent log file in the default location
#' install_in_new_R()
#'
#' # Install using a specific log file
#' install_in_new_R(log_file = "path/to/my/backup/from_version_R-4.2.0....csv")
#' }
install_in_new_R <- function(log_file = NULL) {
   # --- helpers for styling ---
   use_crayon <- requireNamespace("crayon", quietly = TRUE)
   ok <- function(x) if (use_crayon) crayon::green(x) else x
   info <- function(x) if (use_crayon) crayon::cyan(x) else x
   emph <- function(x) if (use_crayon) crayon::bold(x) else x
   warn <- function(x) if (use_crayon) crayon::yellow(x) else x
   fail <- function(x) if (use_crayon) crayon::red(x) else x

   # --- 1. Find the log file ---
   if (is.null(log_file)) {
      default_dir <- file.path(Sys.getenv("HOME", "~"), ".R.Migration.Pkgs")
      if (!dir.exists(default_dir)) {
         stop(glue::glue(
            "Default directory '{default_dir}' not found. ",
            "Please run `collect_from_old_R()` in your old R version first, ",
            "or specify a `log_file`."
         ))
      }

      log_candidates <- list.files(
         default_dir,
         pattern = "\\.csv$",
         full.names = TRUE
      )

      if (length(log_candidates) == 0) {
         stop(glue::glue("No log files found in '{default_dir}'."))
      }

      # Get the most recently modified file
      file_info <- file.info(log_candidates)
      log_file <- log_candidates[which.max(file_info$mtime)]
      message(info(paste0("🪵 Using most recent log file: ", emph(basename(log_file)))))
   }

   if (!file.exists(log_file)) {
      stop(glue::glue("Specified log file does not exist: {log_file}"))
   }

   # --- 2. Read package data and prepare for installation ---
   pkg_data <- tryCatch(
      {
         utils::read.csv(log_file, stringsAsFactors = FALSE)
      },
      error = function(e) {
         stop(glue::glue("Could not read or parse the log file: {log_file}\nError: {e$message}"))
      }
   )

   # Column safety: pick the right names if present
   col_has <- function(nm) nm %in% names(pkg_data)
   version_col <- if (col_has("version")) "version" else if (col_has("loadedversion")) "loadedversion" else NA_character_
   source_col <- if (col_has("source")) "source" else if (col_has("Source")) "Source" else NA_character_

   if (is.na(version_col)) {
      warning("No 'version' or 'loadedversion' column found in the log. Version pinning will be skipped.")
   }
   if (is.na(source_col)) {
      warning("No 'source' column found in the log. All packages will be attempted via BiocManager/CRAN.")
   }

   # Robust is_base calculation
   if (!col_has("is_base")) {
      if (col_has("Priority")) {
         pri <- pkg_data$Priority
         pkg_data$is_base <- !is.na(pri) & tolower(pri) %in% c("base", "recommended")
      } else {
         pkg_data$is_base <- FALSE
      }
   } else {
      pkg_data$is_base <- as.logical(pkg_data$is_base)
      pkg_data$is_base[is.na(pkg_data$is_base)] <- FALSE
   }

   # Filter out base/recommended packages
   if (!col_has("package")) {
      stop("The log file seems malformed: no 'package' column present.")
   }
   pkgs_to_install <- pkg_data[!pkg_data$is_base, ]

   if (nrow(pkgs_to_install) == 0) {
      message(warn("🤷 No user-installed packages found in the log file to install."))
      return(invisible(NULL))
   }

   total_pkgs <- nrow(pkgs_to_install)

   # --- 3. Set up error logging directory ---
   log_parent_dir <- dirname(log_file)
   error_dir <- file.path(log_parent_dir, "errors")
   if (!dir.exists(error_dir)) {
      dir.create(error_dir, recursive = TRUE, showWarnings = FALSE)
   }

   message(info(glue::glue(
      "😊 Starting installation of {emph(total_pkgs)} packages.\n",
      "🪵 Error logs will be saved in: {emph(error_dir)}"
   )))

   # Ensure we have remotes/BiocManager when needed
   ensure_pkg <- function(pkg) {
      if (!requireNamespace(pkg, quietly = TRUE)) {
         message(info(paste0("💁 Installing required helper package: ", emph(pkg))))
         utils::install.packages(pkg)
      }
   }

   ensure_pkg("BiocManager") # used for CRAN + Bioconductor broadly

   successes <- character(0)
   failures <- character(0)
   already_installed <- rownames(installed.packages())

   # --- 4. Loop and install packages one by one ---
   for (i in seq_len(total_pkgs)) {
      pkg_row <- pkgs_to_install[i, ]
      pkg_name <- pkg_row$package


      pkg_version <- if (!is.na(version_col)) pkg_row[[version_col]] else NA_character_
      pkg_source <- if (!is.na(source_col)) pkg_row[[source_col]] else NA_character_

      # Print progress message
      progress_msg <- glue::glue("{pkg_name}{if (!is.na(pkg_version) && nzchar(pkg_version)) paste0(' (', pkg_version, ')') else ''} [{i}/{total_pkgs}]")
      if (pkg_name %in% already_installed) {
         cat(ok(paste0("🕰️  Skipping already installed: ", progress_msg, "\n", sep = "")))
         successes <- c(successes, pkg_name)
         next
      }
      cat("\r", info(paste0("📦 Installing ", progress_msg, "...")), sep = "")
      if (interactive()) flush.console()

      # Decide installer based on source
      install_ok <- FALSE
      err_msg <- NULL

      tryCatch(
         {
            if (!is.na(pkg_source) && grepl("git(hub|lab)|bitbucket", pkg_source, ignore.case = TRUE)) {
               # Extract content inside parentheses: user/repo@ref if present
               inside <- sub(".*\\(([^)]+)\\).*", "\\1", pkg_source)
               if (grepl("github", pkg_source, ignore.case = TRUE)) {
                  ensure_pkg("remotes")
                  remotes::install_github(inside, upgrade = "never", quiet = TRUE)
               } else if (grepl("gitlab", pkg_source, ignore.case = TRUE)) {
                  ensure_pkg("remotes")
                  remotes::install_gitlab(inside, upgrade = "never", quiet = TRUE)
               } else if (grepl("bitbucket", pkg_source, ignore.case = TRUE)) {
                  ensure_pkg("remotes")
                  remotes::install_bitbucket(inside, upgrade = "never", quiet = TRUE)
               } else {
                  BiocManager::install(pkg_name, update = FALSE, ask = FALSE, quiet = TRUE)
               }
            } else if (!is.na(pkg_source) && grepl("bioconductor", pkg_source, ignore.case = TRUE)) {
               BiocManager::install(pkg_name, update = FALSE, ask = FALSE, quiet = TRUE)
            } else {
               BiocManager::install(pkg_name, update = FALSE, ask = FALSE, quiet = TRUE)
            }
            install_ok <- TRUE
         },
         error = function(e) {
            err_msg <<- e$message
         },
         warning = function(w) {
            err_msg <<- paste("Warning:", w$message)
         }
      )

      if (install_ok) {
         cat("\r", ok(paste0("✅ Installed ", progress_msg, "        ")), "\n", sep = "")
         successes <- c(successes, pkg_name)
      } else {
         cat("\r", fail(paste0("❌ FAILED ", progress_msg, "        ")), "\n", sep = "")
         failures <- c(failures, pkg_name)

         ts <- format(Sys.time(), "%Y%m%d-%H%M%S")
         error_log_path <- file.path(error_dir, glue::glue("{pkg_name}-{ts}.log"))
         error_content <- c(
            paste("Package:", pkg_name),
            paste("Version in Log:", if (!is.na(pkg_version)) pkg_version else "NA"),
            paste("Source in Log:", if (!is.na(pkg_source)) pkg_source else "NA"),
            paste("Timestamp:", Sys.time()),
            "",
            "--- ERROR MESSAGE ---",
            if (!is.null(err_msg)) err_msg else "(no message)"
         )
         writeLines(error_content, error_log_path)
      }
   }

   # --- 5. Summary ---
   message("")
   message(info(emph("Migration summary")))
   message(ok(paste0("  ✅ Installed: ", length(successes))))
   if (length(failures) > 0) {
      message(fail(paste0("  ❌ Failed:    ", length(failures))))
      # Save a summary CSV of failures for convenience
      summary_csv <- file.path(dirname(log_file), "failed_packages.csv")
      utils::write.csv(data.frame(package = failures, stringsAsFactors = FALSE),
         summary_csv,
         row.names = FALSE
      )
      message(warn(paste0("  📜 Failed package list saved to: ", summary_csv)))
      message(warn(paste0("  See detailed error logs in: ", error_dir)))
   }

   message(ok("🥳 Package migration process complete."))
   invisible(NULL)
}
