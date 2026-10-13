#' Audit the project species table for complete, valid records
#'
#' Reads the project species table (\code{data/_species.csv}) and checks each
#' row for completeness and validity. A row is \strong{complete} when
#' \code{COMMON.NAME}, \code{SCIENTIFIC.NAME}, \code{ALPHA.CODE},
#' \code{EBD.RECORDS} and \code{GAP.RANGE} all have a non-blank entry. A complete row is
#' additionally \strong{valid} when its \code{EBD.RECORDS} entry matches
#' (exactly) a directory name under \code{<project_dir>/data/ebird} and its
#' \code{GAP.RANGE} entry matches (exactly) a directory name under
#' \code{<project_dir>/data/shapefiles}. The function also reports which
#' \code{ebird} and \code{shapefiles} directories are not yet referenced by
#' any complete record.
#'
#' @details
#' \strong{Column detection}
#'
#' Column names are normalized to uppercase with punctuation removed before
#' matching, so minor variations (e.g., \code{EBD.RECORDS} vs
#' \code{EBD_RECORDS}) are handled automatically. The \code{EBD.RECORDS} and
#' \code{GAP.RANGE} columns must be present. \code{COMMENT} is optional, and
#' any other column the table carries is reported but not required.
#'
#' \strong{Completeness vs. validity}
#'
#' Completeness only checks that a value is present (non-\code{NA}, non-blank
#' after trimming whitespace) in the five columns named above, which are the
#' ones that decide whether a species can run. Checking every column instead
#' would report every row of a v0.1.0 species table as incomplete, because
#' that schema carries columns the pipeline never reads and leaves empty.
#' Validity
#' additionally requires that, for complete rows, the \code{EBD.RECORDS} and
#' \code{GAP.RANGE} values correspond exactly to existing subdirectory names.
#' A row that is complete but references a missing directory is reported as
#' complete-but-invalid, with the reason noted in the \code{REASON} column of
#' the returned \code{records} data frame.
#'
#' \strong{Unreferenced directories}
#'
#' Directory names under \code{data/ebird} and \code{data/shapefiles} that do
#' not appear in the \code{EBD.RECORDS} or \code{GAP.RANGE} column of any
#' \emph{complete} row are reported separately, since they represent data on
#' disk that has not yet been tied to a fully specified species record.
#'
#' @param project_dir Character. Path to the rENM project root. If \code{NULL}
#'   (default), resolved via \code{\link{rENM_project_dir}} (argument,
#'   \code{rENM.project_dir} option, \code{RENM_PROJECT_DIR} environment
#'   variable).
#'
#' @return Invisibly returns a list with class \code{renm_species_check}
#'   containing:
#'   \describe{
#'     \item{\code{records}}{The species table with three columns appended:
#'       \code{COMPLETE} (logical), \code{VALID} (logical), and \code{REASON}
#'       (character; empty string for valid rows).}
#'     \item{\code{unused_ebird}}{Character vector of directory names under
#'       \code{data/ebird} not referenced by any complete record.}
#'     \item{\code{unused_shapefiles}}{Character vector of directory names
#'       under \code{data/shapefiles} not referenced by any complete record.}
#'     \item{\code{summary}}{Named integer vector with counts \code{total},
#'       \code{complete}, \code{valid}, \code{incomplete}, and
#'       \code{complete_invalid}.}
#'   }
#'   Called primarily for the side effect of printing an audit report to the
#'   console.
#'
#' @seealso \code{\link{rENM_project_dir}}, \code{\link{show_species}},
#'   \code{\link{get_species_info}}
#'
#' @importFrom utils read.csv flush.console
#'
#' @examples
#' \dontrun{
#' check_species()
#' result <- check_species(project_dir = "/projects/rENM")
#' result$unused_ebird
#' result$unused_shapefiles
#' }
#'
#' @export
check_species <- function(project_dir = NULL) {

  # ---------------------------------------------------------------------------
  # Resolve project directory and locate species table
  # ---------------------------------------------------------------------------
  project_root <- rENM_project_dir(project_dir)
  csv_path     <- .expand(file.path(project_root, "data", "_species.csv"))

  if (!file.exists(csv_path)) {
    stop(
      "Species file not found at: ", csv_path, "\n",
      "Expected location: <project_dir>/data/_species.csv",
      call. = FALSE
    )
  }

  # ---------------------------------------------------------------------------
  # Read species table
  # ---------------------------------------------------------------------------
  df <- tryCatch(
    utils::read.csv(csv_path, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) {
      stop("Failed to read _species.csv: ", conditionMessage(e), call. = FALSE)
    }
  )

  if (!nrow(df)) {
    stop("The species table is present but empty: ", csv_path, call. = FALSE)
  }

  # ---------------------------------------------------------------------------
  # Locate required columns (normalized match: uppercase, punctuation stripped)
  # ---------------------------------------------------------------------------
  norm     <- function(x) gsub("[^A-Z0-9]", "", toupper(x))
  col_norm <- norm(names(df))

  find_col <- function(target) {
    idx <- match(target, col_norm, nomatch = 0L)
    if (idx == 0L) NA_character_ else names(df)[idx]
  }

  ebd_col     <- find_col("EBDRECORDS")
  gap_col     <- find_col("GAPRANGE")
  comment_col <- find_col("COMMENT")

  # COMMENT is optional, as in get_species_info(): the published v0.1.0
  # datasets carry a species table without it, and requiring it made this
  # function unusable against them.
  missing_req <- c("EBD.RECORDS", "GAP.RANGE")[c(is.na(ebd_col), is.na(gap_col))]
  if (length(missing_req)) {
    stop(
      "Missing expected column(s) in species table: ",
      paste(missing_req, collapse = ", "),
      ". Available columns are: ", paste(names(df), collapse = ", "),
      call. = FALSE
    )
  }

  # ---------------------------------------------------------------------------
  # Completeness: the columns that decide whether a row can actually run
  # ---------------------------------------------------------------------------
  # Checked against a named set rather than "every column except COMMENT".
  # On a v0.2.0 table those are the same five columns, so nothing changes
  # there. On the published v0.1.0 tables they are not: EBD.RANGE and rENM
  # are empty in every row and SGCN.STATE is empty in several, none of which
  # has any bearing on whether the species will run, so the old rule would
  # have reported every row incomplete. Completeness now means what the
  # pipeline needs, not how many columns the file happens to carry.
  core_cols  <- c("COMMONNAME", "SCIENTIFICNAME", "ALPHACODE",
                  "EBDRECORDS", "GAPRANGE")
  check_cols <- names(df)[col_norm %in% core_cols]
  check_cols <- setdiff(check_cols, comment_col)
  entry_ok   <- vapply(
    df[check_cols],
    function(col) !is.na(col) & nzchar(trimws(as.character(col))),
    logical(nrow(df))
  )
  is_complete  <- apply(entry_ok, 1, all)
  missing_cols <- apply(entry_ok, 1, function(r) paste(check_cols[!r], collapse = ", "))

  # ---------------------------------------------------------------------------
  # Validity: EBD.RECORDS / GAP.RANGE must match an existing directory name
  # ---------------------------------------------------------------------------
  ebird_dir      <- .expand(file.path(project_root, "data", "ebird"))
  shapefiles_dir <- .expand(file.path(project_root, "data", "shapefiles"))

  list_dirnames <- function(path) {
    if (!dir.exists(path)) return(character(0))
    list.dirs(path, full.names = FALSE, recursive = FALSE)
  }

  ebird_names <- list_dirnames(ebird_dir)
  shp_names   <- list_dirnames(shapefiles_dir)

  ebd_vals <- trimws(as.character(df[[ebd_col]]))
  gap_vals <- trimws(as.character(df[[gap_col]]))
  has_ebd  <- entry_ok[, ebd_col]
  has_gap  <- entry_ok[, gap_col]

  ebd_valid <- has_ebd & (ebd_vals %in% ebird_names)
  gap_valid <- has_gap & (gap_vals %in% shp_names)

  is_valid <- is_complete & ebd_valid & gap_valid

  # ---------------------------------------------------------------------------
  # Build per-row reason strings
  # ---------------------------------------------------------------------------
  reason <- character(nrow(df))
  for (i in seq_len(nrow(df))) {
    parts <- character(0)
    if (!is_complete[i]) {
      parts <- c(parts, paste0("missing required field(s): ", missing_cols[i]))
    }
    if (has_ebd[i] && !ebd_valid[i]) {
      parts <- c(parts, sprintf("EBD.RECORDS '%s' has no matching directory in data/ebird", ebd_vals[i]))
    }
    if (has_gap[i] && !gap_valid[i]) {
      parts <- c(parts, sprintf("GAP.RANGE '%s' has no matching directory in data/shapefiles", gap_vals[i]))
    }
    reason[i] <- paste(parts, collapse = "; ")
  }

  records            <- df
  records$COMPLETE   <- is_complete
  records$VALID      <- is_valid
  records$REASON     <- reason

  # ---------------------------------------------------------------------------
  # Directories not yet referenced by any complete record
  # ---------------------------------------------------------------------------
  unused_ebird      <- sort(setdiff(ebird_names, ebd_vals[is_complete]))
  unused_shapefiles <- sort(setdiff(shp_names,   gap_vals[is_complete]))

  summary_counts <- c(
    total            = nrow(df),
    complete         = sum(is_complete),
    valid            = sum(is_valid),
    incomplete       = sum(!is_complete),
    complete_invalid = sum(is_complete & !is_valid)
  )

  # ---------------------------------------------------------------------------
  # Console report
  # ---------------------------------------------------------------------------
  .catln(.sep_line())
  .catln("check_species()")
  .catln("Timestamp: ", .now())
  .catln("File: ", csv_path)
  .catln(.sep_line())
  .catln(sprintf(
    "Rows: %d | Complete: %d | Valid: %d | Incomplete: %d | Complete-but-invalid: %d",
    summary_counts["total"], summary_counts["complete"], summary_counts["valid"],
    summary_counts["incomplete"], summary_counts["complete_invalid"]
  ))
  .catln(.sep_line())

  valid_records <- records[is_valid, , drop = FALSE]
  .catln("Complete and valid records:")
  if (nrow(valid_records)) {
    print(format(valid_records, justify = "left"), row.names = FALSE, right = FALSE)
  } else {
    .catln("  None.")
  }
  .catln(.sep_line())

  flagged <- records[!is_valid, , drop = FALSE]
  if (nrow(flagged)) {
    .catln("Flagged records (incomplete or invalid):")
    print(format(flagged, justify = "left"), row.names = FALSE, right = FALSE)
  } else {
    .catln("All species records are complete and valid.")
  }
  .catln(.sep_line())

  if (!dir.exists(ebird_dir)) {
    .catln("Note: data/ebird directory not found at ", ebird_dir)
  }
  .catln("eBird directories not yet used in a complete record:")
  .catln(if (length(unused_ebird)) paste(" -", unused_ebird, collapse = "\n") else "  None.")
  .catln(.sep_line())

  if (!dir.exists(shapefiles_dir)) {
    .catln("Note: data/shapefiles directory not found at ", shapefiles_dir)
  }
  .catln("Shapefile directories not yet used in a complete record:")
  .catln(if (length(unused_shapefiles)) paste(" -", unused_shapefiles, collapse = "\n") else "  None.")
  .catln(.sep_line())
  .catln("Done.")
  .catln(.sep_line())

  # ---------------------------------------------------------------------------
  # Return
  # ---------------------------------------------------------------------------
  out <- list(
    records           = records,
    unused_ebird      = unused_ebird,
    unused_shapefiles = unused_shapefiles,
    summary           = summary_counts
  )
  class(out) <- "renm_species_check"

  invisible(out)
}
