#' Add a blank `Exclude` column to a deployment file
#'
#' Appends an empty `Exclude` column to an existing water logger
#' deployment `.csv` file, so it can be hand-edited afterward to flag
#' loggers for `read_water_logger_deployments()`'s `Exclude` support
#' (see that function's `@details`).
#'
#' @param file Path to a deployment `.csv` file. Must already exist.
#'
#' @details
#' Edits `file` by rewriting its raw text lines rather than
#' round-tripping through a data frame, so existing formatting
#' (column order, quoting, number formatting, etc.) is left
#' untouched. If `file` already has an `Exclude` column (detected by
#' the literal string `"Exclude"` appearing in the header line),
#' nothing is changed and a message says so.
#'
#' Otherwise, `,Exclude` is appended to the header line and a
#' trailing `,` to every other line, the result is written to a
#' temporary copy, and that copy is read back and checked against the
#' original to confirm nothing besides the new column changed. Only
#' then is the original file renamed to `*_original.csv` (kept as a
#' backup) and the temporary copy renamed into its place at `file`.
#'
#' @return Invisibly, `NULL`. Called for its side effect of rewriting
#'    `file` (and creating a `*_original.csv` backup) on disk.
#' @export
#'
#' @examples
#' \dontrun{
#' add_exclude_column("inundation_metrics/Data/rr/deployments.csv")
#' }
add_exclude_column <- function(file) {
   stopifnot(
      length(file) == 1, is.character(file), file.exists(file),
      grepl("\\.csv$", file)
   )
   copy <- gsub("\\.csv$", "_temp.csv", x = file)
   backup <- gsub("\\.csv$", "_original.csv", x = file)

   if (copy == file) stop("Regexp failed")
   if (file.exists(copy)) stop("temp copy already exists at: ", copy)
   if (file.exists(backup)) stop("backup copy already exists at: ", backup)

   original_text <- readLines(file)

   if (grepl("Exclude", original_text[1])) {
      message(file, " already has an Exclude column. Nothing changed.")
      return(invisible(NULL))
   }

   new_text <- paste0(
      original_text,
      c(",Exclude", rep(",", length(original_text) - 1))
   )
   writeLines(new_text, copy)

   # Check that appending the new column didn't alter anything else:
   # strip the trailing field back off and compare to the original.
   landed_text <- readLines(copy)
   expected <- gsub(",[^,]*$", "", landed_text)
   stopifnot(all(original_text == expected))

   # Substitute modified copy for original.
   file.rename(file, backup)
   file.rename(copy, file)

   message("Updated file: ", file)
   message("Backup of original file: ", backup)

   invisible(NULL)
}
