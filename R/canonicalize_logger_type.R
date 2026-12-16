#' Canonicalize water-logger deployment types
#'
#' Maps the raw `type` values recorded in a deployment sheet (e.g.
#' `"plat"`, `"Platform"`, `"chan"`) onto the canonical set documented
#' in `inundation_metrics/Data/types.txt` (e.g. `"Plat"`, `"Creek"`),
#' via the synonym lookup in `inundation_metrics/Data/
#' type_synonyms.txt`. Raw values vary across sites and deployments
#' because they're typed into the deployment sheet by hand with no
#' enforced vocabulary.
#'
#' @param type Character vector of raw `type` values, as read from a
#'    deployment sheet.
#' @param type_synonyms Data frame with columns `type` (canonical) and
#'    `synonym` (a raw value that maps to it), e.g. read from
#'    `inundation_metrics/Data/type_synonyms.txt`. Every canonical
#'    value must also appear as its own synonym (self-mapped).
#'
#' @return Character vector the same length as `type`, with each
#'    value replaced by its canonical form.
#'
#' @examples
#' \dontrun{
#' type_synonyms <- readr::read_tsv(
#'    "inundation_metrics/Data/type_synonyms.txt"
#' )
#' canonicalize_logger_type(c("plat", "Platform", "chan"), type_synonyms)
#' }
#' @export
canonicalize_logger_type <- function(type, type_synonyms) {

   match_index <- match(type, type_synonyms$synonym)

   unmapped <- unique(type[is.na(match_index)])
   if (length(unmapped) > 0) {
      stop("Logger type(s) not found in type_synonyms table: ",
           paste(unmapped, collapse = ", "))
   }

   type_synonyms$type[match_index]
}
