#' Read the management practice of the fields
#'
#' @description
#' Normalises the different ways the management practice of the fields can be
#' provided - a path to a CSV file, a data.frame, or a named vector - into a
#' single named character vector, mapping each field identifier to the
#' management practice it is farmed under.
#'
#' @details
#' The management information is a \emph{declaration list}: it names only the
#' fields whose practice is known and departs from the default. Any field it
#' does not name is given \code{management.default} rather than \code{NA}, so
#' that the practice is always defined. A field named in the list but absent
#' from the study area is simply ignored.
#'
#' Practices are free text - \code{"organic"}, \code{"soil conservation"},
#' \code{"minimum tillage"}, ... - which lets a study describe as many
#' categories as it needs without the package having to know them in advance.
#' They are returned as character, trimmed of surrounding white space, so that
#' they can be compared regardless of how each file was read.
#'
#' @param fields.management Character, data.frame or named vector. Either a
#'   path to a CSV file declaring the management practice of the fields, a
#'   data.frame already holding it, or a named vector whose names are the field
#'   identifiers and whose values are the practices. \code{NULL} returns an
#'   empty vector.
#' @param col.management.id Character. Column of \code{fields.management}
#'   holding the field identifiers, used when a file path or a data.frame is
#'   given (default \code{"field.id"}).
#' @param col.management Character. Column of \code{fields.management} holding
#'   the management practice (default \code{"management"}).
#' @param verbose Logical. Whether to report what was read (default
#'   \code{TRUE}).
#'
#' @return A named character vector: the field identifiers as names, the
#'   management practices as values. Possibly of length zero.
#'
#' @seealso \code{\link{compute.fields.Cfactor}},
#'   \code{\link{add.management.status}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @examples
#' # as a named vector, the names being the field identifiers
#' fieldcoveR::get.fields.management(
#'   c("TCC000002" = "organic", "TCC000005" = "soil conservation"),
#'   verbose = FALSE
#' )
#'
#' # or as a table, naming the two columns that hold them
#' management <- data.frame(
#'   field.id   = c("TCC000002", "TCC000005"),
#'   management = c("organic", "soil conservation")
#' )
#' fieldcoveR::get.fields.management(management, verbose = FALSE)
#'
#' @export
get.fields.management <- function(
    fields.management,
    col.management.id = "field.id",
    col.management    = "management",
    verbose           = TRUE
) {

  if (missing(fields.management) || is.null(fields.management)) {
    return(stats::setNames(character(0), character(0)))
  }

  # A single string is ambiguous: a file path when it points at an existing
  # file, and otherwise not enough information to build a mapping at all.
  if (is.character(fields.management) && length(fields.management) == 1 &&
      is.null(names(fields.management)) && file.exists(fields.management)) {
    fields.management <- utils::read.csv(fields.management)
  }

  if (is.data.frame(fields.management)) {

    if (!col.management.id %in% names(fields.management)) {
      stop("'col.management.id' ('", col.management.id, "') was not found in 'fields.management'. ",
           "Available columns: ", paste(names(fields.management), collapse = ", "))
    }
    if (!col.management %in% names(fields.management)) {
      stop("'col.management' ('", col.management, "') was not found in 'fields.management'. ",
           "Available columns: ", paste(names(fields.management), collapse = ", "))
    }

    ids      <- as.character(fields.management[[col.management.id]])
    practice <- as.character(fields.management[[col.management]])

  } else if (is.character(fields.management) || is.factor(fields.management)) {

    # A named vector: the names carry the field identifiers. Without names
    # there is no way to tell which field each practice belongs to.
    if (is.null(names(fields.management))) {
      stop("'fields.management' given as a vector must be named, the names being the field ",
           "identifiers and the values the management practices (e.g. c(TCC000002 = \"organic\")). ",
           "Alternatively, provide a data.frame or the path to a CSV file.")
    }
    ids      <- as.character(names(fields.management))
    practice <- as.character(fields.management)

  } else {
    stop("'fields.management' must be a file path (character), a data.frame, or a named vector ",
         "of management practices.")
  }

  practice <- trimws(practice)

  # Drop the rows that declare nothing: they are indistinguishable from a field
  # that was never listed, and both fall back on 'management.default'.
  keep     <- !is.na(ids) & ids != "" & !is.na(practice) & practice != ""
  ids      <- ids[keep]
  practice <- practice[keep]

  # A field declared twice would make the mapping ambiguous.
  if (any(duplicated(ids))) {
    dup <- unique(ids[duplicated(ids)])
    stop("Some field(s) are declared more than once in 'fields.management': ",
         paste(utils::head(dup, 5), collapse = ", "),
         if (length(dup) > 5) { paste0(" (and ", length(dup) - 5, " more)") } else { "" },
         ". Each field must have a single management practice.")
  }

  out <- stats::setNames(practice, ids)

  if (verbose) {
    n.cat <- length(unique(practice))
    message("   ...", length(out), " field(s) with a declared management practice (",
            n.cat, " categor", if (n.cat == 1) { "y" } else { "ies" }, ": ",
            paste(sort(unique(practice)), collapse = ", "), ")")
  }

  return(out)
}
