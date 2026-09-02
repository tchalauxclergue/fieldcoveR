#' Add the management practice to a rotation table
#'
#' @description
#' Resolves the management practice of each field of a rotation table into a
#' single column, whether it is already there, carried year by year as a
#' succession, or supplied separately as a declaration list.
#'
#' @details
#' Three sources are tried, in this order:
#' \enumerate{
#'   \item a \code{col.management} column already present in \code{df}, which
#'     is returned unchanged (as character);
#'   \item a \code{rotation.[col.management]} succession, as produced by
#'     \code{\link{compute.rotations.Cfactor}} when the management practice was
#'     carried through the yearly results. It holds one practice per year and
#'     is reduced to a single one by \code{management.rule};
#'   \item \code{fields.management}, a declaration list read by
#'     \code{\link{get.fields.management}}.
#' }
#' If none of them provides anything, \code{df} is returned untouched.
#'
#' Fields that no source names are given \code{management.default}, never
#' \code{NA}: a declaration list states which fields depart from the usual
#' practice, so its silence is itself an answer.
#'
#' \strong{Reducing a succession.} A field may change practice during the
#' observation window - converting to organic, say - so a succession does not
#' always hold a single value. \code{management.rule} decides which one
#' describes the field: \code{"last"} (default) takes the most recent year,
#' which is the one to use when fields convert; \code{"first"} takes the
#' earliest; and \code{"most"} takes the practice observed in the greatest
#' number of years, ties being broken by the most recent of the tied ones.
#'
#' @param df data.frame. The rotation table to add the practice to.
#' @param fields.management Optional. The management practice of the fields, as
#'   a path to a CSV file, a data.frame, or a named vector - see
#'   \code{\link{get.fields.management}}. Only used when \code{df} carries
#'   neither the column nor the succession.
#' @param col.management.id Character. Column of \code{fields.management}
#'   holding the field identifiers (default \code{"field.id"}).
#' @param col.management Character. Name of the management column, both as read
#'   from \code{fields.management} and as written into \code{df} (default
#'   \code{"management"}).
#' @param col.field.id Character. Column of \code{df} holding the field
#'   identifiers (default \code{"field.id"}).
#' @param management.rule Character. How a per-year succession is reduced to a
#'   single practice: \code{"last"} (default), \code{"first"} or \code{"most"}
#'   - see \sQuote{Details}.
#' @param management.default Character. The practice given to the fields that
#'   no source names (default \code{"conventional"}).
#' @param sep Character. Separator of the per-year succession (default
#'   \code{" > "}).
#' @param verbose Logical. If \code{TRUE} (default), reports which source was
#'   used.
#'
#' @return \code{df} with the character column \code{col.management} added next
#'   to the successions it describes, or \code{df} unchanged when no source
#'   provided anything.
#'
#' @seealso \code{\link{get.fields.management}},
#'   \code{\link{rotations.statistics}}, \code{\link{rotations.pattern}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @examples
#' rotations <- data.frame(
#'   field.id           = c("A", "B"),
#'   rotation.crop_name = c("wheat > barley", "maize > wheat")
#' )
#'
#' # from a declaration list: 'B' is not named, and falls back on the default
#' fieldcoveR::add.management.status(
#'   rotations,
#'   fields.management = c("A" = "organic"),
#'   verbose           = FALSE
#' )
#'
#' @export
add.management.status <- function(
    df,
    fields.management  = NULL,
    col.management.id  = "field.id",
    col.management     = "management",
    col.field.id       = "field.id",
    management.rule    = c("last", "first", "most"),
    management.default = "conventional",
    sep                = " > ",
    verbose            = TRUE
) {

  management.rule         <- match.arg(management.rule)
  col.rotation.management <- paste0("rotation.", col.management)

  # Already there: nothing to resolve, but make sure it is a character so that
  # the grouping and the reporting downstream behave the same either way.
  if (col.management %in% names(df)) {
    df[[col.management]] <- as.character(df[[col.management]])
    df[[col.management]][is.na(df[[col.management]]) | df[[col.management]] == ""] <- management.default
    return(df)
  }

  practice <- NULL

  if (col.rotation.management %in% names(df)) {

    per.year <- strsplit(as.character(df[[col.rotation.management]]), sep, fixed = TRUE)

    practice <- vapply(per.year, function(x) {
      x <- trimws(x)
      x <- x[!is.na(x) & x != "" & x != "NA"]
      if (length(x) == 0) { return(management.default) }
      switch(management.rule,
             "last"  = x[[length(x)]],
             "first" = x[[1]],
             # Ties go to the most recent of the tied practices: 'rev()' puts
             # the latest years first, and 'which.max()' stops at the first
             # maximum it meets.
             "most"  = { n <- table(rev(x)); names(n)[[which.max(n)]] })
    }, character(1))

    if (verbose) {
      message("Management practice reduced from '", col.rotation.management,
              "' with rule '", management.rule, "'.")
    }

  } else if (!is.null(fields.management)) {

    if (!col.field.id %in% names(df)) {
      stop("'col.field.id' ('", col.field.id, "') was not found, so the management practice of ",
           "the fields cannot be matched. Available columns: ", paste(names(df), collapse = ", "))
    }

    lookup <- fieldcoveR::get.fields.management(
      fields.management = fields.management,
      col.management.id = col.management.id,
      col.management    = col.management,
      verbose           = verbose
    )

    practice <- unname(lookup[as.character(df[[col.field.id]])])
    practice[is.na(practice)] <- management.default
  }

  if (is.null(practice)) {
    return(df)
  }

  df[[col.management]] <- practice

  # Sit it next to the successions it describes rather than at the far right
  nms    <- setdiff(names(df), col.management)
  anchor <- c(col.rotation.management, grep("^rotation\\.", nms, value = TRUE))
  after  <- suppressWarnings(max(match(anchor, nms), na.rm = TRUE))

  if (is.finite(after)) {
    df <- df[c(nms[seq_len(after)], col.management, nms[-seq_len(after)])]
  }

  return(df)
}
