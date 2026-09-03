#' Summarise the leading crop rotations of a region
#'
#' @description
#' Reduces the per-rotation table returned by \code{\link{rotations.statistics}}
#' to the rotations that matter most on a chosen metric: the largest by
#' cultivated surface, the most widespread by number of fields, or those with
#' the highest or the lowest C-factor. The rotations are ranked on that metric
#' and cut off either at a fixed number (\code{n}, e.g. the top 5) or once they
#' cumulatively reach a share of it (\code{prop}, e.g. the rotations covering
#' 70\% of the area).
#'
#' @details
#' \strong{Ranking.} Rows are ordered by \code{by}, from the largest to the
#' smallest (\code{order = "highest"}, the default) or the other way round
#' (\code{order = "lowest"}, e.g. to pick out the rotations with the lowest
#' C-factor). \code{NA} values of \code{by} are sent to the bottom.
#'
#' \strong{Cutoff.} Exactly one of \code{n} or \code{prop} selects how many
#' rotations are kept:
#' \itemize{
#'   \item \code{n}: the first \code{n} rotations of the ranking.
#'   \item \code{prop}: as many rotations as it takes for their cumulative share
#'     of \code{by} to reach \code{prop} (a fraction of 1) - the row that
#'     crosses the threshold is included. A cumulative share is only meaningful
#'     when \code{by} is an additive quantity (a total, a count or a
#'     percentage): \code{prop} is therefore accepted only for \code{n.field},
#'     \code{n.field.pct}, \code{surf.total}, \code{surf.pct} and
#'     \code{Cfac.cumulated}. For any other column (e.g. \code{Cfac.mean}) a
#'     cumulative share has no meaning - use \code{n} instead.
#' }
#'
#' \strong{Representativity.} When \code{by} is additive, a \code{cum.pct}
#' column is added, giving each kept rotation's running share of the whole
#' region's \code{by} (so the last row shows how much the selection represents
#' altogether). It is not added for a non-additive \code{by}, where a running
#' total would be meaningless.
#'
#' The result is the selected rows only, in ranking order, with every column of
#' \code{df.statistics} preserved. It is not a re-aggregation: the statistics of
#' each kept rotation are exactly those computed by
#' \code{\link{rotations.statistics}}.
#'
#' @param df.statistics data.frame, or a CSV file path: the per-rotation table
#'   returned by \code{\link{rotations.statistics}}.
#' @param by Character. The numeric column to rank the rotations on (default
#'   \code{"surf.total"}). Any numeric column of \code{df.statistics} is
#'   accepted for \code{n}; only an additive one for \code{prop} (see
#'   \sQuote{Details}).
#' @param order Character. \code{"highest"} (default) keeps the rotations with
#'   the largest \code{by}, \code{"lowest"} the smallest.
#' @param n Integer or \code{NULL}. Keep the first \code{n} rotations of the
#'   ranking. Exactly one of \code{n} or \code{prop} must be given.
#' @param prop Numeric in (0, 1], or \code{NULL}. Keep rotations until their
#'   cumulative share of \code{by} reaches \code{prop} (e.g. \code{0.7} for the
#'   rotations making up 70\% of \code{by}).
#' @param digits.pct Integer. Decimal places for the \code{cum.pct} column
#'   (default \code{1}).
#' @param save.dir Character. Directory to save the output CSV to. Defaults to
#'   \code{getwd()} if missing.
#' @param note Character. Optional suffix appended to the output filename.
#' @param save.result Logical. If \code{TRUE}, saves the result to a CSV file in
#'   \code{save.dir}, named \code{"Cfactor_rotations-summary_[note].csv"}
#'   (default \code{FALSE}).
#' @param return.result Logical. If \code{TRUE} (default), returns the result;
#'   if \code{FALSE}, returns \code{invisible(NULL)}.
#' @param fileNA Character. String used for missing values when saving (default
#'   \code{"NA"}).
#' @param fileEncoding Character. Encoding used when saving; see
#'   \code{\link[base]{file}}.
#' @param verbose Logical. If \code{TRUE} (default), reports what was kept.
#'
#' @return A data.frame with the selected rotations, ranked by \code{by}, every
#'   column of \code{df.statistics} preserved, plus \code{cum.pct} (the running
#'   share of \code{by}) when \code{by} is additive. If
#'   \code{return.result = FALSE}, invisibly returns \code{NULL}.
#'
#' @seealso \code{\link{rotations.statistics}}, \code{\link{rotations.pattern}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @examples
#' stats <- data.frame(
#'   pattern.rotation.crop_name = c("wheat > barley", "maize > wheat",
#'                                  "pea > wheat", "rye > oat"),
#'   n.field    = c(12L, 8L, 3L, 1L),
#'   surf.total = c(120, 60, 15, 5),
#'   Cfac.mean  = c(0.22, 0.31, 0.10, 0.28),
#'   stringsAsFactors = FALSE
#' )
#'
#' # the rotations covering 70 % of the area
#' fieldcoveR::rotations.summary(stats, by = "surf.total", prop = 0.7,
#'                               save.result = FALSE, verbose = FALSE)
#'
#' # the three rotations with the highest mean C-factor
#' fieldcoveR::rotations.summary(stats, by = "Cfac.mean", order = "highest",
#'                               n = 3, save.result = FALSE, verbose = FALSE)
#'
#' @export
rotations.summary <- function(
    df.statistics,
    by            = "surf.total",
    order         = c("highest", "lowest"),
    n             = NULL,
    prop          = NULL,
    digits.pct    = 1,
    save.dir,
    note,
    save.result   = FALSE,
    return.result = TRUE,
    fileNA        = "NA",
    fileEncoding  = "",
    verbose       = TRUE
) {

  order <- match.arg(order)

  # ----- Input validation -----

  if (is.character(df.statistics)) {
    if (!file.exists(df.statistics)) {
      stop("The file path provided for 'df.statistics' does not exist: ", df.statistics)
    }
    if (verbose) message("Loading 'df.statistics' from path: ", df.statistics)
    df.statistics <- utils::read.csv(df.statistics, check.names = FALSE)
  } else if (!is.data.frame(df.statistics)) {
    stop("'df.statistics' must be a file path (character) or a data.frame.")
  }

  df.statistics <- as.data.frame(df.statistics)

  if (nrow(df.statistics) == 0) {
    stop("'df.statistics' is empty.")
  }

  if (!by %in% names(df.statistics)) {
    stop("'by' ('", by, "') was not found in 'df.statistics'. Available columns: ",
         paste(names(df.statistics), collapse = ", "))
  }
  if (!is.numeric(df.statistics[[by]])) {
    stop("'by' ('", by, "') must be a numeric column to rank the rotations on.")
  }

  # exactly one of 'n' / 'prop'
  if (is.null(n) == is.null(prop)) {
    stop("Provide exactly one of 'n' (top N rotations) or 'prop' (cumulative share of 'by').")
  }

  if (!is.null(n)) {
    if (!is.numeric(n) || length(n) != 1 || n < 1) {
      stop("'n' must be a single positive integer.")
    }
    n <- as.integer(n)
  }

  # A cumulative share is only meaningful for an additive quantity.
  additive.by <- c("n.field", "n.field.pct", "surf.total", "surf.pct", "Cfac.cumulated")
  is.additive <- by %in% additive.by

  if (!is.null(prop)) {
    if (!is.numeric(prop) || length(prop) != 1 || prop <= 0 || prop > 1) {
      stop("'prop' must be a single number in (0, 1] - a fraction of 'by' to reach.")
    }
    if (!is.additive) {
      stop("'prop' needs an additive 'by' (a total, a count or a percentage): one of ",
           paste(additive.by, collapse = ", "), ".\n '", by,
           "' is not additive, so a cumulative share is meaningless - use 'n' instead.")
    }
  }


  # ----- Rank -----

  # 'NA' values of 'by' are pushed to the bottom whichever the direction.
  ord      <- order(df.statistics[[by]], decreasing = (order == "highest"), na.last = TRUE)
  ranked   <- df.statistics[ord, , drop = FALSE]
  values   <- ranked[[by]]


  # ----- Cumulative share of 'by' (additive columns only) -----

  if (is.additive) {
    total     <- sum(values, na.rm = TRUE)
    cum.share <- if (isTRUE(total > 0)) {
      cumsum(ifelse(is.na(values), 0, values)) / total
    } else {
      rep(NA_real_, length(values))
    }
  }


  # ----- Select -----

  if (!is.null(n)) {
    keep <- seq_len(min(n, nrow(ranked)))
  } else {
    # as many rotations as needed for the cumulative share to reach 'prop'; the
    # row that crosses the threshold is kept. 'which.max(cum.share >= prop)'
    # returns the first row at or above it.
    reached <- which(cum.share >= prop)
    last    <- if (length(reached) == 0) { nrow(ranked) } else { reached[[1]] }
    keep    <- seq_len(last)
  }

  result <- ranked[keep, , drop = FALSE]

  if (is.additive) {
    result[["cum.pct"]] <- round(100 * cum.share[keep], digits = digits.pct)
    # sit 'cum.pct' next to the ranking column it summarises
    others <- setdiff(names(result), "cum.pct")
    after  <- match(by, others)
    result <- result[, append(others, "cum.pct", after = after), drop = FALSE]
  }

  row.names(result) <- NULL

  if (verbose) {
    message(
      "Kept ", nrow(result), " of ", nrow(df.statistics), " rotation(s), ranked by '",
      by, "' (", order, ")",
      if (!is.null(prop)) {
        paste0(" - ", round(100 * prop), "% of ", by, " reached at ",
               round(tail(result[["cum.pct"]], 1), digits.pct), "%.")
      } else if (is.additive) {
        paste0(" - ", round(tail(result[["cum.pct"]], 1), digits.pct), "% of ", by, ".")
      } else { "." }
    )
  }


  # ----- Save -----

  if (save.result) {

    if (missing(save.dir)) {
      save.dir <- getwd()
    } else if (!dir.exists(save.dir)) {
      stop("'save.dir' do not exists")
    }

    base.name <- "Cfactor_rotations-summary"
    if (!missing(note)) {
      base.name <- paste(base.name, note, sep = "_")
    }

    utils::write.csv(
      x            = result,
      file         = file.path(save.dir, paste0(base.name, ".csv")),
      row.names    = FALSE,
      na           = fileNA,
      fileEncoding = fileEncoding
    )
  }


  # ----- Return -----

  if (!return.result) {
    return(invisible(NULL))
  }

  return(result)
}
