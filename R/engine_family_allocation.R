#' Allocate entry copies to locations by full-sib family (round-robin)
#'
#' @description The family option of \code{do_optim()}: deals each full-sib
#' family's copies across the locations so that the lines of a family are
#' spread over the locations instead of being left to chance. This is the
#' round-robin rule evaluated in a pre-registered simulation benchmark of
#' family- and pedigree-aware allocation, ported line for line so that, for
#' the same seed and family labels, it gives exactly the benchmarked
#' allocation:
#' \itemize{
#'   \item every entry gets \code{floor(copies / l)} copies at every location;
#'   \item families are taken in random order, and the entries within a family
#'     in random order;
#'   \item the remaining \code{copies - l * floor(copies / l)} copies of each
#'     entry are dealt cyclically over a random permutation of the locations,
#'     shifted by one location after each full lap.
#' }
#' Each entry then has \code{floor(copies / l)} or one more copies at each
#' location, and location totals differ by at most one copy, like the block
#' search. Unlike the block search, the dealing rule does not balance how often
#' each pair of locations shares an entry, so its classical D-efficiency can be
#' slightly lower.
#'
#' @param family Family labels of the entries, in entry order (one per entry).
#' @param copies Copies per entry.
#' @param l Number of locations.
#' @return A list like \code{allocation_blocks()} (the caller checks the
#'   allocation with \code{allocation_check()}): \code{allocation}, a
#'   \code{table} of copy counts (entries by locations \code{B1}, \code{B2},
#'   ...), and \code{record}, the search record kept in
#'   \code{metadata$allocation_search}.
#' @noRd
allocation_family_roundrobin <- function(family, copies, l) {
  v <- length(family)
  q <- copies %/% l
  rho <- copies - q * l
  fams <- unique(family)
  fams <- fams[sample.int(length(fams))]
  ord <- unlist(lapply(fams, function(f) {
    i <- which(family == f)
    i[sample.int(length(i))]
  }), use.names = FALSE)
  perm <- sample.int(l)
  X <- matrix(as.integer(q), v, l)
  k <- 0L
  for (i in ord) for (r in seq_len(rho)) {
    k <- k + 1L
    e <- perm[(k - 1L + (k - 1L) %/% l) %% l + 1L]   # shift one location per lap
    X[i, e] <- X[i, e] + 1L
  }
  allocation <- as.table(X)
  dimnames(allocation) <- list(as.character(seq_len(v)), paste0("B", seq_len(l)))
  record <- list(stop_reason = "family_round_robin", evaluations = 0, even_repairs = 0L)
  list(allocation = allocation, record = record)
}

#' Check the family labels given to do_optim()
#' @return The labels as a character vector.
#' @noRd
validate_family <- function(family, lines) {
  if (is.factor(family)) family <- as.character(family)
  if (!is.atomic(family) || !is.null(dim(family)) || is.list(family) ||
      length(family) != lines) {
    fieldhub_abort("`family` must give one family label per line (", lines, " labels).",
                   data = list(argument = "family"))
  }
  family <- trimws(as.character(family))
  if (anyNA(family) || any(family == "")) {
    fieldhub_abort("Every line needs a FAMILY label; ", sum(is.na(family) | family == ""),
                   " are missing.", data = list(argument = "family"))
  }
  family
}

#' Family labels of the lines in an uploaded ENTRY | NAME | FAMILY table
#'
#' @description The check rows come first in the table, as for the entry
#' lists of these designs; the lines follow in the order the allocation uses.
#' @param data The user's data frame; FAMILY is its third column.
#' @param checks Number of check rows at the top of the table.
#' @param lines Number of lines.
#' @return A list: \code{family}, the lines' labels in order, and
#'   \code{lookup}, a data frame mapping every line's ENTRY to its FAMILY.
#' @noRd
family_from_data <- function(data, checks, lines) {
  if (is.null(data) || !is.data.frame(data) || ncol(data) < 3L) {
    fieldhub_abort("Allocating by family needs data with three columns: ENTRY | NAME | FAMILY.",
                   data = list(argument = "data"))
  }
  table <- data[stats::complete.cases(data[, 1:2]), 1:3, drop = FALSE]
  colnames(table) <- c("ENTRY", "NAME", "FAMILY")
  checks <- if (is.null(checks)) 0L else checks
  if (nrow(table) - checks != lines) {
    fieldhub_abort("Input lines does not match number of lines in input data!")
  }
  rows <- setdiff(seq_len(nrow(table)), seq_len(checks))   # x[-seq_len(0)] would drop every row
  family <- validate_family(table$FAMILY[rows], lines)
  list(family = family, lookup = data.frame(ENTRY = table$ENTRY[rows], FAMILY = family))
}

#' Add the FAMILY column to a field book, right after TREATMENT
#'
#' @description Lines get their family label by ENTRY; checks and filler
#' plots get NA.
#' @noRd
add_family_column <- function(field_book, lookup) {
  family <- lookup$FAMILY[match(field_book$ENTRY, lookup$ENTRY)]
  at <- match("TREATMENT", names(field_book))
  out <- field_book
  out$FAMILY <- family
  if (!is.na(at)) out <- out[, c(names(field_book)[seq_len(at)], "FAMILY",
                                 names(field_book)[-seq_len(at)]), drop = FALSE]
  out
}

#' Refuse an allocation made with other family labels than the data's
#' @noRd
check_allocation_family <- function(allocation, family) {
  used <- allocation$metadata$parameters$family
  if (is.null(used) || !identical(as.character(used), family)) {
    fieldhub_abort("The allocation given was not made with this FAMILY column. ",
                   "Rebuild it with do_optim(..., family = ) from the same data.",
                   data = list(argument = "family"))
  }
  invisible(TRUE)
}
