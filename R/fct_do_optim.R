#' @title  Generate the sparse or p-rep allocation to multiple locations.
#' @param design Type of experimental design. It can be \code{prep} or \code{sparse}
#' @param lines Number of genotypes, experimental lines or treatments.
#' @param l Number of locations or sites. By default  \code{l = 1}.
#' @param copies_per_entry Number of copies per plant.
#' When design is \code{sparse} then \code{copies_per_entry} should be less than \code{l}
#' @param add_checks Option to add checks. Optional if \code{design = "prep"}
#' @param checks Number of genotypes checks.
#' @param rep_checks Replication for each check.
#' @param force_balance Get balanced unbalanced locations. By default \code{force_balance = TRUE}.
#' @param data (optional) Data frame with 2 columns: \code{ENTRY | NAME }. ENTRY must be numeric.
#' @param seed (optional) Real number that specifies the starting seed to obtain reproducible designs.
#' @param family (optional) Full-sib family label of each line, in the order of the lines
#'   (the order of \code{data}, without its check rows). When given, the copies are dealt
#'   to the locations family by family (see Details) instead of by the block search.
#'   By default \code{family = NULL}.
#'
#' @author Didier Murillo [aut],
#'         Salvador Gezan [aut],
#'         Ana Heilman [ctb]
#'
#' @return A list with five elements, classed \code{c("fieldhub_sparse_optimization",
#'   "Sparse")} or \code{c("fieldhub_multi_prep_optimization", "MultiPrep")}: the
#'   legacy \code{Sparse}/\code{MultiPrep} class is retained for compatibility,
#'   with an additional \code{fieldhub_*} class alongside it.
#' \itemize{
#'   \item \code{multi_location_data} is a data frame with the entries of every
#'     location: \code{LOCATION | ENTRY | NAME}, with a \code{REPS} column
#'     for p-rep allocations.
#'   \item \code{list_locs} is a list with each location list of entries.
#'   \item \code{allocation} is a data frame of test-entry copy counts, with
#'     one column per location.
#'   \item \code{size_locations} is a named vector of test-entry copies per
#'     location, excluding checks.
#'   \item \code{metadata} records the allocation type, schema version, seed,
#'     random-number settings, package version and evaluated input parameters.
#'     With the same package versions and RNG settings, rebuild the allocation
#'     with \code{do.call(do_optim, x$metadata$parameters)}. Its
#'     \code{allocation_search} element records how the search ended:
#'     \code{stop_reason}, \code{evaluations} and \code{even_repairs}.
#' }
#'
#' @details
#' The entry copies are allocated to the locations by FielDHub's own compiled
#' block-design search: D-optimal plot swaps after Edmondson (2020), 20 searches
#' from random starts drawn with the seed (the first starts from a square
#' lattice when the shape is one). Every allocation is even: each entry
#' has \code{floor(copies_per_entry / l)} or one more copies at each location (a
#' final even-up step guarantees it), and location totals differ by at most one
#' copy before \code{force_balance}. One location takes every copy without a
#' search. From FielDHub 1.7.0 this search replaces \code{blocksdesign::blocks()},
#' so allocations for a given seed differ from earlier versions.
#'
#' With \code{family}, the copies are instead dealt family by family: every entry gets
#' \code{floor(copies_per_entry / l)} copies at each location, then the families are taken
#' in random order (and the lines within a family in random order) and the remaining copies
#' are dealt cyclically over a random permutation of the locations, shifted by one location
#' after each full lap. The allocation is as even as the block search's (same copies per
#' entry and location, totals within one copy), and the lines of each full-sib family are
#' spread over the locations. This is the family round-robin of a pre-registered simulation
#' benchmark: in simulated inbred-line programs it spread families over more locations and
#' slightly lowered the model-based prediction error variance of untested lines in sparse
#' trials (by about 1\% or less), with essentially no change in p-rep trials. It has not
#' been shown to improve realized prediction accuracy, selection or yield. It does not
#' balance how often each pair of locations shares an entry, so its classical D-efficiency
#' can be slightly lower than the block search's. \code{metadata$allocation_search} then
#' records \code{stop_reason = "family_round_robin"}.
#'
#' The swap search stops after at most 60 seconds; the even-up step and the
#' final scoring run after it, outside that limit. A run stopped by the limit warns,
#' records \code{stop_reason = "time_limit"}, and may not be reproducible from its
#' seed, because where it stopped depends on the machine's speed.
#'
#' @references
#' Edmondson, R.N. Multi-level Block Designs for Comparative Experiments. JABES 25,
#' 500–522 (2020). https://doi.org/10.1007/s13253-020-00416-0
#'
#' @examples
#' sparse_example <- do_optim(
#'    design = "sparse",
#'    lines = 120,
#'    l = 4,
#'    copies_per_entry = 3,
#'    add_checks = TRUE,
#'    checks = 4,
#'    seed = 15
#' )
#' # Spread full-sib families across the locations
#' family_example <- do_optim(
#'    design = "sparse",
#'    lines = 120,
#'    l = 4,
#'    copies_per_entry = 3,
#'    add_checks = TRUE,
#'    checks = 4,
#'    seed = 15,
#'    family = rep(1:30, each = 4)
#' )
#' @export
do_optim <- function(
    design = "sparse",
    lines,
    l,
    copies_per_entry,
    add_checks = FALSE,
    checks = NULL,
    rep_checks = NULL,
    force_balance = TRUE,
    seed,
    data = NULL,
    family = NULL) {
    validate_locations(l)
    validate_flag(add_checks, "add_checks")
    validate_flag(force_balance, "force_balance")
    # set a random seed if it is missing
    if (missing(seed)) seed <- NULL
    seed <- resolve_seed(seed, default = function() sample.int(10000, size = 1))
    local_design_seed(seed)
    if (missing(lines)) fieldhub_abort("Please, define the number of lines/treatments for this design.")
    if (missing(l)) fieldhub_abort("Please, define the number of locations for this design.")
    if ((!is.character(design) && !is.factor(design)) || !is.null(dim(design)) ||
        length(design) != 1L || is.na(design) || !design %in% c("prep", "sparse")) {
        fieldhub_abort("Input design is unknown. Please, choose one: 'sparse' or 'prep'.")
    }
    if (missing(copies_per_entry)) fieldhub_abort("Please, define copies_per_entry for this design.")
    if (design == "prep") validate_iteration_budget(copies_per_entry, "copies_per_entry")
    if (design == "prep" && copies_per_entry <= l) {
        fieldhub_abort("p-reps option requires that copies_per_entry be greater than the number of locations")
    }
    if (design == "sparse") {
        if (is.null(checks)) fieldhub_abort("Please, specify the number of checks!")
        validate_iteration_budget(checks, "checks")
    }
    if (design == "prep") {
        if (add_checks == TRUE & is.null(checks) & is.null(rep_checks)) {
            fieldhub_abort("Please, specify the number of checks!")
        }
        if (add_checks && !is.null(checks) && !is.null(rep_checks)) {
            validate_iteration_budget(checks, "checks")
            validate_count_vector(rep_checks, "rep_checks")
            if (length(rep_checks) != checks) {
                fieldhub_abort("Length of rep_checks does not match with number of checks")
            }
        }
    }
    max_entry <- lines
    validate_iteration_budget(lines, "lines")
    validate_allocation_size(lines, l)
    if (!is.null(family)) family <- validate_family(family, lines)
    if (!is.null(data)) {
        if (design == "sparse") {
            data_input <- data[, 1:2]
            data_input <- stats::na.omit(data_input)
            colnames(data_input) <- c("ENTRY", "NAME")
            if (length(data_input$ENTRY) != length(unique(data_input$ENTRY))) {
              fieldhub_abort("Please ensure all ENTRIES in data are distinct.")
            }
            if (length(data_input$NAME) != length(unique(data_input$NAME))) {
              fieldhub_abort("Please ensure all NAMES in data are distinct.")
            }
            df_data_checks <- data_input[1:checks, ]
            df_data_lines <- data_input[(checks + 1):nrow(data_input), ]
            ENTRY <- as.vector(df_data_lines$ENTRY)
            if (!is.numeric(ENTRY)) fieldhub_abort("ENTRY column should have integer numbers!")
            max_entry <- lines
            if (nrow(df_data_lines) != lines) {
                fieldhub_abort("The number of treatments/lines in the data does not match the input value")
            }
        } else {
            if (add_checks == TRUE) {
                data_input <- data[, 1:2]
                data_input <- stats::na.omit(data_input)
                colnames(data_input) <- c("ENTRY", "NAME")
                if (length(data_input$ENTRY) != length(unique(data_input$ENTRY))) {
                  fieldhub_abort("Please ensure all ENTRIES in data are distinct.")
                }
                if (length(data_input$NAME) != length(unique(data_input$NAME))) {
                  fieldhub_abort("Please ensure all NAMES in data are distinct.")
                }
                df_data_checks <- data_input[1:checks, ]
                df_data_lines <- data_input[(checks + 1):nrow(data_input), ]
                ENTRY <- as.vector(df_data_lines$ENTRY)
                if (!is.numeric(ENTRY)) fieldhub_abort("ENTRY column should have integer numbers!")
                max_entry <- lines
                if (nrow(df_data_lines) != lines) {
                  fieldhub_abort("The number of treatments/lines in the data does not match the input value")
                }
            } else {
                data_input <- data[, 1:2]
                data_input <- stats::na.omit(data_input)
                df_data_lines <- data_input
                colnames(df_data_lines) <- c("ENTRY", "NAME")
                if (length(df_data_lines$ENTRY) != length(unique(df_data_lines$ENTRY))) {
                    fieldhub_abort("Please ensure all ENTRIES in data are distinct.")
                }
                if (length(df_data_lines$NAME) != length(unique(df_data_lines$NAME))) {
                    fieldhub_abort("Please ensure all NAMES in data are distinct.")
                }
                ENTRY <- as.vector(df_data_lines$ENTRY)
                if (!is.numeric(ENTRY)) fieldhub_abort("ENTRY column should have integer numbers!")
                max_entry <- lines
                if (nrow(df_data_lines) != lines) {
                    fieldhub_abort("The number of treatments/lines in the data does not match the input value")
                }
            }
        }
    }
    # Generate the optim IBs
    validate_iteration_budget(copies_per_entry, "copies_per_entry")
    allocation_plots <- validate_design_size(c(lines, copies_per_entry))
    validate_design_size(c(lines, l))
    if (2 * as.double(l) > allocation_plots || as.double(lines) + l - 1 > allocation_plots) {
        fieldhub_abort("There are insufficient entry copies for the requested location blocks.",
                       data = list(plots = allocation_plots, locations = l, lines = lines))
    }
    if (design == "sparse" || (add_checks && !is.null(checks) && !is.null(rep_checks))) {
        validate_design_size(as.double(lines) + as.double(checks))
        check_plots <- if (design == "sparse") checks else sum(as.double(rep_checks))
        validate_design_size(allocation_plots + check_plots * as.double(l))
    }
    # Allocate the copies to the locations: by family (round-robin) or by the
    # C++ block engine; either way a table of counts
    search <- if (is.null(family)) {
        allocation_blocks(lines, copies_per_entry, l)
    } else {
        dealt <- allocation_family_roundrobin(family, copies_per_entry, l)
        allocation_check(dealt$allocation, lines, copies_per_entry, l)
        dealt
    }
    allocation <- search$allocation
    key_value <- 0
    add_value <- 1
    if (design == "prep") {
        key_value <- 1
        add_value <- 2
    }
    # Check if there are unbalanced locations and force them to be balanced
    size_locs <- as.vector(base::colSums(allocation))
    max_size_locs <- max(size_locs)
    if (!all(size_locs == max_size_locs) & force_balance == TRUE) {
        allocation <- balance_allocation(allocation, key_value, add_value)
    }
    allocation_df <- as.data.frame.matrix(allocation)
    colnames(allocation_df) <- paste0("LOC", 1:l)
    # Create a wide data frame with number of copies and average per plant
    col_sum <- base::colSums(allocation_df)
    wide_allocation <- allocation_df |>
        dplyr::mutate(
            copies = rowSums(dplyr::across(dplyr::everything())),
            avg = copies / l
        )
    # Create a long data frame with the allocations per location
    long_allocation <- as.data.frame(allocation) |>
        dplyr::rename_with(~c("ENTRY", "LOCATION", "REPS"), dplyr::everything()) |>  # rename columns
        dplyr::mutate(
            LOCATION = gsub("B", "LOC", LOCATION),
            NAME = paste0("G-", ENTRY)
        ) |>
        dplyr::select(LOCATION, ENTRY, NAME, REPS)
    # Create a data frame for the checks
    if (design != "prep") {
        if (!add_checks) fieldhub_abort("Un-replicated designs need checks")
        if (!is.null(checks) & checks > 0) {
            df_checks <- data.frame(
                ENTRY = (max_entry + 1):((max_entry + checks)),
                NAME = paste0("CH-", (max_entry + 1):((max_entry + checks)))
            )
        }
    } else {
        if (add_checks == TRUE & !is.null(checks) & !is.null(rep_checks)) {
            if (length(rep_checks) != checks) {
                fieldhub_abort("Length of rep_checks does not match with number of checks")
            }
            df_checks <- data.frame(
                ENTRY = (max_entry + 1):((max_entry + checks)),
                NAME = paste0("CH-", (max_entry + 1):((max_entry + checks))),
                REPS = rep_checks
            )
        } else df_checks <- NULL
    }
    # Create a space in memory for the locations data entry list
    list_locs <- setNames(
        object = vector(mode = "list", length = l),
        nm = unique(long_allocation$LOCATION)
    )
    # Generate the lists of entries for each location
    for (site in unique(long_allocation$LOCATION)) {
        df_loc <- long_allocation |>
            dplyr::filter(LOCATION == site, REPS > 0) |>
            dplyr::mutate(ENTRY = as.numeric(ENTRY)) |>
            dplyr::select(ENTRY, NAME, REPS) |>
            dplyr::bind_rows(df_checks) |>
            dplyr::arrange(dplyr::desc(ENTRY))

        if (design == "prep") {
            df_loc <- df_loc |>
                dplyr::arrange(dplyr::desc(REPS))
        }

        if (design != "prep") {
            df_loc <- df_loc |>
                dplyr::select(ENTRY, NAME)
        }

        list_locs[[site]] <- df_loc
    }
    if (design == "prep") {
        # Combine the data frames into a single data frame with a new column for the list element name
        multi_location_data <- dplyr::bind_rows(lapply(names(list_locs), function(name) {
            dplyr::mutate(list_locs[[name]], LOCATION = name)
        })) |>
            dplyr::select(LOCATION, ENTRY, NAME, REPS)
    } else {
         # Combine the data frames into a single data frame with a new column for the list element name
        multi_location_data <- dplyr::bind_rows(lapply(names(list_locs), function(name) {
            dplyr::mutate(list_locs[[name]], LOCATION = name)
        })) |>
            dplyr::select(LOCATION, ENTRY, NAME)
    }
    # out object with the allocation and the list of entries per location
    out <- list(
        multi_location_data = multi_location_data,
        list_locs = list_locs,
        allocation = allocation_df,
        size_locations = col_sum
    )
    out <- new_fieldhub_allocation(out, search = search$record, parameters = list(
        design = design, lines = lines, l = l, copies_per_entry = copies_per_entry,
        add_checks = add_checks, checks = checks, rep_checks = rep_checks,
        force_balance = force_balance, seed = seed, data = data, family = family
    ))
    return(out)
}

#' Construct an allocation plan without changing its legacy data or class
#' @noRd
new_fieldhub_allocation <- function(x, parameters, search = NULL) {
  if (!is.list(x) || !is.list(parameters)) {
    fieldhub_abort("Internal error: an allocation and its parameters must be lists.",
                   class = "fieldhub_internal_error", call. = FALSE)
  }
  if ((!is.character(parameters$design) && !is.factor(parameters$design)) ||
      length(parameters$design) != 1L || is.na(parameters$design) ||
      !parameters$design %in% c("sparse", "prep")) {
    fieldhub_abort("Internal error: allocation parameters have no supported design.",
                   class = "fieldhub_internal_error", call. = FALSE)
  }
  design <- unname(as.character(parameters$design))
  prep <- identical(design, "prep")
  # A fieldhub_* class marks this as a FielDHub result you can recognize
  # without matching on the legacy Sparse/MultiPrep name (see
  # api_result_contract.R). It is not "fieldhub_sparse_allocation" /
  # "fieldhub_multi_location_prep": those names are reserved for the fuller,
  # field-book-shaped objects sparse_allocation()/multi_location_prep() build
  # around do_optim() (classed via new_fieldhub_design()), and for FielDHub
  # 1.5.0 objects upgraded by with_design_class() -- both have a $fieldBook
  # their print/summary methods read, which this bare allocation plan (just
  # $allocation, $list_locs, $size_locations, $multi_location_data) does not.
  classes <- if (prep) {
    c("fieldhub_multi_prep_optimization", "MultiPrep")
  } else {
    c("fieldhub_sparse_optimization", "Sparse")
  }
  out <- new_fieldhub_result(x, paste0("allocation_", design), parameters$seed, parameters,
                            classes, validate_fieldhub_allocation)
  if (!is.null(search)) out$metadata$allocation_search <- search
  out
}

#' Validate the allocation-specific result schema
#'
#' Allocations are entry plans, not field books: they have no plot coordinates.
#' Location sizes count test-entry copies, excluding the appended checks.
#' @noRd
validate_fieldhub_allocation <- function(x) {
  fail <- function(message) {
    fieldhub_abort("Internal error: the allocation result ", message, ".",
                   class = "fieldhub_internal_error", call. = FALSE)
  }
  if (!is.list(x)) fail("must be a list")
  meta <- x$metadata
  if (!is.list(meta) || !is.character(meta$design) || length(meta$design) != 1L ||
      is.na(meta$design) || !meta$design %in% c("allocation_sparse", "allocation_prep")) {
    fail("has no metadata naming the allocation")
  }
  prep <- identical(meta$design, "allocation_prep")
  if (!inherits(x, if (prep) "MultiPrep" else "Sparse")) fail("has an inconsistent class")
  problems <- fieldhub_metadata_problems(meta)
  if (length(problems) > 0L) fail(paste(problems, collapse = ", "))
  parameters <- meta$parameters
  if (!is.list(parameters) || !identical(names(parameters), names(formals(do_optim))) ||
      (!is.character(parameters$design) && !is.factor(parameters$design)) ||
      !identical(unname(as.character(parameters$design)), if (prep) "prep" else "sparse") ||
      !identical(parameters$seed, meta$seed)) {
    fail("has inconsistent recorded input parameters")
  }

  allocation <- x$allocation
  if (!is.data.frame(allocation) || nrow(allocation) == 0L || ncol(allocation) == 0L ||
      anyDuplicated(names(allocation)) > 0L || anyNA(names(allocation)) ||
      !all(vapply(allocation, allocation_counts_valid, logical(1)))) {
    fail("has no valid allocation count table")
  }
  locations <- names(allocation)
  sizes <- x$size_locations
  if (!allocation_counts_valid(sizes) || !identical(names(sizes), locations) ||
      !identical(as.numeric(sizes), as.numeric(colSums(allocation)))) {
    fail("has location sizes that disagree with its allocation")
  }
  columns <- c("ENTRY", "NAME", if (prep) "REPS")
  lists <- x$list_locs
  if (!is.list(lists) || is.data.frame(lists) || !identical(names(lists), locations) ||
      !all(vapply(lists, allocation_table_valid, logical(1), columns = columns))) {
    fail("has invalid location entry lists")
  }
  if (!allocation_table_valid(x$multi_location_data, c("LOCATION", columns)) ||
      !setequal(x$multi_location_data$LOCATION, locations)) {
    fail("has invalid multi-location entries")
  }
  invisible(x)
}

#' Allocate entry copies to locations with the block engine
#'
#' One location takes every copy without a search. Otherwise
#' `blocks_engine()` places `copies` copies of each of `lines` entries into
#' `l` locations, drawing from the random stream the caller seeded. The
#' result is checked before it is returned: exact copies per entry, every
#' entry-location count in {floor(copies / l), floor(copies / l) + 1}, and
#' location totals within one copy of each other.
#' @return A list: `allocation`, a `table` of copy counts, entries by
#'   locations (`B1`, `B2`, ...), and `record`, the search outcome kept in the
#'   result's `metadata$allocation_search` (`stop_reason`, `evaluations`,
#'   `even_repairs`).
#' @noRd
allocation_blocks <- function(lines, copies, l) {
  if (l == 1) {
    treatments <- factor(rep(seq_len(lines), each = copies), levels = seq_len(lines))
    allocation <- table(treatments, factor(rep("B1", length(treatments)), levels = "B1"),
                        dnn = NULL)
    record <- list(stop_reason = "one_location", evaluations = 0, even_repairs = 0L)
    return(list(allocation = allocation, record = record))
  }
  engine <- blocks_engine(treatments = lines, replicates = copies, blocks = l, searches = 20L)
  allocation <- table(engine$Design$treatments, engine$Design$Level_1)
  allocation_check(allocation, lines, copies, l)
  record <- list(stop_reason = engine$search$stop_reason,
                 evaluations = engine$search$evaluations,
                 even_repairs = as.integer(engine$search$even_repairs))
  list(allocation = allocation, record = record)
}

#' Check the allocation size before the block search, in the user's terms
#' @noRd
validate_allocation_size <- function(lines, l) {
  if (l >= 2 && lines < 2) {
    fieldhub_abort("An allocation to two or more locations needs at least 2 lines.",
                   data = list(argument = "lines"))
  }
  if (l > 1000) {
    fieldhub_abort("An allocation supports at most 1000 locations.",
                   data = list(argument = "l"))
  }
  if (as.double(lines) * l > 1e8) {
    fieldhub_abort("An allocation supports at most 1e8 line-location pairs (lines \u00d7 l).",
                   data = list(lines = lines, l = l))
  }
  invisible(NULL)
}

#' Refuse an allocation outside the even pattern a block search should give
#' @noRd
allocation_check <- function(allocation, lines, copies, l) {
  low <- copies %/% l
  totals <- colSums(allocation)
  if (!identical(dim(allocation), c(as.integer(lines), as.integer(l))) ||
      any(rowSums(allocation) != copies) ||
      any(allocation < low | allocation > low + 1) ||
      max(totals) - min(totals) > 1) {
    fieldhub_abort("Internal error: the block search returned an uneven allocation.",
                   class = "fieldhub_internal_error",
                   data = list(lines = lines, copies = copies, locations = l,
                               cell_range = range(allocation), totals = range(totals)))
  }
  invisible(allocation)
}
