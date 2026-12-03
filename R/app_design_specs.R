#' How each design page is built
#'
#' @description One entry per design, rendered and run by
#' \code{mod_design_ui()}/\code{mod_design_server()}. Every page has:
#' \itemize{
#'   \item \code{title}: heading of the page.
#'   \item \code{engine}: the public design function.
#'   \item \code{controls}: the sidebar, built from the shared \code{ctl_*()}
#'     constructors (R/app_controls.R), in parser dependency order. Original
#'     display order and row groupings are held in app_sidebar_layout().
#'   \item \code{upload}: key of the page's upload controls
#'     (\code{app_upload_spec()}), or \code{NULL}; \code{upload_shape} turns
#'     the file into the entries the engine reads.
#'   \item \code{data}: \code{function(upload, controls)}, the \code{data}
#'     sent to the engine (the shaped upload, or \code{NULL}).
#'   \item \code{values}: \code{function(controls, data)}, the \code{values}
#'     the argument builder reads, from the parsed controls
#'     (\code{read_design_controls()}) and \code{data}.
#'   \item \code{args}: the argument builder \code{design_args_<Module>()},
#'     so the page and a direct API call build the same design.
#'   \item \code{kind}: \code{"classic"} or \code{"spatial"}.
#'   \item \code{workflow}, \code{layout}: the result panels
#'     (\code{classic_workflow_spec()}, or \code{spatial_workflow_spec()}
#'     with no \code{layout}).
#'   \item \code{summary}: whether the page shows a "Summary Design" tab.
#'   \item \code{long_running}: whether a run may take long (used to run it
#'     without blocking other sessions).
#' }
#'
#' A spatial page (\code{kind = "spatial"}) builds its design in steps
#' (\code{app_spatial_page()}): Run! reads the controls, and where the
#' design needs one computes the allocation (\code{optim}: the engine and
#' argument builder of the \code{do_optim()} step, and the \code{values}
#' field its result goes to). It then offers its \code{steps} with
#' \code{stage = "run"} (the field size, from plain choice functions); each
#' Randomize! reads them, offers the \code{"randomize"} steps (the
#' percentage of checks) and builds the design. Its other fields describe
#' the result tabs: \code{setup} (what the first tab shows), \code{entries}
#' (the entry tables), \code{panels} (the field grids or plots),
#' \code{field_size} (the field the simulation fills), \code{accept} (a
#' last check of the design), \code{upload_repeats} (a flag that lets an
#' upload repeat entries), \code{randomizing} (the progress message) and
#' \code{file_tag} (the export file name).
#'
#' Every page has the same shared controls (locations where its engine
#' takes them, plot order, starting plots, location names, seed); counts
#' that describe the design keep the page's own defaults, and so do the
#' spatial pages' starting plot (1) and locations. A minimum differs from
#' the concept's only where the engine accepts a smaller value:
#' \code{CRD()} takes a single treatment, and \code{CRD()},
#' \code{latin_square()}, \code{split_plot()}, \code{split_split_plot()} and
#' \code{strip_plot()} a single replicate; the split-plot engines take a
#' single whole plot. \code{full_factorial()} takes a single replicate for
#' its CRD type only; a minimum cannot follow the design type the page
#' selects (it is a hint written into the page), so the page offers 1 and
#' the engine explains that the RCBD type needs 2. The spatial pages keep
#' the smallest number of entries and locations they have always offered.
#'
#' The specs are built once per R session (\code{design_app_spec()}).
#' @noRd
fieldhub_design_specs <- function() {
  if (is.null(design_spec_cache$specs)) design_spec_cache$specs <- build_design_specs()
  design_spec_cache$specs
}

#' Specs built by the first fieldhub_design_specs() call of the session
#' @noRd
design_spec_cache <- new.env(parent = emptyenv())

#' Build every design page spec (see fieldhub_design_specs())
#' @noRd
build_design_specs <- function() {
  classic <- function(module, title, engine, controls, upload, upload_columns,
                      values, omit_na = TRUE, upload_check = identity,
                      data = function(upload, controls) upload, summary = FALSE,
                      summary_field = FALSE,
                      long_running = FALSE, busy_message = "Randomizing design...") {
    workflow <- classic_workflow_spec(module)
    list(
      module = module, title = title, engine = engine, controls = controls,
      upload = upload,
      upload_shape = function(data) upload_check(shape_design_upload(data, upload_columns, omit_na)),
      data = data, values = values,
      args = get(paste0("design_args_", module), mode = "function"),
      kind = "classic", workflow = workflow, layout = workflow$layout, summary = summary,
      # the field book of the design has no rows and columns: the summary
      # shows the plots and the field of the layout in view
      summary_field = summary_field,
      long_running = long_running, busy_message = busy_message
    )
  }
  spatial <- function(module, title, engine, controls, upload, upload_columns, values, steps,
                      setup, entries, panels, file_tag, upload_check = identity,
                      data = function(upload, controls) upload, optim = NULL,
                      field_size = function(design, values) list(nrows = values$nrows, ncols = values$ncols),
                      accept = identity, upload_repeats = NULL, long_running = TRUE,
                      randomizing = "Randomizing ...", report = NULL, upload_optional = NULL) {
    list(
      module = module, title = title, engine = engine, controls = controls, upload = upload,
      upload_shape = function(data) upload_check(shape_design_upload(data, upload_columns,
                                                                     optional = upload_optional)),
      data = data, values = values,
      args = get(paste0("design_args_", module), mode = "function"),
      kind = "spatial", optim = optim, steps = steps, setup = setup, entries = entries,
      panels = panels, workflow = spatial_workflow_spec(module), layout = NULL, summary = FALSE,
      field_size = field_size, accept = accept, upload_repeats = upload_repeats,
      long_running = long_running, randomizing = randomizing, busy_message = randomizing,
      file_tag = file_tag, report = report
    )
  }
  # Result tabs of the spatial pages
  entry_table <- function(data, caption = NULL, height = "600px", filter = "top") {
    list(data = data, caption = caption, height = height, filter = filter)
  }
  # Field maps use the same renderer as plot(); matrices remain only for CSV.
  image_panel <- function(title, id, grid, label = "ENTRY") {
    list(type = "image", title = title, id = id, grid = grid,
      view = function(design, location, values) {
        checked_layout_view(design, location = location, text.string = label)$out_layout
      })
  }
  plot_panel <- function(title, id, label, view) {
    list(type = "image", title = title, id = id, label = label, view = view)
  }
  field_panel <- function(view) image_panel("Randomized Field", "field_layout", view)
  numbers_panel <- function(component) {
    image_panel("Plot Number Field", "plot_numbers", function(design, location, values) {
      field_grid_view(design[[component]][[location]])
    }, label = "PLOT")
  }
  prep_panels <- function(entries) {
    list(field_panel(entries), numbers_panel("plotNumber"))
  }
  checks_view <- function(design, location, values) {
    checks <- design$infoDesign$entry_checks[[location]]
    field_grid_view(design$layoutRandom[[location]], highlight = checks,
                    colours = spatial_highlight_colours("checks", length(checks)))
  }
  summary_setup <- list(type = "summary")
  # A page whose Field setup holds the steps of the field and nothing else
  steps_setup <- list(type = "none")
  # The Design block of the p-rep pages, under the steps of Field setup: what
  # the run holds, and the field in the select as it changes, before
  # Randomize. `sizes` holds the rows and columns chosen for each location
  # (one for all where they share a field), `plots` the plots of each.
  count <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  field_facts <- function(sizes, plots) {
    if (!length(sizes) || any(vapply(sizes, length, 1L) != 2L)) return(NULL)
    sizes <- rep_len(sizes, length(plots))
    fillers <- vapply(sizes, prod, numeric(1)) - plots
    # a select between two runs may still hold a field of the last one
    if (any(fillers < 0)) return(NULL)
    fields <- vapply(sizes, function(size) paste(size[1L], "\u00d7", size[2L]), "")
    each <- function(values) paste(paste0("Location ", seq_along(values), ": ", values), collapse = ", ")
    alike <- length(unique(fields)) == 1L
    list(
      list(label = "Field", value = if (alike) unique(fields) else "By location",
           tip = if (alike) "Rows by columns of the field dimensions chosen above." else each(fields)),
      list(label = "Fillers",
           value = if (length(unique(fillers)) == 1L) count(unique(fillers)) else
             paste0(count(min(fillers)), "\u2013", count(max(fillers))),
           tip = if (length(unique(fillers)) == 1L) {
             "Plots left without an entry so the field is a full rectangle."
           } else each(count(fillers))))
  }
  prep_facts <- function(values, data, sizes) {
    groups <- if (is.null(data)) {
      data.frame(entries = values$repGens, copies = values$repUnits)
    } else {
      tally <- table(data$REPS)
      data.frame(entries = as.numeric(tally), copies = as.numeric(names(tally)))
    }
    groups <- groups[order(-groups$copies), , drop = FALSE]
    group <- function(i) {
      list(label = if (groups$copies[i] > 1) "Replicated" else "Unreplicated",
           value = paste(count(groups$entries[i]), "\u00d7", groups$copies[i],
                         if (groups$copies[i] == 1) "copy" else "copies"))
    }
    several <- isTRUE(values$l > 1)
    c(list(list(label = "Entries", value = count(sum(groups$entries)))),
      lapply(seq_len(nrow(groups)), group),
      list(list(label = if (several) "Plots per location" else "Plots", value = count(values$plots))),
      field_facts(sizes, values$plots),
      if (several) list(list(label = "Locations", value = count(values$l))))
  }
  multi_prep_facts <- function(values, data, sizes) {
    plots <- prep_location_plots(values)
    checks <- length(values$rep_checks)
    c(list(list(label = "Entries", value = count(values$lines))),
      if (checks > 0L) list(list(label = "Checks", value = count(checks))),
      list(list(label = "Copies per entry", value = count(as.numeric(values$copies_per_entry))),
           list(label = "Locations", value = count(values$l)),
           list(label = "Plots per location",
                value = if (length(unique(plots)) == 1L) count(unique(plots)) else
                  paste0(count(min(plots)), "\u2013", count(max(plots))))),
      field_facts(sizes, plots))
  }
  prep_setup <- list(type = "none", facts = prep_facts)
  # The diagonal pages: the percentages of checks of the field, and each
  # location's entries and checks
  percent_setup <- list(
    type = "table", stage = "randomize",
    # A short line over the table; the full guide is its tooltip. The table
    # is as tall as its rows, and scrolls past about ten of them.
    caption = "Choose the share of checks for the plot count you want.",
    tip = paste("Reference guide to design your experiment. Choose the percentage (%)",
                "of checks based on the total number of plots you want to have in the final layout."),
    height = "400px", plain = TRUE,
    view = function(values, choices) choices$checks_percent$table
  )
  # The allocation pages (sparse, multi-location p-rep): the allocation of
  # Run!, the copies per entry the locations allow, and each location's
  # entries
  allocation_setup <- function(caption, into, average = FALSE, tip = NULL, facts = NULL, heading = NULL) {
    list(type = "table", stage = "run", caption = caption, export = "Allocation", rows = 6L, tip = tip,
         facts = facts, heading = heading,
         view = function(values, choices) {
           allocation <- values[[into]]
           names <- values$entries$names %||% allocation_entry_names(allocation, values$lines)
           allocation_view(allocation, names, average = average)
         })
  }
  ctl_locations_from <- function(value, min) ctl_count("l", value, min = min)
  ctl_copies_per_entry <- function() {
    ctl_dependent_select("copies_per_entry", depends_on = "l", options = function(values, data) {
      choices <- plant_rep_choices(values$l)
      list(choices = choices, selected = utils::tail(choices, 1L))
    })
  }
  location_plots <- function(allocation) as.numeric(utils::head(allocation$size_locations, 1L))
  location_entries_table <- function(design, location, values) {
    entry_table(location_entries_view(design$list_locs), height = "500px")
  }
  # Plots of each location of a multi-location p-rep design: its entries
  # and its checks
  prep_location_plots <- function(values) {
    as.numeric(values$optim_list$size_locations) + sum(values$rep_checks)
  }
  diagonal_entry_tables <- list(
    function(design, location, values) {
      entry_table(entry_list_view(design$data_entry[[location]]), "List of Entries.")
    },
    function(design, location, values) {
      entry_table(diagonal_checks_view(design, location), "Table of Checks.", height = "350px",
                  filter = "none")
    }
  )
  # Location views, plot order, plot starts, experiment and location names
  # of a spatial page
  spatial_shared <- function(expt_name = ctl_expt_name(), trim_locations = FALSE) {
    list(ctl_location_view(), ctl_planter(), ctl_plot_start("1"), expt_name,
         ctl_location_names(trim = trim_locations))
  }
  # Entries come from the file on the upload path, from `t` otherwise
  entry_count <- function(controls, data) if (is.null(data)) controls$t else nrow(data)
  block_sizes <- function(design) {
    ctl_dependent_select("k", depends_on = "t", options = function(values, data) {
      block_size_choices(entry_count(values, data), design)
    })
  }
  incomplete_block_values <- function(controls, data) {
    list(reps = controls$reps, k = controls$k, t = entry_count(controls, data),
         planter = controls$planter, plot_start = controls$plot_start, l = controls$l,
         location_names = controls$location_names, seed = controls$seed)
  }
  # The engines refuse a count below one in their own words (`reps` must
  # be ...): the lattice pages say it in the page's, with the field's label
  plain_labels <- function(controls) {
    lapply(controls, function(control) {
      if (!identical(control$type, "number") || is.null(control$min)) return(control)
      read <- control$parse
      label <- control$label
      control$parse <- function(value, values) {
        count <- read(value, values)
        if (is.numeric(count) && length(count) == 1L && !is.na(count) && count < 1) {
          control_abort(label, " must be 1 or more.")
        }
        count
      }
      control
    })
  }
  lattice <- function(module, title, engine, design, upload, treatments) {
    classic(module, title, engine, upload = upload, upload_columns = c("ENTRY", "NAME"),
      summary = TRUE, values = incomplete_block_values, long_running = TRUE,
      busy_message = "Optimizing layout...",
      controls = plain_labels(list(
        ctl_count("t", treatments, generated_only = TRUE), ctl_reps(3), block_sizes(design),
        ctl_locations(), ctl_planter(), ctl_plot_start(), ctl_location_names(), ctl_seed()
      )))
  }
  split_types <- function(name) {
    stats::setNames(c("2", "1"), paste(name, c("in a RCBD", "in a CRD")))
  }
  crd_type_only <- "input.type == '1'"

  list(
    CRD = classic("CRD", "Completely Randomized Design", CRD, upload = "crd",
      upload_columns = "TREATMENT", summary = TRUE, summary_field = TRUE,
      controls = plain_labels(list(
        ctl_count("t", 15, min = 1, generated_only = TRUE), ctl_reps(4, min = 1),
        ctl_planter(), ctl_plot_start(), ctl_location_names(), ctl_seed()
      )),
      # CRD() reads each treatment's replicates from the file's REP column
      data = function(upload, controls) {
        if (is.null(upload)) return(NULL)
        upload$REP <- rep(controls$reps, times = nrow(upload))
        colnames(upload) <- c("TREATMENT", "REP")
        upload
      },
      values = function(controls, data) {
        design_values_CRD(treatment_count = entry_count(controls, data), reps = controls$reps,
          planter = controls$planter, plot_start = controls$plot_start[1],
          location_names = controls$location_names, seed = controls$seed, data = data)
      }),
    RCBD = classic("RCBD", "Randomized Complete Block Designs", RCBD, upload = "rcbd",
      upload_columns = "TREATMENT",
      controls = list(
        ctl_count("t", 18, generated_only = TRUE), ctl_reps(3),
        ctl_flag("use_checks"),
        ctl_checks(2, show_if = "input.use_checks == true", enabled_by = "use_checks"),
        ctl_rep_checks(show_if = "input.use_checks == true", enabled_by = "use_checks"),
        ctl_flag("spread_checks", show_if = "input.use_checks == true", enabled_by = "use_checks",
                 disabled_value = TRUE),
        ctl_preview("checks_note", show_if = "input.use_checks == true",
                    text = function(raw, uploaded) rcbd_checks_note(raw, uploaded)),
        ctl_locations(), ctl_planter(), ctl_plot_start(), ctl_flag("continuous"),
        ctl_location_names(), ctl_seed()
      ),
      values = function(controls, data) {
        list(reps = controls$reps, t = entry_count(controls, data), planter = controls$planter,
             plot_start = controls$plot_start, l = controls$l,
             location_names = controls$location_names, continuous = controls$continuous,
             seed = controls$seed, checks = controls$checks, rep_checks = controls$rep_checks,
             spread_checks = controls$spread_checks)
      }),
    LSD = classic("LSD", "Latin Square Design", latin_square, upload = "lsd",
      upload_columns = c("ROW", "COLUMN", "TREATMENT"),
      controls = list(
        ctl_count("t", 5, max = 10, generated_only = TRUE), ctl_reps(1, min = 1),
        ctl_planter(), ctl_plot_start(), ctl_location_names(), ctl_seed()
      ),
      values = function(controls, data) {
        list(t = if (is.null(data)) controls$t, reps = controls$reps,
             plot_start = controls$plot_start[1], planter = controls$planter,
             location_names = controls$location_names[1], seed = controls$seed)
      }),
    Latin_Rectangle = classic("Latin_Rectangle", "Latin Rectangle Design", latin_rectangle,
      upload = "rcbd", upload_columns = "TREATMENT", omit_na = FALSE, summary = TRUE,
      controls = list(
        ctl_count("t", 5, generated_only = TRUE), ctl_count("nrows", 3, min = 2),
        ctl_locations(), ctl_planter(), ctl_plot_start(), ctl_location_names(), ctl_seed()
      ),
      values = function(controls, data) {
        list(t = controls$t, nrows = controls$nrows, l = controls$l,
          plot_start = controls$plot_start, planter = controls$planter,
          location_names = controls$location_names, seed = controls$seed)
      }),
    FD = classic("FD", "Full Factorial Designs", full_factorial, upload = "factorial",
      upload_columns = c("FACTOR", "LEVEL"), upload_check = check_factorial_upload,
      controls = list(
        ctl_select("type", split_types("Factorial"), convert = as.numeric),
        ctl_text_list("setfactors", "2,2,3", generated_only = TRUE,
                      parse = function(value, label, values) parse_control_factor_counts(value, label)),
        ctl_reps(3, min = 1), ctl_locations(), ctl_planter(), ctl_plot_start(), ctl_location_names(),
        ctl_seed()
      ),
      values = function(controls, data) {
        list(setfactors = if (is.null(data)) controls$setfactors, reps = controls$reps,
             planter = controls$planter, plot_start = controls$plot_start, l = controls$l,
             location_names = controls$location_names, type = controls$type,
             seed = controls$seed)
      }),
    SPD = classic("SPD", "Split-Plot Design", split_plot, upload = "spd",
      upload_columns = c("WHOLEPLOT", "SUBPLOT"), omit_na = FALSE,
      controls = list(
        ctl_select("type", split_types("Split-Plot"), convert = as.numeric),
        ctl_count("wp", 4, min = 1, generated_only = TRUE),
        ctl_count("sp", 3, generated_only = TRUE),
        ctl_reps(3, min = 1), ctl_locations(),
        # RCBD-type layouts number whole plots in a fixed order: the plot
        # order only applies to the CRD type
        ctl_planter(show_if = crd_type_only), ctl_plot_start(), ctl_location_names(), ctl_seed()
      ),
      values = function(controls, data) {
        design_values_SPD(wp_count = controls$wp, sp_count = controls$sp, reps = controls$reps,
          l = controls$l, seed = controls$seed, planter = controls$planter,
          plot_start = controls$plot_start, location_names = controls$location_names,
          type = controls$type, data = data)
      }),
    SSPD = classic("SSPD", "Split-Split-Plot Design", split_split_plot, upload = "sspd",
      upload_columns = c("WHOLEPLOT", "SUBPLOT", "SUB_SUBPLOT"), omit_na = FALSE,
      controls = list(
        ctl_select("type", split_types("Split-Split Plot"), convert = as.numeric),
        ctl_count("wp", 2, min = 1, generated_only = TRUE),
        ctl_count("sp", 2, generated_only = TRUE),
        ctl_count("ssp", 5, generated_only = TRUE),
        ctl_reps(3, min = 1), ctl_locations(),
        ctl_planter(show_if = crd_type_only), ctl_plot_start(), ctl_location_names(), ctl_seed()
      ),
      values = function(controls, data) {
        design_values_SSPD(wp_count = controls$wp, sp_count = controls$sp,
          ssp_count = controls$ssp, reps = controls$reps, l = controls$l, seed = controls$seed,
          planter = controls$planter, plot_start = controls$plot_start,
          location_names = controls$location_names, type = controls$type, data = data)
      }),
    STRIPD = classic("STRIPD", "Strip-Plot Design", strip_plot, upload = "strip",
      upload_columns = c("Hplot", "Vplot"), omit_na = FALSE,
      controls = list(
        ctl_count("Hplots", 5, generated_only = TRUE), ctl_count("Vplots", 5, generated_only = TRUE),
        ctl_reps(3, min = 1), ctl_locations(), ctl_planter(), ctl_plot_start(),
        ctl_location_names(), ctl_flag("randomizeH"), ctl_flag("randomizeV"), ctl_seed()
      ),
      values = function(controls, data) {
        # On the upload path the strips are counted from the file
        strips <- if (is.null(data)) c(controls$Hplots, controls$Vplots) else upload_level_counts(data)
        list(Hplots = strips[1], Vplots = strips[2], reps = controls$reps, l = controls$l,
             seed = controls$seed, planter = controls$planter,
             plot_start = controls$plot_start, location_names = controls$location_names,
             randomizeH = controls$randomizeH, randomizeV = controls$randomizeV)
      }),
    IBD = classic("IBD", "Incomplete Blocks Design", incomplete_blocks, upload = "ibd",
      long_running = TRUE, busy_message = "Optimizing layout...",
      upload_columns = c("ENTRY", "NAME"), summary = TRUE, values = incomplete_block_values,
      controls = list(
        ctl_count("t", 15, generated_only = TRUE), ctl_reps(4), block_sizes("incomplete_blocks"),
        ctl_locations(), ctl_planter(), ctl_plot_start(), ctl_location_names(), ctl_seed()
      )),
    RowCol = classic("RowCol", "Row-Column Design", row_column, upload = "rcd",
      long_running = TRUE, busy_message = "Optimizing layout...",
      upload_columns = c("ENTRY", "NAME"), summary = TRUE,
      controls = list(
        ctl_count("t", 42, generated_only = TRUE),
        ctl_dependent_select("nrows", depends_on = "t", options = function(values, data) {
          block_size_choices(entry_count(values, data), "row_column")
        }),
        ctl_reps(2), ctl_locations(), ctl_planter(), ctl_plot_start(), ctl_location_names(),
        ctl_seed()
      ),
      values = function(controls, data) {
        list(reps = controls$reps, nrows = controls$nrows, t = entry_count(controls, data),
             plot_start = controls$plot_start, planter = controls$planter, l = controls$l,
             location_names = controls$location_names, seed = controls$seed)
      }),
    Alpha_Lattice = lattice("Alpha_Lattice", "Alpha Lattice Design", alpha_lattice,
                            "alpha_lattice", "alpha", 36),
    Square_Lattice = lattice("Square_Lattice", "Square Lattice Design", square_lattice,
                             "square_lattice", "square", 49),
    Rectangular_Lattice = lattice("Rectangular_Lattice", "Rectangular Lattice Design",
                                  rectangular_lattice, "rectangular_lattice", "rect", 30),
    # optimized_arrangement() runs in well under a second
    Optim = spatial("Optim", "Unreplicated Optimized Arrangement", optimized_arrangement,
      upload = "optim", upload_columns = c("ENTRY", "NAME", "REPS"),
      upload_check = check_reps_upload, file_tag = "Optim_",
      controls = c(
        list(ctl_checks(4, generated_only = TRUE), ctl_rep_checks("8,8,8,8", generated_only = TRUE),
             ctl_count("lines", 280, min = 5, generated_only = TRUE), ctl_locations()),
        spatial_shared(expt_name = ctl_expt_name(split = FALSE)), list(ctl_seed())
      ),
      values = function(controls, data) {
        list(lines = controls$lines, checks = controls$checks, rep_checks = controls$rep_checks,
             planter = controls$planter, l = controls$l, plot_start = controls$plot_start,
             seed = controls$seed, expt_name = controls$expt_name,
             location_names = controls$location_names,
             plots = if (is.null(data)) optim_total_plots(controls$lines, controls$rep_checks) else sum(data$REPS))
      },
      steps = list(ctl_dimensions(function(values, data) optim_field_choices(values$plots))),
      setup = summary_setup,
      entries = list(
        function(design, location, values) {
          entry_table(entry_list_view(design$dataEntry, c("ENTRY", "NAME", "REPS")), "List of Entries.")
        },
        function(design, location, values) {
          entries <- design$dataEntry
          entry_table(entries[entries$REPS > 1, ], "Table of checks.", height = "350px", filter = "none")
        }
      ),
      panels = list(
        field_panel(function(design, location, values) {
          checks <- as.vector(design$genEntries$entry_checks)
          field_grid_view(design$layoutRandom[[location]], highlight = checks,
                          colours = spatial_highlight_colours("checks", length(checks)))
        }),
        numbers_panel("plotNumber")
      ),
      field_size = function(design, values) {
        list(nrows = max(design$fieldBook$ROW), ncols = max(design$fieldBook$COLUMN))
      }),
    # A new choice of filler plots offers other field sizes without a new Run!
    pREPS = spatial("pREPS", "Single and Multi-Location P-rep Design", partially_replicated,
      upload = "prep", upload_columns = c("ENTRY", "NAME", "REPS"),
      upload_check = check_reps_upload, file_tag = "pREP_", report = "replicate_spacing",
      randomizing = "Running p-rep optimization ...",
      controls = c(
        list(ctl_text_list("repGens", "75,150", generated_only = TRUE),
             ctl_text_list("repUnits", "2,1", generated_only = TRUE,
                           parse = function(value, label, values) {
                             parse_control_rep_units(value, label, values$repGens)
                           }),
             ctl_flag("allow_fillers"), ctl_flag("rowcol_distinct"), ctl_locations()),
        spatial_shared(expt_name = ctl_expt_name(split = FALSE)), list(ctl_seed())
      ),
      values = function(controls, data) {
        list(repGens = controls$repGens, repUnits = controls$repUnits,
             allow_fillers = controls$allow_fillers, rowcol_distinct = controls$rowcol_distinct,
             planter = controls$planter, l = controls$l,
             plot_start = controls$plot_start, seed = controls$seed,
             expt_name = controls$expt_name, location_names = controls$location_names,
             plots = if (is.null(data)) sum(controls$repGens * controls$repUnits) else sum(data$REPS))
      },
      steps = list(ctl_dimensions(function(values, data) {
        prep_field_choices(values$plots, values$allow_fillers)
      }, depends_on = "allow_fillers")),
      setup = prep_setup,
      entries = list(function(design, location, values) {
        entry_table(entry_list_view(design$dataEntry, c("ENTRY", "NAME", "REPS")), height = "500px")
      }),
      panels = prep_panels(function(design, location, values) {
        replicated <- as.vector(design$genEntries$entry_checks)
        field_grid_view(design$layoutRandom[[location]], fillers = design$fillerField[[location]],
                        highlight = replicated,
                        colours = spatial_highlight_colours("replicated", length(replicated)))
      })),
    # RCBD_augmented() runs in well under a second; its layouts are plots
    RCBD_augmented = spatial("RCBD_augmented", "Augmented RCBD", RCBD_augmented,
      upload = "arcbd", upload_columns = c("ENTRY", "NAME"),
      file_tag = "ARCBD_",
      controls = c(
        list(
          ctl_count("lines", 180, generated_only = TRUE), ctl_checks(4, max = 10),
          # The blocks that fit the entries: the typed count, or the rows of
          # the file after its checks
          ctl_dependent_select("b", depends_on = c("lines", "checks"), options = function(values, data) {
            augmented_block_choices(augmented_lines(values$lines, values$checks, data), values$checks)
          }),
          ctl_count("repsExpt", 1, max = 100), ctl_select("repsStack", show_if = "input.repsExpt > 1"),
          ctl_flag("random"),
          ctl_flag("plot_by_block"),
          ctl_count("plot_increment", 100, enabled_by = "plot_by_block",
                    show_if = "input.plot_by_block"),
          ctl_preview("random_note", show_if = "input.random == false",
                      text = function(raw, uploaded) augmented_random_note(raw$random)),
          ctl_locations()
        ),
        spatial_shared(), list(ctl_seed())
      ),
      values = function(controls, data) {
        list(lines = augmented_lines(controls$lines, controls$checks, data), checks = controls$checks,
             b = controls$b, repsExpt = controls$repsExpt,
             repsStack = if (controls$repsExpt > 1) controls$repsStack, random = controls$random,
             l = controls$l, planter = controls$planter, plot_start = controls$plot_start,
             plot_by_block = controls$plot_by_block, plot_increment = controls$plot_increment,
             seed = controls$seed, expt_name = controls$expt_name,
             location_names = controls$location_names)
      },
      steps = list(ctl_dimensions(function(values, data) {
        augmented_field_choices(values$lines, values$checks, values$b)
      })),
      setup = summary_setup,
      entries = list(
        function(design, location, values) {
          entry_table(entry_list_view(design$data_entry), "List of Entries.")
        },
        function(design, location, values) {
          entry_table(design$data_entry[seq_len(values$checks), ], "Table of checks.",
                      height = "350px", filter = "none")
        }
      ),
      panels = list(
        plot_panel("Field Layout", "field_layout", "ENTRY", function(design, location, values) {
          checked_layout_view(design, location = location)$out_layout
        }),
        plot_panel("Plot Number Field", "plot_numbers", "PLOT", function(design, location, values) {
          checked_layout_view(design, location = location)$out_layoutPlots
        })
      ),
      field_size = function(design, values) {
        list(nrows = length(unique(design$fieldBook$ROW)),
             ncols = length(unique(design$fieldBook$COLUMN)))
      }),
    # The field is typed (rows and columns), so the page has no steps. The
    # check direction has no default and must be chosen; the search budget
    # and time limit sit behind the "advanced" flag.
    Augmented_RowCol = spatial("Augmented_RowCol", "Augmented Row-Column", augmented_row_column,
      upload = "sdiag", upload_columns = c("ENTRY", "NAME"), file_tag = "ARC_",
      controls = c(
        list(
          ctl_count("nrows", 10, min = 2), ctl_count("ncols", 10),
          ctl_count("lines", 60, min = 1, generated_only = TRUE), ctl_checks(4, min = 2),
          ctl_check_direction(), ctl_objective(arc_design_defaults()$objective),
          ctl_locations()
        ),
        spatial_shared(expt_name = ctl_expt_name(split = FALSE)),
        list(ctl_optional_number("year"), ctl_flag("advanced"),
             ctl_optional_number("budget", enabled_by = "advanced", show_if = "input.advanced == true"),
             ctl_optional_number("time_limit", whole = FALSE, enabled_by = "advanced",
                                 show_if = "input.advanced == true"),
             ctl_seed())
      ),
      values = function(controls, data) {
        list(nrows = controls$nrows, ncols = controls$ncols,
             lines = if (is.null(data)) controls$lines, checks = controls$checks,
             check_direction = controls$check_direction, objective = controls$objective,
             budget = controls$budget, time_limit = controls$time_limit, l = controls$l,
             planter = controls$planter, plot_start = controls$plot_start,
             expt_name = controls$expt_name, year = controls$year, seed = controls$seed,
             location_names = controls$location_names)
      },
      steps = list(),
      setup = summary_setup,
      entries = list(
        function(design, location, values) {
          entry_table(entry_list_view(arc_location_entries(design, location)), "List of Entries.")
        },
        function(design, location, values) {
          entry_table(arc_location_checks(design, location), "Table of checks.",
                      height = "350px", filter = "none")
        }
      ),
      panels = list(
        plot_panel("Field Layout", "field_layout", "ENTRY", function(design, location, values) {
          checked_layout_view(design, location = location)$out_layout
        }),
        plot_panel("Plot Number Field", "plot_numbers", "PLOT", function(design, location, values) {
          checked_layout_view(design, location = location)$out_layoutPlots
        })
      ),
      field_size = function(design, values) {
        list(nrows = design$infoDesign$nrows, ncols = design$infoDesign$ncols)
      },
      randomizing = "Searching for a balanced design..."),
    # The field sizes are searched after Run!, the percentages of checks
    # after Randomize!
    Diagonal = spatial("Diagonal", "Unreplicated Single Diagonal Arrangement", diagonal_arrangement,
      report = "check_spacing",  # the page offers the design's check spacing (app_check_spacing())
      upload = "sdiag", upload_columns = c("ENTRY", "NAME"), file_tag = "Diagonal_",
      controls = c(
        list(ctl_count("lines", 287, min = 50, generated_only = TRUE), ctl_checks(4, max = 10, choices = 1:10),
             ctl_locations()),
        check_spacing_controls(), spatial_shared(), list(ctl_seed())
      ),
      values = function(controls, data) {
        c(list(lines = controls$lines, checks = controls$checks, l = controls$l,
               planter = controls$planter, plot_start = controls$plot_start, seed = controls$seed,
               expt_name = controls$expt_name, location_names = controls$location_names,
               entries = diagonal_entries(controls$lines, controls$checks, data)),
          check_spacing_values(controls))
      },
      steps = list(
        ctl_dimensions(function(values, data) {
          entries <- values$entries
          diagonal_field_choices(entries$field_entries, entries$entries - values$checks,
                                 entries$checks_entries, planter = values$planter, data = data)
        }),
        ctl_checks_percent(function(values, data) {
          diagonal_percent_choices(values$nrows, values$ncols, values$entries$checks_entries,
                                   values$entries$entries, planter = values$planter, data = data)
        })
      ),
      setup = percent_setup,
      entries = diagonal_entry_tables,
      panels = list(field_panel(checks_view), numbers_panel("plotsNumber")),
      field_size = function(design, values) {
        list(nrows = design$infoDesign$rows, ncols = design$infoDesign$columns)
      }),
    # Experiments (blocks) of entries, laid out by row or column; an
    # uploaded list may repeat its entries across experiments
    diagonal_multiple = spatial("diagonal_multiple", "Unreplicated Multiple Diagonal Arrangement",
      diagonal_arrangement, report = "check_spacing", upload = "mdiag", upload_columns = c("ENTRY", "NAME"),
      upload_repeats = "sameEntries", file_tag = "Diagonal_Multi",
      controls = c(
        list(ctl_flag("sameEntries"), ctl_count("lines", 300, min = 50, generated_only = TRUE),
             ctl_text_list("blocks", "100,120,80"), ctl_checks(4, max = 20, choices = 1:20), ctl_locations(),
             ctl_select("stacked", selected = "By Row")),
        check_spacing_controls(),
        spatial_shared(expt_name = ctl_expt_name("Expt1, Expt2, Expt3", trim = TRUE),
                       trim_locations = TRUE),
        list(ctl_seed())
      ),
      values = function(controls, data) {
        c(list(lines = controls$lines, blocks = controls$blocks, checks = controls$checks,
               sameEntries = controls$sameEntries, stacked = controls$stacked, l = controls$l,
               planter = controls$planter, plot_start = controls$plot_start, seed = controls$seed,
               expt_name = controls$expt_name, location_names = controls$location_names,
               entries = multiple_diagonal_entries(controls$lines, controls$blocks, controls$checks,
                                                   controls$sameEntries, data)),
          check_spacing_values(controls))
      },
      steps = list(
        ctl_dimensions(function(values, data) {
          entries <- values$entries
          diagonal_field_choices(entries$field_entries, entries$entries - values$checks,
                                 entries$checks_entries, kindExpt = "DBUDC", stacked = values$stacked,
                                 planter = values$planter, data = entries$layout)
        }),
        ctl_checks_percent(function(values, data) {
          entries <- values$entries
          diagonal_percent_choices(values$nrows, values$ncols, entries$checks_entries, entries$entries,
                                   kindExpt = "DBUDC", stacked = values$stacked,
                                   planter = values$planter, data = entries$layout,
                                   blocks = length(values$blocks))
        })
      ),
      setup = percent_setup,
      entries = list(
        function(design, location, values) {
          entry_table(entry_list_view(design$data_entry[[location]], c("ENTRY", "NAME", "BLOCK")),
                      "List of Entries.")
        },
        function(design, location, values) {
          entry_table(block_frequency_view(design$data_entry[[location]]), height = "350px", filter = "none")
        }
      ),
      panels = list(
        field_panel(checks_view),
        image_panel("Expt Layout", "expt_layout", function(design, location, values) {
          experiment_grid_view(design, location)
        }, label = "EXPT"),
        numbers_panel("plotsNumber")
      ),
      field_size = function(design, values) {
        list(nrows = design$infoDesign$rows, ncols = design$infoDesign$columns)
      }),
    # Run! allocates the entries to the locations (do_optim()); the field
    # of one location holds its share of the entries and the checks
    sparse_allocation = spatial("sparse_allocation", "Unreplicated Designs: Sparse Allocation",
      sparse_allocation, report = "check_spacing", upload = "sparse_allocation",
      upload_columns = c("ENTRY", "NAME"), upload_optional = "FAMILY", file_tag = "Diagonal_",
      optim = list(engine = do_optim, args = design_args_sparse_allocation_optim, into = "sparse_list"),
      controls = c(
        list(ctl_count("lines", 380, min = 50), ctl_checks(4, max = 10, choices = 1:10), ctl_locations_from(5, 3),
             ctl_copies_per_entry(), ctl_flag("by_family")),
        check_spacing_controls(), spatial_shared(), list(ctl_seed())
      ),
      values = function(controls, data) {
        c(list(lines = controls$lines, checks = controls$checks, l = controls$l,
               copies_per_entry = controls$copies_per_entry, planter = controls$planter,
               plot_start = controls$plot_start, seed = controls$seed, expt_name = controls$expt_name,
               location_names = controls$location_names, by_family = controls$by_family,
               entries = sparse_entries(controls$lines, controls$checks, controls$l, data)),
          check_spacing_values(controls))
      },
      steps = list(
        ctl_dimensions(function(values, data) {
          plots <- location_plots(values$sparse_list)
          diagonal_field_choices(plots, plots, values$entries$checks_entries, planter = values$planter)
        }),
        ctl_checks_percent(function(values, data) {
          plots <- location_plots(values$sparse_list)
          diagonal_percent_choices(values$nrows, values$ncols, values$entries$checks_entries,
                                   plots + values$checks, planter = values$planter)
        })
      ),
      setup = allocation_setup("Table 1: Genotype Allocation Across Environments.", "sparse_list"),
      entries = list(location_entries_table),
      panels = list(field_panel(checks_view), numbers_panel("plotsNumber")),
      field_size = function(design, values) {
        list(nrows = design$infoDesign$rows, ncols = design$infoDesign$columns)
      },
      accept = function(design) {
        if (is.null(design$fieldBook)) {
          fieldhub_abort("The field dimensions do not fit the entries. Please, choose other dimensions.")
        }
        design
      }),
    # Run! allocates the entries to the locations (do_optim()); each
    # location may get a field size of its own
    multi_loc_preps = spatial("multi_loc_preps", "Optimized Multi-Location P-rep Design",
      multi_location_prep, upload = "multi_loc_prep", upload_columns = c("ENTRY", "NAME"),
      upload_optional = "FAMILY",
      upload_check = check_numeric_entries_upload, file_tag = "pREP_", report = "replicate_spacing",
      randomizing = "Running p-rep optimization ...",
      optim = list(engine = do_optim, args = design_args_multi_loc_preps_optim, into = "optim_list"),
      controls = c(
        list(ctl_count("lines", 312),
             ctl_flag("use_checks", FALSE, choices = c(Yes = TRUE, No = FALSE)),
             ctl_checks(3, max = 10, show_if = "input.use_checks == 'TRUE'", enabled_by = "use_checks"),
             ctl_rep_checks("8,8,8", show_if = "input.use_checks == 'TRUE'", enabled_by = "use_checks"),
             ctl_locations_from(6, 2),
             ctl_dependent_select("copies_per_entry", depends_on = "l", options = function(values, data) {
               prep_copies_choices(values$l)
             }),
             ctl_flag("allow_fillers"), ctl_flag("rowcol_distinct"), ctl_flag("by_family")),
        spatial_shared(), list(ctl_seed())
      ),
      values = function(controls, data) {
        list(lines = controls$lines, by_family = controls$by_family, checks = controls$checks,
             rep_checks = controls$rep_checks,
             l = controls$l, copies_per_entry = controls$copies_per_entry,
             allow_fillers = controls$allow_fillers, rowcol_distinct = controls$rowcol_distinct,
             planter = controls$planter,
             plot_start = controls$plot_start, seed = controls$seed, expt_name = controls$expt_name,
             location_names = controls$location_names,
             entries = multi_prep_entries(controls$lines, controls$checks, controls$l, data))
      },
      steps = list(
        ctl_dimensions(function(values, data) {
          prep_field_choices(utils::head(prep_location_plots(values), 1L), values$allow_fillers)
        }, depends_on = "allow_fillers", per_location = TRUE,
        show_if = "input.multi_dimension != true"),
        ctl_flag("multi_dimension", stage = "run"),
        ctl_location_dimensions(function(values, data) {
          prep_location_field_choices(prep_location_plots(values), values$allow_fillers)
        }, enabled_by = "multi_dimension", show_if = "input.multi_dimension == true")
      ),
      # The allocation of Run!, under the steps of the field
      setup = allocation_setup("Copies of each entry at each location.", "optim_list", average = TRUE,
        facts = multi_prep_facts, heading = "Allocation",
        tip = paste("How the optimization shared the copies of each entry among the locations.",
                    "Copies is the total of an entry, Avg its mean per location.")),
      entries = list(function(design, location, values) {
        entry_table(location_entries_view(design$list_locs, c("ENTRY", "NAME", "REPS")), height = "500px")
      }),
      panels = prep_panels(function(design, location, values) {
        replicated <- as.vector(design$treatments_with_reps[[location]])
        field_grid_view(design$layoutRandom[[location]], fillers = design$fillerField[[location]],
                        highlight = replicated,
                        colours = spatial_highlight_colours("replicated", length(replicated)))
      }))
  )
}

#' The page spec of one design
#'
#' @param module Registry name of the design (\code{"CRD"}, \code{"RCBD"},
#'   ...).
#' @return The spec (see \code{fieldhub_design_specs()}).
#' @noRd
design_app_spec <- function(module) {
  specs <- fieldhub_design_specs()
  if (!is.character(module) || !is.null(dim(module)) || length(module) != 1L ||
      is.na(module) || !module %in% names(specs)) {
    fieldhub_abort("Choose an available design page.", data = list(choices = names(specs)))
  }
  spec <- specs[[module]]
  # A page that names a control in its own way does so in the field and in
  # the control's messages alike
  labels <- design_page_labels(module)
  spec$controls <- lapply(spec$controls, function(control) {
    if (control$id %in% names(labels)) control_relabel(control, labels[[control$id]]) else control
  })
  spec
}

#' The controls a page names differently from their concept
#' @param module The page's module.
#' @return Labels, named by control id.
#' @noRd
design_page_labels <- function(module) {
  switch(module,
    Diagonal =, diagonal_multiple =, sparse_allocation = c(spread_checks = "Optimize check spacing"),
    LSD = c(reps = "Replicates (squares)"),
    FD = c(type = "Factorial design type"),
    SPD = c(type = "Split-plot design type"),
    SSPD = c(type = "Split-split-plot design type"),
    pREPS = c(repGens = "Entries per group", repUnits = "Replicates per group"),
    multi_loc_preps = c(use_checks = "Include checks"),
    RCBD_augmented = c(checks = "Checks per block"),
    Augmented_RowCol = c(advanced = "Advanced settings", budget = "Search budget per location",
                         time_limit = "Time limit per location (seconds)"),
    character(0))
}
