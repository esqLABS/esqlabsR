# Plots sections: parse + validate + serialize + mutation.
#
# Owns the three top-level plots-related sections end-to-end:
#   * the dataCombined definitions : named list keyed by `id`.
#   * the plots definitions        : named list keyed by `id` (the plot list).
#   * the plotGrids definitions    : named list keyed by `id`.
# Every entry is a named list of its fields, classed `c("DataCombined","list")`
# / `c("Plot", "list")` / `c("PlotGrid", "list")` so a single definition
# dispatches a print method. The keyed-list shape IS the per-file JSON shape,
# so the parse/serialize step is near-identity. The plotting *engine*
# (createPlots() and its dispatchers) lives in R/create-plots.R and is
# independent of this file.
#
# Called by:
#   - .loadProjectTree() via the three plots definition-tree specs
#     (data-combined / plots / plot-grids).
#   - .runProjectValidation() via .validatePlots()
#   - .projectToJson() via .dataCombinedSectionToJson() / .plotsSectionToJson()
#     / .plotGridsSectionToJson()
#   - users via the public addPlot / removePlot / addPlotGrid /
#     removePlotGrid / addDataCombined / removeDataCombined functions.

# Parse ----
#
# Each plots section persists as its own keyed kind on disk
# (`definitions/data-combined/`, `definitions/plots/`, `definitions/plot-grids/`).
# Each is a keyed list:
#   * dataCombined : named list keyed by `id` (drops the
#                    redundant id field on each entry).
#   * plots        : named list keyed by `id`; each entry classed
#                    `c("Plot", "list")`, fields verbatim.
#   * plotGrids    : named list keyed by `id`; each entry classed
#                    `c("PlotGrid", "list")`, fields verbatim except a
#                    grid's `plots`, read into a character vector of plot
#                    ids.

# Drop the redundant `id` field (it becomes the list key) and
# re-key the list by id. Per-entry sub-lists (`simulated`, `observed`) pass
# through verbatim so adding optional fields at the JSON level does not require
# a code change here.
#
# @keywords internal
# @noRd
.parseNestedDataCombined <- function(nestedData) {
  if (is.null(nestedData) || length(nestedData) == 0) {
    return(list())
  }
  result <- list()
  for (i in seq_along(nestedData)) {
    dc <- nestedData[[i]]
    # Each dataCombined entry must be a named-list object carrying a scalar
    # `id` (the key). A malformed shape (a scalar, an unnamed list,
    # or a missing/empty `id`) would otherwise fail with an opaque
    # base-R "subscript out of bounds" / "less than one element" error naming
    # nothing.
    id <- if (is.list(dc)) dc[["id"]] else NULL
    if (is.null(id) || !is.character(id) || length(id) != 1L || is.na(id)) {
      cli::cli_abort(c(
        "Malformed {.field dataCombined} entry at position {i}.",
        "x" = "Each entry must be an object with a single \\
        {.field id} field.",
        "i" = "Check the {.field plots} section of the project file."
      ))
    }
    entry <- list(
      simulated = dc$simulated %||% list(),
      observed = dc$observed %||% list()
    )
    class(entry) <- c("DataCombined", "list")
    result[[id]] <- entry
  }
  result
}

# Parse a list of JSON objects (one per plot / grid) into a keyed list, keyed
# by each record's id field, dropping NULL/NA-valued fields so an absent
# optional field is simply absent from the entry list (no NA cell). Each entry
# is classed so a single definition dispatches its print method without the
# class leaking into the on-disk JSON (the serializer rebuilds plain records).
# `idClass` is the entry class to stamp (`"Plot"` or `"PlotGrid"`).
#
# @keywords internal
# @noRd
.parsePlotEntries <- function(data, idField, idClass) {
  if (is.null(data) || length(data) == 0) {
    return(list())
  }
  result <- list()
  for (entry in data) {
    id <- entry[[idField]]
    cleaned <- Filter(
      function(x) !(is.null(x) || (length(x) == 1L && is.na(x))),
      entry
    )
    class(cleaned) <- c(idClass, "list")
    result[[id]] <- cleaned
  }
  result
}

# Print ----

#' @exportS3Method
#' @noRd
print.Plot <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  ospsuite.utils::ospPrintItems(
    list(
      "Plot Id" = x$id %||% "",
      "DataCombined Id" = x$dataCombined %||% "",
      "Plot Type" = x$plotType %||% "",
      "Title" = x$title %||% ""
    ),
    print_empty = TRUE
  )
  invisible(x)
}

#' @exportS3Method
#' @noRd
print.PlotGrid <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  ospsuite.utils::ospPrintItems(
    list(
      "Plot Grid Id" = x$id %||% "",
      "Plot Ids" = x$plots %||% "",
      "Title" = x$title %||% ""
    ),
    print_empty = TRUE
  )
  invisible(x)
}

#' @exportS3Method
#' @noRd
print.DataCombined <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  ospsuite.utils::ospPrintItems(
    list(
      "Simulated Entries" = length(x$simulated %||% list()),
      "Observed Entries" = length(x$observed %||% list())
    ),
    print_empty = TRUE
  )
  invisible(x)
}

# Section validation adapter ----
#
# Registered in `.validationAdapters` (R/validation.R) and called by
# `.runProjectValidation()`. The plots adapter is one cross-cutting validator
# that reads the three top-level sections (`dataCombined`, `plots`,
# `plotGrids`), since they are tightly coupled by inner cross-refs.

#' @keywords internal
#' @noRd
.plotsValidatorAdapter <- function(project) {
  .validatePlots(
    .unwrapDefinitionList(project$definitions$dataCombined),
    .unwrapDefinitionList(project$definitions$plots),
    .unwrapDefinitionList(project$definitions$plotGrids)
  )
}

#' Validate the plots-related sections of a Project
#'
#' Covers `plots` (the plot list) and `plotGrids`. The shape of the
#' `dataCombined` section is validated separately by `.validateDataCombined()`;
#' `dataCombined` is passed here only so a plot's `dataCombined` can be
#' checked against the set of known dataCombined ids.
#'   * plot entries must declare `id`, `dataCombined`,
#'     and `plotType`; `id` must be unique; `dataCombined` must
#'     reference a known dataCombined entry; `plotType` must be one of
#'     `.validPlotTypes`.
#'   * plotGrids entries reference plot ids via `plots`, a character vector of
#'     plot ids; a grid that names no plot (no `plots`, or an empty vector) is
#'     a critical error, and so are unknown ids. This check also runs when the
#'     plot list is empty (every referenced id is then unknown). An unknown
#'     grid field, `plotList`, and a value outside the rule of its field in
#'     `.plotGridFields` are critical errors too.
#'
#' Both reference checks match a reference to its definition exactly, the same
#' way `createPlots()` resolves it, and report an unresolved reference with the
#' closest existing id.
#'
#' Cross-section references that escape these sections (dataCombined ->
#' scenarios) are validated in `.validateCrossReferences()`.
#'
#' @param dataCombined Named list from `dataCombined` definitions, used only as
#'   the set of known ids a plot's `dataCombined` may reference.
#' @param plotConfig Named list from `plots` definitions (the plot list, keyed
#'   by `id`).
#' @param plotGrids Named list from `plotGrids` definitions.
#' @return validationResult.
#' @keywords internal
#' @noRd
.validatePlots <- function(
  dataCombined,
  plotConfig = list(),
  plotGrids = list()
) {
  result <- validationResult$new()

  # No plots concern declared at all: warn once, matching the prior behavior
  # when the whole plots section was absent.
  if (
    length(dataCombined %||% list()) == 0 &&
      length(plotConfig %||% list()) == 0 &&
      length(plotGrids %||% list()) == 0
  ) {
    result$addWarning("Data", "No plots defined")
    return(result)
  }

  plotConfig <- plotConfig %||% list()
  plotGrids <- plotGrids %||% list()
  dataCombinedKeys <- names(dataCombined %||% list())
  links <- .undefinedPlotLinks(plotGrids, plotConfig, dataCombinedKeys)

  # The shape of each `dataCombined` entry (required `label`/`scenario`/`path`
  # on simulated, `label`/`dataSet` on observed) is validated by the
  # `dataCombined` adapter (`.validateDataCombined()`, `R/data-combined.R`).
  # Here `dataCombined` is used only as the set of known ids the plot list may
  # reference (see the `dataCombined` check below).

  if (length(plotConfig) == 0) {
    result$addWarning("Data", "plotConfiguration is empty")
  } else {
    for (field in c("id", "dataCombined", "plotType")) {
      missingField <- Filter(
        function(p) is.null(p[[field]]),
        plotConfig
      )
      for (plotId in names(missingField)) {
        result$addCriticalError(
          "Missing Fields",
          paste0("Plot '", plotId, "' is missing required field '", field, "'"),
          definitions = .definitionsOf("plots", plotId)
        )
      }
    }

    plotIds <- vapply(
      plotConfig,
      function(p) p$id %||% NA_character_,
      character(1)
    )
    result <- .checkNoDuplicates(plotIds, "id", result, section = "plots")

    for (plotId in names(plotConfig)) {
      unknown <- setdiff(unlist(plotConfig[[plotId]]$plotType), .validPlotTypes)
      if (length(unknown) == 0L) {
        next
      }
      result$addCriticalError(
        "Invalid Reference",
        paste0(
          "Plot '",
          plotId,
          "' has an unknown plotType: ",
          paste(unknown, collapse = ", "),
          ". Must be one of: ",
          paste(.validPlotTypes, collapse = ", ")
        ),
        definitions = .definitionsOf("plots", plotId)
      )
    }

    # One error per plot, so it names the plot to fix and leaves out only
    # that plot.
    undefinedDataCombined <- links$plotDataCombined
    for (plotId in names(undefinedDataCombined)) {
      unknown <- undefinedDataCombined[[plotId]]
      result$addCriticalError(
        "Invalid Reference",
        paste0(
          "Plot '",
          plotId,
          if (length(unknown) == 1L) {
            "' draws from a DataCombined"
          } else {
            "' draws from DataCombined"
          },
          " the project does not define: ",
          paste(unknown, collapse = ", "),
          .suggestSuffixMulti(unknown, dataCombinedKeys)
        ),
        definitions = .definitionsOf("plots", plotId)
      )
    }

    # Unknown fields and invalid values stop the build, so they are critical
    # here too.
    for (plotId in names(plotConfig)) {
      for (message in .plotEntryFieldErrors(plotConfig[[plotId]])) {
        result$addCriticalError(
          "Invalid Field",
          message,
          definitions = .definitionsOf("plots", plotId)
        )
      }
    }

    # A supported field on a plotType that does not apply it is ignored by the
    # build, so warn (non-blocking) rather than fail: the plot still renders,
    # just without that field.
    result <- .warnPlotTypeIrrelevantFields(plotConfig, result)
  }

  # A plot grid is built from the plots it names, so a grid that names none
  # (no `plots`, or `[]`) and a grid naming an unknown plot are both critical.
  # The checks run even when the plot list is empty (the state after removing
  # the last plot): every referenced id is then unknown.
  if (length(plotGrids) > 0) {
    withoutPlots <- vapply(
      plotGrids,
      function(g) length(g$plots) == 0L,
      logical(1)
    )
    for (gridId in names(plotGrids)[withoutPlots]) {
      result$addCriticalError(
        "Missing Fields",
        paste0(
          "Plot grid '",
          gridId,
          "' names no plots: set its 'plots' field to the ids of the plots it ",
          "shows"
        ),
        definitions = .definitionsOf("plotGrids", gridId)
      )
    }

    # One error per grid, so it names the grid to fix and leaves out only that
    # grid.
    undefinedPlots <- links$gridPlots
    for (gridId in names(undefinedPlots)) {
      unknown <- undefinedPlots[[gridId]]
      result$addCriticalError(
        "Invalid Reference",
        paste0(
          "Plot grid '",
          gridId,
          if (length(unknown) == 1L) "' names a plot" else "' names plots",
          " the project does not define: ",
          paste(unknown, collapse = ", "),
          .suggestSuffixMulti(unknown, names(plotConfig))
        ),
        definitions = .definitionsOf("plotGrids", gridId)
      )
    }

    # Unknown fields and invalid values stop the build, so they are critical
    # here too, as for plots.
    for (gridId in names(plotGrids)) {
      for (message in .plotGridEntryFieldErrors(plotGrids[[gridId]])) {
        result$addCriticalError(
          "Invalid Field",
          message,
          definitions = .definitionsOf("plotGrids", gridId)
        )
      }
    }
  }

  result
}

#' Warn about plot fields that have no effect on a plot configuration
#'
#' Each field in `.plotFields` applies to some plot types only (for example
#' `quantiles` only to `population` plots). When one is set on any other
#' `plotType`, the build path ignores it. The same holds for a text style field
#' without its text (`titleColor` without `title`) and for the fields in
#' `.plotFieldsNotSupportedYet`. This adds a non-blocking warning to `result`
#' for each such field so the mismatch is surfaced without gating execution.
#'
#' @param plotConfig Named list from `plots` definitions (keyed by `id`).
#' @param result `validationResult` to mutate.
#' @return The mutated `validationResult`.
#' @keywords internal
#' @noRd
.warnPlotTypeIrrelevantFields <- function(plotConfig, result) {
  textFields <- c("title", "subtitle", "caption", "legendTitle")
  for (entry in plotConfig) {
    plotType <- entry$plotType
    if (is.null(plotType) || !(plotType %in% .validPlotTypes)) {
      next
    }
    plotId <- entry$id %||% "<unknown>"
    presentFields <- intersect(names(.plotFields), names(entry))
    # A field present but empty (NULL / NA) is not really "set"; skip it.
    presentFields <- Filter(
      function(f) !.isMissingField(entry[[f]]),
      presentFields
    )
    notSupportedYet <- intersect(presentFields, .plotFieldsNotSupportedYet)
    if (length(notSupportedYet) > 0L) {
      result$addWarning(
        "Data",
        paste0(
          "Plot '",
          plotId,
          "' sets ",
          paste0("'", notSupportedYet, "'", collapse = ", "),
          ", which the OSP Suite plot functions cannot draw yet. ",
          if (length(notSupportedYet) > 1L) {
            "The settings have no effect."
          } else {
            "The setting has no effect."
          }
        )
      )
    }
    for (field in setdiff(presentFields, .plotFieldsNotSupportedYet)) {
      usedByTypes <- .plotFields[[field]]$appliesTo
      if (plotType %in% usedByTypes) {
        next
      }
      result$addWarning(
        "Data",
        paste0(
          "Plot '",
          plotId,
          "' of plotType '",
          plotType,
          "' sets '",
          field,
          "', which only applies to plotType ",
          paste0("'", usedByTypes, "'", collapse = ", "),
          " and is ignored.",
          if (field == "pointsColor") {
            " On a time profile, observed points take the color of their curve: use 'linesColor'."
          }
        )
      )
    }
    for (textField in setdiff(textFields, presentFields)) {
      styleFields <- intersect(
        paste0(textField, .plotTextStyleSuffixes),
        presentFields
      )
      if (length(styleFields) > 0L) {
        result$addWarning(
          "Data",
          paste0(
            "Plot '",
            plotId,
            "' sets ",
            paste0("'", styleFields, "'", collapse = ", "),
            " but not '",
            textField,
            "', so there is no text to style and the setting is ignored."
          )
        )
      }
    }
  }

  result
}

# Serialize ----
#
# `.projectToJson()` turns a project into one JSON-shaped list holding every
# section, the form `projectStatus()` compares and `project$asList` returns. The
# plots concern takes three top-level keys in it (`dataCombined`, `plots`,
# `plotGrids`), each a JSON array of the records its definition tree holds,
# built by one of these helpers.

# JSON array of dataCombined records (the inlined `dataCombined` section);
# `NULL` when the section is empty so the key round-trips as the absent shape.
.dataCombinedSectionToJson <- function(project) {
  dataCombined <- .unwrapDefinitionList(project$definitions$dataCombined)
  if (is.null(dataCombined) || length(dataCombined) == 0) {
    return(NULL)
  }
  .dataCombinedToNestedJson(dataCombined)
}

# JSON array of plot records (the inlined `plots` section, the plot list);
# `NULL` when empty.
.plotsSectionToJson <- function(project) {
  plots <- .unwrapDefinitionList(project$definitions$plots)
  if (is.null(plots) || length(plots) == 0) {
    return(NULL)
  }
  .plotEntriesToJson(plots)
}

# JSON array of plot-grid records (the inlined `plotGrids` section); `NULL`
# when empty.
.plotGridsSectionToJson <- function(project) {
  plotGrids <- .unwrapDefinitionList(project$definitions$plotGrids)
  if (is.null(plotGrids) || length(plotGrids) == 0) {
    return(NULL)
  }
  lapply(.plotEntriesToJson(plotGrids), .gridPlotsToJson)
}

# Inverts .parseNestedDataCombined: re-adds the `id` field from the
# list key. Empty `simulated`/`observed` lists are omitted to keep the JSON
# terse.
#
# @keywords internal
# @noRd
.dataCombinedToNestedJson <- function(dataCombined) {
  if (is.null(dataCombined) || length(dataCombined) == 0) {
    return(list())
  }
  unname(lapply(names(dataCombined), function(id) {
    dc <- dataCombined[[id]]
    entry <- list(id = id)
    if (length(dc$simulated) > 0) {
      entry$simulated <- dc$simulated
    }
    if (length(dc$observed) > 0) {
      entry$observed <- dc$observed
    }
    entry
  }))
}

# Inverts `.parsePlotEntries`: turn a keyed list of plot / grid entries into a
# plain unnamed JSON array of records (one object per entry). Each entry is
# already the per-record shape; this strips the entry class (`c("Plot", "list")`
# / `c("PlotGrid", "list")`) so it never leaks into JSON, and drops the list
# name (the id field is already a field of the record).
#
# @keywords internal
# @noRd
.plotEntriesToJson <- function(entries) {
  if (is.null(entries) || length(entries) == 0) {
    return(list())
  }
  unname(lapply(entries, function(entry) {
    class(entry) <- "list"
    entry
  }))
}

# Public CRUD: plots ----

.validPlotTypes <- c(
  "individual",
  "population",
  "observedVsSimulated",
  "residualsVsSimulated",
  "residualsVsTime"
)

# Plot definition fields ----
#
# A Plot definition accepts the fields of the `DefaultPlotConfiguration` that
# `{tlf}` gave esqlabsR 5.x (the "configuration fields", also the names
# `createEsqlabsPlotConfiguration()` may hold) plus five Plot-only fields. Each
# field has a value rule and the plot types that apply it. This one table is
# read by the validator, `addPlot()`, the Excel import, the plot builder, and
# the sensitivity name check.

.timeProfilePlotTypes <- c("individual", "population")
.residualPlotTypes <- c("residualsVsSimulated", "residualsVsTime")
.plotIdentityFields <- c("id", "dataCombined", "plotType")
.plotAxisScales <- c("linear", "log")
.plotFontFaces <- c("plain", "bold", "italic", "bold.italic")
.plotAlignments <- c("left", "center", "right")
.plotLinetypes <- c(
  "blank",
  "solid",
  "dashed",
  "dotted",
  "dotdash",
  "longdash",
  "twodash"
)
.plotLegendPositions <- c(
  "none",
  "insideTop",
  "insideTopLeft",
  "insideLeft",
  "insideBottomLeft",
  "insideBottom",
  "insideBottomRight",
  "insideRight",
  "insideTopRight",
  "outsideTop",
  "outsideTopLeft",
  "outsideLeft",
  "outsideBottomLeft",
  "outsideBottom",
  "outsideBottomRight",
  "outsideRight",
  "outsideTopRight",
  "top",
  "bottom",
  "left",
  "right"
)
.plotTickLabelNames <- c(
  "default",
  "none",
  "identity",
  "log",
  "ln",
  "sqrt",
  "greek",
  "pi",
  "percentiles"
)
# Elements whose text style is set by the `<element>Color`, `...Size`,
# `...FontFace`, `...FontFamily`, `...Angle`, `...Align`, and `...Margin` fields.
.plotTextElements <- c(
  "title",
  "subtitle",
  "caption",
  "xLabel",
  "yLabel",
  "legendTitle",
  "legendKeys",
  "xAxisLabelTicks",
  "yAxisLabelTicks"
)
.plotTextStyleSuffixes <- c(
  "Color",
  "Size",
  "FontFace",
  "FontFamily",
  "Angle",
  "Align",
  "Margin"
)

# One field of the table.
#
# @param type `"text"` (free text, never split), `"string"`, `"choice"`,
#   `"number"`, `"logical"`, `"color"`, `"linetype"`, or `"tickLabels"`.
# @param appliesTo Plot types that apply the field.
# @param count Exact number of values, or `NULL` for "one or more" when
#   `multiple` is `TRUE`.
# @param multiple Whether the field holds several values.
# @param allowed Allowed values of a `"choice"` field.
# @param range Allowed numeric range, inclusive.
# @param whole Whether a `"number"` field takes whole numbers only.
# @keywords internal
# @noRd
.plotField <- function(
  type,
  appliesTo = .validPlotTypes,
  multiple = FALSE,
  count = NULL,
  allowed = NULL,
  range = NULL,
  whole = FALSE
) {
  list(
    type = type,
    appliesTo = appliesTo,
    multiple = multiple || (!is.null(count) && count > 1L),
    count = count %||% if (!multiple) 1L,
    allowed = allowed,
    range = range,
    whole = whole
  )
}

# Text style fields of one element (title, legend keys, ...), and of the
# watermark, which has no `Margin`-less variant.
.plotTextStyleFields <- function(element) {
  stats::setNames(
    list(
      .plotField("color"),
      .plotField("number", range = c(0, Inf)),
      .plotField("choice", allowed = .plotFontFaces),
      .plotField("string"),
      .plotField("number"),
      .plotField("choice", allowed = .plotAlignments),
      .plotField("number", count = 4L)
    ),
    paste0(element, .plotTextStyleSuffixes)
  )
}

.plotLineStyleFields <- function(prefix, appliesTo = .validPlotTypes) {
  stats::setNames(
    list(
      .plotField("color", appliesTo),
      .plotField("number", appliesTo, range = c(0, Inf)),
      .plotField("linetype", appliesTo)
    ),
    paste0(prefix, c("Color", "Size", "Linetype"))
  )
}

.plotBackgroundFields <- function(prefix) {
  stats::setNames(
    list(
      .plotField("color"),
      .plotField("color"),
      .plotField("number", range = c(0, Inf)),
      .plotField("linetype")
    ),
    paste0(prefix, c("Fill", "Color", "Size", "Linetype"))
  )
}

.plotConfigurationFields <- function() {
  ovs <- "observedVsSimulated"
  errorbarTypes <- c(.timeProfilePlotTypes, ovs)
  alpha <- c(0, 1)
  c(
    list(
      xUnit = .plotField("string", c(.timeProfilePlotTypes, "residualsVsTime")),
      # The residuals of a residualsVsTime plot have no unit, and its x axis
      # is time, so the y unit changes nothing there.
      yUnit = .plotField(
        "string",
        c(.timeProfilePlotTypes, "observedVsSimulated", "residualsVsSimulated")
      ),
      title = .plotField("text"),
      subtitle = .plotField("text"),
      caption = .plotField("text"),
      xLabel = .plotField("text"),
      yLabel = .plotField("text"),
      legendTitle = .plotField("text"),
      legendPosition = .plotField("choice", allowed = .plotLegendPositions),
      legendBackgroundColor = .plotField("color"),
      legendBackgroundAlpha = .plotField("number", range = alpha),
      legendBorderColor = .plotField("color"),
      legendBorderType = .plotField("linetype"),
      legendBorderSize = .plotField("number", range = c(0, Inf))
    ),
    unlist(
      lapply(.plotTextElements, .plotTextStyleFields),
      recursive = FALSE
    ),
    list(
      xAxisScale = .plotField("choice", allowed = .plotAxisScales),
      yAxisScale = .plotField("choice", allowed = .plotAxisScales),
      xAxisLimits = .plotField("number", count = 2L),
      yAxisLimits = .plotField("number", count = 2L),
      xValuesLimits = .plotField("number", count = 2L),
      yValuesLimits = .plotField("number", count = 2L),
      xAxisTicks = .plotField("number", multiple = TRUE),
      yAxisTicks = .plotField("number", multiple = TRUE),
      xAxisTicksLabels = .plotField("tickLabels", multiple = TRUE),
      yAxisTicksLabels = .plotField("tickLabels", multiple = TRUE),
      xAxisExpand = .plotField("logical"),
      yAxisExpand = .plotField("logical")
    ),
    .plotLineStyleFields("xAxis"),
    .plotLineStyleFields("yAxis"),
    .plotLineStyleFields("xGrid"),
    .plotLineStyleFields("yGrid"),
    .plotBackgroundFields("plotBackground"),
    .plotBackgroundFields("plotPanelBackground"),
    list(watermark = .plotField("text")),
    .plotTextStyleFields("watermark"),
    list(
      linesColor = .plotField("color", .timeProfilePlotTypes, multiple = TRUE),
      linesSize = .plotField("number", range = c(0, Inf)),
      # The fold lines of an observedVsSimulated plot take their line types
      # from a scale `ospsuite.plots` builds, with no argument to set them.
      linesLinetype = .plotField(
        "linetype",
        c(.timeProfilePlotTypes, .residualPlotTypes),
        multiple = TRUE
      ),
      linesAlpha = .plotField("number", range = alpha),
      pointsColor = .plotField(
        "color",
        c(ovs, .residualPlotTypes),
        multiple = TRUE
      ),
      pointsShape = .plotField(
        "choice",
        multiple = TRUE,
        allowed = ospsuite.plots::ospShapeNames
      ),
      pointsSize = .plotField("number", range = c(0, Inf)),
      pointsAlpha = .plotField("number", range = alpha),
      ribbonsFill = .plotField("color", "population", multiple = TRUE),
      ribbonsSize = .plotField("number", "population", range = c(0, Inf)),
      ribbonsLinetype = .plotField("linetype", "population", multiple = TRUE),
      ribbonsAlpha = .plotField("number", "population", range = alpha),
      # Residual plots draw no error bars.
      errorbarsSize = .plotField("number", errorbarTypes, range = c(0, Inf)),
      errorbarsCapSize = .plotField("number", errorbarTypes, range = c(0, Inf)),
      errorbarsLinetype = .plotField("linetype", errorbarTypes),
      errorbarsAlpha = .plotField("number", errorbarTypes, range = alpha),
      displayLLOQ = .plotField("logical", c(.timeProfilePlotTypes, ovs)),
      lloqDirection = .plotField(
        "choice",
        c(.timeProfilePlotTypes, ovs),
        allowed = c("horizontal", "vertical", "both")
      ),
      foldLinesLegend = .plotField("logical", ovs),
      foldLinesLegendDiagonal = .plotField("logical", ovs)
    )
  )
}

.plotOnlyFields <- function() {
  list(
    aggregation = .plotField("string", "population"),
    quantiles = .plotField("number", "population", count = 3L, range = c(0, 1)),
    nsd = .plotField("number", "population", range = c(0, Inf)),
    foldDistance = .plotField(
      "number",
      "observedVsSimulated",
      multiple = TRUE,
      range = c(0, Inf)
    ),
    lloqOnBothAxes = .plotField("logical", "observedVsSimulated")
  )
}

.plotConfigurationFieldNames <- names(.plotConfigurationFields())

# Fields a Plot definition accepts but that the `ospsuite` plot functions have
# no argument for yet: a watermark on one plot, leaving the LLOQ out, and
# leaving the line of identity out of the fold-line legend. They have no effect,
# and validation warns about them.
.plotFieldsNotSupportedYet <- c(
  "watermark",
  paste0("watermark", .plotTextStyleSuffixes),
  "displayLLOQ",
  "foldLinesLegendDiagonal"
)
.plotFields <- c(.plotConfigurationFields(), .plotOnlyFields())

# Plot grid fields ----
#
# The fields of a Plot Grid definition: the public fields of
# `PlotGridConfiguration` except `plotList`, which `createPlots()` fills from
# the grid's `plots`. Built with `.plotField()`, whose `appliesTo` has no
# meaning for a grid. This one table is read by `addPlotGrid()`, the validator,
# the Excel import, and the grid builder.

.plotGridIdentityFields <- c("id", "plots")
.plotGridGuides <- c("collect", "keep", "auto")
# Lowercase and uppercase letters, numbers, lowercase and uppercase Roman
# numerals.
.plotGridTagLevels <- c("a", "A", "1", "i", "I")
.plotGridTagPositions <- c(
  "topleft",
  "top",
  "topright",
  "left",
  "right",
  "bottomleft",
  "bottom",
  "bottomright"
)

# A title, subtitle, or caption of the grid and the fields of its text style.
.plotGridTextFields <- function(element) {
  stats::setNames(
    list(
      .plotField("text"),
      .plotField("color"),
      .plotField("number", range = c(0, Inf)),
      .plotField("choice", allowed = .plotFontFaces),
      .plotField("string"),
      .plotField("number"),
      .plotField("number"),
      .plotField("number"),
      .plotField("number", count = 4L)
    ),
    c(
      element,
      paste0(
        element,
        c(
          "Color",
          "Size",
          "FontFace",
          "FontFamily",
          "HorizontalJustification",
          "VerticalJustification",
          "Angle",
          "Margin"
        )
      )
    )
  )
}

.plotGridFields <- c(
  .plotGridTextFields("title"),
  .plotGridTextFields("subtitle"),
  .plotGridTextFields("caption"),
  list(
    nColumns = .plotField("number", range = c(1, Inf), whole = TRUE),
    nRows = .plotField("number", range = c(1, Inf), whole = TRUE),
    byRow = .plotField("logical"),
    widths = .plotField("number", multiple = TRUE, range = c(0, Inf)),
    heights = .plotField("number", multiple = TRUE, range = c(0, Inf)),
    guides = .plotField("choice", allowed = .plotGridGuides),
    design = .plotField("text"),
    tagLevels = .plotField(
      "choice",
      multiple = TRUE,
      allowed = .plotGridTagLevels
    ),
    tagPrefix = .plotField("text"),
    tagSuffix = .plotField("text"),
    tagSeparator = .plotField("text"),
    tagPosition = .plotField("choice", allowed = .plotGridTagPositions),
    tagColor = .plotField("color"),
    tagSize = .plotField("number", range = c(0, Inf)),
    tagFontFace = .plotField("choice", allowed = .plotFontFaces),
    tagFontFamily = .plotField("string"),
    tagHorizontalJustification = .plotField("number"),
    tagVerticalJustification = .plotField("number"),
    tagAngle = .plotField("number"),
    tagLineHeight = .plotField("number"),
    tagMargin = .plotField("number", count = 4L)
  )
)

# Line type numbers 0 to 6 as their names, the `ggplot2` order.
.plotLinetypeName <- function(token) {
  if (grepl("^[0-6]$", token)) {
    return(.plotLinetypes[[as.integer(token) + 1L]])
  }
  token
}

# The values of one stored field, converted to the field's type.
#
# A stored value is a number, a logical, a vector (a JSON array), or one string
# that holds several values separated by commas, where double quotes protect a
# comma inside one value (the `origin/main` reading rule). Free text is never
# split.
#
# @param value The stored value (not `NULL`).
# @param spec The field's entry in `.plotFields` or `.plotGridFields`.
# @returns The converted values. A value that does not convert is `NA`.
# @keywords internal
# @noRd
.parsePlotFieldValue <- function(value, spec) {
  value <- unlist(value, use.names = FALSE)
  if (identical(spec$type, "text")) {
    return(paste(as.character(value), collapse = ", "))
  }
  if (is.character(value) && length(value) == 1L) {
    value <- trimws(scan(
      text = value,
      what = "character",
      sep = ",",
      quiet = TRUE,
      strip.white = TRUE
    ))
  }
  switch(
    spec$type,
    number = suppressWarnings(as.numeric(value)),
    logical = vapply(
      value,
      function(x) {
        if (is.logical(x)) {
          return(x)
        }
        token <- tolower(as.character(x))
        if (token %in% c("true", "t", "1", "yes", "y")) {
          return(TRUE)
        }
        if (token %in% c("false", "f", "0", "no", "n")) {
          return(FALSE)
        }
        NA
      },
      logical(1),
      USE.NAMES = FALSE
    ),
    linetype = vapply(
      as.character(value),
      .plotLinetypeName,
      character(1),
      USE.NAMES = FALSE
    ),
    as.character(value)
  )
}

# The problem with one field value, or `NULL` when the value follows its rule.
#
# @param id The id of the definition that holds the field.
# @param spec The field's entry in `.plotFields` or `.plotGridFields`.
# @param owner The kind of definition, as the message names it: `"Plot"` or
#   `"Plot grid"`.
# @keywords internal
# @noRd
.plotFieldValueProblem <- function(id, field, value, spec, owner = "Plot") {
  parsed <- .parsePlotFieldValue(value, spec)
  shown <- paste(as.character(unlist(value)), collapse = ", ")
  problem <- function(rule) {
    messages$invalidPlotFieldValue(id, field, shown, rule, owner)
  }
  rangeRule <- if (isTRUE(spec$whole)) {
    paste0("a whole number of at least ", spec$range[[1]])
  } else if (!is.null(spec$range)) {
    paste0("numbers from ", spec$range[[1]], " to ", spec$range[[2]])
  }
  if (identical(spec$type, "text")) {
    return(NULL)
  }
  if (length(parsed) == 0L) {
    return(problem("a value"))
  }
  if (!is.null(spec$count) && length(parsed) != spec$count) {
    return(problem(paste(
      spec$count,
      if (spec$count == 1L) "value" else "values"
    )))
  }
  if (anyNA(parsed)) {
    return(problem(switch(
      spec$type,
      number = if (isTRUE(spec$whole)) rangeRule else "numbers",
      logical = "TRUE or FALSE",
      "valid values"
    )))
  }
  if (identical(spec$type, "choice") && !all(parsed %in% spec$allowed)) {
    if (field %in% c("xAxisScale", "yAxisScale")) {
      return(messages$invalidPlotAxisScale(id, field, shown, spec$allowed))
    }
    return(problem(paste0("one of: ", paste(spec$allowed, collapse = ", "))))
  }
  if (identical(spec$type, "linetype") && !all(parsed %in% .plotLinetypes)) {
    return(problem(paste0(
      "line types: ",
      paste(.plotLinetypes, collapse = ", "),
      ", or 0 to 6"
    )))
  }
  if (identical(spec$type, "color")) {
    isColor <- vapply(
      parsed,
      function(x) {
        !inherits(
          tryCatch(grDevices::col2rgb(x), error = function(e) e),
          "error"
        )
      },
      logical(1)
    )
    if (!all(isColor)) {
      return(problem("color names or hexadecimal color codes"))
    }
  }
  if (isTRUE(spec$whole) && any(!is.finite(parsed) | parsed %% 1 != 0)) {
    return(problem(rangeRule))
  }
  if (
    !is.null(spec$range) &&
      any(parsed < spec$range[[1]] | parsed > spec$range[[2]])
  ) {
    return(problem(rangeRule))
  }
  NULL
}

# The problems with the configuration fields of one Plot definition that stop
# it from being built: an unknown field, a value outside its rule, two
# different scales on an `observedVsSimulated` plot (it has one scale for both
# axes), an `lloqDirection` that the plot type cannot draw or that contradicts
# `lloqOnBothAxes`, and tick label texts without matching ticks. Shared by the
# validator (critical errors) and `addPlot()`, which aborts on them, so the two
# can never disagree.
#
# @param entry One Plot definition (a named list).
# @returns A character vector of messages, empty when the fields are valid.
# @keywords internal
# @noRd
.plotEntryFieldErrors <- function(entry) {
  plotId <- entry$id %||% "<unknown>"
  plotType <- entry$plotType
  errors <- character()

  unknown <- setdiff(names(entry), c(.plotIdentityFields, names(.plotFields)))
  if (length(unknown) > 0L) {
    errors <- c(errors, messages$unknownPlotFields(plotId, unknown))
  }

  valueErrors <- character()
  for (field in intersect(names(entry), names(.plotFields))) {
    if (is.null(entry[[field]])) {
      next
    }
    valueErrors <- c(
      valueErrors,
      .plotFieldValueProblem(
        plotId,
        field,
        entry[[field]],
        .plotFields[[field]]
      )
    )
  }
  # The checks across fields read the values, so they wait for valid ones.
  if (length(valueErrors) > 0L) {
    return(c(errors, valueErrors))
  }

  if (
    identical(plotType, "observedVsSimulated") &&
      !is.null(entry[["xAxisScale"]]) &&
      !is.null(entry[["yAxisScale"]]) &&
      !identical(entry[["xAxisScale"]], entry[["yAxisScale"]])
  ) {
    errors <- c(
      errors,
      messages$conflictingPlotAxisScales(
        plotId,
        entry[["xAxisScale"]],
        entry[["yAxisScale"]]
      )
    )
  }

  direction <- entry[["lloqDirection"]]
  if (!is.null(direction) && !is.null(plotType)) {
    allowedDirections <- if (plotType %in% .timeProfilePlotTypes) {
      "horizontal"
    } else if (identical(plotType, "observedVsSimulated")) {
      c("vertical", "both")
    }
    if (!is.null(allowedDirections) && !direction %in% allowedDirections) {
      errors <- c(
        errors,
        messages$invalidLloqDirection(
          plotId,
          plotType,
          direction,
          allowedDirections
        )
      )
    } else if (
      identical(plotType, "observedVsSimulated") &&
        !is.null(entry[["lloqOnBothAxes"]])
    ) {
      onBothAxes <- .parsePlotFieldValue(
        entry[["lloqOnBothAxes"]],
        .plotFields$lloqOnBothAxes
      )
      if (!identical(onBothAxes, identical(direction, "both"))) {
        errors <- c(
          errors,
          messages$conflictingLloqSettings(plotId, direction, onBothAxes)
        )
      }
    }
  }

  for (axis in c("x", "y")) {
    labelsField <- paste0(axis, "AxisTicksLabels")
    if (is.null(entry[[labelsField]])) {
      next
    }
    labels <- .parsePlotFieldValue(
      entry[[labelsField]],
      .plotFields[[labelsField]]
    )
    if (length(labels) == 1L && labels %in% .plotTickLabelNames) {
      next
    }
    ticksField <- paste0(axis, "AxisTicks")
    ticks <- if (!is.null(entry[[ticksField]])) {
      .parsePlotFieldValue(entry[[ticksField]], .plotFields[[ticksField]])
    }
    if (length(ticks) != length(labels)) {
      errors <- c(
        errors,
        messages$tickLabelsWithoutTicks(
          plotId,
          labelsField,
          ticksField,
          length(labels)
        )
      )
    }
  }

  errors
}

# Abort with every field problem, one bullet per problem, and an optional
# `"i"` hint. Each bullet interpolates its message as a value, so a field name
# holding `{` or `}` is printed as is.
#
# @param problems Character vector of field problems.
# @param kind The kind of field, as the header names it (`"plot
#   configuration"`, `"plot grid"`).
# @param hint A note shown after the problems, or `NULL`.
# @returns `NULL`, invisibly, when there is no problem.
# @keywords internal
# @noRd
.abortOnFieldProblems <- function(problems, kind, hint = NULL, call) {
  if (length(problems) == 0L) {
    return(invisible(NULL))
  }
  bullets <- rlang::set_names(
    sprintf("{problems[[%d]]}", seq_along(problems)),
    rep("x", length(problems))
  )
  cli::cli_abort(
    c(
      messages$invalidPlotFieldsHeader(kind, length(problems)),
      bullets,
      if (!is.null(hint)) c("i" = "{hint}")
    ),
    call = call
  )
}

# Abort with every field problem of the given Plot definitions.
#
# @param entries A list of Plot definitions.
# @returns `entries`, invisibly, when no definition has a field problem.
# @keywords internal
# @noRd
.abortOnPlotEntryFieldErrors <- function(entries, call = rlang::caller_env()) {
  .abortOnFieldProblems(
    unlist(lapply(entries, .plotEntryFieldErrors)),
    "plot configuration",
    call = call
  )
  invisible(entries)
}

# Whether a plot grid field value leaves the field unset: `NULL`, or a single
# `NA` (an empty Excel cell). Shared by the field check and the grid builder,
# so a value the builder skips is never reported. A value of several elements
# that holds an `NA` is set, and its `NA` breaks the field's rule.
#
# @keywords internal
# @noRd
.isUnsetPlotGridField <- function(value) {
  is.null(value) || (length(value) == 1L && is.na(value))
}

# The field names of one Plot Grid definition that are not grid fields,
# `plotList` included.
#
# @keywords internal
# @noRd
.unknownPlotGridFields <- function(entry) {
  setdiff(names(entry), c(.plotGridIdentityFields, names(.plotGridFields)))
}

# The problems with the fields of one Plot Grid definition that stop it from
# being built: an unknown field, `plotList` (which `createPlots()` fills from
# `plots`), and a value outside the rule of its field in `.plotGridFields`.
# Shared by the validator (critical errors) and `addPlotGrid()`, which aborts
# on them, so the two can never disagree.
#
# @param entry One Plot Grid definition (a named list).
# @returns A character vector of messages, empty when the fields are valid.
# @keywords internal
# @noRd
.plotGridEntryFieldErrors <- function(entry) {
  gridId <- entry$id %||% "<unknown>"
  errors <- character()

  unknown <- .unknownPlotGridFields(entry)
  if ("plotList" %in% unknown) {
    errors <- c(errors, messages$plotGridPlotListField(gridId))
    unknown <- setdiff(unknown, "plotList")
  }
  if (length(unknown) > 0L) {
    errors <- c(
      errors,
      messages$unknownPlotFields(gridId, unknown, owner = "Plot grid")
    )
  }

  for (field in intersect(names(entry), names(.plotGridFields))) {
    if (.isUnsetPlotGridField(entry[[field]])) {
      next
    }
    errors <- c(
      errors,
      .plotFieldValueProblem(
        gridId,
        field,
        entry[[field]],
        .plotGridFields[[field]],
        owner = "Plot grid"
      )
    )
  }
  errors
}

# Abort with every field problem of one Plot Grid definition, and the list of
# grid fields when a field other than `plotList` is unknown.
#
# @param entry One Plot Grid definition (a named list).
# @returns `entry`, invisibly, when it has no field problem.
# @keywords internal
# @noRd
.abortOnPlotGridFieldErrors <- function(entry, call = rlang::caller_env()) {
  unknown <- setdiff(.unknownPlotGridFields(entry), "plotList")
  .abortOnFieldProblems(
    .plotGridEntryFieldErrors(entry),
    "plot grid",
    hint = if (length(unknown) > 0L) {
      messages$plotGridAllowedFields(names(.plotGridFields))
    },
    call = call
  )
  invisible(entry)
}

# Reject a character vector argument (e.g. the id vector that sets N) uniformly
# across the plot add/remove fns. It must be a non-empty character vector with
# no NA / empty element. The caller canonicalizes ids separately.
#
# @keywords internal
# @noRd
.requireNonEmptyStringVector <- function(x, arg) {
  if (
    !is.character(x) ||
      length(x) == 0L ||
      any(is.na(x)) ||
      any(nchar(x) == 0)
  ) {
    cli::cli_abort("{.arg {arg}} must be a non-empty character vector")
  }
  invisible(x)
}

# Build the N per-definition `...` field sets for a vectorized plot / grid add. A
# `...` field that is a list of length N aligns by position (one element per
# definition); any other `...` field (a scalar, or an atomic vector, e.g.
# `quantiles = c(0.05, 0.5, 0.95)`) is a whole-per-definition value applied to
# every definition. This matches the recycling rule: vector-valued-per-definition
# fields are applied whole, never split positionally; to vary a multi-valued
# field per definition, pass a length-N list. Each per-definition set is normalized
# via `.namedDotsAsFields` (NULL dropped, atomic vector collapsed to CSV).
#
# @keywords internal
# @noRd
.dotsToPerDefinitionFields <- function(dots, n) {
  perDefinition <- vector("list", n)
  for (i in seq_len(n)) {
    fields <- list()
    for (nm in names(dots)) {
      value <- dots[[nm]]
      fields[[nm]] <- if (is.list(value) && length(value) == n) {
        value[[i]]
      } else {
        value
      }
    }
    perDefinition[[i]] <- do.call(.namedDotsAsFields, fields)
  }
  perDefinition
}

# Normalise `...` into a keyed list of optional plot / grid fields:
# - NULL fields are dropped (an absent optional field is simply absent from
#   the entry list).
# - A multi-element atomic vector is collapsed to a comma-separated string
#   (e.g. `quantiles = c(0.05, 0.5, 0.95)` becomes `"0.05, 0.5, 0.95"`).
#   This is the canonical in-memory shape for the multi-value
#   plotConfiguration fields: the JSON stores them as comma-separated
#   strings, the parser keeps them as strings, and the plot builder splits
#   them with `.parsePlotFieldValue()`, where double quotes protect a comma
#   inside one value (`c("A, B", "C")` is stored as `"\"A, B\", C"`).
# - A non-empty list is read as the values it holds: `title = list("A")` is
#   stored as `"A"` and `quantiles = list(0.05, 0.5)` as `"0.05, 0.5"`, the
#   same as the vectors `"A"` and `c(0.05, 0.5)`. This happens before NULL
#   fields are dropped, so `title = list(NULL)` is absent like `title = NULL`.
#
# @keywords internal
# @noRd
.namedDotsAsFields <- function(...) {
  dots <- lapply(list(...), function(v) {
    if (is.list(v) && length(v) > 0L) {
      return(unlist(v, use.names = FALSE))
    }
    v
  })
  dots <- Filter(Negate(is.null), dots)
  lapply(dots, function(v) {
    if (length(v) > 1L) {
      # Quote an element that holds a comma, so it reads back as one value.
      if (is.character(v)) {
        v <- ifelse(grepl(",", v, fixed = TRUE), paste0('"', v, '"'), v)
      }
      return(paste(v, collapse = ", "))
    }
    v
  })
}

# A dataCombined field counts as "missing" when it is NULL, or a length-1
# scalar that is NA or the empty string. Shared by the write-time gate
# (`.checkDataCombinedEntry()`) and the lazy validator (`.validatePlots()`) so
# both treat a required field's absence identically.
#
# @keywords internal
# @noRd
.isMissingField <- function(val) {
  is.null(val) ||
    (length(val) == 1L && (is.na(val) || identical(as.character(val), "")))
}

# The required fields of a DataCombined entry, by data type. One definition
# shared by the write-time gate (`.checkDataCombinedEntry()`) and the load-time
# validator (`.checkDataCombinedEntryFields()` in `R/data-combined.R`) so the
# two can never disagree on what a well-formed entry must carry.
#
# @keywords internal
# @noRd
.requiredDataCombinedFields <- function(dataType) {
  if (dataType == "simulated") {
    # `label` is optional on a simulated entry: it defaults to the `path` value
    # exactly as written (see `.effectiveSimulatedLabel()`).
    c("scenario", "path")
  } else {
    c("label", "dataSet")
  }
}

.checkDataCombinedEntry <- function(
  entry,
  dataType,
  id,
  call = rlang::caller_env()
) {
  required <- .requiredDataCombinedFields(dataType)
  for (field in required) {
    if (.isMissingField(entry[[field]])) {
      cli::cli_abort(
        messages$dataCombinedEntryMissingField(id, dataType, field),
        call = call
      )
    }
  }
  invisible(TRUE)
}

# A grid holds its plots as a character vector of plot ids, and its file as a
# JSON list (`"plots": ["pk_iv", "pk_po"]`). Both are read and written like a
# scenario's lists of ids.

# A grid's `plots` as the file writes it: a list, so a grid of one plot is
# written as `["p1"]`, as a scenario's lists of ids are.
#
# @keywords internal
# @noRd
.gridPlotsToJson <- function(grid) {
  if (!is.null(grid$plots)) {
    grid$plots <- as.list(grid$plots)
  }
  grid
}

# The plot ids the given plot grids include, each id once.
#
# @keywords internal
# @noRd
.plotIdsOfGrids <- function(plotGrids) {
  unique(unlist(lapply(plotGrids, `[[`, "plots"), use.names = FALSE)) %||%
    character()
}

# The references to definitions that do not exist: for each grid in
# `plotGrids`, the plot ids it names that are not keys of `plotConfig`
# (`gridPlots`), and for each plot of `plotConfig` in `plotIds`, the
# DataCombined it draws from that are not in `dataCombinedIds`
# (`plotDataCombined`). Both are named lists (grid or plot id -> undefined
# ids) holding only the grids and plots with such a reference. A plot is known
# by its key, as the build looks it up. `setdiff()` rather than
# `.danglingRefs()`: the build resolves a plot's `dataCombined` by exact lookup,
# so a reference reported as resolved has to be one the build can find, and an
# empty-string reference (`""`) stays reportable.
#
# @keywords internal
# @noRd
.undefinedPlotLinks <- function(
  plotGrids,
  plotConfig,
  dataCombinedIds,
  plotIds = names(plotConfig)
) {
  gridPlots <- lapply(plotGrids, function(grid) {
    setdiff(grid$plots, names(plotConfig))
  })
  plotDataCombined <- lapply(
    plotConfig[intersect(plotIds, names(plotConfig))],
    function(plot) {
      setdiff(as.character(unlist(plot$dataCombined)), dataCombinedIds)
    }
  )
  list(
    gridPlots = gridPlots[lengths(gridPlots) > 0],
    plotDataCombined = plotDataCombined[lengths(plotDataCombined) > 0]
  )
}

#' Add a plot definition to a Project
#'
#' @param project A `Project` object.
#' @param id Character, the id of the new plot.
#' @param dataCombined Character id of an existing DataCombined of
#'   the project, whose data the plot shows.
#' @param plotType Character scalar, one of `"individual"`, `"population"`,
#'   `"observedVsSimulated"`, `"residualsVsSimulated"`, `"residualsVsTime"`.
#' @param ... Optional plot fields: the plot settings of esqlabsR 5.x, which
#'   are the `title`, `subtitle`, `caption`, axis titles, and legend title and
#'   their text style (`titleSize`, `xLabelFontFace`, ...), the legend
#'   (`legendPosition`, ...), the axes and their ticks (`xAxisScale`,
#'   `yAxisLimits`, `xAxisTicks`, ...), the grid lines and backgrounds, the
#'   watermark, the style of lines, points, ribbons, and error bars
#'   (`linesColor`, `pointsShape`, ...), the LLOQ, and the fold lines; plus
#'   `aggregation`, `quantiles`, `nsd`, `foldDistance`, and `lloqOnBothAxes`.
#'   `vignette("reference-definition-fields")` lists every field with its
#'   values and the plot types it applies to. A field that is left out takes
#'   the ESQlabs value of [createEsqlabsPlotConfiguration()], or else the
#'   default of the `{ospsuite}` plot function. Each field must be named. An
#'   unknown field name or a value outside the rule of its field is an error.
#'   A field set on a plot type that does not apply it is ignored, and
#'   [validateProject()] warns about it. The watermark settings,
#'   `displayLLOQ`, and `foldLinesLegendDiagonal` are accepted but have no
#'   effect yet, and [validateProject()] warns about these settings as well.
#'   A field given as several values (a vector or a list), such as
#'   `quantiles = c(0.05, 0.5, 0.95)`, is stored as one comma-separated value
#'   (`"0.05, 0.5, 0.95"`); a value that holds a comma is put in double
#'   quotes.
#'
#'   `...` also accepts `overwrite`, a logical scalar. `FALSE` (default): an id
#'   that already exists stops with an error. `TRUE`: the existing plot is
#'   replaced.
#' @returns The `project` object, invisibly.
#' @export
#' @family plots
addPlot <- function(project, id, dataCombined, plotType, ...) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addPlot(id, dataCombined, plotType, ...)
}

# Implementation behind `project$addPlot()` / `addPlot()`.
#
# @keywords internal
# @noRd
.addPlot_impl <- function(
  self,
  private,
  id,
  dataCombined,
  plotType,
  ...,
  .call
) {
  rlang::local_error_call(.call)
  .assertSingleId(id, "addPlot", "plot")
  .requireNonEmptyStringVector(id, "id")
  .assertSingleValueFields(list(
    dataCombined = dataCombined,
    plotType = plotType
  ))
  .assertNonEmptyString(dataCombined, "dataCombined")
  .assertNonEmptyString(plotType, "plotType")
  id <- .canonicalizeId(id)
  # A definition file stores no names, so a named value such as
  # `plotType = c(type = "individual")` is stored without its name and
  # reloads equal.
  dataCombined <- .canonicalizeIdRef(unname(dataCombined))
  plotType <- unname(plotType)
  dots <- list(...)
  .assertAuthoringFieldsNamed(dots)
  # A field given twice keeps its first value.
  dots <- dots[!duplicated(names(dots))]
  # `overwrite` arrives through `...`; pull it out before building fields so it
  # is not stored as a plot field.
  overwrite <- .validateOverwriteFlag(dots[["overwrite"]])
  dots[["overwrite"]] <- NULL
  fields <- lapply(do.call(.namedDotsAsFields, dots), unname)

  .assertNoOverwriteClash(id, names(self$definitions$plots), "plot", overwrite)
  if (!dataCombined %in% names(self$definitions$dataCombined)) {
    cli::cli_abort("dataCombined {.val {dataCombined}} not found in project")
  }
  if (!plotType %in% .validPlotTypes) {
    # cli reads `{.validPlotTypes}` as a style, so the list goes in a local.
    validTypes <- .validPlotTypes
    cli::cli_abort(c(
      "Invalid plotType {.val {plotType}}.",
      "i" = "Must be one of: {.val {validTypes}}."
    ))
  }
  entry <- .buildPlotEntry(id, dataCombined, plotType, fields)
  .abortOnPlotEntryFieldErrors(list(entry), call = .call)

  plotConfig <- .unwrapDefinitionList(private$.getSection("plots")) %||% list()
  plotConfig[[id]] <- entry
  private$.setSection("plots", plotConfig)
  invisible(self)
}

# Build one classed plotConfiguration entry from its scalar fields and the
# already-normalized optional fields.
#
# @keywords internal
# @noRd
.buildPlotEntry <- function(id, dataCombined, plotType, optionalFields) {
  entry <- c(
    list(
      id = id,
      dataCombined = dataCombined,
      plotType = plotType
    ),
    optionalFields
  )
  class(entry) <- c("Plot", "list")
  entry
}

#' Remove one or more plot configurations from a Project
#'
#' @param project A `Project` object.
#' @param id Character vector of plot ids to remove.
#' @returns The `project` object, invisibly.
#' @export
#' @family plots
removePlot <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removePlot(id)
}

# Implementation behind `project$removePlot()` / `removePlot()`.
#
# @keywords internal
# @noRd
.removePlot_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  .requireNonEmptyStringVector(id, "id")
  id <- .canonicalizeId(id)

  plotConfig <- .unwrapDefinitionList(private$.getSection("plots")) %||% list()
  missingIds <- setdiff(id, names(plotConfig))
  if (length(missingIds) > 0L) {
    cli::cli_warn("plot {.val {missingIds}} not found; no-op.")
  }
  toRemove <- intersect(id, names(plotConfig))
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }

  grids <- .unwrapDefinitionList(private$.getSection("plotGrids")) %||% list()
  if (length(grids) > 0) {
    listedByGrid <- lapply(grids, `[[`, "plots")
    referencingGrids <- names(grids)[vapply(
      listedByGrid,
      function(ids) any(toRemove %in% ids),
      logical(1)
    )]
    if (length(referencingGrids) > 0) {
      # Name only the removed plots that a grid actually lists.
      listedPlots <- intersect(toRemove, unlist(listedByGrid))
      cli::cli_warn(messages$plotRemovedStillListedInPlotGrids(
        listedPlots,
        referencingGrids
      ))
    }
  }

  plotConfig[toRemove] <- NULL
  private$.setSection("plots", plotConfig)
  invisible(self)
}

#' Add a plot grid definition to a Project
#'
#' @param project A `Project` object.
#' @param id Character, the id of the new plot grid.
#' @param plots The plot ids of the grid, in panel order, as a character vector or
#'   a list of ids.
#' @param ... Optional plot grid fields: the `title`, `subtitle`, and
#'   `caption` of the grid and their text style (`titleSize`,
#'   `captionFontFace`, ...), the layout of the panels (`nColumns`, `nRows`,
#'   `byRow`, `widths`, `heights`, `guides`, `design`), and the panel tags and
#'   their style (`tagLevels`, `tagPrefix`, `tagSuffix`, `tagPosition`,
#'   `tagSize`, ...). `vignette("reference-definition-fields")` lists every
#'   field with its values and what it controls. A field that is left out
#'   takes the ESQlabs value of [createEsqlabsPlotGridConfiguration()], or
#'   else the default of `{patchwork}`, the package that lays out the grid.
#'   Each field must be named. An unknown field name, `plotList`, or a value
#'   outside the rule of its field is an error. A field given as several
#'   values (a vector or a list), such as `widths = c(2, 1)`, is stored as one
#'   comma-separated value (`"2, 1"`); a value that holds a comma is put in
#'   double quotes.
#'
#'   `...` also accepts `overwrite`, a logical scalar. `FALSE` (default): an id
#'   that already exists stops with an error. `TRUE`: the existing plot grid is
#'   replaced.
#' @returns The `project` object, invisibly.
#' @export
#' @family plots
addPlotGrid <- function(project, id, plots, ...) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addPlotGrid(id, plots, ...)
}

# Implementation behind `project$addPlotGrid()` / `addPlotGrid()`.
#
# @keywords internal
# @noRd
.addPlotGrid_impl <- function(self, private, id, plots, ..., .call) {
  rlang::local_error_call(.call)
  .assertSingleId(id, "addPlotGrid", "plot grid")
  .requireNonEmptyStringVector(id, "id")
  id <- .canonicalizeId(id)
  dots <- list(...)
  .assertAuthoringFieldsNamed(dots)
  # A field given twice keeps its first value.
  dots <- dots[!duplicated(names(dots))]
  # `overwrite` arrives through `...`; pull it out before building fields so it
  # is not stored as a grid field.
  overwrite <- .validateOverwriteFlag(dots[["overwrite"]])
  dots[["overwrite"]] <- NULL
  # A value picked from a named vector keeps its name; a grid read back from its
  # file has none, so neither does the stored one.
  fields <- lapply(do.call(.namedDotsAsFields, dots), unname)

  .assertNoOverwriteClash(
    id,
    names(self$definitions$plotGrids),
    "plot grid",
    overwrite
  )
  existingPlotIDs <- names(self$definitions$plots)
  if (is.null(existingPlotIDs)) {
    cli::cli_abort(c(
      "no plots are defined; add plots before creating a plot grid.",
      "i" = "use {.fn addPlot} to add plots referenced by {.arg plots}."
    ))
  }
  # A definition file's JSON array of plot ids is read as a list; it holds the
  # grid's plot ids like a character vector does.
  if (is.list(plots)) {
    plots <- unlist(plots, use.names = FALSE)
  }
  .requireNonEmptyStringVector(plots, "plots")
  plots <- unname(.canonicalizeIdRef(plots))
  unknown <- setdiff(unique(plots), existingPlotIDs)
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "{.arg plots} references unknown plot ids:",
      "x" = "{.val {unknown}}"
    ))
  }

  entry <- c(list(id = id, plots = plots), fields)
  .abortOnPlotGridFieldErrors(entry, call = .call)
  class(entry) <- c("PlotGrid", "list")
  plotGrids <- .unwrapDefinitionList(private$.getSection("plotGrids")) %||%
    list()
  plotGrids[[id]] <- entry
  private$.setSection("plotGrids", plotGrids)
  invisible(self)
}

#' Remove one or more plot grids from a Project
#'
#' Drop the entries with matching `id`s. Warns (and skips) any `id`
#' not present. All removals are written through in a single pass.
#'
#' @param project A `Project` object.
#' @param id Character vector of plot-grid ids. Each is canonicalized the same
#'   way [addPlotGrid()] canonicalizes it.
#' @returns The `project` object, invisibly.
#' @export
#' @family plots
removePlotGrid <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removePlotGrid(id)
}

# Implementation behind `project$removePlotGrid()` / `removePlotGrid()`.
#
# @keywords internal
# @noRd
.removePlotGrid_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  .requireNonEmptyStringVector(id, "id")
  id <- .canonicalizeId(id)

  plotGrids <- .unwrapDefinitionList(private$.getSection("plotGrids")) %||%
    list()
  missingIds <- setdiff(id, names(plotGrids))
  if (length(missingIds) > 0L) {
    cli::cli_warn("plot grid {.val {missingIds}} not found; no-op.")
  }
  toRemove <- intersect(id, names(plotGrids))
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }

  plotGrids[toRemove] <- NULL
  private$.setSection("plotGrids", plotGrids)
  invisible(self)
}

#' Add a DataCombined definition to a Project
#'
#' Adds one DataCombined definition, with one or more simulated and/or observed entries,
#' to the project.#'
#' @param project A `Project` object.
#' @param id Character, the id of the new DataCombined.
#' @param simulated A list of the DataCombined's simulated entries, each a
#'   named list including `scenario` and `path` (optional `label`, `group`,
#'   `xOffsets`, `xOffsetsUnits`, `yOffsets`, `yOffsetsUnits`,
#'   `xScaleFactors`, `yScaleFactors`). Wrap even a single entry in `list()`:
#'   `simulated = list(list(scenario = "aciclovir_iv", path = "aciclovir_pvb"))`.
#'   `path` may be either a model quantity path or an output-path id (a key of
#'   the project's `outputPaths` definitions); an id is resolved to its model
#'   path when the DataCombined is built by [createDataCombined()]. When `label` is left
#'   out, the curve is named by whatever is written in `path`. The labels of the data sets (observed and simulated) in one
#' DataCombined must be distinct.
#' @param observed A list of the DataCombined's observed entries, each a named
#'   list including `label` and `dataSet` (optional, `group`,
#'   `xOffsets`, `xOffsetsUnits`, `yOffsets`, `yOffsetsUnits`,
#'   `xScaleFactors`, `yScaleFactors`). Wrap even a single entry
#'   in `list()`:
#'   `observed = list(list(label = "Laskin 1982", dataSet = "Laskin 1982"))`.
#' @param overwrite Logical. `FALSE` (default): an id of a DataCombined definition that already
#'   exists stops with an error. `TRUE`: the existing DataCombined is replaced.
#' @returns The `project` object, invisibly.
#' @export
#' @family dataCombined
addDataCombined <- function(
  project,
  id,
  simulated = list(),
  observed = list(),
  overwrite = FALSE
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addDataCombined(id, simulated, observed, overwrite)
}

# Implementation behind `project$addDataCombined()` / `addDataCombined()`.
#
# @keywords internal
# @noRd
.addDataCombined_impl <- function(
  self,
  private,
  id,
  simulated = list(),
  observed = list(),
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  overwrite <- .validateOverwriteFlag(overwrite)
  .assertSingleId(id, "addDataCombined", "DataCombined")
  .requireNonEmptyStringVector(id, "id")
  id <- .canonicalizeId(id)

  .assertNoOverwriteClash(
    id,
    names(self$definitions$dataCombined),
    "DataCombined",
    overwrite
  )
  if (length(simulated) == 0L && length(observed) == 0L) {
    cli::cli_abort(
      "addDataCombined requires at least one simulated or observed entry"
    )
  }
  for (e in simulated) {
    .checkDataCombinedEntry(e, "simulated", id)
  }
  for (e in observed) {
    .checkDataCombinedEntry(e, "observed", id)
  }
  duplicated <- .duplicateDataCombinedLabels(simulated, observed)
  if (length(duplicated) > 0L) {
    cli::cli_abort(messages$duplicateDataCombinedLabels(id, duplicated))
  }

  # Canonicalize the scenario reference on each simulated entry so it matches
  # the canonical scenario id its definition was filed under.
  simulated <- lapply(simulated, function(e) {
    if (!is.null(e$scenario)) {
      e$scenario <- .canonicalizeIdRef(e$scenario)
    }
    e
  })
  entry <- list(simulated = simulated, observed = observed)
  class(entry) <- c("DataCombined", "list")

  dataCombined <- .unwrapDefinitionList(private$.getSection(
    "dataCombined"
  )) %||%
    list()
  dataCombined[[id]] <- entry
  private$.setSection("dataCombined", dataCombined)
  invisible(self)
}

#' Remove one or more DataCombined from a Project
#'
#' Drop the named entries from `dataCombined` definitions. Warns (and skips) any
#' `id` not present, and warns about any plot entries that still reference a
#' removed id. All removals are written through in one pass.
#'
#' @param project A `Project` object.
#' @param id Character vector of DataCombined ids to remove. Each is
#'   canonicalized the same way [addDataCombined()] canonicalizes it.
#' @returns The `project` object, invisibly.
#' @export
#' @family dataCombined
removeDataCombined <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeDataCombined(id)
}

# Implementation behind `project$removeDataCombined()` / `removeDataCombined()`.
#
# @keywords internal
# @noRd
.removeDataCombined_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  .requireNonEmptyStringVector(id, "id")
  id <- .canonicalizeId(id)

  dataCombined <- .unwrapDefinitionList(private$.getSection(
    "dataCombined"
  )) %||%
    list()
  missingIds <- setdiff(id, names(dataCombined))
  if (length(missingIds) > 0L) {
    cli::cli_warn("DataCombined {.val {missingIds}} not found; no-op.")
  }
  toRemove <- intersect(id, names(dataCombined))
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }

  plotCfg <- .unwrapDefinitionList(private$.getSection("plots")) %||% list()
  if (length(plotCfg) > 0) {
    referencingPlots <- names(plotCfg)[vapply(
      plotCfg,
      function(p) isTRUE(p$dataCombined %in% toRemove),
      logical(1)
    )]
    if (length(referencingPlots) > 0) {
      cli::cli_warn(c(
        "Removed DataCombined {.val {toRemove}} still referenced by {length(referencingPlots)} plot{?s}:",
        "*" = "{referencingPlots}"
      ))
    }
  }

  dataCombined[toRemove] <- NULL
  private$.setSection("dataCombined", dataCombined)
  invisible(self)
}
