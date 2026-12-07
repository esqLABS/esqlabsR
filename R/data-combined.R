#' Generate DataCombined objects from a Project
#'
#' @description
#' Builds [`ospsuite::DataCombined`] objects from a JSON-driven
#' [Project][loadProject()]. The project's `dataCombined` section declares the
#' simulated/observed entries. Any of `dataCombined`, `plotGrids` and `plots`
#' selects which DataCombined to build; given together, they are combined, and
#' a DataCombined selected more than once is built once.
#'
#' The observed data is loaded from the project, using only the observed-data
#' sources that provide the data sets the requested DataCombined use: a source
#' whose file is missing or cannot be read, or that has a data set of the same
#' name as another source, does not stop the build as long as none of its data
#' is used. A data set provided twice, by two sources or by a source and a
#' `DataSet` added in this session, is an error. A data set that no readable
#' source provides, while some source could not be read, is an error too, also
#' with `stopIfNotFound = FALSE`, since its data is probably in that source; the
#' error names that source and shows why it could not be read.
#'
#' The names inside a data file are remembered once it has been read. A file
#' whose remembered names include none of the data sets the build uses is not
#' read, as long as every data set the build uses is found in another source. A
#' duplicate that a change made outside R adds to such a file can therefore go
#' unnoticed until the file is read again, for example by [loadObservedData()].
#'
#' A simulated entry's `path` may be either a model quantity path or an
#' output-path id (a key of the project's `outputPaths` definitions). An id is
#' resolved to its model path before the entry is built, and is matched the way
#' the project's other references are matched, so its spelling need not be the
#' canonical one (`Aciclovir_PVB` finds `aciclovir_pvb`). Any value that names
#' no output path is used as a model path.
#'
#' `label` is optional on a simulated entry: when it is left out, the curve is
#' named by whatever is written in `path`, that is the output-path id in the
#' spelling the definition uses, or the model path. `label` is still required on
#' an observed entry. The labels of the curves in one DataCombined must be
#' distinct, counting written and default labels, and simulated and observed
#' curves together; a repeated label aborts.
#'
#' @param project A `Project` (see [loadProject()]).
#' @param dataCombined Names of the DataCombined entries to build. If
#'   any name is not declared in `dataCombined` definitions, an error is
#'   thrown.
#' @param plotGrids Names of plot grids whose DataCombined dependencies
#'   should be built. Combined with `dataCombined` and `plots` if several are
#'   given.
#' @param plots Character vector of plot ids, default `NULL`. The DataCombined
#'   each plot draws from is built, so you can get the data behind a plot that
#'   is not part of any plot grid, such as one you draw on its own with the
#'   `plots` argument of [createPlots()]. Each id is looked up in the project's
#'   `plots` definitions. Combined with `dataCombined` and `plotGrids` if
#'   several are given.
#' @param scenarioResults A named list of Scenario Results (as
#'   returned by [runScenarios()]). Not the OSPS `SimulationResults`.
#' @param stopIfNotFound If `TRUE` (default), the function errors when a
#'   referenced simulated path or observed dataSet cannot be resolved. If
#'   `FALSE`, a warning is emitted and the entry is skipped, except for an
#'   observed data set that is probably in an observed-data source that could
#'   not be read, which still aborts (see Description). An id in `plotGrids` or
#'   `plots` that is not defined in the project always stops with an error.
#' @param validate If `TRUE` (default), the `dataCombined` section is validated
#'   before any DataCombined is built, so a definition missing a required field
#'   aborts with a clear message instead of failing mid-build.
#'
#' @returns A named list of `DataCombined` objects, one per selected
#'   DataCombined, named by its id. An empty list when none of `dataCombined`,
#'   `plotGrids` and `plots` is given.
#'
#' @export
createDataCombined <- function(
  project,
  dataCombined = NULL,
  plotGrids = NULL,
  plots = NULL,
  scenarioResults = NULL,
  stopIfNotFound = TRUE,
  validate = TRUE
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  ospsuite.utils::validateIsString(dataCombined, nullAllowed = TRUE)
  ospsuite.utils::validateIsString(plotGrids, nullAllowed = TRUE)
  ospsuite.utils::validateIsString(plots, nullAllowed = TRUE)

  if (is.null(dataCombined) && is.null(plotGrids) && is.null(plots)) {
    return(list())
  }

  # The requested plot grids and plots are checked before any file is read,
  # so a mistyped id stops at once. Both resolve to plot ids, and each plot
  # adds the DataCombined it draws from.
  plotIds <- NULL
  if (!is.null(plotGrids)) {
    allGrids <- .unwrapDefinitionList(project$definitions$plotGrids) %||%
      list()
    missingGrids <- setdiff(plotGrids[!is.na(plotGrids)], names(allGrids))
    if (length(missingGrids) > 0) {
      cli::cli_abort(messages$plotGridNamesNotFound(missingGrids))
    }
    plotIds <- .plotIdsOfGrids(allGrids[intersect(names(allGrids), plotGrids)])
  }
  if (!is.null(plots)) {
    allPlotIds <- names(
      .unwrapDefinitionList(project$definitions$plots) %||% list()
    )
    missingPlots <- setdiff(plots[!is.na(plots)], allPlotIds)
    if (length(missingPlots) > 0) {
      cli::cli_abort(messages$plotIdsNotFound(missingPlots))
    }
    plotIds <- union(plotIds, plots)
  }
  .abortOnUndefinedPlotDataCombined(project, plotIds)
  dataCombined <- union(
    dataCombined,
    .dataCombinedNamesForPlots(project, plotIds)
  )

  # Pre-flight the dataCombined shape so a hand-edited definition file with a
  # missing required field (`label` / `scenario` / `path` / `dataSet`) aborts
  # with a clean message here, rather than crashing mid-build on a NULL field.
  if (isTRUE(validate)) {
    project$ensureValid(
      sections = "dataCombined",
      opName = "createDataCombined"
    )
  }

  allSpecs <- .unwrapDefinitionList(project$definitions$dataCombined) %||%
    list()
  missingNames <- setdiff(
    dataCombined[!is.na(dataCombined)],
    names(allSpecs)
  )
  if (length(missingNames) > 0) {
    cli::cli_abort(messages$dataCombinedNamesNotFound(missingNames))
  }

  # An output-path id used in a simulated entry's `path` resolves to its literal
  # model path via this map; a `path` that is not a known id is a literal path.
  outputPaths <- .unwrapDefinitionList(project$definitions$outputPaths) %||%
    list()

  selectedSpecs <- allSpecs[intersect(names(allSpecs), dataCombined)]
  observedData <- project$loadObservedDataSets(
    unlist(.dataCombinedDataSetReferences(selectedSpecs), use.names = FALSE)
  )

  # Capture this frame before the loop so a build-time abort attributes to
  # `createDataCombined()`, not the anonymous `lapply()` closure.
  call <- rlang::current_env()
  dataCombinedList <- lapply(names(selectedSpecs), function(name) {
    .buildDataCombined(
      name = name,
      spec = selectedSpecs[[name]],
      outputPaths = outputPaths,
      scenarioResults = scenarioResults,
      observedData = observedData,
      stopIfNotFound = stopIfNotFound,
      call = call
    )
  })
  names(dataCombinedList) <- names(selectedSpecs)
  dataCombinedList
}

# Stop when a selected plot draws from a DataCombined the project does not
# define, naming the plot. Left to the check of the requested names further
# down, the error would list the DataCombined but not the plot that refers to
# it.
#
# @keywords internal
# @noRd
.abortOnUndefinedPlotDataCombined <- function(
  project,
  plotIds,
  call = rlang::caller_env()
) {
  if (length(plotIds) == 0) {
    return(invisible(NULL))
  }
  plotConfig <- .unwrapDefinitionList(project$definitions$plots) %||% list()
  defined <- names(
    .unwrapDefinitionList(project$definitions$dataCombined) %||% list()
  )
  plots <- plotConfig[intersect(names(plotConfig), plotIds)]
  refs <- lapply(plots, function(p) as.character(unlist(p$dataCombined)))
  plotOfRef <- rep(names(refs), lengths(refs))
  refs <- unlist(refs, use.names = FALSE)
  undefined <- !refs %in% defined
  if (any(undefined)) {
    cli::cli_abort(
      messages$plotDataCombinedNotFound(plotOfRef[undefined], refs[undefined]),
      call = call
    )
  }
  invisible(NULL)
}

# Find DataCombined names referenced by the requested plots. Shared by the
# `plotGrids` and `plots` selectors of `createDataCombined()`. Ids not defined
# in the project are skipped.
#
# @keywords internal
# @noRd
.dataCombinedNamesForPlots <- function(project, plots) {
  plotConfig <- .unwrapDefinitionList(project$definitions$plots) %||% list()
  referenced <- plotConfig[intersect(names(plotConfig), plots)]
  if (length(referenced) == 0) {
    return(character(0))
  }
  unique(unlist(lapply(referenced, function(p) p$dataCombined)))
}

# Build a single DataCombined from one JSON spec (its nested `simulated` /
# `observed` entry lists). An empty spec (no entries) yields an empty
# DataCombined carrying just the name. Runtime resolution against
# `scenarioResults` / `observedData` happens here, so it can only run once the
# scenarios have been run; the static shape of the spec is checked at load time
# by `.validateDataCombined()`.
#
# @keywords internal
# @noRd
.buildDataCombined <- function(
  name,
  spec,
  outputPaths,
  scenarioResults,
  observedData,
  stopIfNotFound,
  call = rlang::caller_env()
) {
  dataCombined <- ospsuite::DataCombined$new()

  # Collects entries whose simulated result could not be resolved (only reachable
  # when `stopIfNotFound = FALSE`). Their labels are dropped from the transform
  # step below, which would otherwise operate on a label that was never added.
  skippedLabels <- character(0)

  # Compute the effective entries once, so the label defaulting and the
  # output-path resolution below happen before any curve is added and every
  # downstream consumer (the add loops, `skippedLabels`, the transform step)
  # reads one identity per entry.
  simulatedEntries <- lapply(
    spec$simulated %||% list(),
    function(entry) {
      .effectiveSimulatedEntry(entry, outputPaths, call = call)
    }
  )
  observedEntriesRaw <- spec$observed %||% list()

  duplicated <- .duplicateDataCombinedLabels(
    simulatedEntries,
    observedEntriesRaw
  )
  if (length(duplicated) > 0L) {
    cli::cli_abort(
      messages$duplicateDataCombinedLabels(name, duplicated),
      call = call
    )
  }

  for (entry in simulatedEntries) {
    scenarioName <- entry$scenario
    scenarioResult <- scenarioResults[[scenarioName]]
    results <- scenarioResult$results
    path <- entry$path

    if (!is.null(results) && any(results$allQuantityPaths == path)) {
      dataCombined$addSimulationResults(
        simulationResults = results,
        quantitiesOrPaths = path,
        groups = entry$group %||% NA_character_,
        names = entry$label
      )
    } else {
      # Three distinct reasons the simulated data can't be resolved, each with
      # its own message: the scenario is absent from `scenarioResults`
      # (typo, or not part of the run); it is present but its run produced no
      # results; or the run is fine but the output path was not simulated.
      msg <- if (is.null(scenarioResult)) {
        messages$scenarioNotInResults(
          dataCombinedName = name,
          scenarioName = scenarioName
        )
      } else if (is.null(results)) {
        messages$scenarioRunFailed(
          dataCombinedName = name,
          scenarioName = scenarioName,
          path = path
        )
      } else {
        messages$wrongOutputPath(
          dataCombinedName = name,
          scenarioName = scenarioName,
          path = path,
          outputPathId = entry$.outputPathId
        )
      }
      if (stopIfNotFound) {
        cli::cli_abort(msg, call = call)
      }
      cli::cli_warn(msg)
      skippedLabels <- c(skippedLabels, entry$label)
    }
  }

  observedEntries <- observedEntriesRaw
  if (length(observedEntries) > 0) {
    dataSetIds <- vapply(observedEntries, function(e) e$dataSet, character(1))
    missingDataSets <- setdiff(dataSetIds, names(observedData))
    if (length(missingDataSets) > 0) {
      if (stopIfNotFound) {
        cli::cli_abort(
          messages$invalidDataSetName(missingDataSets),
          call = call
        )
      }
      cli::cli_warn(messages$combineInvalidDataSetName(missingDataSets))
      keep <- !(dataSetIds %in% missingDataSets)
      # Record the dropped labels so the transform step below skips them too:
      # their data was never added, so a transform would run against an absent
      # (all-NA) row.
      skippedLabels <- c(
        skippedLabels,
        vapply(observedEntries[!keep], function(e) e$label, character(1))
      )
      observedEntries <- observedEntries[keep]
      dataSetIds <- dataSetIds[keep]
    }
    if (length(observedEntries) > 0) {
      dataCombined$addDataSets(
        observedData[dataSetIds],
        names = vapply(observedEntries, function(e) e$label, character(1)),
        groups = vapply(
          observedEntries,
          function(e) e$group %||% NA_character_,
          character(1)
        )
      )
    }
  }

  .applyDataCombinedTransformations(
    dataCombined,
    name = name,
    entries = c(simulatedEntries, observedEntriesRaw),
    skippedLabels = skippedLabels
  )

  dataCombined
}

# Turn one raw simulated entry into its effective form: the label it is known
# by, and the literal model path it plots.
#
# The label is the entry's own `label` when it carries one, otherwise the `path`
# value exactly as written (the output-path id in the spelling the definition
# uses, or the model path). Resolution never feeds the label, so two entries
# writing the same id in two spellings are two distinct curves that plot the
# same quantity. An entry with no usable `path` gets no default label: it is
# already a critical error from the required-field check, and fabricating a
# label would hide it.
#
# @keywords internal
# @noRd
.effectiveSimulatedEntry <- function(
  entry,
  outputPaths,
  call = rlang::caller_env()
) {
  entry$label <- .effectiveSimulatedLabel(entry)
  resolved <- .resolveOutputPathValue(entry$path, outputPaths, call = call)
  entry$path <- resolved$path
  entry$.outputPathId <- resolved$fromId
  entry
}

# The label a simulated entry is known by, or `NULL` when it has neither a
# label nor a `path` to default from.
#
# @keywords internal
# @noRd
.effectiveSimulatedLabel <- function(entry) {
  if (!.isMissingField(entry$label)) {
    return(entry$label)
  }
  if (.isMissingField(entry$path)) {
    return(NULL)
  }
  as.character(entry$path)
}

# The labels that occur more than once across one DataCombined's simulated and
# observed entries, counting written and defaulted labels alike.
#
# Labels are compared exactly, letter for letter, because that is what the
# plotting layer underneath does. Entries with no label at all are ignored:
# they are reported by the required-field checks.
#
# @keywords internal
# @noRd
.duplicateDataCombinedLabels <- function(simulated, observed) {
  labels <- c(
    lapply(simulated %||% list(), .effectiveSimulatedLabel),
    lapply(observed %||% list(), function(entry) {
      if (.isMissingField(entry$label)) NULL else entry$label
    })
  )
  labels <- as.character(unlist(labels, use.names = FALSE))
  unique(labels[duplicated(labels)])
}

# Apply the per-entry x/y offsets and scale factors declared on a DataCombined
# spec. Only entries carrying at least one transform are touched, and any label
# that was skipped during the build (its data was never added) is left out so
# the unit conversion never runs against an absent row.
#
# @keywords internal
# @noRd
.applyDataCombinedTransformations <- function(
  dataCombined,
  name,
  entries,
  skippedLabels
) {
  df <- dataCombined$toDataFrame()
  for (entry in entries) {
    if (.isMissingField(entry$label) || entry$label %in% skippedLabels) {
      next
    }
    hasTransform <- !is.null(entry$xOffsets) ||
      !is.null(entry$yOffsets) ||
      !is.null(entry$xScaleFactors) ||
      !is.null(entry$yScaleFactors)
    if (!hasTransform) {
      next
    }

    if (
      (!is.null(entry$xOffsets) && is.null(entry$xOffsetsUnits)) ||
        (!is.null(entry$yOffsets) && is.null(entry$yOffsetsUnits))
    ) {
      cli::cli_abort(messages$offsetUnitsNotDefined(name))
    }

    singleRow <- df[df$name == entry$label, ][1, ]

    xOffset <- NA_real_
    if (!is.null(entry$xOffsets)) {
      xTargetUnit <- singleRow$xUnit
      if (is.na(xTargetUnit)) {
        xTargetUnit <- ""
      }
      xOffset <- ospsuite::toUnit(
        quantityOrDimension = singleRow$xDimension,
        values = as.numeric(entry$xOffsets),
        targetUnit = xTargetUnit,
        sourceUnit = entry$xOffsetsUnits
      )
    }

    yOffset <- NA_real_
    if (!is.null(entry$yOffsets)) {
      yTargetUnit <- singleRow$yUnit
      if (is.na(yTargetUnit)) {
        yTargetUnit <- ""
      }
      yOffset <- ospsuite::toUnit(
        quantityOrDimension = singleRow$yDimension,
        values = as.numeric(entry$yOffsets),
        targetUnit = yTargetUnit,
        sourceUnit = entry$yOffsetsUnits,
        molWeight = singleRow$molWeight,
        molWeightUnit = ospsuite::ospUnits$`Molecular weight`$`g/mol`
      )
    }

    dataCombined$setDataTransformations(
      forNames = entry$label,
      xOffsets = xOffset,
      yOffsets = yOffset,
      xScaleFactors = as.numeric(entry$xScaleFactors %||% NA_real_),
      yScaleFactors = as.numeric(entry$yScaleFactors %||% NA_real_)
    )
  }
}

# Section validation adapter ----

#' @keywords internal
#' @noRd
.dataCombinedValidatorAdapter <- function(project) {
  .validateDataCombined(
    .unwrapDefinitionList(project$definitions$dataCombined)
  )
}

#' Validate the `dataCombined` section of a Project
#'
#' Static, spec-only checks on the JSON `dataCombined` section: every simulated
#' entry must declare `scenario` and `path` (`label` is optional there and
#' defaults to the `path` value as written); every observed entry must declare
#' `label` and `dataSet`; and the curve labels within one DataCombined must be
#' distinct. An empty section is valid. Cross-section
#' reference resolution (a simulated entry's `scenario` against defined
#' scenarios) is handled by the `crossReferences` phase, not here; runtime
#' resolution against scenario results and observed data happens in
#' [createDataCombined()].
#'
#' @param dataCombined Named list of DataCombined specs (from `dataCombined`
#'   definitions), each with nested `simulated` / `observed` entry lists.
#' @returns validationResult.
#' @keywords internal
#' @noRd
.validateDataCombined <- function(dataCombined) {
  result <- validationResult$new()

  if (is.null(dataCombined) || length(dataCombined) == 0) {
    result$addWarning("Data", "No dataCombined defined")
    return(result)
  }

  result <- .checkNoDuplicates(names(dataCombined), "id", result)

  for (id in names(dataCombined)) {
    dc <- dataCombined[[id]]
    for (entry in dc$simulated %||% list()) {
      .checkDataCombinedEntryFields(entry, "simulated", id, result)
    }
    for (entry in dc$observed %||% list()) {
      .checkDataCombinedEntryFields(entry, "observed", id, result)
    }
    duplicated <- .duplicateDataCombinedLabels(dc$simulated, dc$observed)
    if (length(duplicated) > 0) {
      result$addCriticalError(
        "Uniqueness",
        paste0(
          "DataCombined '",
          id,
          "' has several curves with the same label: ",
          paste(duplicated, collapse = ", ")
        )
      )
    }
  }

  result
}

# Record a critical error on `result` for every required field an entry is
# missing. `.isMissingField()` (shared with the write-time gate
# `.checkDataCombinedEntry()`) defines "missing" identically at load time.
#
# @keywords internal
# @noRd
.checkDataCombinedEntryFields <- function(entry, dataType, id, result) {
  required <- .requiredDataCombinedFields(dataType)
  for (field in required) {
    if (.isMissingField(entry[[field]])) {
      result$addCriticalError(
        "Missing Fields",
        paste0(
          "DataCombined '",
          id,
          "' has a ",
          dataType,
          " entry missing required field: ",
          field
        )
      )
    }
  }
  result
}
