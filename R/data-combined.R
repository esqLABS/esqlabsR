#' Generate DataCombined objects from a Project
#'
#' @description
#' Creates [`ospsuite::DataCombined`] defined in the project - either by specifying the DataCombined IDs, or plots that use the DataCombined.
#'
#' The observed data is loaded from the project.
#'
#' @param project A `Project` (see [loadProject()]).
#' @param dataCombined Character vector of DataCombined ids to build.
#' @param plotGrids Character vector of plot grid ids whose DataCombined
#'   dependencies should be built. Combined with `dataCombined` and `plots` if several are
#'   given.
#' @param plots Character vector of plot ids whose DataCombined dependencies
#'   should be built. Combined with `dataCombined` and `plotGrids` if
#'   several are given.
#' @param scenarioResults A named list of Scenario Results (as
#'   returned by [runScenarios()]). Not the OSPS `SimulationResults`.
#' @param stopIfNotFound If `TRUE` (default), the function stops when:
#'   - an id requested in `dataCombined`, `plotGrids` or `plots` is not defined
#'     in the project;
#'   - a requested plot grid names a plot the project does not define, or a
#'     requested plot, or a plot of a requested grid, draws from a DataCombined
#'     the project does not define;
#'   - a DataCombined to build has a critical error, for example a missing
#'     required field or a scenario the project does not define;
#'   - a simulated path or observed data set required in a DataCombined cannot
#'     be found.
#'
#'   If `FALSE`, a warning names what cannot be found, and only that is
#'   skipped: the other plots of a grid still add their DataCombined. A
#'   DataCombined with a critical error is left out, and the rest is built. A
#'   critical error that does not belong to any one definition, for example an
#'   error in the project file itself, still stops the call.
#'
#'   The plot grids and plots are followed only to find their DataCombined, so
#'   their own settings are not checked, and a plot grid with no plots adds no
#'   DataCombined.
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
  stopIfNotFound = TRUE
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  ospsuite.utils::validateIsString(dataCombined, nullAllowed = TRUE)
  ospsuite.utils::validateIsString(plotGrids, nullAllowed = TRUE)
  ospsuite.utils::validateIsString(plots, nullAllowed = TRUE)
  .createDataCombinedFromProject(
    project,
    dataCombined = dataCombined,
    plotGrids = plotGrids,
    plots = plots,
    scenarioResults = scenarioResults,
    stopIfNotFound = stopIfNotFound
  )
}

# Body of `createDataCombined()`, shared with `createPlots()`. `checkProject =
# FALSE` skips the check of the DataCombined definitions, for a caller that has
# checked them already. Errors are attributed to `call`.
# @keywords internal
# @noRd
.createDataCombinedFromProject <- function(
  project,
  dataCombined = NULL,
  plotGrids = NULL,
  plots = NULL,
  scenarioResults = NULL,
  stopIfNotFound = TRUE,
  checkProject = TRUE,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  if (is.null(dataCombined) && is.null(plotGrids) && is.null(plots)) {
    return(list())
  }

  # The requested ids are checked before any file is read, so a mistyped id
  # stops at once, or is skipped with one warning under
  # `stopIfNotFound = FALSE`. Plot grids and plots resolve to plot ids, and
  # each plot adds the DataCombined it draws from.
  allGrids <- .unwrapDefinitionList(project$definitions$plotGrids) %||% list()
  allPlotIds <- names(
    .unwrapDefinitionList(project$definitions$plots) %||% list()
  )
  allSpecs <- .unwrapDefinitionList(project$definitions$dataCombined) %||%
    list()
  missingGrids <- setdiff(plotGrids[!is.na(plotGrids)], names(allGrids))
  missingPlots <- setdiff(plots[!is.na(plots)], allPlotIds)
  missingNames <- setdiff(dataCombined[!is.na(dataCombined)], names(allSpecs))
  if (isTRUE(stopIfNotFound)) {
    if (length(missingGrids) > 0) {
      cli::cli_abort(messages$plotGridNamesNotFound(missingGrids))
    }
    if (length(missingPlots) > 0) {
      cli::cli_abort(messages$plotIdsNotFound(missingPlots))
    }
    if (length(missingNames) > 0) {
      cli::cli_abort(messages$dataCombinedNamesNotFound(missingNames))
    }
  } else if (
    length(missingGrids) + length(missingPlots) + length(missingNames) > 0
  ) {
    cli::cli_warn(messages$requestedIdsSkipped(
      gridIds = missingGrids,
      plotIds = missingPlots,
      dataCombinedIds = missingNames
    ))
  }

  # Each requested grid and plot leads to the DataCombined its plots draw
  # from; a grid that names no plots, or whose `plots` is not a list of plot
  # ids, leads to none.
  gridPlotIds <- lapply(
    allGrids[intersect(names(allGrids), plotGrids)],
    .gridPlotIds
  )
  plotIds <- union(unlist(gridPlotIds, use.names = FALSE), plots)
  .checkPlotReferences(project, gridPlotIds, plotIds, stopIfNotFound)
  plotIds <- intersect(plotIds, allPlotIds)
  dataCombined <- intersect(
    union(dataCombined, .dataCombinedNamesForPlots(project, plotIds)),
    names(allSpecs)
  )

  # Check the DataCombined to build before any is built, so a hand-edited
  # definition file with a missing required field (`label` / `scenario` /
  # `path` / `dataSet`) stops with a clear message instead of failing
  # mid-build. Under `stopIfNotFound = FALSE` a broken one is left out whole:
  # building only its valid curves would show a figure that does not match
  # its definition.
  if (checkProject) {
    uses <- lapply(dataCombined, function(id) {
      .dataCombinedUses(project, id)
    })
    names(uses) <- dataCombined
    problems <- project$ensureValid(
      sections = c(
        "dataCombined",
        "observedDataSources",
        "outputPaths",
        "crossReferences"
      ),
      opName = "createDataCombined",
      used = .mergeDefinitions(uses),
      stopOnError = stopIfNotFound
    )
    if (!is.null(problems)) {
      dropped <- .idsUsingBroken(uses, problems$broken)
      .warnDroppedDefinitions(
        opName = "createDataCombined",
        argName = "stopIfNotFound",
        lines = problems$lines,
        droppedKind = "DataCombined definition",
        dropped = dropped,
        otherCount = problems$otherCount
      )
      dataCombined <- setdiff(dataCombined, dropped)
    }
  }

  # An output-path id used in a simulated entry's `path` resolves to its literal
  # model path via this map; a `path` that is not a known id is a literal path.
  outputPaths <- .unwrapDefinitionList(project$definitions$outputPaths) %||%
    list()

  selectedSpecs <- allSpecs[intersect(names(allSpecs), dataCombined)]
  observedData <- project$loadObservedDataSets(
    unname(.dataSetReferences(selectedSpecs, "observed", "dataSet"))
  )

  # Capture this frame before the loop so a build-time abort attributes to
  # the calling entry point, not the anonymous `lapply()` closure.
  buildCall <- rlang::current_env()
  dataCombinedList <- lapply(names(selectedSpecs), function(name) {
    .buildDataCombined(
      name = name,
      spec = selectedSpecs[[name]],
      outputPaths = outputPaths,
      scenarioResults = scenarioResults,
      observedData = observedData,
      stopIfNotFound = stopIfNotFound,
      call = buildCall
    )
  })
  names(dataCombinedList) <- names(selectedSpecs)
  dataCombinedList
}

# Stop when a requested plot grid names a plot the project does not define, or
# when a plot in `plotIds` draws from a DataCombined the project does not
# define, naming every such link; under `stopIfNotFound = FALSE`, warn once
# instead, and the caller skips only what cannot be found. `gridPlotIds` holds
# the plot ids of each requested grid. Only these links are checked, not the
# grids and plots themselves: `createDataCombined()` builds DataCombined.
# `createPlots()` checks its grids and plots before it builds their
# DataCombined, so it never gets here with a broken link.
#
# @keywords internal
# @noRd
.checkPlotReferences <- function(
  project,
  gridPlotIds,
  plotIds,
  stopIfNotFound,
  call = rlang::caller_env()
) {
  plotConfig <- .unwrapDefinitionList(project$definitions$plots) %||% list()
  dataCombinedIds <- names(
    .unwrapDefinitionList(project$definitions$dataCombined) %||% list()
  )
  undefinedPlots <- lapply(gridPlotIds, setdiff, names(plotConfig))
  undefinedPlots <- undefinedPlots[lengths(undefinedPlots) > 0]
  plots <- plotConfig[intersect(plotIds, names(plotConfig))]
  undefinedDataCombined <- lapply(plots, function(plot) {
    setdiff(as.character(unlist(plot$dataCombined)), dataCombinedIds)
  })
  undefinedDataCombined <- undefinedDataCombined[
    lengths(undefinedDataCombined) > 0
  ]
  if (length(undefinedPlots) + length(undefinedDataCombined) == 0) {
    return(invisible(NULL))
  }
  if (isTRUE(stopIfNotFound)) {
    cli::cli_abort(
      messages$plotReferencesNotFound(undefinedPlots, undefinedDataCombined),
      call = call
    )
  }
  cli::cli_warn(messages$plotReferencesNotFound(
    undefinedPlots,
    undefinedDataCombined,
    skipped = TRUE
  ))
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
#' scenarios, an observed entry's `dataSet` against the project's observed data
#' set names) is handled by the `crossReferences` phase, not here; runtime
#' resolution against scenario results and the loaded observed data happens in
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

  result <- .checkNoDuplicates(
    names(dataCombined),
    "id",
    result,
    section = "dataCombined"
  )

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
        ),
        definitions = .definitionsOf("dataCombined", id)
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
        ),
        definitions = .definitionsOf("dataCombined", id)
      )
    }
  }
  result
}
