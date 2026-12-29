# Scenario ----
#
# Plain-data scenario record produced by `.parseScenarios()` below.
# Holds the typed shape of a JSON scenario entry
# without any runtime side effects: no Simulation construction, no
# Population loading, no parameter merging. A `Scenario` is a classed
# list with copy semantics: extracted entries are independent copies,
# never references into a `Project`.

# Explicit field list backing `as.list.Scenario()`. Kept in sync with
# the v2.0 `Project.json` scenario entry shape so adding a method on
# `Scenario` does not change the JSON-shape contract.
.scenarioFieldNames <- c(
  "id",
  "label",
  "modelFile",
  "application",
  "individual",
  "population",
  "outputPaths",
  "simulationType",
  "steadyState",
  "simulationTime",
  "simulationTimeUnit",
  "steadyStateTime",
  "steadyStateTimeUnit",
  "overwriteFormulasInSS",
  "parameterSets",
  "initialConditions",
  "solverSettings"
)

#' Create a Scenario
#'
#' @description Builds a plain-data `Scenario` record holding the configuration
#'   fields of a v2.0 `Project.json` scenario entry. It does not create or hold
#'   ospsuite runtime objects; the runtime is built by [runScenarios()] at
#'   execution time.
#'
#'   A `Scenario` is a named list with copy semantics: an entry extracted from
#'   `scenarios` definitions is an independent copy, and changing it does not
#'   change the project. To change a scenario, pass its id and the new values to
#'   [setScenario()]; [saveProject()] then writes it to disk.
#'
#' @param id Character. Id of the scenario. Required.
#' @param label Character or `NULL`. Free-text name of the scenario, kept
#'   exactly as typed. `NULL` when the scenario has none.
#' @param modelFile Character. Name of the `.pkml` model file (relative to the
#'   model folder).
#' @param application Character or `NULL`. Id referencing `applications`
#'   definitions.
#' @param individual Character or `NULL`. Id referencing `individuals`
#'   definitions.
#' @param population Character or `NULL`. Id referencing `populations`
#'   definitions.
#' @param outputPaths Named character vector of literal output paths. Names are
#'   the ids referencing `outputPaths` definitions; values are the literal
#'   paths. `NULL` when the scenario declares no outputs. Round-trip
#'   serialization reads `names(outputPaths)` to rebuild the `outputPaths` id
#'   array, so the named-vector invariant must be preserved. The project keeps
#'   only the ids: a scenario read from `scenarios` definitions shows the path
#'   each id has in `outputPaths` definitions at that moment.
#' @param simulationType Character. `"Individual"` or `"Population"`. Defaults
#'   to `"Population"` when `population` is set, `"Individual"` otherwise.
#' @param steadyState Logical. If `TRUE`, run steady-state before the main
#'   simulation.
#' @param simulationTime The parsed time grid: a list of length-3 numeric
#'   vectors `c(start, end, resolution)`, one per interval. This is the stored
#'   form; [addScenario()] and [setScenario()] also take a single interval as
#'   `c(start, end, resolution)` or a `"start, end, resolution"` string and
#'   parse it to this shape.
#' @param simulationTimeUnit Character or `NULL`. Time unit for
#'   `simulationTime`. A scenario in a project always has one when it has a
#'   `simulationTime`.
#' @param steadyStateTime Numeric. Steady-state time **in base unit (minutes)**.
#' @param steadyStateTimeUnit Character or `NULL`. The unit the steady-state
#'   time is written in to the definition file; `steadyStateTime` itself is held
#'   in minutes. A scenario in a project always has one when it has steady state
#'   on or a steady-state time other than 1000 min.
#' @param overwriteFormulasInSS Logical. Overwrite formula parameters during
#'   steady-state.
#' @param parameterSets Character vector. Ids of parameter sets applied to the simulation.
#' @param initialConditions Character vector. Initial-condition set ids
#'   referencing `initialConditions` definitions.
#' @param solverSettings How the solver behaves, as a named list of
#'   [SolverSettings](https://www.open-systems-pharmacology.org/OSPSuite-R/reference/SolverSettings.html)
#'   values: any of `absTol`, `relTol`, `h0`, `hMin`, `hMax`, `mxStep`,
#'   `useJacobian` and `checkForNegativeValues`, for example
#'   `list(relTol = 1e-6)`. A setting given here wins over the project's
#'   `defaultSolverSettings`. A setting you leave out keeps the project's value,
#'   or the value stored in the model file where the project gives none. `NULL`
#'   (default) leaves every setting to those two.
#'
#' @returns A `Scenario` object: a named list carrying exactly the fields above.
#' @export
Scenario <- function(
  id,
  label = NULL,
  modelFile = NULL,
  application = NULL,
  individual = NULL,
  population = NULL,
  outputPaths = NULL,
  simulationType = if (is.null(population)) "Individual" else "Population",
  steadyState = FALSE,
  simulationTime = NULL,
  simulationTimeUnit = NULL,
  steadyStateTime = 1000,
  steadyStateTimeUnit = NULL,
  overwriteFormulasInSS = FALSE,
  parameterSets = NULL,
  initialConditions = NULL,
  solverSettings = NULL
) {
  # A scenario is stored under its id, the name of its definition file.
  if (missing(id) || !.isNonEmptyString(id)) {
    cli::cli_abort(messages$scenarioIdRequired())
  }
  # `mget()` reads every formal by name (the formals are exactly
  # `.scenarioFieldNames`, in order), keeping NULL-valued slots so the record
  # always carries the full shape regardless of which arguments are set.
  structure(mget(.scenarioFieldNames), class = c("Scenario", "list"))
}

#' @exportS3Method
#' @noRd
as.list.Scenario <- function(x, ...) {
  unclass(x)
}

#' @exportS3Method
#' @noRd
print.Scenario <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  ospsuite.utils::ospPrintItems(
    c(
      list("Id" = x$id),
      # Only a scenario with a usable label shows the line. A label that is not
      # one string is left out, as in the section print; `validateProject()`
      # reports it.
      if (.isNonEmptyString(x$label)) list("Label" = x$label),
      list(
        "Model" = x$modelFile %||% "",
        "Type" = x$simulationType %||% "",
        "Individual" = x$individual %||% "",
        "Population" = x$population %||% "",
        "Administration Protocol" = x$application %||% "",
        "Parameter Sets" = paste(x$parameterSets, collapse = ", ")
      ),
      .scenarioReferencedParameterSetItems(x),
      list(
        "Initial Conditions" = paste(x$initialConditions, collapse = ", "),
        "Steady State" = x$steadyState %||% FALSE,
        "Solver Settings" = paste(names(x$solverSettings), collapse = ", ")
      )
    ),
    print_empty = TRUE
  )
  .printScenarioOutputPaths(x$outputPaths)
  invisible(x)
}

# The `print.Scenario()` lines naming the parameter sets that the scenario's
# individual and application apply on top of its own `parameterSets`, in the
# order they are applied. Only a scenario read from a project knows them (see
# `.attachReferencedParameterSets()`). A line is left out when the individual or
# application is not defined, or when it was changed on the copy after reading,
# since the sets known then belong to the former one.
#
# @keywords internal
# @noRd
.scenarioReferencedParameterSetItems <- function(x) {
  referenced <- attr(x, "referencedParameterSets", exact = TRUE)
  items <- list()
  for (kind in names(referenced)) {
    if (identical(x[[kind]], referenced[[kind]]$id)) {
      items[[paste0("Parameter Sets (", kind, ")")]] <-
        paste(referenced[[kind]]$parameterSets, collapse = ", ")
    }
  }
  items
}

# The `Output Paths` block of `print.Scenario()`: an `Output Paths:` bullet
# sitting with the scalar fields above it, and the referenced paths one level
# deeper under it.
#
# `ospPrintItems()` cannot express that nesting: its `title` is a flush-left
# header rather than a bullet, so the block would sit outside the field list it
# belongs to. The block is therefore built from the same `cli` pieces
# `ospPrintItems()` itself uses, with the inner list's margin at 0 so it indents
# by exactly one level rather than two.
#
# @keywords internal
# @noRd
.printScenarioOutputPaths <- function(outputPaths) {
  lines <- .scenarioOutputPathLines(outputPaths)
  block <- cli::cli_format_method({
    cli::cli_div(theme = list(ul = list(`margin-left` = 2)))
    cli::cli_ul()
    cli::cli_li("Output Paths:")
    cli::cli_div(theme = list(ul = list(`margin-left` = 0)))
    cli::cli_ul()
    for (line in lines) {
      cli::cli_li("{line}")
    }
    cli::cli_end()
    cli::cli_end()
    cli::cli_end()
    cli::cli_end()
  })
  cat(block, sep = "\n")
  invisible(NULL)
}

# One display line per referenced output path, for `print.Scenario()`.
#
# `outputPaths` is the scenario's stored named character vector (names are
# `outputPaths` definition ids, values the literal paths). Referential
# integrity is lazy, so a value can be `NA` for an id with no matching
# definition; name that id instead of printing a bare `NA`, which would hide
# the dangling reference the cross-reference validator later reports.
#
# Returns one string per referenced path. A scenario with no output paths
# yields the house empty marker, so the block still renders a bullet instead of
# a bare `Output Paths:`, which would read as a section cut short.
#
# @keywords internal
# @noRd
.scenarioOutputPathLines <- function(outputPaths) {
  if (length(outputPaths) == 0L) {
    return("<empty vector>")
  }
  ids <- names(outputPaths) %||% rep("", length(outputPaths))
  lines <- vapply(
    seq_along(outputPaths),
    function(i) {
      value <- outputPaths[[i]]
      if (!is.na(value) && nzchar(value)) {
        return(value)
      }
      if (nzchar(ids[[i]])) {
        paste0(ids[[i]], " (unknown output path)")
      } else {
        "(unknown output path)"
      }
    },
    character(1)
  )
  lines
}

# Parse ----
#
# Internal: parse the JSON `scenarios` array into a named list of
# `Scenario` objects, keyed by scenario id.
#
# `scenariosData` is the raw `simplifyVector = FALSE` shape produced by
# `jsonlite::fromJSON()`: a list of plain named lists.
#
# This helper handles only what's needed at parse time: field copies,
# `simulationType` derivation from `population` presence,
# `simulationTime` string parsing, `steadyStateTime` unit conversion. The
# `outputPaths` id array is kept as ids, the stored form; the section accessor
# fills in the literal paths (`.fillScenarioOutputPaths()`).
#
# @keywords internal
# @noRd
.parseScenarios <- function(scenariosData) {
  if (is.null(scenariosData)) {
    return(list())
  }

  result <- list()
  for (entry in scenariosData) {
    # The scenario id is the filename stem; assert it is a usable scalar that
    # matches the file before anything else, so a file with no `id` (or one
    # disagreeing with its filename) aborts naming the file
    # rather than producing an opaque base-R index error or a dangling key.
    id <- .keyedTreeRecordId(entry, "id", "scenario")
    # Reject a malformed scalar field early, with a message naming the
    # scenario and field. A hand-edited file (e.g. the standard `jsonlite`
    # round-trip that turns `"population": null` into `{}`) otherwise
    # produces a non-scalar value that mis-derives `simulationType` and later
    # crashes validation with an opaque internal error that names nothing.
    .assertScalarScenarioField(entry, "individual")
    .assertScalarScenarioField(entry, "population")
    .assertScalarScenarioField(entry, "application")
    .assertScalarScenarioField(entry, "modelFile")
    # Backstop the per-field checks above with the generic empty-object guard,
    # so any other scalar field corrupted by the `null -> {}` round-trip (e.g.
    # `steadyStateTime: {}`) also fails fast instead of slipping through.
    .assertNoEmptyObjectFields(entry, "scenario")
    # Use `[[` rather than `$` throughout: list `$` does partial matching,
    # so `entry$simulationTime` would wrongly resolve to `simulationTimeUnit`
    # (and `steadyStateTime` to `steadyStateTimeUnit`) when only the unit is
    # declared.
    simulationTime <- NULL
    if (!is.null(entry[["simulationTime"]])) {
      simulationTime <- .parseSimulationTimeIntervals(entry[["simulationTime"]])
    }
    # Preserve a declared unit even when `simulationTime` is null, so a
    # standalone `simulationTimeUnit` round-trips instead of being dropped.
    simulationTimeUnit <- .simulationTimeUnitOrBase(
      simulationTime,
      entry[["simulationTimeUnit"]]
    )

    steadyStateTime <- .defaultSteadyStateTimeMinutes
    steadyStateTimeUnit <- NULL
    if (!is.null(entry[["steadyStateTime"]])) {
      if (is.null(entry[["steadyStateTimeUnit"]])) {
        cli::cli_abort(
          "Scenario {.val {id}} has {.field steadyStateTime} set \\
          but {.field steadyStateTimeUnit} is null. Please specify a unit \\
          (e.g. {.val min})."
        )
      }
      # Coerce to double before the unit conversion: `jsonlite::fromJSON`
      # reads a whole number (e.g. `1000`) as integer, and a same-unit
      # conversion preserves that integer type, so without this the parsed
      # record's `steadyStateTime` would be integer while a freshly built
      # scenario (default `1000`, a double) is double, breaking a round trip.
      steadyStateTime <- ospsuite::toBaseUnit(
        quantityOrDimension = ospsuite::ospDimensions$Time,
        values = as.double(entry[["steadyStateTime"]]),
        unit = entry[["steadyStateTimeUnit"]]
      )
      steadyStateTimeUnit <- entry[["steadyStateTimeUnit"]]
    }
    # A steady-state file that names no time has the default 1000 min. A unit
    # it names only labels that time, as a unit-only `setScenario()` change
    # does; with no unit, the time is labelled in minutes. A file with steady
    # state off and no time keeps no unit, so nothing new is written to it.
    if (isTRUE(entry[["steadyState"]]) && is.null(entry[["steadyStateTime"]])) {
      steadyStateTimeUnit <- entry[["steadyStateTimeUnit"]]
    }
    steadyStateTimeUnit <- .steadyStateTimeUnitOrBase(
      entry[["steadyState"]],
      steadyStateTime,
      steadyStateTimeUnit
    )

    # Collapse a repeated id to a single entry (first-seen order) so the same
    # output path is never resolved, run, or plotted twice; `unique()` keeps
    # the first occurrence. An absent key and an empty `outputPaths: []` both
    # collapse to NULL, matching the serializer's array-shape symmetry.
    scenarioOutputPaths <- unique(unlist(entry[["outputPaths"]]))

    result[[id]] <- Scenario(
      id = id,
      # Kept verbatim, like `solverSettings` below: a label that is not a single
      # string loads and is then reported by `validateProject()`.
      label = entry[["label"]],
      modelFile = entry[["modelFile"]],
      application = entry[["application"]],
      individual = entry[["individual"]],
      population = entry[["population"]],
      outputPaths = scenarioOutputPaths,
      steadyState = isTRUE(entry[["steadyState"]]),
      simulationTime = simulationTime,
      simulationTimeUnit = simulationTimeUnit,
      steadyStateTime = steadyStateTime,
      steadyStateTimeUnit = steadyStateTimeUnit,
      overwriteFormulasInSS = entry[["overwriteFormulasInSS"]] %||% FALSE,
      parameterSets = if (!is.null(entry[["parameterSets"]])) {
        unlist(entry[["parameterSets"]])
      },
      initialConditions = if (!is.null(entry[["initialConditions"]])) {
        unlist(entry[["initialConditions"]])
      },
      # Kept verbatim: which settings a scenario may name, and their types, are
      # checked by the validators, not here, so a hand-edited file loads and
      # then reports rather than aborting mid-parse.
      solverSettings = entry[["solverSettings"]]
    )
  }
  result
}

# Output paths: stored as ids, resolved on read ----
#
# A stored scenario holds only the ids of its output paths, as its definition
# file does. The literal path behind an id lives once, in the `outputPaths`
# section, so `setOutputPath()` and `addOutputPath(overwrite = TRUE)` reach
# every scenario that records the id without an update step. The section
# accessor (`project$definitions$scenarios`) fills in the paths on every read,
# so the printout, the build, the run, and user code all see the `id -> path`
# vector of the current definitions.

# Give each scenario's `outputPaths` its current literal paths, as a named
# vector of `id -> path`. Referential integrity is lazy: an id with no
# `outputPaths` definition (a hand-edited file, or a removed output path) keeps
# its name with an `NA` path, so it round-trips and the cross-reference
# validator (which checks `names(sc$outputPaths)`) flags it at
# validate/run/plot time. `outputPaths` is the section's named list of
# `id -> path`; ids are matched exactly.
#
# @keywords internal
# @noRd
.fillScenarioOutputPaths <- function(scenarios, outputPaths) {
  if (length(scenarios) == 0L) {
    return(scenarios)
  }
  lapply(scenarios, function(sc) {
    ids <- sc$outputPaths
    if (length(ids) > 0L) {
      paths <- vapply(
        match(ids, names(outputPaths)),
        function(i) if (is.na(i)) NA_character_ else outputPaths[[i]],
        character(1)
      )
      sc$outputPaths <- stats::setNames(paths, ids)
    }
    sc
  })
}

# Attach to each scenario the parameter sets its individual and its application
# name, so `print.Scenario()` can show every set applied to the simulation. They
# are an attribute and not a field: the scenario does not hold them. The id is
# kept with the sets so the print can tell when a copy read from the project was
# changed to another individual or application.
#
# @keywords internal
# @noRd
.attachReferencedParameterSets <- function(
  scenarios,
  individuals,
  applications
) {
  sections <- list(individual = individuals, application = applications)
  lapply(scenarios, function(sc) {
    referenced <- list()
    for (kind in names(sections)) {
      id <- sc[[kind]]
      if (.isNonEmptyString(id) && id %in% names(sections[[kind]])) {
        referenced[[kind]] <- list(
          id = id,
          parameterSets = unlist(sections[[kind]][[id]]$parameterSets)
        )
      }
    }
    # Cleared when nothing is found: `setScenario()` stores the record as it
    # read it, attribute included, and that one may be out of date by now.
    attr(sc, "referencedParameterSets") <- if (length(referenced) > 0L) {
      referenced
    }
    sc
  })
}

# Reduce each scenario's `outputPaths` to the stored form, the ids alone. A
# record read through the section accessor carries the resolved `id -> path`
# vector, whose names are the ids; a record taken from the stored section
# already holds the bare ids and is kept as it is.
#
# @keywords internal
# @noRd
.storeScenarioOutputPathIds <- function(scenarios) {
  if (length(scenarios) == 0L) {
    return(scenarios)
  }
  lapply(scenarios, function(sc) {
    ids <- names(sc$outputPaths)
    if (!is.null(ids)) {
      sc$outputPaths <- ids
    }
    sc
  })
}

# Assert that a scenario JSON field, when present, is a length-1 string (or
# `NULL`/absent). Catches a hand-edited file that turned a scalar field into
# an object/array (e.g. `"population": null` round-tripped to `{}`), which
# would otherwise mis-derive `simulationType` and crash validation with an
# opaque internal error. The message names the scenario and the field so the
# user can find the offending file (`definitions/scenarios/<name>.json`).
#
# @keywords internal
# @noRd
.assertScalarScenarioField <- function(entry, field) {
  value <- entry[[field]]
  if (is.null(value)) {
    return(invisible(NULL))
  }
  if (!is.character(value) || length(value) != 1L) {
    name <- entry[["id"]] %||% "<unnamed>"
    cli::cli_abort(c(
      "Scenario {.val {name}} has an invalid {.field {field}}.",
      "i" = "Expected a single string or {.code null}; check \\
      {.file definitions/scenarios/{name}.json}.",
      "i" = "A hand-edit that turned {.code \"{field}\": null} into an empty \\
      object {.code {{}}} is the usual cause."
    ))
  }
  invisible(NULL)
}

# Section validation adapters ----
#
# Registered in `.validationAdapters` (R/validation.R) and called by
# `.runProjectValidation()`. Each pulls the right slice of the project
# and delegates to a section-local `.validate*` helper. They only run
# when `validateProject()` (or a targeted `.ensureValid`) is called;
# they do not run during parsing or simulation.

#' @keywords internal
#' @noRd
.scenariosValidatorAdapter <- function(project) {
  .validateScenarios(
    project$definitions$scenarios,
    project$paths$simulationsFolder,
    project$paths$populationsFolder,
    project$definitions$populations,
    unsavedPopulationIds = Filter(
      function(id) !is.null(project$getPendingPopulationPath(id)),
      names(project$definitions$populations)
    )
  )
}

#' @keywords internal
#' @noRd
.applicationsValidatorAdapter <- function(project) {
  .validateApplications(project$definitions$applications)
}

#' Validate the `scenarios` section of a Project
#'
#' Per-entry checks: `modelFile` is set and non-empty, resolves on disk
#' (warning), `simulationType` is one of the supported values, population-typed
#' scenarios declare a `population`, and a scenario the runtime would read from
#' a csv file has that file on disk (warning).
#'
#' Cross-section reference checks (individual, parameterSets, application, …)
#' live in `.validateCrossReferences()`.
#'
#' @param scenarios Named list of `Scenario` objects from `scenarios`
#'   definitions.
#' @param simulationsFolder Character. Absolute path to the project's
#'   simulations folder, used to resolve relative `modelFile` paths. May be
#'   `NULL`.
#' @param populationsFolder Character. Absolute path to the project's
#'   populations folder, used to resolve the csv file of a csv population. May
#'   be `NULL`.
#' @param populations Named list from `populations` definitions. Read only for
#'   the `file` of a csv population. Whether the referenced population exists at
#'   all is `.validateCrossReferences()`'s check, not this one.
#' @param unsavedPopulationIds Ids of the population objects `saveProject()` has
#'   not written yet. A scenario runs with the object, so its file is not
#'   checked.
#' @return validationResult.
#' @keywords internal
#' @noRd
.validateScenarios <- function(
  scenarios,
  simulationsFolder = NULL,
  populationsFolder = NULL,
  populations = NULL,
  unsavedPopulationIds = character()
) {
  result <- validationResult$new()

  if (is.null(scenarios) || length(scenarios) == 0) {
    result$addWarning("Data", "No scenarios defined")
    return(result)
  }

  for (name in names(scenarios)) {
    sc <- scenarios[[name]]

    if (is.null(sc$modelFile) || sc$modelFile == "") {
      result$addCriticalError(
        "Missing Fields",
        paste0("Scenario '", name, "' has no modelFile"),
        definitions = .definitionsOf("scenarios", name)
      )
    } else if (!is.null(simulationsFolder)) {
      # A relative `modelFile` that escapes the simulations folder is a
      # critical error here, matching the abort `.prepareScenario()` raises at
      # run time, so `validateProject()` does not give false assurance on a
      # path the runtime would reject. An absolute `modelFile` is used verbatim
      # at run time (no containment), so it is not checked here either.
      if (
        !fs::is_absolute_path(sc$modelFile) &&
          .pathEscapesRoot(sc$modelFile, simulationsFolder)
      ) {
        result$addCriticalError(
          "Path Containment",
          paste0(
            "Scenario '",
            name,
            "' references a modelFile outside the project folder: ",
            sc$modelFile
          ),
          definitions = .definitionsOf("scenarios", name)
        )
      } else {
        modelFilePath <- file.path(simulationsFolder, sc$modelFile)
        if (!file.exists(modelFilePath)) {
          result$addWarning(
            "File Not Found",
            paste0(
              "Scenario '",
              name,
              "' references non-existent modelFile: ",
              sc$modelFile
            )
          )
        }
      }
    }

    simType <- sc$simulationType %||% ""
    if (!simType %in% c("Individual", "Population")) {
      result$addCriticalError(
        "Validation",
        paste0(
          "Scenario '",
          name,
          "' has invalid simulationType '",
          simType,
          "'"
        ),
        definitions = .definitionsOf("scenarios", name)
      )
    }

    # `.parseScenarios` already rejects a non-scalar `population` on load, so
    # `sc$population` is a length-1 string or `NULL` here. Use a scalar-safe
    # emptiness test so a stray non-scalar value can never make the `&&`
    # operand `NA` and crash with an opaque internal error.
    hasPopulationId <- !is.null(sc$population) &&
      length(sc$population) == 1L &&
      !is.na(sc$population) &&
      nzchar(sc$population)

    if (simType == "Population" && !hasPopulationId) {
      result$addCriticalError(
        "Missing Fields",
        paste0("Population scenario '", name, "' has no population"),
        definitions = .definitionsOf("scenarios", name)
      )
    }

    if (simType != "Population" && hasPopulationId) {
      result$addWarning(
        "Validation",
        paste0(
          "Scenario '",
          name,
          "' has a population but simulationType is '",
          simType,
          "'; it will load as a Population scenario on the next reload."
        )
      )
    }

    # The csv file of a csv population is an input of the scenario that uses it.
    # Graded like a missing `modelFile`: a warning, since the project still
    # parses and one absent input file should not block every scenario. An entry
    # with no usable `file` is reported by `.validatePopulations()`.
    if (hasPopulationId && !sc$population %in% unsavedPopulationIds) {
      popData <- populations[[sc$population]]
      fileName <- popData$file
      if (
        identical(popData$type, "csv") &&
          .isNonEmptyString(fileName) &&
          !is.null(populationsFolder)
      ) {
        if (.pathEscapesRoot(fileName, populationsFolder)) {
          result$addCriticalError(
            "Path Containment",
            paste0(
              "Scenario '",
              name,
              "' reads a population file outside the project folder: ",
              fileName
            ),
            definitions = .definitionsOf("scenarios", name)
          )
        } else if (
          !file.exists(.resolveProjectPath(
            fileName,
            populationsFolder,
            "population"
          ))
        ) {
          result$addWarning(
            "File Not Found",
            paste0(
              "Scenario '",
              name,
              "' reads population '",
              sc$population,
              "' from a non-existent csv file: ",
              fileName
            )
          )
        }
      }
    }

    # A label is free text, but one non-empty string: a hand-edited file can
    # hold `""`, a number or an array instead.
    if (!is.null(sc$label) && !.isNonEmptyString(sc$label)) {
      result$addCriticalError(
        "Validation",
        paste0(
          "Scenario '",
          name,
          "' has a label that is not a single non-empty string"
        ),
        definitions = .definitionsOf("scenarios", name)
      )
    }

    # An unsound `solverSettings` block reaches here only from a hand-edited
    # definition file; both authoring doors reject one. Report it now rather
    # than letting the solver take a truncated or negative value in silence.
    for (problem in .checkSolverSettings(sc$solverSettings)) {
      result$addCriticalError(
        "Validation",
        paste0("Scenario '", name, "': ", problem),
        definitions = .definitionsOf("scenarios", name)
      )
    }
  }

  result
}

#' Structural fail-fast validation for one scenario, run on every edit
#'
#' Checks a single scenario's own shape (independent of cross-references)
#' before it enters the section: it must be a `Scenario`
#' record, carry a name that is a safe single path segment and matches the
#' list key it is stored under, carry a non-empty `modelFile`, and declare
#' a supported `simulationType`. Referential checks (does `individual` /
#' `outputPaths` / ... resolve) stay lazy and live in
#' `.validateCrossReferences()`; they are not enforced here so a project
#' can pass through a transiently-inconsistent graph during editing.
#'
#' Aborts on the first structural problem so a malformed scenario never
#' lands on disk.
#'
#' @param sc A `Scenario` record.
#' @param name The scenario's key (the authoritative id; the definition file
#'   is named after it).
#' @keywords internal
#' @noRd
.validateScenarioStructure <- function(sc, name) {
  if (!inherits(sc, "Scenario")) {
    cli::cli_abort(
      "Scenario {.val {name}} must be a {.cls Scenario} record."
    )
  }
  # The list key is the authoritative scenario id: it names the definition file
  # and is what removal, cross-reference validation, and `names()` key off.
  # The authoring API (`addScenario()` / `setScenario()`) canonicalizes the
  # id before it reaches here, so the key is already safe. This structural
  # backstop still rejects any key that is not already canonical (mixed case, a
  # forbidden character, ...) and points the user at the canonical form, so a
  # non-canonical key reaching the write path (the section accessor is
  # read-only, so only an internal `.setSection()` write can) is caught here.
  # This subsumes the old case-insensitive-collision guard: two keys differing
  # only in case cannot both be canonical, so they can never both reach the
  # tree.
  canonical <- .silentlyCanonicalized(.canonicalizeId(name))
  if (!identical(name, canonical)) {
    cli::cli_abort(c(
      "Scenario id {.val {name}} is not a canonical definition-file id.",
      "i" = "Use {.code addScenario(project, {.val {name}}, ...)}, which \\
      canonicalizes it to {.val {canonical}}, or store the scenario under \\
      the key {.val {canonical}}."
    ))
  }
  # The record's own `id` must agree with the key it is stored
  # under, or the serialized JSON (`id = sc$id`) would contradict
  # the filename and the cross-reference key.
  if (!identical(sc$id, name)) {
    cli::cli_abort(c(
      "Scenario {.field id} {.val {sc$id}} does not match \\
      the key {.val {name}} it is stored under.",
      "i" = "Store a scenario under a key equal to its {.field id}."
    ))
  }
  if (
    is.null(sc$modelFile) ||
      !is.character(sc$modelFile) ||
      length(sc$modelFile) != 1L ||
      is.na(sc$modelFile) ||
      !nzchar(sc$modelFile)
  ) {
    cli::cli_abort(
      "Scenario {.val {name}} has no {.field modelFile}; \\
      it must be a non-empty string."
    )
  }
  simType <- sc$simulationType %||% ""
  if (!simType %in% c("Individual", "Population")) {
    cli::cli_abort(
      "Scenario {.val {name}} has invalid {.field simulationType} \\
      {.val {simType}}; expected {.val Individual} or {.val Population}."
    )
  }
  # Structural validation must be a true superset of what the serializer
  # (`.scenarioToJson`) requires: a record that passes here must always
  # serialize. The two checks below mirror the serializer's own aborts so a
  # write-through never validates a scenario the writer then chokes on.
  if (isTRUE(sc$steadyState) && is.null(sc$steadyStateTimeUnit)) {
    cli::cli_abort(c(
      "Scenario {.val {name}} has {.field steadyState}=TRUE but \\
      {.field steadyStateTimeUnit} is NULL.",
      "i" = "Set {.field steadyStateTimeUnit} (e.g. {.val min}) so the \\
      steady-state time can round-trip."
    ))
  }
  if (!is.null(sc$outputPaths)) {
    pathIds <- names(sc$outputPaths)
    if (
      !is.character(sc$outputPaths) ||
        is.null(pathIds) ||
        any(pathIds == "")
    ) {
      cli::cli_abort(c(
        "Scenario {.val {name}} has {.field outputPaths} without ids.",
        "i" = "Expected a named character vector: id-as-name, \\
        literal-path-as-value."
      ))
    }
  }
  # The scalar reference fields the serializer emits verbatim
  # (`.scenarioToJson`) must be a length-1 scalar when present, or a wrong-typed
  # value (e.g. `individual <- list(...)`) would silently serialize to a
  # malformed definition file the parser then rejects on the next load. NULL is
  # the only "no reference" value (an Individual scenario has no population; a
  # scenario may have no application): an `NA` would reach the lookups, which
  # skip only NULL.
  for (field in c("individual", "population", "application")) {
    val <- sc[[field]]
    okScalar <- is.null(val) ||
      (is.character(val) && length(val) == 1L && !is.na(val))
    if (!okScalar) {
      cli::cli_abort(
        "Scenario {.val {name}} field {.field {field}} must be a single \\
        string (or NULL), not {.obj_type_friendly {val}}."
      )
    }
  }
  # The section accessor is read-only, so the only way a record reaches this
  # write-through backstop is an authoring function (which sets only known
  # fields) or an internal `.setSection()` call. Reject any field the
  # serializer does not know, so a typo'd or stale field cannot be silently
  # dropped on write and then be absent on the next load. `simulationType` is
  # the derived discriminant validated above. The allowed set is exactly the
  # `Scenario` record shape, `.scenarioFieldNames`.
  knownScenarioFields <- .scenarioFieldNames
  unknown <- setdiff(names(sc), knownScenarioFields)
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "Scenario {.val {name}} has unknown field{?s} {.field {unknown}}.",
      "i" = "Allowed fields: {.field {knownScenarioFields}}."
    ))
  }
  invisible(NULL)
}

#' Validate the `applications` section of a Project
#'
#' The applications section is currently a thin wrapper around its
#' `parameterSets` references, all of which are checked in
#' `.validateCrossReferences()`. This adapter exists so that the
#' canonical section list still resolves to a working validator (and so
#' that future shape checks have an obvious home).
#'
#' @param applications Named list from `applications` definitions.
#' @return validationResult.
#' @keywords internal
#' @noRd
.validateApplications <- function(applications) {
  result <- validationResult$new()
  if (is.null(applications) || length(applications) == 0) {
    result$addWarning("Data", "No applications defined")
  }
  result
}

#' Run a set of scenarios from a `Project`.
#'
#' @description Loads simulations, applies parameters, runs the
#'   simulations, and collects results for one or more scenarios
#'   defined on a parsed [Project]. The project must already have been
#'   loaded with [loadProject()].
#'
#' @param project A [Project] object loaded from a `Project.json` file.
#' @param scenarios Optional character vector of scenario ids to use. `NULL`
#'   (default) uses all scenarios in the project. An id the project does not
#'   define stops the call, or is skipped with a warning under
#'   `stopIfFails = FALSE`.
#' @param customParams A list with vectors `paths`, `values`, and
#'   `units`, applied to every selected scenario after all its parameter
#'   sets. `values` and `units` have one element per path, or one element
#'   that is used for every path. Any other length stops with an error.
#' @param simulationRunOptions How this run is executed: an
#'   [SimulationRunOptions](https://www.open-systems-pharmacology.org/OSPSuite-R/reference/SimulationRunOptions.html)
#'   object setting `numberOfCores` and `showProgress`, for example
#'   `ospsuite::SimulationRunOptions$new(numberOfCores = 8)`. `NULL` (default)
#'   uses the `ospsuite` defaults. This is not project data, so a project file
#'   never supplies it.
#' @param solverSettings How the solver behaves, as a named list of
#'   [SolverSettings](https://www.open-systems-pharmacology.org/OSPSuite-R/reference/SolverSettings.html)
#'   values: any of `absTol`, `relTol`, `h0`, `hMin`, `hMax`, `mxStep`,
#'   `useJacobian` and `checkForNegativeValues`, for example
#'   `list(relTol = 1e-6)`.
#'   A setting given here wins over the project's `defaultSolverSettings` and
#'   over each scenario's own `solverSettings`. A setting you leave out keeps
#'   whichever of those applies, or the value stored in the model file where
#'   neither gives one. `NULL` (default) leaves every setting to those two.
#' @param stopIfParameterNotFound Logical. If `TRUE` (default), a scenario
#'   whose model does not have a path it sets fails to build; `stopIfFails`
#'   decides whether that stops the call or skips the scenario. Set to `FALSE`
#'   to skip such paths and apply the others.
#' @param stopIfFails Logical. If `TRUE` (default), the call stops when:
#'   - a scenario requested in `scenarios` is not defined in the project;
#'   - a requested scenario, or a definition it uses, has a critical error;
#'   - a scenario fails to build, for example because its model does not have
#'     a parameter path and `stopIfParameterNotFound` is `TRUE`;
#'   - the simulation of a scenario produced no results.
#'
#'   If `FALSE`, the other scenarios are run, and a warning names each
#'   scenario that is skipped.
#'
#' @returns A named list keyed by scenario id. Each entry is a list
#'   with `simulation` (the initialized [ospsuite::Simulation]),
#'   `results` ([ospsuite::SimulationResults]), `outputValues` (the
#'   computed output values), and `population` (an [ospsuite::Population] for
#'   population scenarios, or `NULL` for individual scenarios).
#'
#'   Under `stopIfFails = FALSE`, a scenario the project does not define gets
#'   no entry. A scenario that was not built has `simulation`, `results`,
#'   `outputValues` and `population` all `NULL`. A scenario that was built but
#'   produced no results keeps its `simulation`, and its `results` and
#'   `outputValues` are `NULL`.
#'
#' @seealso [buildSimulations()] to obtain the parameterized simulations
#'   without running them.
#'
#' @export
runScenarios <- function(
  project,
  scenarios = NULL,
  customParams = NULL,
  simulationRunOptions = NULL,
  solverSettings = NULL,
  stopIfParameterNotFound = TRUE,
  stopIfFails = TRUE
) {
  if (!inherits(project, "Project")) {
    cli::cli_abort(
      "{.arg project} must be a {.cls Project} \
                    (see {.fn loadProject})."
    )
  }
  .runScenariosFromProject(
    project = project,
    scenarioNames = scenarios,
    customParams = customParams,
    simulationRunOptions = simulationRunOptions,
    solverSettings = solverSettings,
    stopIfParameterNotFound = stopIfParameterNotFound,
    stopIfFails = stopIfFails
  )
}

#' Build the simulations for a set of scenarios without running them
#'
#' @description Loads and fully parameterizes (but does not run) the
#'   [ospsuite::Simulation] (and, for a population scenario, the
#'   [ospsuite::Population]) for one or more scenarios defined on a parsed
#'   [Project]. Use this to inspect or modify a simulation before running
#'   it yourself, to save the configured simulation to PKML, or to hand it
#'   to another OSP-suite routine. To simulate and collect results in one
#'   step, use [runScenarios()].
#'
#' @inheritParams runScenarios
#' @param simulationRunOptions How the steady-state pre-solve is executed, for
#'   a scenario with `steadyState` set. Takes the same form as in
#'   [runScenarios()]. The simulations returned here are not run, so it has no
#'   other effect.
#' @param stopIfFails Logical. If `TRUE` (default), the call stops when:
#'   - a scenario requested in `scenarios` is not defined in the project;
#'   - a requested scenario, or a definition it uses, has a critical error;
#'   - a scenario fails to build, for example because its model does not have
#'     a parameter path and `stopIfParameterNotFound` is `TRUE`.
#'
#'   If `FALSE`, the other scenarios are built, and a warning names each
#'   scenario that is skipped.
#'
#' @returns A named list keyed by scenario id. Each entry is a list
#'   with `simulation` (the initialized, not-yet-run
#'   [ospsuite::Simulation]) and `population` (an [ospsuite::Population]
#'   for population scenarios, or `NULL` for individual scenarios). Pass the
#'   result to [ospsuite::runSimulations()], or inspect and edit the
#'   `Simulation` first.
#'
#'   Under `stopIfFails = FALSE`, a scenario the project does not define gets
#'   no entry. A scenario that was not built has the entry `NULL`.
#'
#' @seealso [runScenarios()] to build and run in one step.
#'
#' @export
buildSimulations <- function(
  project,
  scenarios = NULL,
  customParams = NULL,
  simulationRunOptions = NULL,
  solverSettings = NULL,
  stopIfParameterNotFound = TRUE,
  stopIfFails = TRUE
) {
  if (!inherits(project, "Project")) {
    cli::cli_abort(
      "{.arg project} must be a {.cls Project} \
                    (see {.fn loadProject})."
    )
  }
  .buildSimulationsFromProject(
    project = project,
    scenarioNames = scenarios,
    customParams = customParams,
    simulationRunOptions = simulationRunOptions,
    solverSettings = solverSettings,
    stopIfParameterNotFound = stopIfParameterNotFound,
    stopIfFails = stopIfFails
  )
}

# Public CRUD: scenarios ----

#' Add a scenario to a Project
#'
#' @param project A `Project` object.
#' @param id Character, the id of the new scenario.
#' @param modelFile Character, name of the `.pkml` model file (relative to model
#'   folder).
#' @param individual Character scalar or `NULL` (default). Id of an individual
#'   from the project's `individuals` definitions.
#' @param population Character scalar or `NULL` (default). Id of a population
#'   from the project's `populations` definitions.
#' @param application Character scalar or `NULL` (default). Id of an application
#'   protocol from the project's `applications` definitions.
#' @param parameterSets The ids of the scenario's parameter sets, as a
#'   character vector. `NULL` (default), `character(0)` and an empty list all
#'   mean none.
#' @param initialConditions The ids of the scenario's initial-condition sets,
#'   from the project's `initialConditions` definitions.
#' @param outputPaths The ids of the scenario's output paths, from the project's
#'   `outputPaths` definitions.
#' @param simulationTime The simulation time grid, or `NULL` (default) to keep
#'   the one the model file carries. One interval is a length-3 numeric vector
#'   `c(start, end, resolution)` or the same grid written as a string,
#'   `"start, end, resolution"`. Several intervals go in one string,
#'   `"start, end, resolution; start, end, resolution"`, or in a list of
#'   length-3 numeric vectors, which is the shape a scenario's parsed
#'   `simulationTime` carries.
#' @param simulationTimeUnit A time unit. The unit of `simulationTime`. Default
#'   `"min"`. See the section on time units.
#' @param steadyState `TRUE` or `FALSE`. Whether the scenario is first brought
#'   to steady state. Default `FALSE`.
#' @param steadyStateTime A single number. How long the steady-state run lasts,
#'   in `steadyStateTimeUnit`. Default `1000`. It cannot be negative, and with
#'   `steadyState = TRUE` it must be greater than 0.
#' @param steadyStateTimeUnit A time unit. The unit of `steadyStateTime`.
#'   Default `"min"`. See the section on time units.
#' @param overwriteFormulasInSS `TRUE` or `FALSE`. Whether molecules and
#'   parameters whose start value is a formula get their steady-state value
#'   instead. Default `FALSE`: they keep the formula.
#' @param solverSettings How the solver behaves, as a named list of
#'   [SolverSettings](https://www.open-systems-pharmacology.org/OSPSuite-R/reference/SolverSettings.html)
#'   values: any of `absTol`, `relTol`, `h0`, `hMin`, `hMax`, `mxStep`,
#'   `useJacobian` and `checkForNegativeValues`, for example
#'   `list(relTol = 1e-6)`. A setting given here wins over the project's
#'   `defaultSolverSettings`. A setting you leave out keeps the project's value,
#'   or the value stored in the model file where the project gives none. `NULL`
#'   (default) leaves every setting to those two.
#' @param label Character scalar or `NULL` (default). A free-text name for the
#'   scenario.
#' @param overwrite Logical scalar. `FALSE` (default): an id that already exists
#'   stops with an error. `TRUE`: the existing scenario is replaced.
#'
#' @section Time units:
#'   `simulationTimeUnit` and `steadyStateTimeUnit` take a time unit that OSPS
#'   knows, such as `"min"`, `"h"` or `"day(s)"`. Anything else stops with an
#'   error.
#'
#'   A scenario with a `simulationTime` always has a `simulationTimeUnit`, and a
#'   scenario with `steadyState = TRUE` or a steady-state time other than 1000
#'   min always has a `steadyStateTimeUnit`. Where that unit would be missing,
#'   also because you pass `NULL`, it is `"min"`.
#'
#'   [setScenario()] describes what changes when you give a scenario another
#'   unit.
#'
#' @returns The `project` object, invisibly.
#' @export
#' @family scenario
addScenario <- function(
  project,
  id,
  modelFile,
  individual = NULL,
  population = NULL,
  application = NULL,
  parameterSets = NULL,
  initialConditions = NULL,
  outputPaths = NULL,
  simulationTime = NULL,
  simulationTimeUnit = "min",
  steadyState = FALSE,
  steadyStateTime = 1000,
  steadyStateTimeUnit = "min",
  overwriteFormulasInSS = FALSE,
  solverSettings = NULL,
  label = NULL,
  overwrite = FALSE
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addScenario(
    id = id,
    modelFile = modelFile,
    individual = individual,
    population = population,
    application = application,
    parameterSets = parameterSets,
    initialConditions = initialConditions,
    outputPaths = outputPaths,
    simulationTime = simulationTime,
    simulationTimeUnit = simulationTimeUnit,
    steadyState = steadyState,
    steadyStateTime = steadyStateTime,
    steadyStateTimeUnit = steadyStateTimeUnit,
    overwriteFormulasInSS = overwriteFormulasInSS,
    solverSettings = solverSettings,
    label = label,
    overwrite = overwrite
  )
}

# Implementation behind `project$addScenario()` / `addScenario()`. Receives the
# project's own `self` / `private` from the calling method, so it reaches the
# section seam directly through `private$` without any accessor.
#
# @keywords internal
# @noRd
.addScenario_impl <- function(
  self,
  private,
  id,
  modelFile,
  individual = NULL,
  population = NULL,
  application = NULL,
  parameterSets = NULL,
  initialConditions = NULL,
  outputPaths = NULL,
  simulationTime = NULL,
  simulationTimeUnit = "min",
  steadyState = FALSE,
  steadyStateTime = 1000,
  steadyStateTimeUnit = "min",
  overwriteFormulasInSS = FALSE,
  solverSettings = NULL,
  label = NULL,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  overwrite <- .validateOverwriteFlag(overwrite)
  .assertScenarioIdNotRecord(id)
  .assertSingleId(id, "addScenario", "scenario")
  id <- .canonicalizeId(id)
  simulationTime <- .asSimulationTimeString(simulationTime)

  fields <- list(
    modelFile = modelFile,
    label = label,
    individual = individual,
    population = population,
    application = application,
    simulationTime = simulationTime,
    simulationTimeUnit = simulationTimeUnit,
    steadyState = steadyState,
    steadyStateTime = steadyStateTime,
    steadyStateTimeUnit = steadyStateTimeUnit,
    overwriteFormulasInSS = overwriteFormulasInSS,
    parameterSets = parameterSets,
    initialConditions = initialConditions,
    outputPaths = outputPaths,
    solverSettings = solverSettings
  )
  fields <- .assertSingleValueFields(
    fields,
    except = .scenarioSeveralValueFields,
    keepNames = "solverSettings"
  )

  .assertNoOverwriteClash(
    id,
    names(self$definitions$scenarios),
    "scenario",
    overwrite
  )
  scenario <- .buildScenarioEntry(self, id, fields, call = .call)

  scenarios <- private$.getSection("scenarios") %||% list()
  scenarios[[id]] <- scenario
  private$.setSection("scenarios", scenarios)
  invisible(self)
}

# The base unit of time, which a scenario time given without a unit is read in.
#
# @keywords internal
# @noRd
.baseTimeUnit <- "min"

# The unit of a scenario's simulation time. A scenario with a `simulationTime`
# always has one: with none declared, or with one given as `NULL`, it is the
# base unit, and the numbers of the time grid stay as they are. A scenario
# without a `simulationTime` keeps the unit it has, or none.
#
# @keywords internal
# @noRd
.simulationTimeUnitOrBase <- function(simulationTime, unit) {
  if (is.null(simulationTime)) unit else unit %||% .baseTimeUnit
}

# The steady-state time, in minutes, of a scenario whose definition file names
# no steady-state time.
#
# @keywords internal
# @noRd
.defaultSteadyStateTimeMinutes <- 1000

# A steady-state time given in `unit`, in minutes, the unit `steadyStateTime`
# is stored in. A time given without a unit is already in minutes. The time is
# made a double first, because a conversion from minutes to minutes keeps the
# type: a whole number such as `120L` is stored as the loader reads it back.
#
# @keywords internal
# @noRd
.steadyStateTimeInMinutes <- function(time, unit) {
  time <- as.double(time)
  if (is.null(unit)) {
    return(time)
  }
  ospsuite::toBaseUnit(
    quantityOrDimension = ospsuite::ospDimensions$Time,
    values = time,
    unit = unit
  )
}

# The unit of a scenario's steady-state time. A steady-state scenario always
# has one, and so does a scenario whose steady-state time (`time`, in minutes)
# is not the default 1000 min, since its definition file stores no time without
# a unit. With none declared, or with one given as `NULL`, it is `"min"`, the
# base unit of time and the unit `steadyStateTime` is stored in. Any other
# scenario keeps the unit it has; with none, its file gets no steady-state time.
# The time is compared with a tolerance: 1000 min written to a file in another
# unit is read back with a rounding error.
#
# @keywords internal
# @noRd
.steadyStateTimeUnitOrBase <- function(steadyState, time, unit) {
  needsUnit <- isTRUE(steadyState) ||
    !isTRUE(all.equal(time, .defaultSteadyStateTimeMinutes))
  if (needsUnit && is.null(unit)) .baseTimeUnit else unit
}

# The problem line for a `unit` that is not a time unit OSPS knows, naming the
# field it belongs to (`simulationTimeUnit` or `steadyStateTimeUnit`); none when
# the unit is fine. A `NULL` unit is no problem: `.simulationTimeUnitOrBase()`
# and `.steadyStateTimeUnitOrBase()` fill it in where one is needed.
#
# @keywords internal
# @noRd
.timeUnitProblems <- function(unit, field) {
  # `hasUnit()` matches the unit whatever its letter case, as the unit
  # conversion does, and fails on a value that is not a string, so the string
  # check comes first.
  isTimeUnit <- is.null(unit) ||
    (.isNonEmptyString(unit) &&
      ospsuite::hasUnit(unit, ospsuite::ospDimensions$Time))
  if (isTimeUnit) {
    character()
  } else {
    messages$scenarioTimeUnitUnknown(field, unit)
  }
}

# The problem lines for steady-state values a scenario cannot be simulated
# with: a flag that is not `TRUE` or `FALSE`, a unit that is not a time unit, or
# a time that is not one finite number, is negative, or is not greater than 0
# with steady state on. Only the fields present in `fields` are checked, so it
# serves a whole scenario as well as the fields one call changes. Fields are
# read with `[[`, which never partially matches.
#
# @keywords internal
# @noRd
.steadyStateValueProblems <- function(fields) {
  present <- names(fields)
  problems <- character()
  if ("steadyState" %in% present && !rlang::is_bool(fields[["steadyState"]])) {
    problems <- c(problems, messages$scenarioFieldNotFlag("steadyState"))
  }
  if ("steadyStateTime" %in% present) {
    time <- fields[["steadyStateTime"]]
    # Stricter than `.isInvalidNumericField()`: a scenario's time is never "not
    # set", so `NA` and a number written as a string are refused too.
    if (!(is.numeric(time) && length(time) == 1L && is.finite(time))) {
      problems <- c(problems, messages$scenarioSteadyStateTimeNotNumber())
    } else if (time <= 0 && isTRUE(fields[["steadyState"]])) {
      problems <- c(problems, messages$scenarioSteadyStateTimeNotPositive())
    } else if (time < 0) {
      problems <- c(problems, messages$scenarioSteadyStateTimeNegative())
    }
  }
  problems <- c(
    problems,
    .timeUnitProblems(fields[["steadyStateTimeUnit"]], "steadyStateTimeUnit")
  )
  if (
    "overwriteFormulasInSS" %in%
      present &&
      !rlang::is_bool(fields[["overwriteFormulasInSS"]])
  ) {
    problems <- c(
      problems,
      messages$scenarioFieldNotFlag("overwriteFormulasInSS")
    )
  }
  problems
}

# Build one `Scenario` record from its id and field list, running the
# foreign-key and structural checks of `addScenario()`. Aborts naming the
# scenario on a problem. `call` attributes the abort to the public caller.
#
# @keywords internal
# @noRd
.buildScenarioEntry <- function(
  project,
  id,
  fields,
  call = rlang::caller_env()
) {
  modelFile <- fields$modelFile

  # Canonicalize the foreign-key references the moment they enter the API, so a
  # definition and any later reference made from the same typed string land on
  # the same canonical id.
  individual <- .canonicalizeIdRef(fields$individual)
  population <- .canonicalizeIdRef(fields$population)
  application <- .canonicalizeIdRef(fields$application)
  parameterSets <- .canonicalizeVectorIdRef(fields$parameterSets)
  initialConditions <- .canonicalizeVectorIdRef(fields$initialConditions)
  outputPaths <- .canonicalizeVectorIdRef(fields$outputPaths)
  # Collapse a repeated id (first-seen order) so the same output path is never
  # resolved, run, or plotted twice. A repeat is not an error, just redundant.
  if (!is.null(outputPaths)) {
    outputPaths <- unique(outputPaths)
  }

  errors <- .scenarioEntryProblems(
    project,
    list(
      modelFile = modelFile,
      label = fields$label,
      individual = individual,
      population = population,
      application = application,
      parameterSets = parameterSets,
      initialConditions = initialConditions,
      outputPaths = outputPaths,
      solverSettings = fields$solverSettings,
      simulationTimeUnit = fields$simulationTimeUnit,
      steadyState = fields$steadyState,
      steadyStateTime = fields$steadyStateTime,
      steadyStateTimeUnit = fields$steadyStateTimeUnit,
      overwriteFormulasInSS = fields$overwriteFormulasInSS
    )
  )

  if (length(errors) > 0L) {
    cli::cli_abort(
      c(
        "Cannot add scenario {.val {id}}:",
        stats::setNames(errors, rep("x", length(errors)))
      ),
      call = call
    )
  }

  # The field contract stores steadyStateTime in the base unit (minutes), so a
  # non-minute unit round-trips (the serializer converts back to
  # steadyStateTimeUnit).
  steadyStateTime <- .steadyStateTimeInMinutes(
    fields$steadyStateTime,
    fields$steadyStateTimeUnit
  )
  steadyStateTimeUnit <- .steadyStateTimeUnitOrBase(
    fields$steadyState,
    steadyStateTime,
    fields$steadyStateTimeUnit
  )
  simulationTime <- .parseSimulationTimeIntervals(fields$simulationTime)
  Scenario(
    id = id,
    label = fields$label,
    modelFile = modelFile,
    application = application,
    individual = individual,
    population = population,
    outputPaths = outputPaths,
    steadyState = fields$steadyState,
    simulationTime = simulationTime,
    simulationTimeUnit = .simulationTimeUnitOrBase(
      simulationTime,
      fields$simulationTimeUnit
    ),
    steadyStateTime = steadyStateTime,
    steadyStateTimeUnit = steadyStateTimeUnit,
    overwriteFormulasInSS = fields$overwriteFormulasInSS,
    parameterSets = parameterSets,
    initialConditions = initialConditions,
    solverSettings = fields$solverSettings
  )
}

# The problems `addScenario()` reports for a scenario's fields, one string
# each: a missing model file, a label that is not one string, a reference with
# no definition in `project`, unsound solver settings, a simulation time unit
# that is not a time unit, and a steady-state value the scenario cannot be
# simulated with. The references in `fields` must already be canonical. Fields
# are read with `[[`, which never partially matches.
#
# @keywords internal
# @noRd
.scenarioEntryProblems <- function(project, fields) {
  errors <- character()
  if (!.isNonEmptyString(fields[["modelFile"]])) {
    errors <- c(errors, messages$scenarioModelFileMissing())
  }
  label <- fields[["label"]]
  if (!is.null(label) && !.isNonEmptyString(label)) {
    errors <- c(errors, messages$scenarioLabelNotString())
  }
  c(
    errors,
    .checkScalarScenarioFK(
      fields[["individual"]],
      "individual",
      project$definitions$individuals,
      "individuals"
    ),
    .checkScalarScenarioFK(
      fields[["population"]],
      "population",
      project$definitions$populations,
      "populations"
    ),
    .checkScalarScenarioFK(
      fields[["application"]],
      "application",
      project$definitions$applications,
      "applications"
    ),
    .checkVectorScenarioFK(
      fields[["parameterSets"]],
      "parameterSets",
      .allParameterSets(project),
      "the project's parameter sets"
    ),
    .checkVectorScenarioFK(
      fields[["initialConditions"]],
      "initialConditions",
      project$definitions$initialConditions,
      "project$definitions$initialConditions"
    ),
    .checkVectorScenarioFK(
      fields[["outputPaths"]],
      "outputPaths",
      project$definitions$outputPaths,
      "outputPaths"
    ),
    .checkSolverSettings(fields[["solverSettings"]]),
    .timeUnitProblems(fields[["simulationTimeUnit"]], "simulationTimeUnit"),
    .steadyStateValueProblems(fields)
  )
}

#' Remove one or more scenarios from a Project
#'
#' Removes the scenarios with these ids. An id that is not in the project is
#' skipped with a warning.
#'
#' @param project A `Project` object.
#' @param id Character vector of scenario ids to remove.
#' @returns The `project` object, invisibly.
#' @export
#' @family scenario
removeScenario <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeScenario(id)
}

# Implementation behind `project$removeScenario()` / `removeScenario()`.
#
# @keywords internal
# @noRd
.removeScenario_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  toRemove <- .idsToRemove(id, names(self$definitions$scenarios), "scenario")
  for (one in toRemove) {
    .warnIfReferenced(self, "scenario", one)
  }
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }
  scenarios <- private$.getSection("scenarios")
  scenarios[toRemove] <- NULL
  private$.setSection("scenarios", scenarios)
  invisible(self)
}

#' Change a scenario of a Project
#'
#' @description Changes fields of an existing scenario. Only the fields you pass
#'   in `...` change; every other field keeps its value.
#'
#' @param project A `Project` object.
#' @param id Character. The scenario must already exist.
#' @param ... Named fields to change. Accepted: `modelFile`, `individual`,
#'   `population`, `application`, `parameterSets`, `initialConditions`,
#'   `outputPaths`, `simulationTime`, `simulationTimeUnit`, `steadyState`,
#'   `steadyStateTime`, `steadyStateTimeUnit`, `overwriteFormulasInSS`,
#'   `solverSettings`, `label`. An optional field passed as `NULL` is cleared;
#'   `modelFile`, `steadyState`, `steadyStateTime` and `overwriteFormulasInSS`
#'   always need a value. Each value must be one [addScenario()] accepts. Any
#'   other field is an error.
#'
#' @section Changing a time unit:
#'   If you change only the unit, the two times behave differently:
#'
#'   * `steadyStateTimeUnit`: the duration stays the same. A steady-state time
#'     of 2 h becomes 120 min.
#'   * `simulationTimeUnit`: the numbers of `simulationTime` stay the same, so
#'     the duration changes. A simulation from 0 to 24 h becomes one from 0 to
#'     24 min. To keep the duration, also pass `simulationTime` in the new unit.
#'
#'   `NULL` does the same as `"min"` for a scenario that needs the unit: see the
#'   section on time units in [addScenario()].
#'
#' @returns The `project` object, invisibly.
#' @export
#' @family scenario
setScenario <- function(project, id, ...) {
  ospsuite.utils::validateIsOfType(project, "Project")
  dots <- list(...)
  # `overwrite` reaches the impl as an unknown field, which would name it in the
  # generic "unknown field" message. Say what it is instead: `addScenario()` is the
  # one with an `overwrite`, and this scenario also has an argument whose name
  # starts the same way.
  if ("overwrite" %in% names(dots)) {
    cli::cli_abort(messages$setScenarioNoOverwrite())
  }
  project$setScenario(id, ...)
}

# The scenario fields that hold several values: the reference lists hold
# several ids and `solverSettings` several settings, whose names are the
# settings themselves. Every other field holds one value.
#
# @keywords internal
# @noRd
.scenarioSeveralValueFields <- c(
  "parameterSets",
  "initialConditions",
  "outputPaths",
  "solverSettings"
)

# The scenario fields `setScenario()` can change, in the spelling its arguments
# use (`id` names the scenario and is not one of them).
#
# @keywords internal
# @noRd
.settableScenarioFields <- c(
  "modelFile",
  "label",
  "individual",
  "population",
  "application",
  "parameterSets",
  "initialConditions",
  "outputPaths",
  "simulationTime",
  "simulationTimeUnit",
  "steadyState",
  "steadyStateTime",
  "steadyStateTimeUnit",
  "overwriteFormulasInSS",
  "solverSettings"
)

# Implementation behind `project$setScenario()` / `setScenario()`. The `...`
# carries only the fields the caller supplied (partial update); a present but
# NULL field clears it, an absent field is left untouched.
#
# @keywords internal
# @noRd
.setScenario_impl <- function(self, private, id, ..., .call) {
  rlang::local_error_call(.call)
  .assertScenarioIdNotRecord(id)
  .assertSingleId(id, "setScenario", "scenario")
  id <- .canonicalizeId(id)
  if (!id %in% names(self$definitions$scenarios)) {
    cli::cli_abort(
      messages$definitionsNotInProject("scenario", id, "addScenario")
    )
  }

  problemHeader <- messages$scenarioChangeProblems(id)
  fields <- .scenarioFieldChanges(list(...), id, problemHeader, .call)
  scenarios <- private$.getSection("scenarios")
  scenarios[[id]] <- .setOneScenario(
    self,
    self$definitions$scenarios[[id]],
    fields,
    problemHeader,
    call = .call
  )
  private$.setSection("scenarios", scenarios)
  invisible(self)
}

# Check the field changes passed in the `...` of `setScenario()` or
# `duplicateScenario()` for the scenario `id`, and bring them to the form
# `.setOneScenario()` applies. An unknown field aborts under `problemHeader`.
# `call` attributes an abort to the public caller.
#
# @keywords internal
# @noRd
.scenarioFieldChanges <- function(fields, id, problemHeader, call) {
  rlang::local_error_call(call)
  .assertAuthoringFieldsNamed(fields)
  # A name that is not a scenario field would otherwise be quietly dropped,
  # since nothing applies it.
  unknownFields <- setdiff(names(fields), .settableScenarioFields)
  if (length(unknownFields) > 0L) {
    cli::cli_abort(messages$unknownFieldsToChange(
      "scenario",
      id,
      unknownFields,
      .settableScenarioFields,
      header = problemHeader
    ))
  }
  if ("simulationTime" %in% names(fields)) {
    # With one scenario, a list is always that scenario's intervals.
    # `x[name] <- list(value)` keeps a supplied NULL (which clears the field) as
    # a present-but-NULL element, where `x$name <- NULL` would drop the name and
    # turn "clear it" into "leave it untouched".
    fields["simulationTime"] <- list(
      .asSimulationTimeString(fields$simulationTime)
    )
  }
  .assertSingleValueFields(
    fields,
    except = .scenarioSeveralValueFields,
    keepNames = "solverSettings"
  )
}

# Apply a partial-update field set to the scenario record `sc`, returning the
# updated `Scenario` record. `fields` carries only the names the caller
# supplied (a present-but-NULL field clears it). Runs the foreign-key checks of
# `addScenario()` on the supplied references, and aborts under `problemHeader`
# (a catalog entry naming the scenario) with one line per problem.
#
# @keywords internal
# @noRd
.setOneScenario <- function(
  project,
  sc,
  fields,
  problemHeader,
  call = rlang::caller_env()
) {
  errors <- character()
  supplied <- names(fields)

  # The model file is required: a supplied value must be one `addScenario()`
  # would accept, so `NULL`, `NA` or `""` cannot clear it.
  if ("modelFile" %in% supplied && !.isNonEmptyString(fields$modelFile)) {
    errors <- c(errors, messages$scenarioModelFileRequired())
  }
  if (
    "label" %in%
      supplied &&
      !is.null(fields$label) &&
      !.isNonEmptyString(fields$label)
  ) {
    errors <- c(errors, messages$scenarioLabelNotString())
  }

  # Canonicalize the supplied foreign-key references (matching the definition
  # side) before validating, so a reference resolves to its definition.
  if ("individual" %in% supplied) {
    fields$individual <- .canonicalizeIdRef(fields$individual)
  }
  if ("population" %in% supplied) {
    fields$population <- .canonicalizeIdRef(fields$population)
  }
  if ("application" %in% supplied) {
    fields$application <- .canonicalizeIdRef(fields$application)
  }
  if ("parameterSets" %in% supplied) {
    fields$parameterSets <- .canonicalizeVectorIdRef(fields$parameterSets)
  }
  if ("initialConditions" %in% supplied) {
    fields$initialConditions <- .canonicalizeVectorIdRef(
      fields$initialConditions
    )
  }
  if ("outputPaths" %in% supplied) {
    fields$outputPaths <- .canonicalizeVectorIdRef(fields$outputPaths)
    # Collapse a repeated id (first-seen order) so the same output path is
    # never resolved, run, or plotted twice; a repeat is redundant, not an
    # error.
    if (!is.null(fields$outputPaths)) {
      fields$outputPaths <- unique(fields$outputPaths)
    }
  }

  if ("solverSettings" %in% supplied) {
    errors <- c(errors, .checkSolverSettings(fields$solverSettings))
  }

  # Validate only the foreign-key arguments the caller actually supplied,
  # reusing the exact checks `addScenario()` runs.
  if ("individual" %in% supplied) {
    errors <- c(
      errors,
      .checkScalarScenarioFK(
        fields$individual,
        "individual",
        project$definitions$individuals,
        "individuals"
      )
    )
  }
  if ("population" %in% supplied) {
    errors <- c(
      errors,
      .checkScalarScenarioFK(
        fields$population,
        "population",
        project$definitions$populations,
        "populations"
      )
    )
  }
  if ("application" %in% supplied) {
    errors <- c(
      errors,
      .checkScalarScenarioFK(
        fields$application,
        "application",
        project$definitions$applications,
        "applications"
      )
    )
  }
  if ("parameterSets" %in% supplied) {
    errors <- c(
      errors,
      .checkVectorScenarioFK(
        fields$parameterSets,
        "parameterSets",
        .allParameterSets(project),
        "the project's parameter sets"
      )
    )
  }
  if ("initialConditions" %in% supplied) {
    errors <- c(
      errors,
      .checkVectorScenarioFK(
        fields$initialConditions,
        "initialConditions",
        project$definitions$initialConditions,
        "project$definitions$initialConditions"
      )
    )
  }
  if ("outputPaths" %in% supplied) {
    errors <- c(
      errors,
      .checkVectorScenarioFK(
        fields$outputPaths,
        "outputPaths",
        project$definitions$outputPaths,
        "outputPaths"
      )
    )
  }
  # A time grid passed without a unit is read in the scenario's own unit, so
  # that unit is checked with it. It can be one that is not a time unit when the
  # scenario comes from a hand-edited definition file.
  simulationTimeUnit <- fields[["simulationTimeUnit"]]
  if (
    !is.null(fields[["simulationTime"]]) &&
      !"simulationTimeUnit" %in% supplied
  ) {
    simulationTimeUnit <- sc[["simulationTimeUnit"]]
  }
  # The steady-state flag, time and unit are sound only together, so when the
  # call passes some of them, the others are checked as the scenario has them.
  steadyStateFields <- c(
    "steadyState",
    "steadyStateTime",
    "steadyStateTimeUnit"
  )
  changesSteadyState <- any(steadyStateFields %in% supplied)
  checkedFields <- fields
  if (changesSteadyState) {
    unchanged <- setdiff(steadyStateFields, supplied)
    checkedFields[unchanged] <- sc[unchanged]
  }
  errors <- c(
    errors,
    .timeUnitProblems(simulationTimeUnit, "simulationTimeUnit"),
    .steadyStateValueProblems(checkedFields)
  )

  if (length(errors) > 0L) {
    cli::cli_abort(
      c(
        problemHeader,
        stats::setNames(errors, rep("x", length(errors)))
      ),
      call = call
    )
  }

  # Apply each supplied field to the working record. A reference cleared with
  # `NULL` keeps its slot (the `[` form), so the record keeps its full shape.
  if ("modelFile" %in% supplied) {
    sc$modelFile <- fields$modelFile
  }
  if ("label" %in% supplied) {
    sc["label"] <- list(fields$label)
  }
  if ("individual" %in% supplied) {
    sc["individual"] <- list(fields$individual)
  }
  if ("population" %in% supplied) {
    sc["population"] <- list(fields$population)
    sc$simulationType <- if (is.null(fields$population)) {
      "Individual"
    } else {
      "Population"
    }
  }
  if ("application" %in% supplied) {
    sc["application"] <- list(fields$application)
  }
  if ("parameterSets" %in% supplied) {
    sc$parameterSets <- fields$parameterSets
  }
  if ("initialConditions" %in% supplied) {
    sc$initialConditions <- fields$initialConditions
  }
  if ("outputPaths" %in% supplied) {
    # The ids alone, the stored form; the `[` form keeps a supplied NULL as a
    # cleared slot instead of dropping it, as for `simulationTime` below.
    sc["outputPaths"] <- list(fields$outputPaths)
  }
  if ("simulationTime" %in% supplied) {
    # `sc[name] <- list(value)`, not `sc$name <- value`: clearing the field with
    # the `$` form would drop the slot from the record, and a later
    # `sc$simulationTime` would then partial-match `simulationTimeUnit` and hand
    # back the unit string instead of NULL.
    sc["simulationTime"] <- list(
      .parseSimulationTimeIntervals(fields$simulationTime)
    )
  }
  if ("simulationTimeUnit" %in% supplied) {
    sc["simulationTimeUnit"] <- list(fields$simulationTimeUnit)
  }
  # A grid without a unit is in minutes, whichever of the two this call changed.
  sc["simulationTimeUnit"] <- list(.simulationTimeUnitOrBase(
    sc[["simulationTime"]],
    sc[["simulationTimeUnit"]]
  ))
  if ("steadyState" %in% supplied) {
    sc$steadyState <- fields$steadyState
  }
  if (changesSteadyState) {
    # steadyStateTime is stored in the base unit (minutes). The effective unit
    # is the supplied one if given, else the record's. A supplied value is read
    # in the effective unit, or in minutes when there is none, and converted to
    # the base value. A unit-only change relabels: the stored base value stays,
    # since converting it would rescale the physical duration. A scenario left
    # without a unit gets minutes, the unit its time is already stored in, when
    # it has steady state on or a time other than the default.
    # `sc$steadyState` already holds this call's value.
    newUnit <- if ("steadyStateTimeUnit" %in% supplied) {
      fields[["steadyStateTimeUnit"]]
    } else {
      sc[["steadyStateTimeUnit"]]
    }
    if ("steadyStateTime" %in% supplied) {
      sc$steadyStateTime <- .steadyStateTimeInMinutes(
        fields$steadyStateTime,
        newUnit
      )
    }
    newUnit <- .steadyStateTimeUnitOrBase(
      sc[["steadyState"]],
      sc[["steadyStateTime"]],
      newUnit
    )
    # The `[` form keeps the slot when the unit is empty.
    sc["steadyStateTimeUnit"] <- list(newUnit)
  }
  if ("overwriteFormulasInSS" %in% supplied) {
    sc$overwriteFormulasInSS <- fields$overwriteFormulasInSS
  }
  if ("solverSettings" %in% supplied) {
    # The block is replaced, not merged into: a supplied NULL clears it, which
    # needs the `[` form for the same reason `simulationTime` does above.
    sc["solverSettings"] <- list(fields$solverSettings)
  }
  sc
}

#' Rename an existing scenario
#'
#' @description Renames the scenario currently keyed `id` to `newId`,
#'   preserving its configuration. The in-memory key changes and the record's
#'   stored name is updated to match it, so a reload round-trips (the
#'   name-equals-key invariant the project relies on); the next [saveProject()]
#'   writes the definition under `newId` and removes the old file.
#'
#'   Both `id` and `newId` are canonicalized the same way [addScenario()]
#'   canonicalizes an id (lowercased, made a safe single-path-segment id, with
#'   a warning when the value changed), so the same typed strings used to
#'   create and reference a scenario resolve consistently.
#'
#' @param project A `Project` object.
#' @param id Character. Id of the scenario to rename; must exist in
#'   `scenarios` definitions (after canonicalization).
#' @param newId Character. New id for the scenario; its canonical form must
#'   not already belong to a different scenario.
#'
#' @returns The `project` object, invisibly.
#' @export
#' @family scenario
renameScenario <- function(project, id, newId) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$renameScenario(id, newId)
}

# Implementation behind `project$renameScenario()` / `renameScenario()`.
#
# @keywords internal
# @noRd
.renameScenario_impl <- function(self, private, id, newId, .call) {
  rlang::local_error_call(.call)
  id <- .assertNonEmptyString(id, "id")
  newId <- .assertNonEmptyString(newId, "newId")

  id <- .canonicalizeId(id)
  .assertScenarioExists(self, id, "rename")
  newId <- .canonicalizeId(newId)

  if (identical(id, newId)) {
    return(invisible(self))
  }
  .assertScenarioTargetFree(self, newId)

  sc <- self$definitions$scenarios[[id]]
  # Keep the record's `id` in step with its new key so the definition file
  # `saveProject()` writes (`id = sc$id`) and the key agree, which is what
  # `.validateScenarioStructure()` enforces.
  sc$id <- newId

  # Renaming de-references the old id just like removing it: warn about any
  # holder still naming the scenario by its old id before the key changes.
  .warnIfReferenced(self, "scenario", id)

  # Rebuild the whole section in one write so the write-through diff sees the
  # new key (written through to `newId`'s file) and the gone key (its file
  # removed) together.
  scenarios <- private$.getSection("scenarios")
  scenarios[[id]] <- NULL
  scenarios[[newId]] <- sc
  private$.setSection("scenarios", scenarios)

  invisible(self)
}

#' Duplicate an existing scenario
#'
#' @description Copies the scenario `id` under the id `newId` and leaves the
#'   original as it is. The copy keeps every field of `id` except the label and
#'   the fields you give in `...`. It has no `label`, since the label names the
#'   original, unless you pass one.
#'
#'   The copy is checked like a scenario added with [addScenario()]: every
#'   individual, population, application, parameter set, initial-condition set
#'   and output path it refers to must exist in the project. If a check fails,
#'   the call stops with an error and the project stays as it was. The copy
#'   is written to its own definition file on the next [saveProject()].
#'
#'   Both `id` and `newId` are canonicalized the same way [addScenario()]
#'   canonicalizes an id (lowercased, made a safe single-path-segment id, with
#'   a warning when the value changed).
#'
#'   Copying a scenario into another project is not supported.
#'
#' @param project A `Project` object.
#' @param id Character. Id of the scenario to copy; must exist in
#'   `scenarios` definitions (after canonicalization).
#' @param newId Character. Id for the new copy; its canonical form must not
#'   already belong to an existing scenario.
#' @param ... Named fields that differ in the copy, with the names and rules of
#'   [setScenario()]: a field you leave out is copied from `id`, `NULL` clears a
#'   field as it does there, and any other name is an error.
#'
#' @returns The `project` object, invisibly.
#' @examples
#' project <- loadProject(exampleProjectPath())
#' # A copy that uses another model file
#' duplicateScenario(
#'   project,
#'   "aciclovir_iv",
#'   "aciclovir_iv_v2",
#'   modelFile = "Aciclovir_v2.pkml"
#' )
#' # A copy with its own label
#' duplicateScenario(
#'   project,
#'   "aciclovir_iv",
#'   "aciclovir_iv_labelled",
#'   label = "Aciclovir IV, 250 mg"
#' )
#' project$definitions$scenarios[["aciclovir_iv_labelled"]]
#' @export
#' @family scenario
duplicateScenario <- function(project, id, newId, ...) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$duplicateScenario(id, newId, ...)
}

# Implementation behind `project$duplicateScenario()` / `duplicateScenario()`.
#
# @keywords internal
# @noRd
.duplicateScenario_impl <- function(self, private, id, newId, ..., .call) {
  rlang::local_error_call(.call)
  .assertScenarioIdNotRecord(id, duplicating = TRUE)
  id <- .assertNonEmptyString(id, "id")
  newId <- .assertNonEmptyString(newId, "newId")

  id <- .canonicalizeId(id)
  .assertScenarioExists(self, id, "duplicate")
  newId <- .canonicalizeId(newId)
  .assertScenarioTargetFree(self, newId)
  header <- messages$scenarioDuplicateProblems(id, newId)
  fields <- .scenarioFieldChanges(list(...), id, header, .call)

  # A `Scenario` is a plain-data list with copy semantics, so the stored record
  # is already an independent copy, with its output paths as ids. Its id follows
  # the new key, and the label names the original scenario, so the copy starts
  # without one.
  base <- private$.getSection("scenarios")[[id]]
  base$id <- newId
  base["label"] <- list(NULL)

  # The fields passed in `...` are checked as `setScenario()` checks them, and
  # the whole copy as `addScenario()` checks a new scenario. The second check
  # can only find a value the copy took over from `id`, such as a reference to
  # a definition removed since.
  copy <- .setOneScenario(self, base, fields, header, call = .call)
  problems <- .scenarioEntryProblems(self, copy)
  if (length(problems) > 0L) {
    cli::cli_abort(c(
      header,
      stats::setNames(problems, rep("x", length(problems))),
      messages$scenarioDuplicateInheritedHint(id, length(problems))
    ))
  }

  scenarios <- private$.getSection("scenarios")
  scenarios[[newId]] <- copy
  private$.setSection("scenarios", scenarios)

  invisible(self)
}

# Abort when a (canonical) scenario `id` is not in the project, with a
# "did you mean '...'?" suggestion drawn from the existing scenario ids, the
# same way the cross-reference validator phrases a dangling reference. `call`
# attributes the abort to the public caller.
#
# @keywords internal
# @noRd
.assertScenarioExists <- function(
  project,
  id,
  action,
  call = rlang::caller_env()
) {
  if (id %in% names(project$definitions$scenarios)) {
    return(invisible(NULL))
  }
  suggestion <- .suggestSuffix(id, names(project$definitions$scenarios))
  cli::cli_abort(
    c(
      "Cannot {action} scenario {.val {id}}: it does not exist.",
      "i" = paste0(
        "Available scenarios: ",
        "{.val {names(project$definitions$scenarios)}}",
        suggestion
      )
    ),
    call = call
  )
}

# Abort when a (canonical) target id `newId` already belongs to a scenario, so
# a rename/duplicate never silently overwrites an existing scenario. `call`
# attributes the abort to the public caller.
#
# @keywords internal
# @noRd
.assertScenarioTargetFree <- function(
  project,
  newId,
  call = rlang::caller_env()
) {
  if (newId %in% names(project$definitions$scenarios)) {
    cli::cli_abort(
      "Cannot use {.val {newId}}: a scenario with that id already exists.",
      call = call
    )
  }
  invisible(NULL)
}

# Abort when a `Scenario` record is passed where `addScenario()`,
# `setScenario()` or `duplicateScenario()` (`duplicating = TRUE`) take the id of
# one scenario: copying a scenario is `duplicateScenario()`, and a change is
# passed field by field. Checked with `inherits()` rather than
# `ospsuite.utils::isOfType()`, which also accepts an empty vector or list as an
# object of any type.
#
# @keywords internal
# @noRd
.assertScenarioIdNotRecord <- function(
  id,
  duplicating = FALSE,
  call = rlang::caller_env()
) {
  if (inherits(id, "Scenario")) {
    cli::cli_abort(messages$scenarioRecordAsId(duplicating), call = call)
  }
  invisible(NULL)
}

# Bring a `simulationTime` authoring argument to the one string form the rest of
# the pipeline reads, so `addScenario()`, `setScenario()` and
# `createScenariosFromPKML()` accept the numeric time grid as readily as the
# string. A length-3 numeric vector `c(start, end, resolution)` is one interval,
# and a character value passes through untouched, which is how several
# intervals stay expressible in one string ("0, 42, 48; 48, 96, 24").
#
# A list is read two ways, and `perScenario` decides which. For the one
# scenario of `addScenario()` / `setScenario()` (`perScenario = FALSE`) a list
# holds that scenario's intervals, the shape a parsed scenario's own
# `simulationTime` carries, so a scenario's time grid can be handed straight
# back. `createScenariosFromPKML()` creates several scenarios and passes
# `perScenario = TRUE`: there a list holds one grid per scenario, and the result
# has one string per scenario.
#
# @keywords internal
# @noRd
.asSimulationTimeString <- function(
  simulationTime,
  perScenario = FALSE,
  call = rlang::caller_env()
) {
  if (is.null(simulationTime) || is.character(simulationTime)) {
    return(simulationTime)
  }
  if (length(simulationTime) == 0L) {
    return(NULL)
  }
  if (perScenario && is.list(simulationTime)) {
    return(vapply(
      simulationTime,
      .simulationTimeIntervalString,
      character(1),
      perScenario = TRUE,
      call = call
    ))
  }
  .simulationTimeIntervalString(
    simulationTime,
    perScenario = perScenario,
    call = call
  )
}

# One scenario's time grid as a string. Accepts the string form verbatim, turns
# `c(start, end, resolution)` into "start, end, resolution", and joins a list of
# intervals (the parsed record's shape) into "a, b, c; d, e, f"; anything else
# aborts naming the accepted forms. The intervals themselves (positive
# resolution, start before end) are checked later, by
# `.parseSimulationTimeIntervals()`. `perScenario` only picks the hint of the
# error message (see `.asSimulationTimeString()`).
#
# @keywords internal
# @noRd
.simulationTimeIntervalString <- function(
  value,
  perScenario = FALSE,
  call = rlang::caller_env()
) {
  if (is.character(value) && length(value) == 1L && !is.na(value)) {
    return(value)
  }
  if (is.list(value)) {
    return(paste(
      vapply(
        value,
        .simulationTimeIntervalString,
        character(1),
        perScenario = perScenario,
        call = call
      ),
      collapse = "; "
    ))
  }
  if (!is.numeric(value) || length(value) != 3L || anyNA(value)) {
    cli::cli_abort(
      messages$invalidSimulationTimeArgument(perScenario),
      call = call
    )
  }
  paste(value, collapse = ", ")
}

# Foreign-key validation helpers shared by `addScenario()` and
# `setScenario()`. Each returns a character vector of error strings (empty
# when the value is valid or NULL), so the caller can accumulate and report
# all reference problems at once.

# Validate a scalar foreign-key argument (`individual`, `population`,
# `application`): NULL is allowed (the reference is absent); a
# non-empty string must resolve as a name in `lookup`.
#
# @keywords internal
# @noRd
.checkScalarScenarioFK <- function(value, argName, lookup, lookupLabel) {
  if (is.null(value)) {
    return(character())
  }
  if (!.isNonEmptyString(value)) {
    return(paste0(argName, " must be a non-empty string or NULL"))
  }
  if (!(value %in% names(lookup))) {
    return(paste0(
      argName,
      " '",
      value,
      "' not found in ",
      lookupLabel,
      # The same "did you mean" hint the cross-reference validator gives, so a
      # dangling reference reads alike whether it is caught here at authoring
      # time or later by `validateProject()`.
      .suggestSuffix(value, names(lookup))
    ))
  }
  character()
}

# Validate a vector foreign-key argument (`parameterSets`,
# `outputPaths`): NULL is allowed; a non-empty character vector must have
# no NA/empty entries and every element must resolve in `lookup`.
#
# @keywords internal
# @noRd
.checkVectorScenarioFK <- function(value, argName, lookup, lookupLabel) {
  if (is.null(value)) {
    return(character())
  }
  if (!.isIdVector(value)) {
    return(messages$scenarioReferenceListInvalid(argName))
  }
  bad <- setdiff(value, names(lookup))
  if (length(bad) > 0L) {
    return(paste0(
      argName,
      " not found in ",
      lookupLabel,
      ": ",
      paste(bad, collapse = ", "),
      .suggestSuffixMulti(bad, names(lookup))
    ))
  }
  character()
}
