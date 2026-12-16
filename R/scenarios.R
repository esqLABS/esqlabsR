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
  "readPopulationFromCSV",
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
#' @description Builds a plain-data `Scenario` record holding the
#'   configuration fields of a v2.0 `Project.json` scenario entry. It does
#'   not create or hold ospsuite runtime objects; the runtime is built by
#'   [runScenarios()] at execution time.
#'
#'   A `Scenario` is a named list with copy semantics: an entry extracted
#'   from `scenarios` definitions is an independent copy. The section accessor is
#'   read-only, so to apply a change you edit the record and pass it to an
#'   authoring function (`addScenario()` / `setScenario()`), which validates it
#'   and puts it back into the project; [saveProject()] then writes it to disk.
#'
#' @param id Character. Id of the scenario. Required.
#' @param label Character or `NULL`. Free-text name of the scenario, kept
#'   exactly as typed. `NULL` when the scenario has none.
#' @param modelFile Character. Name of the `.pkml` model file (relative to
#'   the model folder).
#' @param application Character or `NULL`. Id referencing `applications`
#'   definitions.
#' @param individual Character or `NULL`. Id referencing
#'   `individuals` definitions.
#' @param population Character or `NULL`. Id referencing
#'   `populations` definitions.
#' @param outputPaths Named character vector of literal output paths.
#'   Names are the ids referencing `outputPaths` definitions; values are the
#'   literal paths. `NULL` when the scenario declares no outputs.
#'   Round-trip serialization reads `names(outputPaths)` to rebuild the
#'   `outputPaths` id array, so the named-vector invariant must be preserved.
#'   The project keeps only the ids: a scenario read from `scenarios`
#'   definitions shows the path each id has in `outputPaths` definitions at
#'   that moment, and a record passed to [addScenario()] contributes its ids,
#'   not its paths.
#' @param simulationType Character. `"Individual"` or `"Population"`.
#'   Defaults to `"Population"` when `population` is set,
#'   `"Individual"` otherwise.
#' @param readPopulationFromCSV Logical. If `TRUE`, load population from
#'   CSV.
#' @param steadyState Logical. If `TRUE`, run steady-state before
#'   the main simulation.
#' @param simulationTime The parsed time grid: a list of length-3 numeric
#'   vectors `c(start, end, resolution)`, one per interval. This is the stored
#'   form; [addScenario()] and [setScenario()] also take a single interval as
#'   `c(start, end, resolution)` or a `"start, end, resolution"` string and
#'   parse it to this shape.
#' @param simulationTimeUnit Character. Time unit for `simulationTime`.
#' @param steadyStateTime Numeric. Steady-state time **in base unit
#'   (minutes)**.
#' @param steadyStateTimeUnit Character. Original unit for
#'   `steadyStateTime`, preserved for round-trip serialization.
#' @param overwriteFormulasInSS Logical. Overwrite formula parameters
#'   during steady-state.
#' @param parameterSets Character vector. Parameter-set ids
#'   referencing `parameterSets` definitions.
#' @param initialConditions Character vector. Initial-condition set ids
#'   referencing `initialConditions` definitions.
#' @param solverSettings How the solver behaves, as a named list of
#'   [SolverSettings](https://www.open-systems-pharmacology.org/OSPSuite-R/reference/SolverSettings.html)
#'   values: any of `absTol`, `relTol`, `h0`, `hMin`, `hMax`, `mxStep`,
#'   `useJacobian` and `checkForNegativeValues`, for example
#'   `list(relTol = 1e-6)`.
#'   A setting given here wins over the project's `defaultSolverSettings`. A
#'   setting you leave out keeps the project's value, or the value stored in
#'   the model file where the project gives none. `NULL` (default) leaves every
#'   setting to those two.
#'
#' @returns A `Scenario` object: a named list carrying exactly the fields
#'   above.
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
  readPopulationFromCSV = FALSE,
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
        "Parameter Sets" = paste(x$parameterSets, collapse = ", "),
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
# `Scenario` objects, keyed by scenario name.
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
    simulationTimeUnit <- entry[["simulationTimeUnit"]]

    steadyStateTime <- 1000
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
      readPopulationFromCSV = entry[["readPopulationFromCSV"]] %||% FALSE,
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
    project$definitions$populations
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
#' (warning), `simulationType` is one of the supported values,
#' population-typed scenarios declare a `population`, and a scenario the
#' runtime would read from a csv file has that file on disk (warning).
#'
#' Cross-section reference checks (individual, parameterSets, application,
#' …) live in `.validateCrossReferences()`.
#'
#' @param scenarios Named list of `Scenario` objects from
#'   `scenarios` definitions.
#' @param simulationsFolder Character. Absolute path to the project's
#'   simulations folder, used to resolve relative `modelFile` paths. May be
#'   `NULL`.
#' @param populationsFolder Character. Absolute path to the project's
#'   populations folder, used to resolve the csv file a population-from-csv
#'   scenario reads. May be `NULL`.
#' @param populations Named list from `populations` definitions. Read only to
#'   apply the runtime's own rule for *which* file a scenario reads (a `csv`
#'   entry names its own `file`; the scenario flag derives one), so the file
#'   checked here is the file the run opens. Whether the referenced population
#'   exists at all is `.validateCrossReferences()`'s check, not this one.
#' @return validationResult.
#' @keywords internal
#' @noRd
.validateScenarios <- function(
  scenarios,
  simulationsFolder = NULL,
  populationsFolder = NULL,
  populations = NULL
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

    # A population read from a csv file is the one scenario input nothing else
    # checks: the file is named by an id (or by the entry's `file`), not by a
    # path in the scenario, so an absent one surfaced only as a backend
    # exception at run time. The type resolution is the runtime's own
    # (`.resolvePopulation()`): an entry's `type` wins, else the scenario flag
    # decides. Graded like a missing `modelFile`: a warning, since the project
    # still parses and one absent input file should not block every scenario.
    if (hasPopulationId) {
      popData <- populations[[sc$population]]
      readsCsv <- identical(
        popData$type %||%
          (if (isTRUE(sc$readPopulationFromCSV)) "csv" else "spec"),
        "csv"
      )
      if (readsCsv && !is.null(populationsFolder)) {
        fileName <- .populationCsvFileName(
          sc$population,
          populationsFolder,
          popData$file
        )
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
        } else if (!file.exists(file.path(populationsFolder, fileName))) {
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
#' @param scenarios Optional character vector of scenario names to
#'   run. `NULL` (default) runs all scenarios in the project. Each name is
#'   canonicalized (the same lowercasing and character-substitution ids get)
#'   and matched against the canonical ids scenarios were authored under, so
#'   the name you passed to [addScenario()] resolves; a name that canonicalizes
#'   to a different form warns, naming the id it resolved to. A name the
#'   project does not define stops the call, or is skipped with a warning
#'   under `stopIfFails = FALSE`.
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
#' @param stopIfParameterNotFound Logical. If `TRUE` (default), a path that
#'   the model of a scenario does not have stops the run, with an error that
#'   names every such path. This covers the paths of the scenario's parameter
#'   sets, of its initial conditions, and of `customParams`. Set to `FALSE` to
#'   skip such paths and apply the others. Each skipped path is reported in a
#'   printed line, not as an R warning.
#' @param stopIfFails Logical. If `TRUE` (default), the run stops when:
#'   - a requested scenario, or a definition it uses, has a critical error
#'     (checked before any scenario is built);
#'   - a scenario fails to build, for example because of a missing model
#'     parameter path;
#'   - the simulation of a scenario produced no results.
#'
#'   If `FALSE`, the other scenarios are run. A scenario that uses a definition
#'   with a critical error is left out without being built, and a scenario that
#'   fails is skipped. A warning names both, and their `results` and
#'   `outputValues` are `NULL`.
#'
#' @returns A named list keyed by scenario name. Each entry is a list
#'   with `simulation` (the initialized [ospsuite::Simulation]),
#'   `results` ([ospsuite::SimulationResults]), `outputValues` (the
#'   computed output values), and `population` (an [ospsuite::Population] for
#'   population scenarios, or `NULL` for individual scenarios).
#'
#'   Every requested scenario gets an entry, including one that produced no
#'   results under `stopIfFails = FALSE`. Such an entry carries `results = NULL`
#'   (and `outputValues = NULL`), which is what tells a skipped scenario from one
#'   that ran; a closing warning also names every scenario that produced none.
#'   Select the ones that ran with
#'   `Filter(\(x) !is.null(x$results), results)` before reaching into them.
#'
#' @details Before any scenario is built, `runScenarios()` checks the
#'   requested scenarios and the definitions they use: their individual,
#'   population and application, the parameter sets of the scenario, its
#'   individual and its application, its initial conditions and its output
#'   paths. A problem in a definition no requested scenario uses does not stop
#'   the run; a message says how many there are. With `stopIfFails = TRUE`
#'   (default), a critical error stops the run and lists every problem found.
#'   With `stopIfFails = FALSE`, a warning lists the problems and the
#'   scenarios left out because of them, and the other scenarios run. A
#'   scenario with a problem is never run, because its results would not match
#'   its definition. Run [validateProject()] to see every problem in the
#'   project, warnings included.
#'
#'   If a scenario fails, either at build time or because its
#'   simulation produced no results, `runScenarios()` aborts by default
#'   (`stopIfFails = TRUE`), naming the scenario. Set `stopIfFails = FALSE` to
#'   instead produce a warning, skip the failing scenario, and leave its
#'   `results` and `outputValues` `NULL`.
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
#' @param project A [Project] object loaded from a `Project.json` file.
#' @param scenarios Optional character vector of scenario names to
#'   build. `NULL` (default) builds all scenarios in the project. Each name is
#'   canonicalized (the same lowercasing and character-substitution ids get)
#'   and matched against the canonical ids scenarios were authored under, so
#'   the name you passed to [addScenario()] resolves; a name that canonicalizes
#'   to a different form warns, naming the id it resolved to. A name the
#'   project does not define stops the call, or is skipped with a warning
#'   under `stopIfFails = FALSE`.
#' @param customParams A list with vectors `paths`, `values`, and
#'   `units`, applied to every selected scenario after all its parameter
#'   sets. `values` and `units` have one element per path, or one element
#'   that is used for every path. Any other length stops with an error.
#' @inheritParams runScenarios
#' @param simulationRunOptions How the steady-state pre-solve is executed, for
#'   a scenario with `steadyState` set. Takes the same form as in
#'   [runScenarios()]. The simulations returned here are not run, so it has no
#'   other effect.
#' @param stopIfParameterNotFound Logical. If `TRUE` (default), a path that
#'   the model of a scenario does not have stops the build, with an error that
#'   names every such path. This covers the paths of the scenario's parameter
#'   sets, of its initial conditions, and of `customParams`. Set to `FALSE` to
#'   skip such paths and apply the others. Each skipped path is reported in a
#'   printed line, not as an R warning.
#' @param stopIfFails Logical. If `TRUE` (default), the build stops when a
#'   requested scenario, or a definition it uses, has a critical error, or
#'   when a scenario fails to build. Set to `FALSE` to build the other
#'   scenarios anyway: a scenario with a problem is named in a warning and
#'   its entry is `NULL`.
#'
#' @details Before any scenario is built, `buildSimulations()` checks the
#'   requested scenarios and the definitions they use, as [runScenarios()]
#'   does.
#'
#' @returns A named list keyed by scenario name. Each entry is a list
#'   with `simulation` (the initialized, not-yet-run
#'   [ospsuite::Simulation]) and `population` (an [ospsuite::Population]
#'   for population scenarios, or `NULL` for individual scenarios), or `NULL`
#'   for a scenario left out under `stopIfFails = FALSE`. Pass
#'   the result to [ospsuite::runSimulations()], or inspect and edit the
#'   `Simulation` first. This is not the shape [saveScenarioResults()]
#'   expects; use [runScenarios()] for that.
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

#' Add one or more scenarios programmatically to a Project
#'
#' Creates new `Scenario` records and adds them to `scenarios` definitions after
#' validating all references. The call vectorizes over a vector of ids (see
#' the recycling rule under Details). Scalar-per-definition fields (`modelFile`,
#' `individual`, `population`, `application`, `simulationTime`,
#' `simulationTimeUnit`, `steadyState`, `steadyStateTime`,
#' `steadyStateTimeUnit`, `overwriteFormulasInSS`, `readPopulationFromCSV`,
#' `label`)
#' follow the recycle/align rule. The vector-valued-per-definition fields
#' `parameterSets` and `outputPaths` are applied whole to every
#' scenario; to give a different set per scenario, pass a list of the same
#' length as `id` (one character vector per scenario). `initialConditions`
#' follows the same whole-vector rule.
#'
#' @inherit vectorizedAuthoring details
#'
#' @section Passing a scenario back:
#'   `id` also takes a `Scenario` record read out of a project
#'   (`project$definitions$scenarios[["sc"]]`), in which case the record supplies
#'   every field and no other field argument may be given. That is how a scenario
#'   is copied to another project, or revised by editing the record's own field
#'   and passing it back:
#'
#'   ```
#'   sc <- project$definitions$scenarios[["aciclovir_iv"]]
#'   sc$modelFile <- "Aciclovir_v2.pkml"
#'   addScenario(project, sc, overwrite = TRUE)
#'   ```
#'
#'   An optional field the record leaves empty (`label`, `individual`,
#'   `population`, `application`, `simulationTime`, `solverSettings`, or an
#'   empty reference vector) is empty in the scenario too, so
#'   `sc$individual <- NULL; setScenario(project, sc)` removes the individual. A
#'   unit the record leaves empty (`simulationTimeUnit`, `steadyStateTimeUnit`)
#'   is left to this function's default.
#'
#' @param project A `Project` object.
#' @param id Character vector of ids (names) for the new scenarios (the number
#'   of scenarios to add). Each is canonicalized to a safe, lowercase,
#'   single-path-segment id (a warning names the result if it changed); each
#'   canonical id must not already exist in `scenarios` definitions. A
#'   `Scenario` record is also accepted; see the section below.
#' @param modelFile Character. Name of the `.pkml` model file (relative
#'   to model folder).
#' @param individual Character or `NULL`. Id referencing
#'   `individuals` definitions.
#' @param population Character or `NULL`. Id referencing
#'   `populations` definitions.
#' @param application Character or `NULL`. Id of the application protocol
#'   referencing `applications` definitions.
#' @param parameterSets Character vector or `NULL`. Parameter-set ids
#'   referencing `parameterSets` definitions. Applied whole to every scenario.
#' @param initialConditions Character vector or `NULL`. Initial-condition set
#'   ids referencing `initialConditions` definitions. Applied whole to every
#'   scenario.
#' @param outputPaths Character vector or `NULL`. Output-path ids referencing
#'   `outputPaths` definitions. Applied whole to every scenario.
#' @param simulationTime The simulation time grid, or `NULL` (default) to keep
#'   the one the model file carries. One interval is a length-3 numeric vector
#'   `c(start, end, resolution)` or the same grid written as a string,
#'   `"start, end, resolution"`. Several intervals go in one string,
#'   `"start, end, resolution; start, end, resolution"`, or in a list of
#'   length-3 numeric vectors, which is the shape a scenario's parsed
#'   `simulationTime` carries. To give a different grid per scenario, pass a list
#'   with one element (in any of those forms) per id.
#' @param simulationTimeUnit Character. Time unit string. Default `"h"`.
#' @param steadyState Logical. Whether to simulate steady state. Default
#'   `FALSE`.
#' @param steadyStateTime Numeric. Steady-state time in
#'   `steadyStateTimeUnit`. Default `1000`.
#' @param steadyStateTimeUnit Character. Unit for `steadyStateTime`.
#'   Default `"min"`.
#' @param overwriteFormulasInSS Logical. Overwrite formulas during
#'   steady state. Default `FALSE`.
#' @param readPopulationFromCSV Logical. Load population from CSV.
#'   Default `FALSE`.
#' @param solverSettings How the solver behaves, as a named list of
#'   [SolverSettings](https://www.open-systems-pharmacology.org/OSPSuite-R/reference/SolverSettings.html)
#'   values: any of `absTol`, `relTol`, `h0`, `hMin`, `hMax`, `mxStep`,
#'   `useJacobian` and `checkForNegativeValues`, for example
#'   `list(relTol = 1e-6)`.
#'   A setting given here wins over the project's `defaultSolverSettings`. A
#'   setting you leave out keeps the project's value, or the value stored in
#'   the model file where the project gives none. `NULL` (default) leaves every
#'   setting to those two.
#'   The list counts as one value per scenario, so an `id` naming several
#'   scenarios gives each of them the same settings.
#' @param label Character or `NULL` (default). A free-text name for the
#'   scenario, kept exactly as typed, for example `"Aciclovir IV 2.5 mg/kg"`.
#'   Unlike `id`, it is not changed to lowercase, so it keeps the spelling the
#'   id loses. It shows when you print the scenario or the scenarios of a
#'   project. Results and messages still name the scenario by its id.
#' @param overwrite Logical. When `FALSE` (default), an id that already exists
#'   aborts. When `TRUE`, the existing scenario is replaced (last-write-wins).
#'   Distinct from `overwriteFormulasInSS`, which is a steady-state model
#'   option unrelated to duplicate handling.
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
  simulationTimeUnit = "h",
  steadyState = FALSE,
  steadyStateTime = 1000,
  steadyStateTimeUnit = "min",
  overwriteFormulasInSS = FALSE,
  readPopulationFromCSV = FALSE,
  solverSettings = NULL,
  label = NULL,
  overwrite = FALSE
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  if (inherits(id, "Scenario")) {
    .assertScenarioRecordAlone(
      .addScenarioExtraFields(match.call(), missing(modelFile))
    )
    return(do.call(
      project$addScenario,
      c(.scenarioRecordArgs(id), list(overwrite = overwrite))
    ))
  }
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
    readPopulationFromCSV = readPopulationFromCSV,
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
  simulationTimeUnit = "h",
  steadyState = FALSE,
  steadyStateTime = 1000,
  steadyStateTimeUnit = "min",
  overwriteFormulasInSS = FALSE,
  readPopulationFromCSV = FALSE,
  solverSettings = NULL,
  label = NULL,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  overwrite <- .validateOverwriteFlag(overwrite)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  n <- length(id)
  simulationTime <- .asSimulationTimeString(simulationTime, n = n)

  perDefinition <- .alignAuthoringArgs(
    id,
    scalarFields = list(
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
      readPopulationFromCSV = readPopulationFromCSV
    ),
    wholeFields = list(
      parameterSets = parameterSets,
      initialConditions = initialConditions,
      outputPaths = outputPaths,
      # Wrapped so `.wholeField()` cannot read one block of N settings in an
      # N-id call as one setting per id: each id gets the whole block.
      solverSettings = rep(list(solverSettings), n)
    )
  )

  .assertNoOverwriteClash(
    id,
    names(self$definitions$scenarios),
    "scenario",
    overwrite
  )
  call <- .call
  scenarios <- .collectCanonicalizedRefs(lapply(seq_len(n), function(i) {
    .buildScenarioEntry(self, id[[i]], perDefinition[[i]], call = call)
  }))

  newScenarios <- private$.getSection("scenarios") %||% list()
  for (i in seq_len(n)) {
    newScenarios[[id[[i]]]] <- scenarios[[i]]
  }
  private$.setSection("scenarios", newScenarios)
  invisible(self)
}

# Build one `Scenario` record from its id and per-definition field list, running
# the same foreign-key + structural checks `addScenario()` always has. Aborts
# naming the scenario on a problem. `call` attributes the abort to the public
# caller.
#
# @keywords internal
# @noRd
.buildScenarioEntry <- function(
  project,
  id,
  fields,
  call = rlang::caller_env()
) {
  errors <- character()
  modelFile <- fields$modelFile
  if (!.isNonEmptyString(modelFile)) {
    errors <- c(errors, "modelFile must be a non-empty string")
  }
  if (!is.null(fields$label) && !.isNonEmptyString(fields$label)) {
    errors <- c(errors, messages$scenarioLabelNotString())
  }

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

  errors <- c(
    errors,
    .checkScalarScenarioFK(
      individual,
      "individual",
      project$definitions$individuals,
      "individuals"
    ),
    .checkScalarScenarioFK(
      population,
      "population",
      project$definitions$populations,
      "populations"
    ),
    .checkScalarScenarioFK(
      application,
      "application",
      project$definitions$applications,
      "applications"
    ),
    .checkVectorScenarioFK(
      parameterSets,
      "parameterSets",
      project$definitions$parameterSets,
      "project$definitions$parameterSets"
    ),
    .checkVectorScenarioFK(
      initialConditions,
      "initialConditions",
      project$definitions$initialConditions,
      "project$definitions$initialConditions"
    ),
    .checkVectorScenarioFK(
      outputPaths,
      "outputPaths",
      project$definitions$outputPaths,
      "outputPaths"
    ),
    .checkSolverSettings(fields$solverSettings)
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

  steadyStateTimeUnit <- fields$steadyStateTimeUnit
  Scenario(
    id = id,
    label = fields$label,
    modelFile = modelFile,
    application = application,
    individual = individual,
    population = population,
    outputPaths = outputPaths,
    readPopulationFromCSV = fields$readPopulationFromCSV,
    steadyState = fields$steadyState,
    simulationTime = if (!is.null(fields$simulationTime)) {
      .parseSimulationTimeIntervals(fields$simulationTime)
    },
    simulationTimeUnit = fields$simulationTimeUnit,
    # The field contract stores steadyStateTime in the base unit (minutes);
    # convert from the user-declared unit so a non-minute unit round-trips
    # correctly (the serializer converts back to steadyStateTimeUnit).
    steadyStateTime = ospsuite::toBaseUnit(
      quantityOrDimension = ospsuite::ospDimensions$Time,
      values = fields$steadyStateTime,
      unit = steadyStateTimeUnit
    ),
    steadyStateTimeUnit = steadyStateTimeUnit,
    overwriteFormulasInSS = fields$overwriteFormulasInSS,
    parameterSets = parameterSets,
    initialConditions = initialConditions,
    solverSettings = fields$solverSettings
  )
}

#' Remove one or more scenarios from a Project
#' @param project A `Project` object.
#' @param id Character vector of scenario ids to remove in one in-memory edit.
#'   Each is canonicalized the same way [addScenario()] canonicalizes it, so
#'   the same typed id removes what it created. A not-found id warns and is
#'   skipped.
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
  .assertIdVector(id)
  id <- .canonicalizeId(id)

  missingIds <- setdiff(id, names(self$definitions$scenarios))
  if (length(missingIds) > 0L) {
    cli::cli_warn("scenario {.val {missingIds}} not found; no-op.")
  }
  toRemove <- intersect(id, names(self$definitions$scenarios))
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

#' Modify fields of an existing scenario
#'
#' @description Changes one or more fields of the scenario identified by
#'   `id`, in memory, the same way [addScenario()] does; write the change to the
#'   scenario's definition file with [saveProject()]. The section accessor
#'   `project$definitions$scenarios` is read-only, so this is the way to revise
#'   an existing scenario: read it if you need the current values
#'   (`sc <- project$definitions$scenarios[[name]]`), then pass the changes here
#'   (`setScenario(project, name, ...)`).
#'
#'   Only the arguments you pass are changed; every other field keeps its
#'   current value (partial update). For an optional field, passing `NULL`
#'   clears it (e.g. `individual = NULL` detaches the individual), whereas
#'   omitting the argument leaves it untouched. The required `modelFile`
#'   cannot be cleared.
#'
#'   References are validated exactly as in [addScenario()]: every supplied
#'   foreign-key argument (`individual`, `population`, `application`,
#'   `parameterSets`, `initialConditions`, `outputPaths`) must resolve in the
#'   project, and the changed scenario must pass structural validation before it
#'   is written, so an invalid change touches neither memory nor disk. A
#'   dangling reference is rejected eagerly with an immediate error, not
#'   deferred to [validateProject()].
#'
#'   The call vectorizes over a vector of ids (see the recycling rule under
#'   Details): a supplied scalar-per-definition field is recycled or aligned
#'   across `id`, and the whole-vector fields `parameterSets` /
#'   `initialConditions` / `outputPaths` are applied whole to every scenario. A
#'   field left unsupplied is untouched on every scenario.
#'
#'   There is no `overwrite` argument: `setScenario()` always updates the
#'   scenario named by `id`, and passing the name is an error. Use
#'   [addScenario()] for the `overwrite` that replaces a definition, and spell
#'   `overwriteFormulasInSS` out in full for the steady-state model option.
#'
#' @inherit vectorizedAuthoring details
#' @inheritSection addScenario Passing a scenario back
#' @param project A `Project` object.
#' @param id Character vector. Ids of the scenarios to modify. Each is
#'   canonicalized the same way [addScenario()] canonicalizes it, and must
#'   already exist in `scenarios` definitions. A `Scenario` record is also
#'   accepted, and then supplies every field; see the section below.
#' @param ... Named fields to change. Accepted: `modelFile`, `individual`,
#'   `population`, `application`, `parameterSets`, `initialConditions`,
#'   `outputPaths`, `simulationTime`, `simulationTimeUnit`, `steadyState`,
#'   `steadyStateTime`, `steadyStateTimeUnit`, `overwriteFormulasInSS`,
#'   `readPopulationFromCSV`, `solverSettings`, `label`. Each takes the value
#'   [addScenario()] documents for it, but has no default here: an omitted
#'   field is left untouched, a field passed as `NULL` is cleared.
#'   Scalar-per-definition fields recycle/align across `id`; `parameterSets`,
#'   `initialConditions`, `outputPaths` and `solverSettings` are applied whole,
#'   so `solverSettings` replaces the scenario's block rather than merging into
#'   it. An unknown or unnamed field triggers an error.
#'
#' @returns The `project` object, invisibly.
#' @export
#' @family scenario
setScenario <- function(project, id, ...) {
  ospsuite.utils::validateIsOfType(project, "Project")
  dots <- list(...)
  # `overwrite` reaches the impl as an unknown field, which would name it in the
  # generic "cannot set" message. Say what it is instead: `addScenario()` is the
  # one with an `overwrite`, and this scenario also has an argument whose name
  # starts the same way.
  if ("overwrite" %in% names(dots)) {
    cli::cli_abort(messages$setScenarioNoOverwrite())
  }
  if (inherits(id, "Scenario")) {
    # This branch returns before `.setScenario_impl()` runs, so the naming rule
    # is enforced here too. An all-unnamed `...` has no names attribute at all,
    # which would leave `.assertScenarioRecordAlone()` with nothing to report.
    .assertAuthoringFieldsNamed(dots)
    .assertScenarioRecordAlone(names(dots))
    return(do.call(project$setScenario, .scenarioRecordArgs(id)))
  }

  project$setScenario(id, ...)
}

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
  "readPopulationFromCSV",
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
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  n <- length(id)
  missingIds <- setdiff(id, names(self$definitions$scenarios))
  if (length(missingIds) > 0L) {
    cli::cli_abort(c(
      "Cannot modify scenario {.val {missingIds}}: it does not exist.",
      "i" = "Use {.fn addScenario} to create it first."
    ))
  }

  dots <- list(...)
  .assertAuthoringFieldsNamed(dots)
  # A name that is not a scenario field would otherwise be aligned as a
  # per-definition field and then quietly dropped when nothing applies it.
  unknownFields <- setdiff(names(dots), .settableScenarioFields)
  if (length(unknownFields) > 0L) {
    cli::cli_abort(messages$setScenarioUnknownFields(
      unknownFields,
      .settableScenarioFields
    ))
  }
  if ("simulationTime" %in% names(dots)) {
    # `x[name] <- list(value)` keeps a supplied NULL (which clears the field) as
    # a present-but-NULL element, where `x$name <- NULL` would drop the name and
    # turn "clear it" into "leave it untouched".
    dots["simulationTime"] <- list(
      .asSimulationTimeString(dots$simulationTime, n = n)
    )
  }
  wholeNames <- intersect(
    c("parameterSets", "initialConditions", "outputPaths", "solverSettings"),
    names(dots)
  )
  scalarSupplied <- dots[setdiff(names(dots), wholeNames)]
  wholeSupplied <- dots[wholeNames]
  if ("solverSettings" %in% wholeNames) {
    # Wrapped so `.wholeField()` cannot read one block of N settings in an
    # N-id call as one setting per id: each id gets the whole block. The
    # `[` form keeps a supplied NULL, which clears the block.
    wholeSupplied["solverSettings"] <- list(
      rep(list(dots[["solverSettings"]]), n)
    )
  }

  perDefinition <- .alignAuthoringArgs(
    id,
    scalarFields = scalarSupplied,
    wholeFields = wholeSupplied
  )
  suppliedNames <- names(dots)

  call <- .call
  updated <- .collectCanonicalizedRefs(lapply(seq_len(n), function(i) {
    .setOneScenario(
      self,
      id[[i]],
      perDefinition[[i]][suppliedNames],
      call = call
    )
  }))

  scenarios <- private$.getSection("scenarios")
  for (i in seq_len(n)) {
    scenarios[[id[[i]]]] <- updated[[i]]
  }
  private$.setSection("scenarios", scenarios)
  invisible(self)
}

# Apply a partial-update field set to one existing scenario, returning the
# updated `Scenario` record. `fields` carries only the names the caller
# supplied (a present-but-NULL field clears it). Runs the same FK + apply
# logic the scalar `setScenario()` always has. Aborts naming the scenario.
#
# @keywords internal
# @noRd
.setOneScenario <- function(project, id, fields, call = rlang::caller_env()) {
  sc <- project$definitions$scenarios[[id]]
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
        project$definitions$parameterSets,
        "project$definitions$parameterSets"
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

  if (length(errors) > 0L) {
    cli::cli_abort(
      c(
        "Cannot modify scenario {.val {id}}:",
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
      if (is.null(fields$simulationTime)) {
        NULL
      } else {
        .parseSimulationTimeIntervals(fields$simulationTime)
      }
    )
  }
  if ("simulationTimeUnit" %in% supplied) {
    sc$simulationTimeUnit <- fields$simulationTimeUnit
  }
  if ("steadyState" %in% supplied) {
    sc$steadyState <- fields$steadyState
  }
  if ("steadyStateTime" %in% supplied || "steadyStateTimeUnit" %in% supplied) {
    # steadyStateTime is stored in the base unit (minutes). When a value is
    # supplied it is interpreted under the effective unit (the newly supplied
    # unit if given, else the record's current unit) and converted to the base
    # value. A unit-only change is a pure relabel: it updates the declared unit
    # while leaving the stored base value untouched (converting there would
    # rescale the physical duration).
    newUnit <- if ("steadyStateTimeUnit" %in% supplied) {
      fields$steadyStateTimeUnit
    } else {
      sc$steadyStateTimeUnit
    }
    sc$steadyStateTimeUnit <- newUnit
    if ("steadyStateTime" %in% supplied) {
      sc$steadyStateTime <- if (is.null(newUnit)) {
        fields$steadyStateTime
      } else {
        ospsuite::toBaseUnit(
          quantityOrDimension = ospsuite::ospDimensions$Time,
          values = fields$steadyStateTime,
          unit = newUnit
        )
      }
    }
  }
  if ("overwriteFormulasInSS" %in% supplied) {
    sc$overwriteFormulasInSS <- fields$overwriteFormulasInSS
  }
  if ("readPopulationFromCSV" %in% supplied) {
    sc$readPopulationFromCSV <- fields$readPopulationFromCSV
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
#' @description Creates a deep copy of the scenario currently keyed `id` under
#'   `newId`, leaving the original untouched. The copy is a new definition
#'   written through to `newId` (the in-memory store and the on-disk project
#'   both gain an independent scenario). The copy has no `label`, since the
#'   label names the original; give it one with `setScenario(project, newId,
#'   label = ...)`.
#'
#'   Both `id` and `newId` are canonicalized the same way [addScenario()]
#'   canonicalizes an id (lowercased, made a safe single-path-segment id, with
#'   a warning when the value changed).
#'
#' @param project A `Project` object.
#' @param id Character. Id of the scenario to copy; must exist in
#'   `scenarios` definitions (after canonicalization).
#' @param newId Character. Id for the new copy; its canonical form must not
#'   already belong to an existing scenario.
#'
#' @returns The `project` object, invisibly.
#' @export
#' @family scenario
duplicateScenario <- function(project, id, newId) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$duplicateScenario(id, newId)
}

# Implementation behind `project$duplicateScenario()` / `duplicateScenario()`.
#
# @keywords internal
# @noRd
.duplicateScenario_impl <- function(self, private, id, newId, .call) {
  rlang::local_error_call(.call)
  id <- .assertNonEmptyString(id, "id")
  newId <- .assertNonEmptyString(newId, "newId")

  id <- .canonicalizeId(id)
  .assertScenarioExists(self, id, "duplicate")
  newId <- .canonicalizeId(newId)
  .assertScenarioTargetFree(self, newId)

  # A `Scenario` is a plain-data list with copy semantics, so this is already a
  # deep, independent copy; only its id has to follow the new key. The label
  # names the original scenario, so the copy starts without one.
  copy <- private$.getSection("scenarios")[[id]]
  copy$id <- newId
  copy["label"] <- list(NULL)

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

# Translate a parsed `Scenario` record into the named argument list
# `addScenario()` / `setScenario()` take, so a scenario read out of a project can
# be handed straight back to the function that authors one.
#
# The record's fields carry the argument names, so only three shapes differ:
# the `id -> path` map of `outputPaths` becomes its ids again, the base-unit
# `steadyStateTime` returns to its declared unit, and the derived
# `simulationType` is dropped because it is not an argument. A list of
# `simulationTime` intervals is passed as it is, since the authoring functions
# take that shape.
#
# A field whose authoring default is "none" (`.scenarioClearableFields`, and the
# reference vectors, passed empty when the record has none) is always passed, so
# a record handed to `setScenario()` clears what the record leaves empty, and
# `addScenario()` gets the value its default would give anyway. Any other `NULL`
# field is dropped, so the authoring default applies: that is what keeps
# `steadyStateTime` / `steadyStateTimeUnit` round-tripping when the record
# declares no unit.
#
# @keywords internal
# @noRd
.scenarioRecordArgs <- function(record) {
  fields <- setdiff(.scenarioFieldNames, "simulationType")
  args <- lapply(stats::setNames(fields, fields), function(f) record[[f]])
  args$outputPaths <- names(record$outputPaths) %||% record$outputPaths
  for (field in c("parameterSets", "initialConditions", "outputPaths")) {
    args[field] <- list(args[[field]] %||% character(0))
  }
  args["steadyStateTime"] <- list(
    if (!is.null(record$steadyStateTimeUnit)) {
      ospsuite::toUnit(
        quantityOrDimension = ospsuite::ospDimensions$Time,
        values = record$steadyStateTime,
        targetUnit = record$steadyStateTimeUnit
      )
    }
  )
  if (length(args$solverSettings) == 0L) {
    args["solverSettings"] <- list(NULL)
  }
  keep <- !vapply(args, is.null, logical(1)) |
    names(args) %in% .scenarioClearableFields
  args[keep]
}

# The optional scenario fields whose authoring default is `NULL`, so passing
# `NULL` for one means "this scenario has none".
#
# @keywords internal
# @noRd
.scenarioClearableFields <- c(
  "label",
  "individual",
  "population",
  "application",
  "simulationTime",
  "solverSettings"
)

# Abort when a `Scenario` record is passed as `id` alongside field arguments.
# The record is the whole field set, so an accompanying field would be silently
# ignored; edit the record's own field and pass it back, or name the id instead
# of the record. `extra` is the field names the caller was given, which each
# entrypoint reads off its own arguments: `setScenario()` from its `...`,
# `addScenario()` from `match.call()` plus the one field its formals let through
# positionally.
#
# @keywords internal
# @noRd
.assertScenarioRecordAlone <- function(extra, errorCall = rlang::caller_env()) {
  if (length(extra) > 0L) {
    cli::cli_abort(messages$scenarioRecordWithFields(extra), call = errorCall)
  }
  invisible(NULL)
}

# The field names an `addScenario()` call carried alongside a `Scenario` record.
# `call` is the caller's `match.call()`, whose names cover every named argument;
# `modelFileMissing` covers the one field that can be passed positionally (and a
# further positional argument implies it was).
#
# @keywords internal
# @noRd
.addScenarioExtraFields <- function(call, modelFileMissing) {
  extra <- setdiff(names(call), c("", "project", "id", "overwrite"))
  if (!modelFileMissing) {
    extra <- union("modelFile", extra)
  }
  extra
}

# Bring a `simulationTime` authoring argument to the one string form the rest of
# the pipeline reads, so `addScenario()` and `setScenario()` accept the numeric
# time grid as readily as the string. A length-3 numeric vector
# `c(start, end, resolution)` is one interval, and a character value passes
# through untouched, which is how several intervals stay expressible in one
# string ("0, 42, 48; 48, 96, 24"). Converting here, ahead of
# `.alignAuthoringArgs()`, is what keeps a length-3 numeric from being read as
# three per-definition values.
#
# A list is read two ways, and `n` (the id count) decides which: one element per
# id is the documented per-definition form, and any other length is one
# multi-interval grid applied to every id. That second reading is the shape a
# parsed scenario's own `simulationTime` carries, so a scenario's time grid can
# be handed straight back. `n = NULL` means the caller does not know the id count
# yet because it derives it from these very lengths
# (`createScenariosFromPKML()`), so there every list is one element per id.
#
# @keywords internal
# @noRd
.asSimulationTimeString <- function(
  simulationTime,
  n = NULL,
  call = rlang::caller_env()
) {
  if (is.null(simulationTime) || is.character(simulationTime)) {
    return(simulationTime)
  }
  if (length(simulationTime) == 0L) {
    return(NULL)
  }
  perId <- is.list(simulationTime) &&
    (is.null(n) || length(simulationTime) == n)
  if (perId) {
    return(vapply(
      simulationTime,
      .simulationTimeIntervalString,
      character(1),
      call = call
    ))
  }
  .simulationTimeIntervalString(simulationTime, call = call)
}

# One scenario's time grid as a string. Accepts the string form verbatim, turns
# `c(start, end, resolution)` into "start, end, resolution", and joins a list of
# intervals (the parsed record's shape) into "a, b, c; d, e, f"; anything else
# aborts naming the accepted forms. The intervals themselves (positive
# resolution, start before end) are checked later, by
# `.parseSimulationTimeIntervals()`.
#
# @keywords internal
# @noRd
.simulationTimeIntervalString <- function(value, call = rlang::caller_env()) {
  if (is.character(value) && length(value) == 1L && !is.na(value)) {
    return(value)
  }
  if (is.list(value)) {
    return(paste(
      vapply(value, .simulationTimeIntervalString, character(1), call = call),
      collapse = "; "
    ))
  }
  if (!is.numeric(value) || length(value) != 3L || anyNA(value)) {
    cli::cli_abort(messages$invalidSimulationTimeArgument(), call = call)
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
  if (
    !is.character(value) ||
      length(value) == 0L ||
      any(is.na(value)) ||
      any(nchar(value) == 0)
  ) {
    return(paste0(
      argName,
      " must be a non-empty character vector with no NA or empty entries"
    ))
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
