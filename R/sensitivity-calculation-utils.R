# dataframe extraction helpers ------------------------------

#' Extract PK parameters dataframe from a list of `SimulationResults` objects
#'
#' This function processes simulation result batches by parameterPath and
#' extracts PK parameters into a dataframe.
#'
#' @param simulationResultsBatch List of simulation result batches.
#' @param parameterPaths List of parameter paths corresponding to the simulation
#' results.
#' @param customOutputFunctions Optional list of custom output functions. The sensitivities
#' will be calculated for the outputs of these functions.
#'
#' @returns A dataframe containing the PK parameters (or values of custom
#' function) from all simulation results.
#'
#' @keywords internal
#' @noRd
.simulationResultsBatchToPKDataFrame <- function(
  simulationResultsBatch,
  parameterPaths,
  customOutputFunctions
) {
  batchResultsList <- list()

  for (i in seq_along(simulationResultsBatch)) {
    batchResultsList[[i]] <- .simulationResultsToPKDataFrame(
      simulationResultsBatch[[i]],
      parameterPaths[i],
      customOutputFunctions
    )
  }
  pkDataFrame <- dplyr::bind_rows(batchResultsList)

  return(pkDataFrame)
}

#' Calculate PK parameters dataframe from simulation results
#'
#' This function calculates standard PK analyses from simulation results and
#' converts them into a dataframe. If custom output functions are provided, it
#' calculates user-defined PK analyses and integrates them with the standard PK
#' data.
#'
#' @param simulationResults List of simulation results from which PK analyses
#'   are to be calculated.
#' @param parameterPath Path to the parameter in the simulation results.
#' @param customOutputFunctions Optional list of custom output functions for
#'   user-defined PK analyses.
#'
#' @returns A dataframe containing the combined standard and user-defined PK
#'   data.
#'
#' @keywords internal
#' @noRd
.simulationResultsToPKDataFrame <- function(
  simulationResults,
  parameterPath,
  customOutputFunctions = NULL
) {
  # When every run for this parameter failed, the nesting step in
  # `sensitivityCalculation()` dropped all results and `simulationResults` is an
  # empty list. There is nothing to extract, so warn and return an empty frame
  # with the expected columns rather than erroring downstream in `rename()`.
  if (length(simulationResults) == 0) {
    cli::cli_warn(messages$sensitivityAllRunsFailed(parameterPath))
    return(.emptyPKDataFrame())
  }

  # calculate standard pkAnalyses
  pkDataList <- userPKDataList <-
    stats::setNames(
      vector("list", length(simulationResults)),
      names(simulationResults)
    )
  for (simResult in names(simulationResults)) {
    pkDataFrame <- ospsuite::pkAnalysesToDataFrame(
      ospsuite::calculatePKAnalyses(
        simulationResults[[simResult]]
      )
    )
    pkDataList[[simResult]] <- pkDataFrame
  }
  pkData <- dplyr::bind_rows(pkDataList, .id = "ParameterFactor")

  # calculate user-defined pkAnalyses
  if (!is.null(customOutputFunctions)) {
    for (simResult in names(simulationResults)) {
      userPKDataFrame <- .calculateCustomPK(
        simulationResults[[simResult]],
        customOutputFunctions
      )
      userPKDataList[[simResult]] <- userPKDataFrame
    }
    userPKData <- dplyr::bind_rows(userPKDataList, .id = "ParameterFactor")
  } else {
    userPKData <- data.frame()
  }

  # combine standard and user-defined PK data
  pkData <- dplyr::bind_rows(pkData, userPKData)

  # modify and format data
  pkData <- dplyr::rename(
    pkData,
    OutputPath = QuantityPath,
    PKParameter = Parameter,
    PKParameterValue = Value
  )

  pkData <- .addParameterColumns(pkData, simulationResults, parameterPath)
  pkData <- dplyr::group_by(pkData, ParameterPath, PKParameter) |>
    dplyr::group_modify(.f = ~ .computePercentChange(.x, .y)) |>
    dplyr::ungroup()

  pkData <- dplyr::select(pkData, -dplyr::any_of("IndividualId"))
  pkData <- dplyr::relocate(
    pkData,
    "OutputPath",
    dplyr::starts_with("Parameter"),
    dplyr::starts_with("PK"),
    Unit
  ) |>
    dplyr::arrange(ParameterPath, PKParameter, ParameterFactor)

  return(pkData)
}

#' Empty PK parameter data frame
#'
#' Returns a zero-row data frame with the columns produced by
#' `.simulationResultsToPKDataFrame()`, used when every run for a parameter
#' failed and no PK data can be extracted.
#'
#' @keywords internal
#' @noRd
.emptyPKDataFrame <- function() {
  data.frame(
    OutputPath = character(0),
    ParameterPath = character(0),
    ParameterFactor = numeric(0),
    ParameterValue = numeric(0),
    ParameterUnit = character(0),
    ParameterPathUserName = character(0),
    PKParameter = character(0),
    PKParameterValue = numeric(0),
    PKPercentChange = numeric(0),
    Unit = character(0),
    SensitivityPKParameter = numeric(0),
    stringsAsFactors = FALSE
  )
}

# dataframe modification helpers ------------------------------

#' Calculate custom PK values
#'
#' This function calculates user-defined PK values from simulation results using
#' custom output functions.
#'
#' @param simulationResults `SimulationResults` object containing the simulation
#'   data.
#' @param customOutputFunctions Named list of custom output functions to
#'   calculate PK values.
#'
#' @returns A dataframe containing the custom PK values.
#'
#' @keywords internal
#' @noRd
.calculateCustomPK <- function(simulationResults, customOutputFunctions) {
  # validate customOutputFunctions
  .validateIsNamedList(customOutputFunctions, nullAllowed = TRUE)
  ospsuite.utils::validateIsOfType(
    customOutputFunctions,
    "function",
    nullAllowed = TRUE
  )

  # extract all output paths
  outputPaths <- simulationResults$allQuantityPaths

  # extract simulation result values
  simulationResultsDf <- ospsuite::simulationResultsToDataFrame(
    simulationResults
  )

  userPKValuePathList <- stats::setNames(
    vector("list", length(outputPaths)),
    outputPaths
  )

  for (outputPath in outputPaths) {
    # filter the data frame for the current output path
    outputData <- dplyr::filter(simulationResultsDf, paths == outputPath)
    x <- outputData$Time
    y <- outputData$simulationValues

    userPKValueList <- stats::setNames(
      vector("list", length(customOutputFunctions)),
      names(customOutputFunctions)
    )

    # calculate user-defined PK values using user-defined functions
    for (customFunctionName in names(customOutputFunctions)) {
      customOutputFunction <- customOutputFunctions[[customFunctionName]]
      formalNames <- names(formals(customOutputFunction))

      # user-defined functions should have either 'x', 'y',
      # or both 'x' and 'y' as parameters
      userPKValue <- switch(
        paste(sort(formalNames), collapse = ","),
        "x,y" = customOutputFunction(x = x, y = y),
        "x" = customOutputFunction(x = x),
        "y" = customOutputFunction(y = y),
        cli::cli_abort(messages$invalidCustomFunctionParameters(formalNames))
      )

      userPKValueList[[customFunctionName]] <- data.frame(
        Parameter = customFunctionName,
        Value = userPKValue,
        IndividualId = simulationResults$allIndividualIds[1],
        QuantityPath = outputPath,
        Unit = NA
      )
    }
    userPKValuePathList[[outputPath]] <- dplyr::bind_rows(userPKValueList)
  }

  # combined and prepare PK data to match calculatePKAnalyses() output
  userPKDataFrame <- dplyr::bind_rows(userPKValuePathList)
  userPKDataFrame <- dplyr::select(
    userPKDataFrame,
    IndividualId,
    QuantityPath,
    Parameter,
    Value,
    Unit
  )

  return(userPKDataFrame)
}

#' @title Percent change in PK parameters
#'
#' @description Compute %change in PK parameters and their sensitivity
#'
#' @param data A dataframe returned by `pkAnalysesAsDataFrame()` and with
#'   columns renamed to follow `UpperCamel` case.
#' @param groupKeys Optional one-row data frame of grouping keys as supplied by
#'   `dplyr::group_modify()`. `group_modify()` strips the grouping columns
#'   (`ParameterPath`, `PKParameter`) from `data`, so the keys are read from here
#'   to give the missing-baseline warning meaningful context. When called
#'   directly (outside `group_modify()`) the keys are taken from `data` instead.
#'
#' @keywords internal
#' @noRd
.computePercentChange <- function(data, groupKeys = NULL) {
  # baseline values with a scaling of 1, i.e. no scaling
  baseDataFrame <- dplyr::filter(data, ParameterFactor == 1.0)

  # Handle case where no baseline data (ParameterFactor == 1.0) exists
  if (nrow(baseDataFrame) == 0) {
    parameterPath <- groupKeys$ParameterPath %||% unique(data$ParameterPath)
    pkParameter <- groupKeys$PKParameter %||% unique(data$PKParameter)

    cli::cli_warn(
      messages$sensitivityPKParameterNotCalculated(
        parameterPath[1],
        pkParameter[1]
      )
    )

    return(
      dplyr::mutate(
        data,
        PKPercentChange = NA_real_,
        SensitivityPKParameter = NA_real_
      )
    )
  }

  # Join the per-OutputPath baseline values back onto every row so that values
  # align by OutputPath instead of relying on silent vector recycling, which is
  # only correct when rows happen to be ordered output-major.
  baseValues <- baseDataFrame |>
    dplyr::select(
      OutputPath,
      ParameterBaseValue = ParameterValue,
      PKParameterBaseValue = PKParameterValue
    )

  # add columns with %change and sensitivity
  # reference: https://docs.open-systems-pharmacology.org/shared-tools-and-example-workflows/sensitivity-analysis#mathematical-background
  data |>
    dplyr::left_join(baseValues, by = "OutputPath") |>
    dplyr::mutate(
      PKPercentChange = ((PKParameterValue - PKParameterBaseValue) /
        PKParameterBaseValue) *
        100,
      # delta PK / PK
      SensitivityPKParameter = ((PKParameterValue - PKParameterBaseValue) /
        PKParameterBaseValue) *
        # p / delta p
        (ParameterBaseValue / (ParameterValue - ParameterBaseValue))
    ) |>
    dplyr::select(-ParameterBaseValue, -PKParameterBaseValue)
}

#' @keywords internal
#' @noRd
.convertToWide <- function(
  data,
  pkParameterNames = names(ospsuite::StandardPKParameter)
) {
  dataWide <- tidyr::pivot_wider(
    data,
    names_from = PKParameter,
    values_from = c(
      PKParameterValue,
      Unit,
      PKPercentChange,
      SensitivityPKParameter
    ),
    names_glue = "{PKParameter}_{.value}"
  ) |>
    dplyr::rename_all(
      ~ stringr::str_remove(.x, "PK$|PKParameter$|_PKParameterValue")
    ) |>
    # metrics for each parameter are grouped together
    dplyr::select(
      dplyr::matches("Output|^Parameter"),
      dplyr::matches(pkParameterNames)
    ) |>
    dplyr::arrange(OutputPath)

  return(dataWide)
}

#' @title Add columns with details about parameter paths
#'
#' @description
#'
#' Adds columns with additional details about parameter paths:
#' - name,
#' - reference values
#' - scaled values
#'
#' @param data A dataframe returned by `pkAnalysesAsDataFrame()` or by
#'   `simulationResultsToDataFrame()`.
#' @param simulationResults List of simulation results the parameter details are
#'   read from.
#' @param parameterPath Path to the parameter in the simulation results.
#'
#' @note Note that the function will work only with a single parameter path.
#'
#' @keywords internal
#' @noRd
.addParameterColumns <- function(data, simulationResults, parameterPath) {
  parameter <- ospsuite::getAllParametersMatching(
    parameterPath,
    purrr::pluck(simulationResults, 1L, "simulation")
  )

  data |>
    dplyr::mutate(
      ParameterPath = purrr::pluck(parameter[[1]], "path"),
      ParameterValue = purrr::pluck(parameter[[1]], "value"),
      ParameterUnit = purrr::pluck(parameter[[1]], "unit"),
      ParameterFactor = as.numeric(ParameterFactor),
      ParameterPathUserName = names(parameterPath) %||% NA_character_,
    ) |>
    dplyr::mutate(ParameterValue = ParameterValue * ParameterFactor)
}

#' Match parameter factors within a relative tolerance
#'
#' Compares `x` against each value in `y`, returning a logical vector the same
#' length as `y`. Uses a relative tolerance so that a user-typed reciprocal
#' (e.g. `3.333333`) matches a computed one (e.g. `1 / 0.3`), which
#' `dplyr::near()`'s much tighter absolute tolerance would reject.
#'
#' @keywords internal
#' @noRd
.factorsMatch <- function(x, y, tol = 1e-4) {
  abs(x - y) <= tol * pmax(abs(x), abs(y), 1)
}

# variationRange handlers -------------------------------------------------

#' @title Validate variation range vector
#'
#' @description
#'
#' Checks that the values entered to vary parameter:
#'
#' - are all numeric
#' - are all unique
#' - include base scaling (i.e. a scaling of 1.0)
#'
#' @param variationRange A numeric vector of values representing scaling
#'   factors.
#'
#' @keywords internal
#' @noRd
.validateVariationRange <- function(variationRange) {
  # only numbers allowed
  ospsuite.utils::validateIsNumeric(variationRange)

  # extract only unique values
  variationRange <- unique(variationRange)

  # if there is no scaling factor of 1.0 (corresponding to no scaling), add it
  if (!any(dplyr::near(1.0, variationRange))) {
    variationRange <- c(1.0, variationRange)
  }

  # return sorted vector of scaling values
  return(sort(variationRange))
}

#' Normalize variation range to a list
#'
#' Ensures that `variationRange` is normalized to a list, either by converting a
#' vector or validating that a provided list is of the correct length matching
#' `parameterPaths`.
#'
#' @param variationRange A vector or list of variation values.
#' @param parameterPaths A single or a vector of the parameter path(s) to be
#'   varied.
#' @returns A named list of `variationRange` values.
#'
#' @keywords internal
#' @noRd
.normalizeVariationRange <- function(variationRange, parameterPaths) {
  variationRange <- ospsuite.utils::toList(variationRange)

  if (length(variationRange) == 1) {
    # Ensure the lengths of variationRange and parameterPath are equal
    variationRange <- rep(variationRange, length(parameterPaths))
  } else if (length(variationRange) != length(parameterPaths)) {
    cli::cli_abort(
      messages$invalidVariationRangeLength()
    )
  }

  names(variationRange) <- parameterPaths

  return(variationRange)
}

#' Transform variation range from absolute to relative
#'
#' This function transforms absolute values in `variationRange` to relative
#' values based on `initialValues` when `variationType` is set to "absolute".
#'
#' @param variationRange A named list of variation values (absolute or
#'   relative).
#' @param initialValues A named list of initial parameter values.
#' @param variationType A string specifying the variation type ("absolute" or
#'   "relative").
#' @returns A list of transformed variationRange values.
#'
#' @keywords internal
#' @noRd
.transformVariationRange <- function(
  variationRange,
  initialValues,
  variationType
) {
  if (variationType == "absolute") {
    # Absolute targets are converted to relative scaling factors by dividing by
    # the initial value. A parameter with an initial value of 0 has no
    # multiplicative scaling that reaches a non-zero target, so dividing would
    # silently produce Inf/NaN factors and undiagnosed batch failures. Guard it.
    zeroInitial <- names(initialValues)[initialValues == 0]
    if (length(zeroInitial) > 0) {
      cli::cli_abort(messages$absoluteVariationZeroInitialValue(zeroInitial))
    }
    variationRange <- purrr::map2(variationRange, initialValues, ~ .x / .y)
  }

  return(variationRange)
}

# validation helpers ------------------------------

#' Validate a character vector
#'
#' @param object An object or a vector of type `character`.
#' @param nullAllowed Boolean flag if `NULL` is accepted for the object. If
#'   `TRUE`, `NULL` always returns TRUE, otherwise `NULL` returns FALSE. Default
#'   is `FALSE`.
#'
#' @return `NULL` if the entered object is a valid character vector, otherwise
#' produces an error. Also accepts `NULL` as input if `nullAllowed` is set to
#' `TRUE`.
#'
#' @keywords internal
#' @noRd
.validateCharVector <- function(object, nullAllowed = FALSE) {
  objectName <- deparse(substitute(object))
  objectType <- "character"

  # Handle NULL
  if (is.null(object)) {
    if (nullAllowed) {
      return(invisible(NULL))
    }
    cli::cli_abort(
      messages$errorWrongType(objectName, class(object)[1], objectType)
    )
  }

  # Check if the argument is of type character
  if (!(is.atomic(object) && typeof(object) == objectType)) {
    cli::cli_abort(
      messages$errorWrongType(objectName, class(object)[1], objectType)
    )
  }

  # Ensure all values are distinct
  if (!ospsuite.utils::hasOnlyDistinctValues(object)) {
    cli::cli_abort(messages$errorDuplicatedValues())
  }

  # Check for empty string values
  if (any(!nzchar(object))) {
    cli::cli_abort(messages$errorEmptyString(objectName))
  }
}


#' Inform user if any non-standard PK parameters have been specified
#'
#' @keywords internal
#' @noRd
.validatePKParameters <- function(pkParameters) {
  if (
    !is.null(pkParameters) &&
      !ospsuite.utils::isIncluded(pkParameters, ospsuite::allPKParameterNames())
  ) {
    nsPKNames <- pkParameters[
      !pkParameters %in% ospsuite::allPKParameterNames()
    ]

    cli::cli_inform(messages$nonStandardPKParametersNotCalculated(nsPKNames))
  }
}

#' Validate Named List
#'
#' Check if the object is a named list. Allows NULL if `nullAllowed` is TRUE.
#'
#' @param object The object to validate.
#' @param nullAllowed Logical. If TRUE, allows NULL. Default is FALSE.
#' @keywords internal
#' @noRd
.validateIsNamedList <- function(
  object,
  nullAllowed = FALSE,
  call = rlang::caller_env()
) {
  ospsuite.utils::validateIsOfType(object, "list", nullAllowed = nullAllowed)

  if (!is.null(object)) {
    listNames <- names(object)
    argName <- deparse(substitute(object))
    if (ospsuite.utils::hasEmptyStrings(listNames)) {
      # `call` attributes the abort to the public function the user called,
      # rather than to this internal validator.
      cli::cli_abort(messages$notNamedList(argName), call = call)
    }
  }
}

# plotting helpers ------------------------------

#' Filter out data not needed for plotting
#'
#' @param data Internal data frame used while plotting.
#' @inheritParams sensitivitySpiderPlot
#'
#' @keywords internal
#' @noRd
.filterPlottingData <- function(
  data,
  outputPaths = NULL,
  parameterPaths = NULL,
  pkParameters = NULL
) {
  if (!is.null(outputPaths)) {
    data <- dplyr::filter(data, OutputPath %in% outputPaths)
  }

  if (!is.null(parameterPaths)) {
    data <- dplyr::filter(data, ParameterPath %in% parameterPaths)
  }

  if (!is.null(pkParameters)) {
    data <- dplyr::filter(data, PKParameter %in% pkParameters)
  }

  return(data)
}


# save / load SensitivityCalculation ------------

#' Simulation of the first retained `SimulationResults`
#'
#' The nested `simulationResults` structure drops entries whose runs all failed,
#' so individual per-parameter buckets (and their factor entries) may be empty.
#' Returns the `Simulation` of the first retained result, scanning across
#' parameters and factors, rather than assuming `[[1]][[1]]` exists.
#'
#' @param simulationResults The nested `simulationResults` list from a
#'   `SensitivityCalculation`.
#'
#' @keywords internal
#' @noRd
.firstRetainedSimulation <- function(simulationResults) {
  for (parameterResults in simulationResults) {
    for (simulationResult in parameterResults) {
      if (!is.null(simulationResult)) {
        return(simulationResult$simulation)
      }
    }
  }
  cli::cli_abort(messages$noRetainedSimulationResults())
}

#' Save Sensitivity Calculation Results
#'
#' Saves the results of a sensitivity analysis to a specified directory,
#' including metadata and simulation output required for restoring or sharing
#' the analysis. The underlying simulation is written to `simulation.pkml` in the
#' same directory so the saved calculation is self-contained and can be reloaded
#' without access to the original simulation file.
#'
#' @param sensitivityCalculation A named list of class `SensitivityCalculation`
#'   as returned by [sensitivityCalculation()], containing `simulationResults`,
#'   `outputPaths`, `parameterPaths`, and `pkData`.
#' @param outputDir A character string specifying the path to the directory
#'   where the results should be saved.
#' @param overwrite Logical. If `TRUE`, an existing directory at `outputDir`
#'   will be deleted and replaced. Default is `FALSE`.
#'
#' @return Invisibly returns `NULL`. Results are saved to disk in the specified
#' folder.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' sensitivityCalculation <- sensitivityCalculation(
#'   simulation = mySim,
#'   outputPaths = "Organism|PeripheralVenousBlood|Drug|Plasma",
#'   parameterPaths = c("Drug|Lipophilicity", "Application|Dose")
#' )
#'
#' saveSensitivityCalculation(
#'   sensitivityCalculation,
#'   outputDir = "output/my-sensitivity",
#'   overwrite = TRUE
#' )
#' }
saveSensitivityCalculation <- function(
  sensitivityCalculation,
  outputDir,
  overwrite = FALSE
) {
  ospsuite.utils::validateIsOfType(
    sensitivityCalculation,
    "SensitivityCalculation"
  )
  ospsuite.utils::validateIsString(outputDir)
  ospsuite.utils::validateIsLogical(overwrite)

  if (dir.exists(outputDir)) {
    if (!overwrite) {
      cli::cli_abort(messages$outputDirExists(outputDir))
    }

    contents <- list.files(outputDir, all.files = TRUE, no.. = TRUE)
    if (interactive() && length(contents) > 0) {
      answer <- utils::menu(
        title = messages$promptDeleteOutputDir(outputDir),
        choices = c("Yes", "No")
      )
      if (answer != 1L) {
        cli::cli_abort(messages$abortedByUser())
      }
    }

    .deletePaths(outputDir, recursive = TRUE)
  }

  dir.create(outputDir, recursive = TRUE)

  simulationResults <- sensitivityCalculation$simulationResults

  # Store the simulation source path so it can be reloaded later. The first
  # parameter bucket can be empty when all of its runs failed, so locate the
  # first retained result rather than assuming `[[1]][[1]]` exists.
  simulation <- .firstRetainedSimulation(simulationResults)
  simFilePath <- simulation$sourceFile
  sensitivityCalculation$simFilePath <- simFilePath

  # Save the simulation itself into the output folder so the saved calculation
  # is self-contained and can be reloaded even when the original source file is
  # unavailable (e.g. moved, renamed, or the folder shared with another user).
  ospsuite::saveSimulation(
    simulation = simulation,
    filePath = file.path(outputDir, "simulation.pkml")
  )

  # Export each SimulationResults object to CSV
  for (i in seq_along(simulationResults)) {
    for (j in seq_along(simulationResults[[i]])) {
      fileName <- sprintf("simulationResult_%03d_%03d.csv", i, j)
      filePath <- file.path(outputDir, fileName)
      ospsuite::exportResultsToCSV(
        simulationResults[[i]][[j]],
        filePath
      )
      # Clear `SimulationResults` while preserving named list structure
      simulationResults[[i]][[j]] <- list(NULL)
    }
  }

  # save sensitivityCalculation w/o `SimulationResults`
  sensitivityCalculation$simulationResults <- simulationResults
  saveRDS(
    sensitivityCalculation,
    file.path(outputDir, "sensitivityCalculation.meta")
  )

  invisible(NULL)
}

#' Load Sensitivity Calculation Results
#'
#' Restores a previously saved sensitivity calculation from a directory created
#' with [saveSensitivityCalculation()]. If no simulation object is provided, the
#' function loads the `simulation.pkml` bundled in the directory, falling back to
#' the simulation file path stored in the metadata for folders saved before the
#' pkml was bundled.
#'
#' @param outputDir Path to the directory containing the saved sensitivity
#'   calculation files.
#' @param simulation Optional. A `Simulation` object. If not provided, the
#'   function loads the `simulation.pkml` bundled in `outputDir`, or, if absent,
#'   the simulation stored at the source path recorded in the metadata.
#'
#' @return A named list of class `SensitivityCalculation`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Load sensitivity analysis result from disk
#' sensitivityCalculation <- loadSensitivityCalculation("output/my-sensitivity")
#' }
loadSensitivityCalculation <- function(outputDir, simulation = NULL) {
  ospsuite.utils::validateIsString(outputDir)
  ospsuite.utils::validateIsOfType(simulation, "Simulation", nullAllowed = TRUE)

  metaPath <- file.path(outputDir, "sensitivityCalculation.meta")
  if (!file.exists(metaPath)) {
    cli::cli_abort(messages$sensitivityCalculationNotFound(metaPath))
  }

  # Load sensitivityCalculation structure
  sensitivityCalculation <- readRDS(metaPath)

  # Resolve the simulation if not provided explicitly. Prefer the pkml bundled
  # in `outputDir` (self-contained, portable) and fall back to the source path
  # stored in the metadata for folders saved before the pkml was bundled. Both
  # sources share the same error handling so callers get a consistent,
  # actionable message when loading fails (e.g. a corrupt bundled pkml).
  if (is.null(simulation)) {
    bundledSimPath <- file.path(outputDir, "simulation.pkml")
    simSource <- if (file.exists(bundledSimPath)) {
      bundledSimPath
    } else {
      sensitivityCalculation$simFilePath
    }
    simulation <- tryCatch(
      {
        ospsuite::loadSimulation(simSource)
      },
      error = function(e) {
        cli::cli_abort(
          messages$failedToLoadSimulation(simSource, e$message)
        )
      }
    )
  }

  # Locate simulation result files
  simResultFiles <- list.files(
    path = outputDir,
    pattern = "^simulationResult_\\d+_\\d+\\.csv$",
    full.names = TRUE
  )

  # One CSV was written per stored `SimulationResults` object, i.e. one per
  # (parameter, retained factor) entry in the nested `simulationResults`
  # structure. This count is robust to per-parameter variation ranges, absolute
  # variation (factors differ per parameter), and dropped failed runs, all of
  # which break the naive `parameters * factors` assumption.
  expectedCount <- sum(lengths(sensitivityCalculation$simulationResults))
  if (length(simResultFiles) != expectedCount) {
    cli::cli_abort(messages$corruptSensitivityCalculation(outputDir))
  }

  simulationResults <- sensitivityCalculation$simulationResults

  # Refill the structure by index using naming convention from export
  for (file in simResultFiles) {
    matches <- stringr::str_match(
      basename(file),
      "simulationResult_(\\d+)_(\\d+)\\.csv$"
    )
    i <- as.integer(matches[2])
    j <- as.integer(matches[3])

    simulationResult <- ospsuite::importResultsFromCSV(simulation, file)
    simulationResults[[i]][[j]] <- simulationResult

    if (
      !all(
        sensitivityCalculation$outputPaths %in%
          simulationResult$allQuantityPaths
      )
    ) {
      cli::cli_abort(messages$corruptSensitivityCalculation(outputDir))
    }
  }

  sensitivityCalculation$simFilePath <- NULL
  sensitivityCalculation$simulationResults <- simulationResults

  return(sensitivityCalculation)
}
