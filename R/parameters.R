# Section validation adapters ----
#
# Registered in `.validationAdapters` (R/validation.R) and called by
# `.runProjectValidation()`. The actual shape checks live in
# `.validateParameterSets()` / `.validateInitialConditions()` (in
# `R/validation.R`).

#' @keywords internal
#' @noRd
.parameterSetsValidatorAdapter <- function(project) {
  .parameterSetSectionValidatorAdapter(project, "parameterSets")
}

#' @keywords internal
#' @noRd
.initialConditionsValidatorAdapter <- function(project) {
  .validateInitialConditions(
    project$definitions$initialConditions,
    "initialConditions"
  )
}

#' @keywords internal
#' @noRd
.individualParameterSetsValidatorAdapter <- function(project) {
  .parameterSetSectionValidatorAdapter(project, "individualParameterSets")
}

#' @keywords internal
#' @noRd
.applicationParameterSetsValidatorAdapter <- function(project) {
  .parameterSetSectionValidatorAdapter(project, "applicationParameterSets")
}

# Parameter-set sections ----
#
# Parameter sets are kept in several project sections, one folder each: the
# general `parameterSets` (`definitions/parameter-sets/`) and the sections that
# group the sets of one kind of definition: `individualParameterSets`
# (`definitions/individual-parameter-sets/`) and `applicationParameterSets`
# (`definitions/application-parameter-sets/`). The sections hold the same
# `ParameterSet` records in the same file format and share one set of ids: a
# reference (a scenario's, an individual's or an application's `parameterSets`)
# resolves against all of them, so a set file moved from one folder to another
# keeps working. Code that reads or writes parameter sets goes through the
# helpers below rather than naming a section: the definition tree, the load,
# the `Project.json` writer, `print(project)`, the lookups, the run gate and the
# Excel import all read this list.
#
# Each entry, in lookup and print order:
#   - `kind`: the folder under `definitions/`.
#   - `definitionLabel`: the kind named in a definition-file error.
#   - `label`: the set's kind in an authoring message.
#   - `printLabel`: the line `print(project)` counts the section under.
#   - `legacyInlineKeys`: the `Project.json` keys of an earlier layout whose
#     sets load into this section.
#   - `warnIfEmpty`: whether `validateProject()` warns when the project has no
#     parameter set at all. Only one section warns, so the warning is given
#     once.
#
# Besides its entry here, a new section needs what cannot be listed: a private
# field `.<section>` in `Project` (R/project.R), an `add*` method and exported
# function (R/parameters.R), a validation adapter registered in
# `.validationAdapters` (R/validation.R), the workbook its sets go to in the
# Excel import and export (R/project-excel.R), and the docs.
#
# @keywords internal
# @noRd
.parameterSetSections <- list(
  parameterSets = list(
    kind = "parameter-sets",
    definitionLabel = "parameterSet",
    label = "general parameter set",
    printLabel = "Parameter Sets",
    legacyInlineKeys = "modelParameterSets",
    warnIfEmpty = TRUE
  ),
  individualParameterSets = list(
    kind = "individual-parameter-sets",
    definitionLabel = "individualParameterSet",
    label = "individual parameter set",
    printLabel = "Individual Parameter Sets",
    legacyInlineKeys = character(),
    warnIfEmpty = FALSE
  ),
  applicationParameterSets = list(
    kind = "application-parameter-sets",
    definitionLabel = "applicationParameterSet",
    label = "application parameter set",
    printLabel = "Application Parameter Sets",
    legacyInlineKeys = character(),
    warnIfEmpty = FALSE
  )
)

# The parameter-set section names, in lookup and print order.
#
# @keywords internal
# @noRd
.parameterSetSectionNames <- function() {
  names(.parameterSetSections)
}

# The shared body of the parameter-set validation adapters. The empty-section
# warning is given by the section whose `warnIfEmpty` is set, and only when no
# section holds a set: a project whose sets are all application sets has sets.
#
# @keywords internal
# @noRd
.parameterSetSectionValidatorAdapter <- function(project, section) {
  .validateParameterSets(
    project$definitions[[section]],
    section,
    warnIfEmpty = .parameterSetSections[[section]]$warnIfEmpty &&
      length(.parameterSetIds(project)) == 0L
  )
}

# Every parameter set of `project`, from all parameter-set sections, as one
# plain list keyed by set id. Ids are unique across the sections (the load and
# the authoring functions make sure of it), so no set hides another.
#
# @keywords internal
# @noRd
.allParameterSets <- function(project) {
  sets <- list()
  for (section in .parameterSetSectionNames()) {
    sets <- c(
      sets,
      .unwrapDefinitionList(project$definitions[[section]]) %||% list()
    )
  }
  sets
}

# Which section holds each parameter set of `project`: a character vector of
# section names, named by set id, read once from every section.
#
# @keywords internal
# @noRd
.parameterSetSectionMap <- function(project) {
  map <- character()
  for (section in .parameterSetSectionNames()) {
    ids <- names(project$definitions[[section]])
    map <- c(map, stats::setNames(rep(section, length(ids)), ids))
  }
  map
}

# The ids of every parameter set of `project`, across all sections.
#
# @keywords internal
# @noRd
.parameterSetIds <- function(project) {
  names(.parameterSetSectionMap(project)) %||% character()
}

# The section holding each of `ids`, `NA` for an id no section holds. With
# `canonical = TRUE` an id matches the set it canonicalizes onto, the way a
# reference resolves; otherwise it must be the set's id as stored.
#
# @keywords internal
# @noRd
.parameterSetSectionsOf <- function(project, ids, canonical = FALSE) {
  map <- .parameterSetSectionMap(project)
  keys <- names(map)
  if (canonical) {
    ids <- .canonicalizeForCompare(ids)
    keys <- .canonicalizeForCompare(keys)
  }
  unname(map[match(ids, keys)])
}

# The name of the section holding parameter set `id`, or `NULL` when no
# section holds it.
#
# @keywords internal
# @noRd
.parameterSetSectionOf <- function(project, id) {
  section <- .parameterSetSectionsOf(project, id)
  if (is.na(section)) NULL else section
}

# Abort when one of `id` is already a set of another parameter-set section than
# `section`. Replacing it there would leave two sets with one id, so this stops
# even when the caller passed `overwrite = TRUE`.
#
# @keywords internal
# @noRd
.assertParameterSetIdNotInOtherSection <- function(
  project,
  id,
  section,
  call = rlang::caller_env()
) {
  owners <- .parameterSetSectionsOf(project, id)
  clash <- which(!is.na(owners) & owners != section)
  if (length(clash) > 0L) {
    first <- clash[[1L]]
    cli::cli_abort(
      messages$parameterSetExistsInOtherSection(
        id[[first]],
        .parameterSetSections[[owners[[first]]]]$label
      ),
      call = call
    )
  }
  invisible(id)
}

# Abort when one set id is in more than one parameter-set section of a parsed
# project (`sections`, as `.parseProjectSections()` builds it), whether the sets
# came from two folders or from two sections of an inline project file. Runs
# once every section is parsed, so the check covers both. `fromFolder` says, per
# section name, whether the section was read from its folder; the message names
# the two folders when both were, and the two project-file sections otherwise.
#
# @keywords internal
# @noRd
.assertUniqueParameterSetIds <- function(sections, fromFolder) {
  owner <- character()
  for (section in .parameterSetSectionNames()) {
    for (id in names(sections[[section]])) {
      if (id %in% names(owner)) {
        both <- c(owner[[id]], section)
        message <- if (all(fromFolder[both])) {
          messages$parameterSetIdInSeveralFolders(
            id,
            vapply(both, \(s) .parameterSetSections[[s]]$kind, character(1))
          )
        } else {
          messages$parameterSetIdInSeveralFileSections(id, both)
        }
        cli::cli_abort(message, call = NULL)
      }
      owner[[id]] <- section
    }
  }
  invisible(NULL)
}

# The definition-tree specs of the parameter-set sections, for
# `.definitionTreeSpecs()`, keyed by section name. Every section stores its sets
# in the same file format; only the folder and the kind named in a file error
# differ.
#
# @keywords internal
# @noRd
.parameterSetTreeSpecs <- function() {
  sections <- .parameterSetSectionNames()
  stats::setNames(lapply(sections, .parameterSetTreeSpec), sections)
}

# The definition-tree spec of one parameter-set section.
#
# @keywords internal
# @noRd
.parameterSetTreeSpec <- function(section) {
  definitionLabel <- .parameterSetSections[[section]]$definitionLabel
  list(
    kind = .parameterSetSections[[section]]$kind,
    serialize = function(sets, project) {
      .serializeParameterSetSet(sets, definitionLabel)
    },
    parse = function(records, project) {
      .parseParameterSetTree(records, definitionLabel)
    },
    # An absent section stays `NULL` (parsed to a bare `list()`); a present
    # empty `{}` becomes an empty record list (parsed to a named-empty list), as
    # for the other map-shaped sections.
    inline = function(jsonData) {
      .mapSectionToRecords(
        .mergeParameterSetSections(jsonData, section),
        .parameterSetMapToRecords
      )
    }
  )
}

# The inline sets of one parameter-set section of a parsed `Project.json`: the
# section's own key, merged with the keys an earlier layout used for the same
# sets (`legacyInlineKeys`, e.g. `modelParameterSets`). Returns `NULL` when none
# of the keys is there, so an absent section stays absent. An id that appears
# under two of the merged keys aborts, since a reference could not tell the two
# sets apart.
#
# @keywords internal
# @noRd
.mergeParameterSetSections <- function(jsonData, section) {
  legacyKeys <- .parameterSetSections[[section]]$legacyInlineKeys
  legacy <- jsonData[intersect(legacyKeys, names(jsonData))]
  hasLegacy <- any(vapply(legacy, length, integer(1)) > 0L)

  # No legacy keys to fold in: the section is used as-is, keeping its own shape
  # (absent -> `NULL`, empty `{}` -> a named empty list, exactly like the other
  # map sections).
  if (!hasLegacy) {
    return(jsonData[[section]])
  }

  sources <- c(
    stats::setNames(list(jsonData[[section]] %||% list()), section),
    legacy
  )
  merged <- list()
  origin <- character()
  for (source in names(sources)) {
    sets <- sources[[source]]
    for (id in names(sets)) {
      if (id %in% names(merged)) {
        cli::cli_abort(
          messages$parameterSetIdInSeveralFileSections(
            id,
            c(origin[[id]], source)
          ),
          call = NULL
        )
      }
      merged[[id]] <- sets[[id]]
      origin[[id]] <- source
    }
  }
  merged
}

#' The columns that make an Excel sheet a parameter sheet
#'
#' What [readParametersFromXLS()] requires, what `exportProjectToExcel()`
#' writes, and what the importer tests a sheet against to tell a parameter sheet
#' from the notes or fit-bounds sheet beside it. One list, so the reader, the
#' writer and the test cannot come to disagree about the shape.
#'
#' @keywords internal
#' @noRd
.parameterSheetColumns <- c(
  "Container Path",
  "Parameter Name",
  "Value",
  "Units"
)

#' Read parameter values from a structured Excel file. Each excel sheet must
#' consist of columns 'Container Path', 'Parameter Name', 'Value', and 'Units'
#'
#' @param paramsXLSpath Path to the excel file
#' @param sheets Names of the excel sheets containing the information about the
#'   parameters. Multiple sheets can be processed. If no sheets are provided,
#'   the first one in the Excel file is used.
#'
#' @returns A list containing vectors `paths` with the full paths to the
#'   parameters, `values` the values of the parameters, and `units` with the
#'   units the values are in.
#' @export
readParametersFromXLS <- function(paramsXLSpath, sheets = NULL) {
  columnNames <- .parameterSheetColumns
  ospsuite.utils::validateIsString(paramsXLSpath)
  ospsuite.utils::validateIsString(sheets, nullAllowed = TRUE)

  if (is.null(sheets)) {
    sheets <- c(1)
  }

  pathsValuesVector <- vector(mode = "numeric")
  pathsUnitsVector <- vector(mode = "character")
  seenPaths <- character(0)

  for (sheet in sheets) {
    data <- readExcel(path = paramsXLSpath, sheet = sheet)

    if (!all(columnNames %in% names(data))) {
      cli::cli_abort(messages$wrongXLSStructure(
        filePath = paramsXLSpath,
        expectedColNames = columnNames
      ))
    }

    fullPaths <- paste(
      data[["Container Path"]],
      data[["Parameter Name"]],
      sep = "|"
    )

    # A non-blank `Value` cell that does not coerce to a number is an error,
    # rather than silently coerced to NA and carried through. A genuinely blank
    # cell (empty/NA) is left as NA and allowed. Mirrors the initial-conditions
    # reader's value validation.
    valuesRaw <- data[["Value"]]
    parsedValues <- suppressWarnings(as.numeric(valuesRaw))
    isBlankValue <- is.na(valuesRaw) | trimws(as.character(valuesRaw)) == ""
    invalidValues <- !isBlankValue & is.na(parsedValues)
    if (any(invalidValues)) {
      cli::cli_abort(messages$missingValuesInParameters(
        filePath = paramsXLSpath,
        parameterPaths = fullPaths[invalidValues]
      ))
    }

    # Warn (rather than silently last-wins) when the same parameter path appears
    # more than once: either within this sheet, or already defined on a prior
    # sheet. The last occurrence wins downstream.
    duplicatePaths <- unique(c(
      fullPaths[duplicated(fullPaths)],
      intersect(fullPaths, seenPaths)
    ))
    if (length(duplicatePaths) > 0) {
      cli::cli_warn(messages$duplicateParameters(
        filePath = paramsXLSpath,
        parameterPaths = duplicatePaths
      ))
    }

    pathsValuesVector[fullPaths] <- parsedValues

    pathsUnitsVector[fullPaths] <- tidyr::replace_na(
      data = as.character(data[["Units"]]),
      replace = ""
    )
    seenPaths <- union(seenPaths, fullPaths)
  }

  return(.parametersVectorToList(pathsValuesVector, pathsUnitsVector))
}

#' Read initial values (molecule start values) from a structured Excel file.
#'
#' @description Each excel sheet must consist of columns `Container Path`,
#'   `Molecule Name`, `Is Present`, `Value`, `Units`, `Scale Divisor`, and
#'   `Neg. Values Allowed`. Units are mandatory for every present molecule; a
#'   present row with a blank `Units` cell is an error.
#'
#' @param filePath Path to the excel file
#' @param sheets Names of the excel sheets containing the information about
#'   the initial values. Multiple sheets can be processed. If no sheets are
#'   provided, the first one in the Excel file is used.
#'
#' @returns A single list combining all processed sheets, containing vectors
#'   `paths` with the full molecule paths, `values` with the values, and `units`
#'   with the units the values are in. When multiple sheets are read, their rows
#'   are merged into this one structure; if the same molecule path occurs more
#'   than once, the last occurrence wins (last sheet, then last row). A duplicate
#'   path, whether within a single sheet or repeated across sheets, triggers a
#'   warning before the earlier value is replaced.
#' @export
#' @family parameters
readInitialConditionsFromXLS <- function(filePath, sheets = NULL) {
  rows <- .readInitialConditionsRows(filePath = filePath, sheets = sheets)

  pathsValuesVector <- vector(mode = "numeric")
  pathsUnitsVector <- vector(mode = "character")
  for (row in rows) {
    pathsValuesVector[row$fullPath] <- row$value
    pathsUnitsVector[row$fullPath] <- row$unit
  }

  return(.parametersVectorToList(pathsValuesVector, pathsUnitsVector))
}

#' Extend parameters structure with new entries
#'
#' @param parameters A parameter structure (a list with elements `paths`,
#'   `values`, and `units`) or `NULL`. If `NULL`, it is treated as an empty
#'   parameter structure. `values` and `units` have one element per path, or
#'   one element that is used for every path. Any other length stops with an
#'   error.
#' @param newParameters A parameter structure (a list with elements `paths`,
#'   `values`, and `units`) or `NULL`. If `NULL`, it is treated as an empty
#'   parameter structure whose entries will be added to or overwrite those in
#'   `parameters`. The lengths follow the same rule as in `parameters`.
#'
#' @details This function adds new parameter entries from `newParameters` to
#'   `parameters`. If an entry with the same path is already present in
#'   `parameters`, its value and unit will be overwritten with the values from
#'   `newParameters`.
#'
#' @returns Updated list of parameter paths, values, and units
#' @export
extendParameterStructure <- function(parameters, newParameters) {
  parameters <- .validateParametersStructure(
    parameterStructure = parameters,
    argumentName = "parameters",
    nullAllowed = TRUE
  )
  newParameters <- .validateParametersStructure(
    parameterStructure = newParameters,
    argumentName = "newParameters",
    nullAllowed = TRUE
  )

  # Normalize NULL inputs to empty parameter structures
  emptyStructure <- list(paths = NULL, values = NULL, units = NULL)
  parameters <- parameters %||% emptyStructure
  newParameters <- newParameters %||% emptyStructure

  # If the parameters structure is empty, return new parameters
  if (ospsuite.utils::isEmpty(parameters$paths)) {
    return(newParameters)
  }

  # If the new parameters structure is empty, return parameters
  if (ospsuite.utils::isEmpty(newParameters$paths)) {
    return(parameters)
  }

  # Convert the input parameter structure into named vectors.
  pathsValuesVector <- parameters$values
  names(pathsValuesVector) <- parameters$paths
  pathsUnitsVector <- parameters$units
  names(pathsUnitsVector) <- parameters$paths

  # Add new entries resp. update with new values
  pathsValuesVector[newParameters$paths] <- newParameters$values
  pathsUnitsVector[newParameters$paths] <- newParameters$units

  return(.parametersVectorToList(pathsValuesVector, pathsUnitsVector))
}

#' Convert parameters vector structure to list structure
#'
#' @param pathsValuesVector Named vector of numerical parameter values with
#'   parameter paths as names
#' @param pathsUnitsVector Named vector of parameter values units with parameter
#'   paths as names
#'
#' @noRd
#'
#' @returns A named list with vectors `paths`, `values`, and `units`
#' @keywords internal
.parametersVectorToList <- function(pathsValuesVector, pathsUnitsVector) {
  paths <- names(pathsValuesVector)

  returnVal <- list(
    paths = paths,
    values = unname(pathsValuesVector[paths]),
    units = unname(pathsUnitsVector[paths])
  )

  return(returnVal)
}

# Read and validate initial-condition rows from a structured Excel file.
#
# Shared reader used by both `readInitialConditionsFromXLS()` (which collapses
# the rows into a flat `{paths, values, units}` structure) and the Excel-import
# parser `.parseExcelInitialConditions()` (which maps each row to a JSON
# `{path, value, unit}` record). Centralising the column-structure, `Is
# Present`, blank-path, duplicate-path, value and unit validation here keeps the
# two readers from drifting apart.
#
# @param filePath Path to the excel file.
# @param sheets Sheets to read. If `NULL`, only the first sheet is read.
# @param call Environment used to attribute raised conditions to the public
#   caller rather than this internal helper.
#
# @returns A list of per-row records (one per kept, present molecule), each a
#   list with `sheet`, `containerPath`, `moleculeName`, `fullPath`, `value`,
#   and `unit`. Rows where `Is Present` is explicitly `FALSE`/`0` are dropped.
# @keywords internal
# @noRd
.readInitialConditionsRows <- function(
  filePath,
  sheets = NULL,
  call = rlang::caller_env()
) {
  columnNames <- c(
    "Container Path",
    "Molecule Name",
    "Is Present",
    "Value",
    "Units",
    "Scale Divisor",
    "Neg. Values Allowed"
  )
  ospsuite.utils::validateIsString(filePath)
  ospsuite.utils::validateIsString(sheets, nullAllowed = TRUE)

  if (is.null(sheets)) {
    sheets <- readxl::excel_sheets(filePath)[1L]
  }

  rows <- list()
  seenPaths <- character(0)

  for (sheet in sheets) {
    data <- readExcel(path = filePath, sheet = sheet)

    if (!all(columnNames %in% names(data))) {
      msg <- messages$wrongXLSStructure(
        filePath = filePath,
        expectedColNames = columnNames
      )
      cli::cli_abort(c("x" = "{msg}"), call = call)
    }

    # "Is Present" must be a logical value or empty. An empty/NA cell is
    # treated as present. Numeric 0/1 (a common Excel representation of a
    # logical column) is accepted. Any other value (e.g. "yes") is rejected
    # rather than silently coerced to NA (which would be kept as present).
    isPresentCol <- data[["Is Present"]]
    isPresentChr <- trimws(as.character(isPresentCol))
    isBlank <- is.na(isPresentCol) | isPresentChr == ""
    isPresent <- as.logical(isPresentChr)
    numericFlag <- isPresentChr %in% c("0", "1")
    isPresent[numericFlag] <- isPresentChr[numericFlag] == "1"
    invalidIsPresent <- !isBlank & is.na(isPresent)
    if (any(invalidIsPresent)) {
      msg <- messages$invalidIsPresentInInitialConditions(
        filePath = filePath,
        moleculePaths = paste(
          data[["Container Path"]],
          data[["Molecule Name"]],
          sep = "|"
        )[invalidIsPresent]
      )
      cli::cli_abort(c("x" = "{msg}"), call = call)
    }

    # Only include rows where Is Present is not explicitly FALSE
    keepRows <- isBlank | isPresent
    keptRowNumbers <- which(keepRows)
    data <- data[keepRows, ]

    if (nrow(data) == 0) {
      next
    }

    # Container Path and Molecule Name must be filled for every kept row,
    # otherwise the constructed path contains "NA" and fails deep in the
    # ospsuite layer with no reference to the originating row.
    containerPath <- as.character(data[["Container Path"]])
    moleculeName <- as.character(data[["Molecule Name"]])
    missingPathParts <- is.na(containerPath) |
      trimws(containerPath) == "" |
      is.na(moleculeName) |
      trimws(moleculeName) == ""
    if (any(missingPathParts)) {
      msg <- messages$missingPathInInitialConditions(
        filePath = filePath,
        sheet = sheet,
        rows = keptRowNumbers[missingPathParts]
      )
      cli::cli_abort(c("x" = "{msg}"), call = call)
    }

    fullPaths <- paste(containerPath, moleculeName, sep = "|")

    # Warn (rather than silently overwrite) when the same molecule path appears
    # more than once: either within this sheet, or already defined on a prior
    # sheet. The last occurrence wins downstream.
    duplicatePaths <- unique(c(
      fullPaths[duplicated(fullPaths)],
      intersect(fullPaths, seenPaths)
    ))
    if (length(duplicatePaths) > 0) {
      msg <- messages$duplicateInitialConditions(
        filePath = filePath,
        moleculePaths = duplicatePaths
      )
      cli::cli_warn(c("!" = "{msg}"), call = call)
    }

    # Validate values and units before accumulating rows, so a failure leaves
    # no partial state behind.
    parsedValues <- suppressWarnings(as.numeric(data[["Value"]]))
    missingValues <- is.na(parsedValues)
    if (any(missingValues)) {
      msg <- messages$missingValuesInInitialConditions(
        filePath = filePath,
        moleculePaths = fullPaths[missingValues]
      )
      cli::cli_abort(c("x" = "{msg}"), call = call)
    }

    unitsRaw <- as.character(data[["Units"]])
    missingUnits <- is.na(data[["Units"]]) | trimws(unitsRaw) == ""
    if (any(missingUnits)) {
      msg <- messages$missingUnitsInInitialConditions(
        filePath = filePath,
        moleculePaths = fullPaths[missingUnits]
      )
      cli::cli_abort(c("x" = "{msg}"), call = call)
    }

    for (i in seq_len(nrow(data))) {
      rows[[length(rows) + 1L]] <- list(
        sheet = sheet,
        containerPath = containerPath[[i]],
        moleculeName = moleculeName[[i]],
        fullPath = fullPaths[[i]],
        value = parsedValues[[i]],
        unit = unitsRaw[[i]]
      )
    }
    seenPaths <- union(seenPaths, fullPaths)
  }

  rows
}

#' @title Check if two parameters are equal with respect to certain properties.
#'
#' @details The parameters are not equal if: The paths of the parameters are not
#' equal; The types of the formulas differ (types checked: isConstant,
#' isDistributed, isExplicit, isTable); Constant formulas have different values;
#' Distributed formulas have different values (not checking for distribution)
#' Explicit formulas: If formula string are not equal, OR one of the parameter
#' values is fixed (formula is overridden), OR both parameter values are fixed
#' and differ, OR checkFormulaValues is TRUE and the values differ (disregarding
#' of overridden or not) Table formulas: If the number of points differ, OR any
#' of the points differ, OR one of the parameter values is fixed (formula is
#' overridden), OR both parameter values are fixed and differ.
#'
#' @param parameter1 First parameter to compare
#' @param parameter2 Second parameter to compare
#' @param checkFormulaValues If TRUE, values of explicit formulas are always
#'   compared. Otherwise, the values are only compared if the formulas are
#'   overridden (isFixedValue == TRUE). FALSE by default.
#' @param compareFormulasByValue If `FALSE`(default), formulas are compared by
#'   their types and string. If `TRUE`, only values are compared.
#'
#' @returns `TRUE` if parameters are considered equal, `FALSE` otherwise
#' @export
isParametersEqual <- function(
  parameter1,
  parameter2,
  checkFormulaValues = FALSE,
  compareFormulasByValue = FALSE
) {
  ospsuite.utils::validateIsOfType(c(parameter1, parameter2), "Parameter")

  # Check for the path
  if (parameter1$path != parameter2$path) {
    return(FALSE)
  }

  formula1 <- parameter1$formula
  formula2 <- parameter2$formula

  # Compare by value
  if (compareFormulasByValue) {
    return(identical(parameter1$value, parameter2$value))
  }

  # Check for formula type equality
  if (
    !all(
      c(
        formula1$isConstant,
        formula1$isDistributed,
        formula1$isExplicit,
        formula1$isTable
      ) ==
        c(
          formula2$isConstant,
          formula2$isDistributed,
          formula2$isExplicit,
          formula2$isTable
        )
    )
  ) {
    return(FALSE)
  }

  # Constant or distributed formula - check for value
  # Comparing using 'identical' to capture NaN and NA cases which can happen
  if (formula1$isConstant || formula1$isDistributed) {
    return(identical(parameter1$value, parameter2$value))
  }

  # Explicit or table formula - check if values are overridden
  if (parameter1$isFixedValue) {
    if (!parameter2$isFixedValue) {
      return(FALSE)
    }
    if (parameter1$value != parameter2$value) {
      return(FALSE)
    }
  }

  # Explicit
  if (formula1$isExplicit) {
    if (
      checkFormulaValues && (!identical(parameter1$value, parameter2$value))
    ) {
      return(FALSE)
    }

    return(formula1$formulaString == formula2$formulaString)
  }

  if (formula1$isTable) {
    return(isTableFormulasEqual(formula1, formula2))
  }

  return(FALSE)
}

#' Check if two table formulas are equal.
#'
#' Table formulas are equal if the number of points is equal and all x-y value
#' pairs are equal between the two formulas
#'
#' @param formula1 First formula to compare
#' @param formula2 Second formula to compare
#'
#' @returns TRUE if the table formulas are equal, FALSE otherwise
#' @export
isTableFormulasEqual <- function(formula1, formula2) {
  allPoints1 <- formula1$allPoints
  allPoints2 <- formula2$allPoints

  if (length(allPoints1) != length(allPoints2)) {
    return(FALSE)
  }

  # Two empty table formulas (no points) are equal. Otherwise every point's x
  # and y must match; the loop only runs once the lengths are known equal.
  all(vapply(
    seq_along(allPoints1),
    \(i) {
      allPoints1[[i]]$x == allPoints2[[i]]$x &&
        allPoints1[[i]]$y == allPoints2[[i]]$y
    },
    logical(1)
  ))
}

#' Set the values of parameters in the simulation by path, if the `condition` is
#' true.
#'
#' @param parameterPaths A single or a list of parameter path
#' @param values A numeric value that should be assigned to the parameters or a
#'   vector of numeric values, if the value of more than one parameter should be
#'   changed. Must have the same length as `parameterPaths`
#' @param condition A function that receives a parameter path as an argument and
#'   returns `TRUE` of `FALSE`
#' @param units A string or a list of strings defining the units of the
#'   `values`. If `NULL` (default), values are assumed to be in base units. If
#'   not `NULL`, must have the same length as `parameterPaths`.
#' @param simulation Simulation used to retrieve parameter instances from given
#'   paths.
#'
#' @examples
#' simPath <- system.file("extdata", "simple.pkml", package = "ospsuite")
#' sim <- loadSimulation(simPath)
#' condition <- function(path) {
#'   ospsuite::isExplicitFormulaByPath(
#'     path = path,
#'     simulation = sim
#'   )
#' }
#' setParameterValuesByPathWithCondition(
#'   c("Organism|Liver|Volume", "Organism|Volume"),
#'   c(2, 3),
#'   sim,
#'   condition
#' )
#' @import ospsuite
#' @export
setParameterValuesByPathWithCondition <- function(
  parameterPaths, # nolint: object_length_linter.
  values,
  simulation,
  condition = function(path) {
    TRUE
  },
  units = NULL
) {
  # Guard the parallel-vector shape before touching the simulation, so a scalar
  # `values` against multi-element `parameterPaths` fails fast here rather than
  # aborting mid-loop with an opaque "subscript out of bounds". `values` may be
  # a scalar (recycled to every path) or match `parameterPaths` length; `units`
  # is optional and, when given, may be a scalar (recycled) or match.
  nPaths <- length(parameterPaths)
  if (length(values) != 1L && length(values) != nPaths) {
    cli::cli_abort(c(
      "{.arg values} must be a scalar or have the same length as \\
      {.arg parameterPaths}.",
      "x" = "Got lengths {.val {length(values)}} and {.val {nPaths}}."
    ))
  }
  if (!is.null(units) && length(units) != 1L && length(units) != nPaths) {
    cli::cli_abort(c(
      "{.arg units} must be {.code NULL}, a scalar, or have the same length \\
      as {.arg parameterPaths}.",
      "x" = "Got lengths {.val {length(units)}} and {.val {nPaths}}."
    ))
  }
  values <- rep(values, length.out = nPaths)
  if (!is.null(units)) {
    units <- rep(units, length.out = nPaths)
  }
  for (i in seq_along(parameterPaths)) {
    path <- parameterPaths[[i]]
    if (condition(path)) {
      ospsuite::setParameterValuesByPath(
        parameterPaths = parameterPaths[[i]],
        values = values[[i]],
        simulation = simulation,
        units = units[[i]]
      )
    }
  }
}

#' Split parameter path into container path and parameter name
#'
#' @param parameterPath Full path to the parameter, with path elements separated
#'   by `|`
#'
#' @returns A list with elements `containerPath` and `parameterName`
#' @keywords internal
#' @noRd
.splitParameterPathIntoContainerAndName <- function(parameterPath) {
  fullPathParts <- strsplit(parameterPath, split = "|", fixed = TRUE)[[1]]

  # A parameter path must carry both a container path and a parameter name; a
  # separator-less path has no container and cannot be split. Aborting here
  # fails fast rather than silently emitting an empty container path (which the
  # Excel exporter would then write as a blank cell).
  if (length(fullPathParts) < 2L) {
    cli::cli_abort(
      "parameter path {.val {parameterPath}} must contain a container path \\
      and a parameter name separated by {.val |}."
    )
  }

  containerPath <- paste(
    utils::head(fullPathParts, -1L),
    collapse = "|"
  )
  paramName <- fullPathParts[[length(fullPathParts)]]
  return(list(containerPath = containerPath, parameterName = paramName))
}

# Print ----

#' @exportS3Method
#' @noRd
print.ParameterSet <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  entries <- unclass(x)
  ospsuite.utils::ospPrintItems(
    list("Number of Entries" = length(entries)),
    print_empty = TRUE
  )
  if (length(entries) > 0L) {
    lines <- vapply(
      entries,
      function(e) {
        units <- if (is.null(e$units) || !nzchar(e$units)) {
          ""
        } else {
          paste0(" [", e$units, "]")
        }
        paste0(
          e$containerPath,
          "|",
          e$parameterName,
          " = ",
          format(e$value),
          units
        )
      },
      character(1)
    )
    ospsuite.utils::ospPrintItems(
      stats::setNames(as.list(lines), rep("", length(lines)))
    )
  }
  invisible(x)
}

#' @exportS3Method
#' @noRd
print.InitialConditionSet <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  entries <- unclass(x)
  ospsuite.utils::ospPrintItems(
    list("Number of Entries" = length(entries)),
    print_empty = TRUE
  )
  if (length(entries) > 0L) {
    lines <- vapply(
      entries,
      function(e) {
        unit <- if (is.null(e$unit) || !nzchar(e$unit)) {
          ""
        } else {
          paste0(" [", e$unit, "]")
        }
        paste0(e$path, " = ", format(e$value), unit)
      },
      character(1)
    )
    ospsuite.utils::ospPrintItems(
      stats::setNames(as.list(lines), rep("", length(lines)))
    )
  }
  invisible(x)
}

# Public CRUD: parameterSets ----

#' Create one or more parameter sets
#'
#' @description
#' Adds empty general parameter sets to the project; pass several ids to add
#' them all in one call. They are listed under
#' `project$definitions$parameterSets` and saved in
#' `definitions/parameter-sets/`. A scenario, an individual or an application
#' applies a set by naming its id in its `parameterSets` field.
#'
#' Parameter sets can also be kept with the definitions they belong to: use
#' [addIndividualParameterSet()] for the sets of an individual and
#' [addApplicationParameterSet()] for the sets of an application. All parameter
#' sets share one list of ids, so an id can be used only once across them, and
#' every `parameterSets` field can name a set of any kind.
#'
#' @inherit vectorizedAuthoring details
#'
#' @param project A `Project` object.
#' @param id Character vector of set ids. Each is canonicalized to a safe,
#'   lowercase id (a warning names the result if it changed); each canonical
#'   id must not already exist.
#' @param overwrite Logical scalar. When `FALSE` (default), an id that already
#'   exists stops with an error. When `TRUE`, a new empty set replaces the
#'   existing one. A set of another kind (for example an application parameter
#'   set) is never replaced: its id always stops with an error.
#' @returns The `project` object, invisibly.
#' @export
#' @family parameters
addParameterSet <- function(project, id, overwrite = FALSE) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addParameterSet(id, overwrite)
}

#' Create one or more individual parameter sets
#'
#' @description
#' Adds empty parameter sets for individuals to the project; pass several ids
#' to add them all in one call. They are listed under
#' `project$definitions$individualParameterSets` and saved in
#' `definitions/individual-parameter-sets/`, apart from the general sets of
#' [addParameterSet()], so the parameters that describe each individual are
#' easy to find, even when an individual changes only one or two of them.
#'
#' An individual parameter set works like any other parameter set. Fill it
#' with [addParameterEntry()], take entries out with [removeParameterEntry()],
#' and remove the whole set with [removeParameterSet()]. An individual applies
#' it when the set's id is among the individual's `parameterSets`: name it when
#' you create the individual with [addIndividual()], or change the sets of an
#' existing individual with [setIndividual()]. A scenario or an application can
#' name it in its `parameterSets` too.
#'
#' All parameter sets share one list of ids, so an id can be used only once
#' across them. Moving a set's file between the parameter-set folders
#' (`definitions/parameter-sets/`, `definitions/individual-parameter-sets/` and
#' `definitions/application-parameter-sets/`) keeps the project working.
#'
#' @inherit vectorizedAuthoring details
#'
#' @param project A `Project` object.
#' @param id Character vector of set ids. Each is canonicalized to a safe,
#'   lowercase id (a warning names the result if it changed); each canonical
#'   id must not already exist.
#' @param overwrite Logical scalar. When `FALSE` (default), an id that already
#'   exists stops with an error. When `TRUE`, a new empty set replaces an
#'   existing individual parameter set. A set of another kind (for example a
#'   general parameter set) is never replaced: its id always stops with an
#'   error.
#' @returns The `project` object, invisibly.
#' @examples
#' project <- loadProject(exampleProjectPath())
#' addIndividualParameterSet(project, "adult_male_ckd")
#' addParameterEntry(
#'   project,
#'   "adult_male_ckd",
#'   containerPath = "Organism|Kidney",
#'   parameterName = "GFR",
#'   value = 30,
#'   units = "ml/min"
#' )
#' addIndividual(
#'   project,
#'   "adult_male_ckd",
#'   species = "Human",
#'   population = "European_ICRP_2002",
#'   gender = "MALE",
#'   weight = 73,
#'   height = 176,
#'   age = 30,
#'   parameterSets = "adult_male_ckd"
#' )
#' project$definitions$individualParameterSets
#' @export
#' @family parameters
addIndividualParameterSet <- function(project, id, overwrite = FALSE) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addIndividualParameterSet(id, overwrite)
}

#' Create one or more application parameter sets
#'
#' @description
#' Adds empty parameter sets for applications to the project; pass several ids
#' to add them all in one call. They are listed under
#' `project$definitions$applicationParameterSets` and saved in
#' `definitions/application-parameter-sets/`, apart from the general sets of
#' [addParameterSet()], so the dose and protocol settings of each application
#' are easy to find.
#'
#' An application parameter set works like any other parameter set. Fill it
#' with [addParameterEntry()], take entries out with [removeParameterEntry()],
#' and remove the whole set with [removeParameterSet()]. An application
#' applies it when the set's id is among the application's `parameterSets`:
#' name it when you create the application with [addApplication()], or choose
#' the sets of an existing application with [setApplicationParameterSets()]. A
#' scenario or an individual can name it in its `parameterSets` too.
#'
#' All parameter sets share one list of ids, so an id can be used only once
#' across them. Moving a set's file between the parameter-set folders
#' (`definitions/parameter-sets/`, `definitions/individual-parameter-sets/` and
#' `definitions/application-parameter-sets/`) keeps the project working.
#'
#' @inherit vectorizedAuthoring details
#'
#' @param project A `Project` object.
#' @param id Character vector of set ids. Each is canonicalized to a safe,
#'   lowercase id (a warning names the result if it changed); each canonical
#'   id must not already exist.
#' @param overwrite Logical scalar. When `FALSE` (default), an id that already
#'   exists stops with an error. When `TRUE`, a new empty set replaces an
#'   existing application parameter set. A set of another kind (for example a
#'   general parameter set) is never replaced: its id always stops with an
#'   error.
#' @returns The `project` object, invisibly.
#' @examples
#' project <- loadProject(exampleProjectPath())
#' addApplicationParameterSet(project, "aciclovir_iv_500mg_default")
#' addParameterEntry(
#'   project,
#'   "aciclovir_iv_500mg_default",
#'   containerPath = "Events|IV 250mg 10min|No formulation|Application_1|ProtocolSchemaItem",
#'   parameterName = "Dose",
#'   value = 500,
#'   units = "mg"
#' )
#' addApplication(
#'   project,
#'   "aciclovir_iv_500mg",
#'   parameterSets = "aciclovir_iv_500mg_default"
#' )
#' project$definitions$applicationParameterSets
#' @export
#' @family parameters
addApplicationParameterSet <- function(project, id, overwrite = FALSE) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addApplicationParameterSet(id, overwrite)
}

# Implementation behind `project$addParameterSet()` / `addParameterSet()`,
# `project$addIndividualParameterSet()` / `addIndividualParameterSet()` and
# `project$addApplicationParameterSet()` / `addApplicationParameterSet()`.
# `section` is the parameter-set section the sets go to; an id held by any other
# parameter-set section aborts, `overwrite` or not.
#
# @keywords internal
# @noRd
.addParameterSet_impl <- function(
  self,
  private,
  id,
  overwrite = FALSE,
  section = "parameterSets",
  .call
) {
  rlang::local_error_call(.call)
  overwrite <- .validateOverwriteFlag(overwrite)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  .assertParameterSetIdNotInOtherSection(self, id, section)
  .assertNoOverwriteClash(
    id,
    names(self$definitions[[section]]),
    "parameter set",
    overwrite
  )
  sets <- private$.getSection(section) %||% list()
  for (one in id) {
    # Replacing an existing set with an empty one discards its entries, so warn
    # if it is still referenced, matching removeParameterSet()'s behaviour.
    if (overwrite && one %in% names(sets)) {
      .warnIfReferenced(self, "parameterSet", one)
    }
    sets[[one]] <- .asParameterSet(list())
  }
  private$.setSection(section, sets)
  invisible(self)
}

#' Remove one or more parameter sets
#'
#' Removes the parameter sets with matching ids in one call, whatever their
#' kind: a general set ([addParameterSet()]), an individual parameter set
#' ([addIndividualParameterSet()]) or an application parameter set
#' ([addApplicationParameterSet()]). Warns (and skips) any id not present, and
#' warns when a removed set is still referenced.
#'
#' @inherit vectorizedAuthoring details
#' @inheritParams addParameterSet
#' @returns The `project` object, invisibly.
#' @export
#' @family parameters
removeParameterSet <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeParameterSet(id)
}

# Implementation behind `project$removeParameterSet()` / `removeParameterSet()`.
#
# @keywords internal
# @noRd
.removeParameterSet_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  existingIds <- .parameterSetIds(self)
  missingIds <- setdiff(id, existingIds)
  if (length(missingIds) > 0L) {
    cli::cli_warn("parameter set {.val {missingIds}} not found; no-op.")
  }
  toRemove <- intersect(id, existingIds)
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }
  for (one in toRemove) {
    .warnIfReferenced(self, "parameterSet", one)
  }
  # Each set leaves the section that holds it; a section is written once, and
  # only when it loses a set.
  for (section in .parameterSetSectionNames()) {
    inSection <- intersect(toRemove, names(self$definitions[[section]]))
    if (length(inSection) > 0L) {
      sets <- private$.getSection(section)
      sets[inSection] <- NULL
      private$.setSection(section, sets)
    }
  }
  invisible(self)
}

#' Add one or many parameter entries to a named parameter set
#'
#' Adds parameter entries to the named parameter set, whatever its kind: a
#' general set ([addParameterSet()]), an individual parameter set
#' ([addIndividualParameterSet()]) or an application parameter set
#' ([addApplicationParameterSet()]). `containerPath`, `parameterName`, `value`,
#' and `units` accept parallel vectors of equal length N to add all N entries
#' in a single call; a scalar call (length-1 vectors) adds one entry.
#'
#' Unlike the other `add*` functions, which abort on a missing parent, this
#' creates the parent set on demand if it does not yet exist (informing you
#' when it does). A set created this way is a general set; to start an
#' individual or application parameter set, create it first with
#' [addIndividualParameterSet()] or [addApplicationParameterSet()]. A duplicate
#' `(containerPath, parameterName)` pair (already in the set, or repeated
#' within a single vectorized call) aborts unless `overwrite = TRUE`, in which
#' case the last value wins.
#'
#' @param project A `Project` object.
#' @param id Character scalar, set id. Canonicalized; created if not present.
#' @param containerPath Character vector of container paths (length N).
#' @param parameterName Character vector of parameter names (length N).
#' @param value Numeric vector of values (length N).
#' @param units Character vector of units (length N). An entry in a base unit
#'   carries no unit: write it as `""` or `NA` (what an empty Units cell read
#'   from Excel gives you). `NULL` (the default) means no unit on any of the N
#'   entries.
#' @param overwrite Logical scalar. When `FALSE` (default), a duplicate
#'   `(containerPath, parameterName)` pair aborts. When `TRUE`, it overwrites
#'   the existing entry (last-write-wins).
#' @returns The `project` object, invisibly.
#' @export
#' @family parameters
addParameterEntry <- function(
  project,
  id,
  containerPath,
  parameterName,
  value,
  units = NULL,
  overwrite = FALSE
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addParameterEntry(
    id,
    containerPath,
    parameterName,
    value,
    units,
    overwrite
  )
}

# Implementation behind `project$addParameterEntry()` / `addParameterEntry()`.
#
# @keywords internal
# @noRd
.addParameterEntry_impl <- function(
  self,
  private,
  id,
  containerPath,
  parameterName,
  value,
  units = NULL,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  overwrite <- .validateOverwriteFlag(overwrite)
  if (!.isNonEmptyString(id)) {
    cli::cli_abort("{.arg id} must be a non-empty string")
  }
  id <- .canonicalizeId(id)
  units <- .normalizeParameterUnits(units, length(containerPath))
  # Validate the batch shape up front so a mismatched call fails fast, before
  # any on-demand set creation is reported.
  .assertParameterEntryVectorLengths(
    containerPath,
    parameterName,
    value,
    units
  )
  # The entries go to the section that holds the set; a set no section holds is
  # created in the general one.
  section <- .parameterSetSectionOf(self, id) %||% "parameterSets"
  current <- self$definitions[[section]][[id]]
  # Unlike the other `add*` functions, `addParameterEntry()` creates its parent
  # set on demand rather than aborting on a missing parent. Inform the user when
  # it does, so the on-demand creation is not silent.
  if (is.null(current)) {
    cli::cli_inform(
      "Created parameter set {.val {id}} on demand to hold the new entr{?y/ies}."
    )
  }
  # Fold all N entries into a copy of the set first, so an entry that aborts
  # leaves the project unchanged.
  sets <- private$.getSection(section)
  sets[[id]] <- .asParameterSet(.addParameterEntries(
    current,
    containerPath,
    parameterName,
    value,
    units,
    overwrite,
    call = .call
  ))
  private$.setSection(section, sets)
  invisible(self)
}

#' Remove one or many parameter entries from a named parameter set
#'
#' Removes parameter entries from the named set. `containerPath` and
#' `parameterName` accept parallel vectors of equal length N to remove all N
#' entries in a single call; a scalar call (length-1 vectors) removes one
#' entry. The set can be of any kind: a general set ([addParameterSet()]), an
#' individual parameter set ([addIndividualParameterSet()]) or an application
#' parameter set ([addApplicationParameterSet()]). If every entry of the set is
#' removed, the set itself is removed from the project. Warns if the set or any
#' named entry doesn't exist.
#'
#' @param project A `Project` object.
#' @param id Character scalar, set id. Canonicalized.
#' @param containerPath Character vector of container paths (length N).
#' @param parameterName Character vector of parameter names (length N).
#' @returns The `project` object, invisibly.
#' @export
#' @family parameters
removeParameterEntry <- function(
  project,
  id,
  containerPath,
  parameterName
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeParameterEntry(id, containerPath, parameterName)
}

# Implementation behind `project$removeParameterEntry()` /
# `removeParameterEntry()`.
#
# @keywords internal
# @noRd
.removeParameterEntry_impl <- function(
  self,
  private,
  id,
  containerPath,
  parameterName,
  .call
) {
  rlang::local_error_call(.call)
  if (!.isNonEmptyString(id)) {
    cli::cli_abort("{.arg id} must be a non-empty string")
  }
  id <- .canonicalizeId(id)
  section <- .parameterSetSectionOf(self, id)
  if (is.null(section)) {
    cli::cli_warn("parameter set {.val {id}} not found; no-op.")
    return(invisible(self))
  }
  # Fold all N removals into a copy of the set first, so the section is updated
  # once, and not at all when nothing was removed.
  result <- .removeParameterEntries(
    self$definitions[[section]][[id]],
    containerPath,
    parameterName
  )
  if (!result$removed) {
    return(invisible(self))
  }
  sets <- private$.getSection(section)
  if (is.null(result$parameters)) {
    .warnIfReferenced(self, "parameterSet", id)
    sets[[id]] <- NULL
  } else {
    sets[[id]] <- .asParameterSet(result$parameters)
  }
  private$.setSection(section, sets)
  invisible(self)
}

# Spell "no unit" the one way the stored record does (`""`), whatever form the
# caller expressed it in: `NULL` for the whole batch (recycled to the `n` entries
# the parallel vectors carry), or an `NA` element, which is what an empty Units
# cell read from Excel gives you. Runs before the parallel-vector length check so
# a `NULL` does not first fail as a length-0 vector. A value that is neither
# leaves untouched, for `.validateParameterEntryArgs()` to reject by type.
#
# @keywords internal
# @noRd
.normalizeParameterUnits <- function(units, n) {
  if (is.null(units)) {
    return(rep("", n))
  }
  units[is.na(units)] <- ""
  units
}

# Validate scalar inputs for an `(containerPath, parameterName, value,
# units)` parameter entry. Returns a character vector of error messages
# (empty if validation passes).
#
# @keywords internal
# @noRd
.validateParameterEntryArgs <- function(
  containerPath,
  parameterName,
  value,
  units
) {
  errors <- character()
  if (!.isNonEmptyString(containerPath)) {
    errors <- c(errors, "containerPath must be a non-empty string")
  }
  if (!.isNonEmptyString(parameterName)) {
    errors <- c(errors, "parameterName must be a non-empty string")
  }
  if (!is.numeric(value) || length(value) != 1L || is.na(value)) {
    errors <- c(errors, "value must be a numeric scalar")
  }
  if (!is.character(units) || length(units) != 1L || is.na(units)) {
    errors <- c(errors, "units must be a string scalar (use \"\" for none)")
  }
  errors
}

# Assert that the parallel `(containerPath, parameterName, value, units)`
# argument vectors all share the same length (the batch size). A scalar
# call is the length-1 case. Aborts naming the lengths otherwise.
#
# @keywords internal
# @noRd
.assertParameterEntryVectorLengths <- function(
  containerPath,
  parameterName,
  value,
  units
) {
  lengths <- c(
    containerPath = length(containerPath),
    parameterName = length(parameterName),
    value = length(value),
    units = length(units)
  )
  if (length(unique(lengths)) != 1L) {
    cli::cli_abort(c(
      "{.arg containerPath}, {.arg parameterName}, {.arg value}, and \\
      {.arg units} must be vectors of the same length.",
      "x" = "Got lengths {.val {lengths[['containerPath']]}}, \\
      {.val {lengths[['parameterName']]}}, {.val {lengths[['value']]}}, \\
      and {.val {lengths[['units']]}}."
    ))
  }
  invisible(lengths[["containerPath"]])
}

# Fold N parameter entries (parallel vectors) into a parameter set in one
# pass, returning the updated list. Each entry is validated and appended via
# `.addParameterEntry`. A duplicate `(containerPath, parameterName)` (already in
# the set, or repeated earlier in this batch) aborts unless `overwrite = TRUE`,
# in which case the last value wins. N=1 is the scalar case. Folding into a
# copy first lets the caller update the section once, and leaves the project
# unchanged when an entry aborts.
#
# @keywords internal
# @noRd
.addParameterEntries <- function(
  parameters,
  containerPath,
  parameterName,
  value,
  units,
  overwrite = FALSE,
  call = rlang::caller_env()
) {
  n <- .assertParameterEntryVectorLengths(
    containerPath,
    parameterName,
    value,
    units
  )
  for (i in seq_len(n)) {
    parameters <- .addParameterEntry(
      parameters,
      containerPath[[i]],
      parameterName[[i]],
      value[[i]],
      units[[i]],
      overwrite,
      call = call
    )
  }
  parameters
}

# Append one parameter entry to a JSON-faithful array-of-records parameter set.
# `parameters` is a list of `list(containerPath, parameterName, value, units)`
# entries (or `NULL`); returns the updated list. A duplicate
# `(containerPath, parameterName)` aborts unless `overwrite = TRUE`, in which
# case it replaces the existing entry (last-write-wins).
#
# @keywords internal
# @noRd
.addParameterEntry <- function(
  parameters,
  containerPath,
  parameterName,
  value,
  units,
  overwrite = FALSE,
  call = rlang::caller_env()
) {
  errors <- .validateParameterEntryArgs(
    containerPath,
    parameterName,
    value,
    units
  )
  if (length(errors) > 0L) {
    cli::cli_abort(
      c(
        "Invalid parameter entry:",
        stats::setNames(errors, rep("x", length(errors)))
      ),
      call = call
    )
  }

  if (is.null(parameters)) {
    parameters <- list()
  }

  existingIdx <- .findParameterEntryIndex(
    parameters,
    containerPath,
    parameterName
  )
  newEntry <- list(
    containerPath = containerPath,
    parameterName = parameterName,
    value = as.double(value),
    units = if (nchar(units) == 0L) NULL else units
  )
  if (length(existingIdx) > 0L) {
    if (!overwrite) {
      cli::cli_abort(
        c(
          "parameter {.val {paste(containerPath, parameterName, sep = '|')}} \\
          already exists in the set.",
          "i" = "Pass {.code overwrite = TRUE} to replace it."
        ),
        call = call
      )
    }
    parameters[[existingIdx]] <- newEntry
  } else {
    parameters[[length(parameters) + 1L]] <- newEntry
  }
  parameters
}

# Drop N parameter entries (parallel vectors) from a parameter set in one
# pass, returning the same `list(parameters=, removed=)` shape as
# `.removeParameterEntry`. `removed` is `TRUE` if ANY named entry was actually
# removed (a not-found entry warns and is skipped, as in the scalar case);
# `parameters` is `NULL` when the removals emptied the set, so the caller
# auto-removes it. N=1 is the scalar case. Folding into a copy first lets the
# caller update the section once.
#
# @keywords internal
# @noRd
.removeParameterEntries <- function(parameters, containerPath, parameterName) {
  if (length(containerPath) != length(parameterName)) {
    cli::cli_abort(c(
      "{.arg containerPath} and {.arg parameterName} must be vectors of \\
      the same length.",
      "x" = "Got lengths {.val {length(containerPath)}} and \\
      {.val {length(parameterName)}}."
    ))
  }
  anyRemoved <- FALSE
  for (i in seq_along(containerPath)) {
    result <- .removeParameterEntry(
      parameters,
      containerPath[[i]],
      parameterName[[i]]
    )
    anyRemoved <- anyRemoved || result$removed
    # A removal that empties the set yields `NULL`; preserve it so a later
    # not-found entry warns against the empty set, matching the scalar path.
    parameters <- result$parameters
  }
  list(parameters = parameters, removed = anyRemoved)
}

# Drop one parameter entry from a JSON-faithful array-of-records
# parameter set. Returns a list with:
#   - `parameters`: the updated set, or `NULL` if removal emptied the set
#     (callers use the `NULL` to auto-remove the named set).
#   - `removed`: `TRUE` if an entry was actually removed, `FALSE` for a
#     no-op (entry not found). Callers gate the section update on this so
#     a no-op warn doesn't touch the section (and so doesn't invalidate the
#     validation cache).
#
# @keywords internal
# @noRd
.removeParameterEntry <- function(parameters, containerPath, parameterName) {
  if (is.null(parameters) || length(parameters) == 0L) {
    cli::cli_warn(
      "parameter {.val {paste(containerPath, parameterName, sep = '|')}} not found; no-op."
    )
    return(list(parameters = parameters, removed = FALSE))
  }
  idx <- .findParameterEntryIndex(parameters, containerPath, parameterName)
  if (length(idx) == 0L) {
    cli::cli_warn(
      "parameter {.val {paste(containerPath, parameterName, sep = '|')}} not found; no-op."
    )
    return(list(parameters = parameters, removed = FALSE))
  }
  parameters <- parameters[-idx]
  if (length(parameters) == 0L) {
    return(list(parameters = NULL, removed = TRUE))
  }
  list(parameters = parameters, removed = TRUE)
}

# Locate a `(containerPath, parameterName)` entry in a parameter-set
# array-of-records. Returns an integer index or `integer(0)` if absent.
#
# @keywords internal
# @noRd
.findParameterEntryIndex <- function(
  parameters,
  containerPath,
  parameterName
) {
  if (is.null(parameters) || length(parameters) == 0L) {
    return(integer(0))
  }
  hits <- vapply(
    parameters,
    function(e) {
      identical(e$containerPath, containerPath) &&
        identical(e$parameterName, parameterName)
    },
    logical(1)
  )
  which(hits)
}

# Public CRUD: initialConditions ----

#' Create one or more initial-condition sets
#'
#' Adds empty initial-condition sets to the project's `initialConditions`
#' section, vectorizing over a vector of ids (all N added in one in-memory edit).
#' An initial-condition set holds molecule start values (`path`, `value`,
#' `unit`) a scenario applies through its `initialConditions` field, distinct
#' from parameter sets (which set model parameters, not molecule start values).
#'
#' @inherit vectorizedAuthoring details
#'
#' @param project A `Project` object.
#' @param id Character vector of set ids. Each is canonicalized to a safe,
#'   lowercase id (a warning names the result if it changed); each canonical
#'   id must not already exist.
#' @param overwrite Logical scalar. When `FALSE` (default), an id that already
#'   exists aborts. When `TRUE`, the existing set is replaced with a new empty
#'   set (last-write-wins).
#' @returns The `project` object, invisibly.
#' @export
#' @family parameters
addInitialConditions <- function(project, id, overwrite = FALSE) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addInitialConditions(id, overwrite)
}

# Implementation behind `project$addInitialConditions()` /
# `addInitialConditions()`.
#
# @keywords internal
# @noRd
.addInitialConditions_impl <- function(
  self,
  private,
  id,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  overwrite <- .validateOverwriteFlag(overwrite)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  .assertNoOverwriteClash(
    id,
    names(self$definitions$initialConditions),
    "initial-condition set",
    overwrite
  )
  initialConditions <- private$.getSection("initialConditions") %||% list()
  for (one in id) {
    # Replacing an existing set with an empty one discards its entries, so warn
    # if it is still referenced, matching removeInitialConditions()'s behaviour.
    if (overwrite && one %in% names(initialConditions)) {
      .warnIfReferenced(self, "initialConditions", one)
    }
    initialConditions[[one]] <- .asInitialConditionSet(list())
  }
  private$.setSection("initialConditions", initialConditions)
  invisible(self)
}

#' Remove one or more initial-condition sets
#'
#' Drop the initial-condition sets with matching ids in one in-memory edit.
#' Warns (and skips) any id not present, and warns when a removed set is still
#' referenced.
#'
#' @inherit vectorizedAuthoring details
#' @inheritParams addInitialConditions
#' @returns The `project` object, invisibly.
#' @export
#' @family parameters
removeInitialConditions <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeInitialConditions(id)
}

# Implementation behind `project$removeInitialConditions()` /
# `removeInitialConditions()`.
#
# @keywords internal
# @noRd
.removeInitialConditions_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  missingIds <- setdiff(id, names(self$definitions$initialConditions))
  if (length(missingIds) > 0L) {
    cli::cli_warn("initial-condition set {.val {missingIds}} not found; no-op.")
  }
  toRemove <- intersect(id, names(self$definitions$initialConditions))
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }
  for (one in toRemove) {
    .warnIfReferenced(self, "initialConditions", one)
  }
  initialConditions <- private$.getSection("initialConditions")
  initialConditions[toRemove] <- NULL
  private$.setSection("initialConditions", initialConditions)
  invisible(self)
}

#' Add one or many entries to a named initial-condition set
#'
#' Adds molecule start-value entries to the named set in
#' `initialConditions` definitions. `path`, `value`, and `unit` accept parallel
#' vectors of equal length N to add all N entries in a single call; a scalar
#' call (length-1 vectors) adds one entry.
#'
#' Unlike the other `add*` functions, which abort on a missing parent, this
#' creates the parent set on demand if it does not yet exist (informing you
#' when it does). A duplicate `path` (already in the set, or repeated within a
#' single vectorized call) aborts unless `overwrite = TRUE`, in which case the
#' last value wins.
#'
#' @param project A `Project` object.
#' @param id Character scalar, set id. Canonicalized; created if not present.
#' @param path Character vector of molecule paths (length N).
#' @param value Numeric vector of start values (length N).
#' @param unit Character vector of units (length N). A unit is mandatory for a
#'   molecule start value; a blank unit is rejected.
#' @param overwrite Logical scalar. When `FALSE` (default), a duplicate `path`
#'   aborts. When `TRUE`, it overwrites the existing entry (last-write-wins).
#' @returns The `project` object, invisibly.
#' @export
#' @family parameters
addInitialConditionEntry <- function(
  project,
  id,
  path,
  value,
  unit,
  overwrite = FALSE
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addInitialConditionEntry(id, path, value, unit, overwrite)
}

# Implementation behind `project$addInitialConditionEntry()` /
# `addInitialConditionEntry()`.
#
# @keywords internal
# @noRd
.addInitialConditionEntry_impl <- function(
  self,
  private,
  id,
  path,
  value,
  unit,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  overwrite <- .validateOverwriteFlag(overwrite)
  if (!.isNonEmptyString(id)) {
    cli::cli_abort("{.arg id} must be a non-empty string")
  }
  id <- .canonicalizeId(id)
  # Validate the batch shape up front so a mismatched call fails fast, before
  # any on-demand set creation is reported.
  .assertInitialConditionEntryVectorLengths(path, value, unit)
  current <- self$definitions$initialConditions[[id]]
  # Unlike the other `add*` functions, this creates its parent set on demand
  # rather than aborting on a missing parent. Inform the user when it does, so
  # the on-demand creation is not silent.
  if (is.null(current)) {
    cli::cli_inform(
      "Created initial-condition set {.val {id}} on demand to hold the new entr{?y/ies}."
    )
  }
  # Fold all N entries into a copy of the set first, so an entry that aborts
  # leaves the project unchanged.
  initialConditions <- private$.getSection("initialConditions")
  initialConditions[[id]] <- .asInitialConditionSet(.addInitialConditionEntries(
    current,
    path,
    value,
    unit,
    overwrite,
    call = .call
  ))
  private$.setSection("initialConditions", initialConditions)
  invisible(self)
}

#' Remove one or many entries from a named initial-condition set
#'
#' Removes molecule start-value entries from the named set. `path` accepts a
#' vector of length N to remove all N entries in a single call; a scalar call
#' (length-1 vector) removes one entry. If every entry of the set is removed,
#' the set itself is auto-removed from `initialConditions` definitions. Warns
#' if the set or any named entry doesn't exist.
#'
#' @param project A `Project` object.
#' @param id Character scalar, set id. Canonicalized.
#' @param path Character vector of molecule paths (length N).
#' @returns The `project` object, invisibly.
#' @export
#' @family parameters
removeInitialConditionEntry <- function(project, id, path) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeInitialConditionEntry(id, path)
}

# Implementation behind `project$removeInitialConditionEntry()` /
# `removeInitialConditionEntry()`.
#
# @keywords internal
# @noRd
.removeInitialConditionEntry_impl <- function(self, private, id, path, .call) {
  rlang::local_error_call(.call)
  if (!.isNonEmptyString(id)) {
    cli::cli_abort("{.arg id} must be a non-empty string")
  }
  id <- .canonicalizeId(id)
  if (!(id %in% names(self$definitions$initialConditions))) {
    cli::cli_warn("initial-condition set {.val {id}} not found; no-op.")
    return(invisible(self))
  }
  # Fold all N removals into a copy of the set first, so the section is updated
  # once, and not at all when nothing was removed.
  result <- .removeInitialConditionEntries(
    self$definitions$initialConditions[[id]],
    path
  )
  if (!result$removed) {
    return(invisible(self))
  }
  initialConditions <- private$.getSection("initialConditions")
  if (is.null(result$entries)) {
    .warnIfReferenced(self, "initialConditions", id)
    initialConditions[[id]] <- NULL
  } else {
    initialConditions[[id]] <- .asInitialConditionSet(result$entries)
  }
  private$.setSection("initialConditions", initialConditions)
  invisible(self)
}

# Validate scalar inputs for a `(path, value, unit)` initial-condition entry.
# Returns a character vector of error messages (empty if validation passes).
#
# @keywords internal
# @noRd
.validateInitialConditionEntryArgs <- function(path, value, unit) {
  errors <- character()
  if (!.isNonEmptyString(path)) {
    errors <- c(errors, "path must be a non-empty string")
  }
  if (!is.numeric(value) || length(value) != 1L || is.na(value)) {
    errors <- c(errors, "value must be a numeric scalar")
  }
  # A unit is mandatory for a molecule start value: `ospsuite::setQuantityValuesByPath()`
  # rejects a blank unit at run time, so reject it here (fail fast at authoring)
  # rather than deferring an opaque failure to the simulation.
  if (!.isNonEmptyString(unit)) {
    errors <- c(errors, "unit must be a non-empty string")
  }
  errors
}

# Assert that the parallel `(path, value, unit)` argument vectors all share the
# same length (the batch size). A scalar call is the length-1 case. Aborts
# naming the lengths otherwise.
#
# @keywords internal
# @noRd
.assertInitialConditionEntryVectorLengths <- function(path, value, unit) {
  lengths <- c(
    path = length(path),
    value = length(value),
    unit = length(unit)
  )
  if (length(unique(lengths)) != 1L) {
    cli::cli_abort(c(
      "{.arg path}, {.arg value}, and {.arg unit} must be vectors of the \\
      same length.",
      "x" = "Got lengths {.val {lengths[['path']]}}, \\
      {.val {lengths[['value']]}}, and {.val {lengths[['unit']]}}."
    ))
  }
  invisible(lengths[["path"]])
}

# Fold N initial-condition entries (parallel vectors) into a set in one pass,
# returning the updated list. Each entry is validated and appended via
# `.addInitialConditionEntry`. A duplicate `path` (already in the set, or
# repeated earlier in this batch) aborts unless `overwrite = TRUE`, in which
# case the last value wins. N=1 is the scalar case. Folding into a copy first
# lets the caller update the section once, and leaves the project unchanged
# when an entry aborts.
#
# @keywords internal
# @noRd
.addInitialConditionEntries <- function(
  entries,
  path,
  value,
  unit,
  overwrite = FALSE,
  call = rlang::caller_env()
) {
  n <- .assertInitialConditionEntryVectorLengths(path, value, unit)
  for (i in seq_len(n)) {
    entries <- .addInitialConditionEntry(
      entries,
      path[[i]],
      value[[i]],
      unit[[i]],
      overwrite,
      call = call
    )
  }
  entries
}

# Append one initial-condition entry to a JSON-faithful array-of-records set.
# `entries` is a list of `list(path, value, unit)` entries (or `NULL`); returns
# the updated list. A duplicate `path` aborts unless `overwrite = TRUE`, in
# which case it replaces the existing entry (last-write-wins).
#
# @keywords internal
# @noRd
.addInitialConditionEntry <- function(
  entries,
  path,
  value,
  unit,
  overwrite = FALSE,
  call = rlang::caller_env()
) {
  errors <- .validateInitialConditionEntryArgs(path, value, unit)
  if (length(errors) > 0L) {
    cli::cli_abort(
      c(
        "Invalid initial-condition entry:",
        stats::setNames(errors, rep("x", length(errors)))
      ),
      call = call
    )
  }

  if (is.null(entries)) {
    entries <- list()
  }

  existingIdx <- .findInitialConditionEntryIndex(entries, path)
  # A unit is mandatory (the validator above rejects a blank one), so it is
  # always a real string here, distinct from a parameter entry's optional units.
  newEntry <- list(
    path = path,
    value = as.double(value),
    unit = unit
  )
  if (length(existingIdx) > 0L) {
    if (!overwrite) {
      cli::cli_abort(
        c(
          "initial condition {.val {path}} already exists in the set.",
          "i" = "Pass {.code overwrite = TRUE} to replace it."
        ),
        call = call
      )
    }
    entries[[existingIdx]] <- newEntry
  } else {
    entries[[length(entries) + 1L]] <- newEntry
  }
  entries
}

# Drop N initial-condition entries (parallel vector) from a set in one pass,
# returning the same `list(entries=, removed=)` shape as
# `.removeInitialConditionEntry`. `removed` is `TRUE` if ANY named entry was
# actually removed (a not-found entry warns and is skipped, as in the scalar
# case); `entries` is `NULL` when the removals emptied the set, so the caller
# auto-removes it. N=1 is the scalar case. Folding into a copy first lets the
# caller update the section once.
#
# @keywords internal
# @noRd
.removeInitialConditionEntries <- function(entries, path) {
  anyRemoved <- FALSE
  for (i in seq_along(path)) {
    result <- .removeInitialConditionEntry(entries, path[[i]])
    anyRemoved <- anyRemoved || result$removed
    # A removal that empties the set yields `NULL`; preserve it so a later
    # not-found entry warns against the empty set, matching the scalar path.
    entries <- result$entries
  }
  list(entries = entries, removed = anyRemoved)
}

# Drop one initial-condition entry from a JSON-faithful array-of-records set.
# Returns a list with:
#   - `entries`: the updated set, or `NULL` if removal emptied the set (callers
#     use the `NULL` to auto-remove the named set).
#   - `removed`: `TRUE` if an entry was actually removed, `FALSE` for a no-op
#     (entry not found). Callers gate the section update on this so a no-op warn
#     doesn't touch the section (and so doesn't invalidate the validation cache).
#
# @keywords internal
# @noRd
.removeInitialConditionEntry <- function(entries, path) {
  if (is.null(entries) || length(entries) == 0L) {
    cli::cli_warn("initial condition {.val {path}} not found; no-op.")
    return(list(entries = entries, removed = FALSE))
  }
  idx <- .findInitialConditionEntryIndex(entries, path)
  if (length(idx) == 0L) {
    cli::cli_warn("initial condition {.val {path}} not found; no-op.")
    return(list(entries = entries, removed = FALSE))
  }
  entries <- entries[-idx]
  if (length(entries) == 0L) {
    return(list(entries = NULL, removed = TRUE))
  }
  list(entries = entries, removed = TRUE)
}

# Locate a `path` entry in an initial-condition array-of-records. Returns an
# integer index or `integer(0)` if absent.
#
# @keywords internal
# @noRd
.findInitialConditionEntryIndex <- function(entries, path) {
  if (is.null(entries) || length(entries) == 0L) {
    return(integer(0))
  }
  hits <- vapply(
    entries,
    function(e) identical(e$path, path),
    logical(1)
  )
  which(hits)
}


#' Validate parameter list structure
#'
#' @param parameterStructure Object to be checked. Expected is a named list with
#'   the names "paths", "values", and "units", in any order. `values` and
#'   `units` have one element per path, or one element that is used for every
#'   path.
#' @param argumentName Name of the checked argument, used in the error message.
#' @param nullAllowed If `TRUE`, `NULL` is accepted and returned.
#' @param call Environment of the function the error is attributed to.
#'
#' @keywords internal
#' @returns The structure with its fields in the order `paths`, `values`,
#'   `units`, and a `values` or `units` of length 1 repeated for every path
#'   (invisibly). Throws an error if the structure is not valid.
.validateParametersStructure <- function(
  parameterStructure,
  argumentName = NULL,
  nullAllowed = FALSE,
  call = rlang::caller_env()
) {
  if (is.null(parameterStructure) && nullAllowed) {
    return(invisible(NULL))
  }

  fieldNames <- c("paths", "values", "units")
  if (
    !is.list(parameterStructure) ||
      length(parameterStructure) != 3L ||
      !setequal(names(parameterStructure), fieldNames)
  ) {
    cli::cli_abort(
      messages$wrongParametersStructure(argumentName = argumentName),
      call = call
    )
  }
  parameterStructure <- parameterStructure[fieldNames]

  # A shorter field would otherwise be reused from its start, giving a path
  # the value of another one without a warning.
  pathCount <- length(parameterStructure$paths)
  for (field in c("values", "units")) {
    fieldLength <- length(parameterStructure[[field]])
    if (fieldLength == pathCount) {
      next
    }
    if (fieldLength == 1L) {
      parameterStructure[[field]] <- rep(parameterStructure[[field]], pathCount)
      next
    }
    cli::cli_abort(
      messages$parametersStructureLengthMismatch(
        argumentName,
        field,
        fieldLength,
        pathCount
      ),
      call = call
    )
  }
  invisible(parameterStructure)
}
