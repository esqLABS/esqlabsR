# Populations: the `populations` section of a Project.
#
# A population entry carries an optional `type`. Absent means a demographics
# spec; `csv` references a population table file.
#
# A population added with `addPopulationObject()` is a pending `csv` entry: its
# entry is `{type: "csv", file: "<id>.csv"}` from the add on, and a copy of the
# object is staged in a temporary CSV file, held on the Project's private slot
# `.pendingPopulations` (id -> staged path). Every read of a pending population
# reads the staged file, so a later change to the object never reaches the
# project. `saveProject()` copies the staged file to `<populationsFolder>/<id>.csv`
# and drops it once the whole save has succeeded; the entry never changes.
# Observed data added as a `DataSet` works the same way (R/observed-data.R).
#
# Saving a pending population never overwrites a CSV file that is already in the
# populations folder, except the file of the population it replaced
# (`overwrite = TRUE`). The files a save may overwrite are held on the private slot
# `.pendingPopulationsOwnedFiles` (id -> absolute paths), set by the add and
# dropped with the staged copy.

# Parse ----
#
# Parse the `populations` JSON array into a named list keyed by
# `id`. Numeric fields are coerced via `as.double`. Each entry
# is stamped with `class = c("Population", "list")` to enable S3 dispatch.
#
# @keywords internal
# @noRd
.parsePopulations <- function(populationsData) {
  if (is.null(populationsData) || length(populationsData) == 0L) {
    return(list())
  }
  result <- list()
  for (entry in populationsData) {
    id <- .keyedTreeRecordId(entry, "id", "population")
    .assertNoEmptyObjectFields(entry, "population")
    popData <- list()
    for (field in names(entry)) {
      if (field == "id") {
        next
      }
      val <- entry[[field]]
      if (is.null(val)) {
        next
      }
      if (field %in% .populationNumericFields) {
        val <- as.double(val)
      } else if (field == "proteinOntogenies") {
        # A JSON array is read as a list; the field is authored as a character
        # vector, so both shapes settle on the vector.
        val <- as.character(unlist(val))
      }
      popData[[field]] <- val
    }
    # A `type` field marks a non-demographics source (a `csv` file reference);
    # it carries no species/age/weight, so stamp it a source class that prints
    # its source instead of empty demographics. An entry with no `type` is the
    # demographics spec, unchanged.
    popData <- if (is.null(popData$type)) {
      class(popData) <- c("Population", "list")
      popData
    } else {
      .asPopulationSource(popData)
    }
    result[[id]] <- popData
  }
  result
}

# Stamp a non-demographics population entry (a `csv` file reference) with
# `c("PopulationSource", "Population", "list")`.
# `"Population"` stays in the chain so `inherits(x, "Population")` still holds,
# while the leading `"PopulationSource"` selects the source-aware print method.
#
# @keywords internal
# @noRd
.asPopulationSource <- function(entry) {
  class(entry) <- c("PopulationSource", "Population", "list")
  entry
}

# Section validation adapter ----
#
# Registered in `.validationAdapters` (R/validation.R) and called by
# `.runProjectValidation()`.

#' @keywords internal
#' @noRd
.populationsValidatorAdapter <- function(project) {
  .validatePopulations(project$definitions$populations)
}

# The CSV file a population is read from: the entry's own `file` when it names
# one, otherwise the `<id>.csv` the legacy scenario-flag path derives. Shared by
# the runtime and by the scenarios validator, so the file the validator checks is
# the file the run opens.
#
# The derived name is matched against the folder listing case-insensitively: an
# id is canonicalized to lowercase while the CSV file keeps the case its author
# gave it (`TestPopulation.csv`), so a literal `<id>.csv` would resolve only on a
# case-insensitive filesystem and fail on Linux. An exact match wins, so a folder
# holding both spellings resolves to the one named. With nothing matching, the
# derived name is returned unchanged, so the caller reports the name the author
# would look for.
#
# @keywords internal
# @noRd
.populationCsvFileName <- function(id, populationsFolder, file = NULL) {
  if (!is.null(file)) {
    return(file)
  }
  derived <- paste0(id, ".csv")
  if (is.null(populationsFolder) || !dir.exists(populationsFolder)) {
    return(derived)
  }
  present <- list.files(
    populationsFolder,
    pattern = "\\.csv$",
    ignore.case = TRUE
  )
  if (derived %in% present) {
    return(derived)
  }
  matched <- present[tolower(present) == tolower(derived)]
  if (length(matched) > 0L) matched[[1]] else derived
}

#' Validate the `populations` section of a Project
#'
#' Per-entry checks: an optional `type` (`csv`) must be recognized; the type's required fields are present (`species` for a
#' demographics spec, `file` for a `csv` source); warns on out-of-range
#' `proportionOfFemales` or inverted Min/Max ranges (age, weight, height,
#' BMI) for demographics specs.
#'
#' @param populations Named list from `populations` definitions.
#' @return validationResult.
#' @keywords internal
#' @noRd
.validatePopulations <- function(populations) {
  result <- validationResult$new()

  if (is.null(populations) || length(populations) == 0) {
    result$addWarning("Data", "No populations defined")
    return(result)
  }

  for (id in names(populations)) {
    pop <- populations[[id]]

    if (!is.null(pop$type) && !pop$type %in% "csv") {
      result$addCriticalError(
        "Data",
        paste0(
          "population '",
          id,
          "' has invalid type '",
          pop$type,
          "'. Must be 'csv', or left out for a population defined by its demographics."
        ),
        definitions = .definitionsOf("populations", id)
      )
      next
    }

    result <- .checkRequiredFields(
      pop,
      if (is.null(pop$type)) "species" else "file",
      paste0("population '", id, "'"),
      result,
      definitions = .definitionsOf("populations", id)
    )

    # A seed the parser could not read as a number is stored as `NA`; it is a
    # mistake in the file, not an unset field.
    if (
      !is.null(pop$seed) && (anyNA(pop$seed) || .isInvalidSeedField(pop$seed))
    ) {
      result$addCriticalError(
        "Data",
        paste0(
          "Field 'seed' in population '",
          id,
          "' must be a whole number"
        ),
        definitions = .definitionsOf("populations", id)
      )
    }

    if (!is.null(pop$proportionOfFemales)) {
      pof <- as.numeric(pop$proportionOfFemales)
      if (!is.na(pof) && (pof < 0 || pof > 100)) {
        result$addWarning(
          "Data Range",
          paste0(
            "proportionOfFemales in population '",
            id,
            "' should be between 0 and 100"
          )
        )
      }
    }

    rangePairs <- list(
      c("ageMin", "ageMax"),
      c("weightMin", "weightMax"),
      c("heightMin", "heightMax"),
      c("BMIMin", "BMIMax")
    )
    for (pair in rangePairs) {
      lo <- pop[[pair[1]]]
      hi <- pop[[pair[2]]]
      if (
        !is.null(lo) &&
          !is.null(hi) &&
          !is.na(lo) &&
          !is.na(hi) &&
          lo > hi
      ) {
        result$addWarning(
          "Data Range",
          paste0(pair[1], " > ", pair[2], " in population '", id, "'")
        )
      }
    }
  }

  result
}

# Print ----

#' @exportS3Method
#' @noRd
print.Population <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  ospsuite.utils::ospPrintItems(
    list(
      "Species" = x$species %||% "",
      "Number of Individuals" = x$numberOfIndividuals %||% "",
      "Proportion of Females" = x$proportionOfFemales %||% "",
      "Age Range" = .formatRange(x$ageMin, x$ageMax),
      "Weight Range" = .formatRange(x$weightMin, x$weightMax),
      "Height Range" = .formatRange(x$heightMin, x$heightMax),
      "Seed" = x$seed %||% ""
    ),
    print_empty = TRUE
  )
  invisible(x)
}

#' @exportS3Method
#' @noRd
print.PopulationSource <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  ospsuite.utils::ospPrintItems(
    list(
      "Type" = x$type %||% "",
      "File" = x$file %||% ""
    ),
    print_empty = TRUE
  )
  invisible(x)
}

# Format a "min - max" range for a population print, or "" when neither bound
# is set.
#
# @keywords internal
# @noRd
.formatRange <- function(lo, hi) {
  if (is.null(lo) && is.null(hi)) {
    return("")
  }
  paste0(format(lo %||% NA), " - ", format(hi %||% NA))
}

#' Possible gender entries as integer values
#'
#' @export
GenderInt <- ospsuite.utils::enum(list(
  MALE = 1,
  FEMALE = 2,
  UNKNOWN = 3
))

#' Add user defined variability on parameters to a population.
#'
#' @param population Object of type `Population`
#' @param parameterPaths Vector of parameter path for which the variability is
#'   to be added.
#' @param meanValues Vector of mean values of the parameters. Must have the same
#'   length as `parameterPaths`. The type of mean (arithmetic, geometric)
#'   depends on the selected `distribution`. The values must be in the base
#'   units of the parameters.
#' @param sdValues Vector of standard deviation values of the parameters. Must
#'   have the same length as `parameterPaths`. The type of standard deviation
#'   depends on the selected `distribution`.
#' @param distributions Type of distribution from which the random values will
#'   be sampled. Must have the same length as `parameterPaths`. A list of
#'   supported distributions is defined in `Distributions`. Default is
#'   `"Normal"`.
#' @export
extendPopulationByUserDefinedParams <- function(
  population, # nolint: object_length_linter.
  parameterPaths,
  meanValues,
  sdValues,
  distributions = Distributions$Normal
) {
  ospsuite.utils::validateIsOfType(population, "Population")
  ospsuite.utils::validateIsString(parameterPaths)
  ospsuite.utils::validateIsNumeric(c(meanValues, sdValues))
  distributions <- distributions %||%
    rep(Distributions$Normal, length(parameterPaths))
  ospsuite.utils::validateIsSameLength(
    parameterPaths,
    meanValues,
    sdValues,
    distributions
  )

  # Iterate through all parameters and sample a parameter values vector
  for (i in seq_along(parameterPaths)) {
    path <- parameterPaths[[i]]
    mean <- meanValues[[i]]
    sd <- sdValues[[i]]

    # Sample values
    vals <- sampleRandomValue(
      distribution = distributions[[i]],
      mean = mean,
      sd = sd,
      n = population$count
    )

    population$setParameterValues(parameterOrPath = path, values = vals)
  }
}


#' Add user defined variability on parameters to a population from an excel
#' file.
#'
#' @param population Object of type `Population`
#' @param XLSpath Path to the excel file that stores the information of
#'   parameters. The file must have the columns "Container Path", "Parameter
#'   Name", "Mean", "SD", "Units", and "Distribution". Mean and SD values must
#'   be in the base units of the parameters.
#' @param sheet Name or the index of the sheet in the excel file. If `NULL`, the
#'   first sheet in the file is used.
#'
#' @details The method reads the information from the specified excel sheet(s)
#'   and calls `extendPopulationByUserDefinedParams`.
#'
#' @import readxl
#' @export
extendPopulationFromXLS <- function(population, XLSpath, sheet = NULL) {
  ospsuite.utils::validateIsOfType(population, "Population")
  ospsuite.utils::validateIsString(XLSpath)
  ospsuite.utils::validateIsString(sheet, nullAllowed = TRUE)
  if (is.null(sheet)) {
    sheet <- 1
  }

  columnNames <- c(
    "Container Path",
    "Parameter Name",
    "Mean",
    "SD",
    "Distribution"
  )

  columnTypes <- c("text", "text", "numeric", "numeric", "text")

  tryCatch(
    {
      data <- readExcel(path = XLSpath, sheet = sheet, col_types = columnTypes)
    },
    error = function(e) {
      cli::cli_abort(
        messages$wrongXLSStructure(
          filePath = XLSpath,
          expectedColNames = columnNames
        )
      )
    }
  )

  if (!all(columnNames %in% names(data))) {
    cli::cli_abort(
      messages$wrongXLSStructure(
        filePath = XLSpath,
        expectedColNames = columnNames
      )
    )
  }

  if (nrow(data) == 0) {
    cli::cli_abort(messages$excelNoDataRows())
  }

  complete_data <- data |>
    dplyr::filter(!dplyr::if_any(dplyr::everything(), ~ is.na(.)))

  if (nrow(complete_data) < nrow(data)) {
    cli::cli_warn(messages$excelUncompleteRows())
  }

  if (nrow(complete_data) == 0) {
    cli::cli_abort(messages$excelNoCompleteRows())
  }

  extendPopulationByUserDefinedParams(
    population = population,
    parameterPaths = paste(
      complete_data$`Container Path`,
      complete_data$`Parameter Name`,
      sep = "|"
    ),
    meanValues = complete_data$Mean,
    sdValues = complete_data$SD,
    distributions = complete_data$Distribution
  )
}

#' Supported distributions for sampling
#' @export
Distributions <- ospsuite.utils::enum(list(
  "Normal",
  "LogNormal"
))

#' Sample a random value from a distribution
#'
#' @param distribution The type of the distribution the random variable is to be
#'   sampled from. See `Distributions` for the list of supported entries.
#' @param mean Mean value of the random variable
#' @param sd Standard deviation of the random variable
#' @param n Size of the sample
#'
#' @returns Numerical vector of size n with randomly sampled values
#' @export
sampleRandomValue <- function(distribution, mean, sd, n) {
  if (!ospsuite.utils::enumHasKey(distribution, Distributions)) {
    cli::cli_abort(messages$distributionNotSupported(distribution))
  }

  if (distribution == Distributions$Normal) {
    return(stats::rnorm(n, mean, sd))
  }

  if (distribution == Distributions$LogNormal) {
    location <- log(mean^2 / sqrt(sd^2 + mean^2))
    shape <- sqrt(log(1 + (sd^2 / mean^2)))
    vals <- stats::rlnorm(n = n, meanlog = location, sdlog = shape)
    return(vals)
  }
  return(NULL)
}

# Public CRUD: populations ----

#' Add a population definition to a Project
#'
#' @description Adds a population defined by its demographics: a species, a
#'   number of individuals and optional ranges of age, weight, height and BMI.
#'   PK-Sim draws the individuals from these demographics when the scenario
#'   runs (unless the scenario reads the population from a CSV file).
#'
#'   To add a population you built or changed in R, use
#'   [addPopulationObject()]; to add one read from a CSV file, use
#'   [addPopulationFromCSV()].
#'
#' @param project A `Project` object.
#' @param id Character, the id of the new population.
#' @param species Character, the species name, one of `ospsuite::Species`. When "Human", the `population` field is required.
#' @param numberOfIndividuals Positive whole number, the number of individuals
#'   to draw.
#' @param ... Optional named fields:
#'   - `population`: the PK-Sim population to draw from, one of
#'     `ospsuite::HumanPopulation`. Required when `species` is `"Human"`.
#'   - `proportionOfFemales`: the percentage of women, from 0 to 100.
#'   - `ageMin`, `ageMax`, `weightMin`, `weightMax`, `heightMin`, `heightMax`,
#'     `BMIMin`, `BMIMax`: the ranges the individuals are drawn from. A range
#'     you leave out is not restricted. For every species other than
#'     `"Human"`, both `weightMin` and `weightMax` are required.
#'   - `ageUnit`, `weightUnit`, `heightUnit`, `BMIUnit`: the units of these
#'     ranges. Without them, the PK-Sim default units are used.
#'   - `gender`, `diseaseState`: stored with the definition but not used yet:
#'     a scenario whose population sets either one stops with an error.
#'   - `seed`: a whole number given to the random number generator that PK-Sim
#'     uses to draw the individuals of the population. With a seed, every run
#'     draws the same individuals; without one, each run draws a new
#'     population, so results differ slightly from run to run.
#'   - `proteinOntogenies`: the ontogenies to apply, one `"Protein:Ontogeny"`
#'     entry each (e.g. `c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")`), or the same
#'     pairs as one comma-separated string, as in the Excel sheets. The ontogeny
#'     name must be one of [ospsuite::StandardOntogeny].
#'   - `overwrite`: logical. `FALSE` (default): an id that already
#'     exists stops with an error. `TRUE`: the existing population is
#'     replaced.
#' @returns The `project` object, invisibly.
#' @seealso [addPopulationObject()] to add a population from an
#'   [ospsuite::Population] object, [addPopulationFromCSV()] to add a
#'   population from a CSV file.
#' @export
#' @family population
addPopulation <- function(
  project,
  id,
  species,
  numberOfIndividuals,
  ...
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addPopulation(id, species, numberOfIndividuals, ...)
}

# Implementation behind `project$addPopulation()` / `addPopulation()`.
#
# @keywords internal
# @noRd
.addPopulation_impl <- function(
  self,
  private,
  id,
  species,
  numberOfIndividuals,
  ...,
  .call
) {
  rlang::local_error_call(.call)
  .assertSingleId(id, "addPopulation", "population")
  id <- .canonicalizeId(id)

  dots <- list(...)
  # `overwrite` arrives through `...`; pull it out (validated) so it is not
  # mistaken for a field of the population.
  overwrite <- .validateOverwriteFlag(dots[["overwrite"]])
  dots[["overwrite"]] <- NULL

  fields <- c(
    list(species = species, numberOfIndividuals = numberOfIndividuals),
    dots
  )
  # An unknown field is left to the unknown-field error in
  # `.buildPopulationEntry()`, which lists the allowed fields, and an object
  # in the `species` position (a Simulation, a data frame) to its
  # "non-empty string" error, which names the actual problem.
  fields <- .assertSingleValueFields(
    fields,
    except = c(
      .populationSeveralValueFields,
      setdiff(names(fields), .populationFields),
      if (is.object(species)) "species"
    )
  )

  .assertNoOverwriteClash(
    id,
    names(self$definitions$populations),
    "population",
    overwrite
  )
  entry <- .buildPopulationEntry(id, fields, call = .call)

  populations <- private$.getSection("populations") %||% list()
  populations[[id]] <- entry
  private$.setSection("populations", populations)
  # A replaced pending population must not stand in for the new demographics.
  private$.dropPendingPopulation(id)
  invisible(self)
}

#' Add a population from an `ospsuite::Population` object to a Project
#'
#' @description Adds a population whose individuals you built or changed in R,
#'   for example with [ospsuite::createPopulation()] and
#'   [extendPopulationByUserDefinedParams()].
#'
#'  [saveProject()] writes it to the file
#'   `<id>.csv` in the populations folder.
#'
#'   [setPopulation()] does not change a population added this way. To change
#'   it, change the object in R and add it again with `overwrite = TRUE`.
#'
#' @param project A `Project` object.
#' @param id Character, the id of the new population.
#' @param population An [ospsuite::Population] object, for example from
#'   [ospsuite::createPopulation()] or [ospsuite::loadPopulation()].
#' @param overwrite Logical. `FALSE` (default): an id that already exists stops
#'   with an error. `TRUE`: the existing population is replaced.
#' @returns The `project` object, invisibly.
#' @seealso [addPopulation()] to add a population from demographics,
#'   [addPopulationFromCSV()] to add a population from a CSV file.
#' @examples
#' project <- loadProject(exampleProjectPath())
#' population <- ospsuite::loadPopulation(
#'   system.file("extdata", "pop.csv", package = "ospsuite")
#' )
#' addPopulationObject(project, "my_population", population)
#' setScenario(project, "aciclovir_iv_population", population = "my_population")
#' @export
#' @family population
addPopulationObject <- function(project, id, population, overwrite = FALSE) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addPopulationObject(id, population, overwrite)
}

# Implementation behind `project$addPopulationObject()` /
# `addPopulationObject()`. The entry is the `csv` source that `saveProject()`
# writes the population to, `<id>.csv`; until then a copy of the object is staged
# in a temporary CSV file. Every check runs before the section changes, so an
# abort changes nothing.
#
# @keywords internal
# @noRd
.addPopulationObject_impl <- function(
  self,
  private,
  id,
  population,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  .assertSingleId(id, "addPopulationObject", "population")
  id <- .canonicalizeId(id)
  overwrite <- .validateOverwriteFlag(overwrite)
  # A population definition of the project is classed "Population" too, and
  # `isOfType()` also accepts a list of populations and an empty list. Only an
  # `ospsuite::Population` is an R6 object; saving anything else would write an
  # empty CSV file.
  if (
    !R6::is.R6(population) ||
      !ospsuite.utils::isOfType(population, "Population")
  ) {
    cli::cli_abort(messages$populationObjectNotPopulation())
  }

  .assertNoOverwriteClash(
    id,
    names(self$definitions$populations),
    "population",
    overwrite
  )

  populationsFolder <- self$paths$populationsFolder
  if (is.null(populationsFolder)) {
    cli::cli_abort(messages$populationObjectNoPopulationsFolder(id))
  }
  entry <- .asPopulationSource(list(type = "csv", file = paste0(id, ".csv")))
  populations <- private$.getSection("populations") %||% list()
  # A replaced pending population passes on the files its own add was allowed to
  # overwrite.
  ownedFiles <- if (is.null(private$.pendingPopulations[[id]])) {
    .populationFilesRead(populations[[id]], populationsFolder)
  } else {
    private$.pendingPopulationsOwnedFiles[[id]]
  }
  .assertPopulationFileFree(
    id,
    entry$file,
    populationsFolder,
    ownedFiles,
    atSave = FALSE
  )

  stagedPath <- tempfile(pattern = "population-", fileext = ".csv")
  ospsuite::exportPopulationToCSV(population, stagedPath)

  populations[[id]] <- entry
  private$.setSection("populations", populations)
  private$.dropPendingPopulation(id)
  private$.pendingPopulations[[id]] <- stagedPath
  private$.pendingPopulationsOwnedFiles[[id]] <- ownedFiles
  invisible(self)
}

# The files on disk that the `csv` entry `entry` reads, as absolute paths; none
# for a demographics entry or a missing file. The listed spelling is returned: on
# a file system that ignores case, `adults.csv` reads a file listed as
# `Adults.csv`.
#
# @keywords internal
# @noRd
.populationFilesRead <- function(entry, populationsFolder) {
  if (!.isNonEmptyString(entry$file)) {
    return(character(0))
  }
  path <- .absoluteAgainstRoot(
    entry$file,
    as.character(fs::path_abs(populationsFolder))
  )
  listed <- .existingDataFiles(path)
  if (path %in% listed) {
    return(path)
  }
  if (file.exists(path)) listed else character(0)
}

# Abort when the populations folder already holds a file named `file` (ignoring
# case), other than `ownedFiles`, which saving the pending population `id` would
# overwrite. `atSave` says whether the save or the add checks.
#
# @keywords internal
# @noRd
.assertPopulationFileFree <- function(
  id,
  file,
  populationsFolder,
  ownedFiles,
  atSave,
  call = rlang::caller_env()
) {
  path <- .resolveProjectPath(file, populationsFolder, "file", call = call)
  existing <- setdiff(.existingDataFiles(path), ownedFiles)
  if (length(existing) > 0L) {
    cli::cli_abort(
      messages$populationObjectFileExists(
        id,
        file,
        basename(existing),
        atSave
      ),
      call = call
    )
  }
  invisible(NULL)
}

#' Add a population from a CSV file to a Project
#'
#' @description Adds a population whose individuals are read from a population
#'   table (a CSV file) in the project's populations folder
#'   (`project$paths$populationsFolder`), for example a population exported
#'   from PK-Sim or written with [ospsuite::exportPopulationToCSV()]. A
#'   scenario uses it through its `population` field and runs with exactly the
#'   individuals of the table; PK-Sim draws no new ones.
#'
#'   The file is read when a scenario that uses the population runs. A file
#'   that is not there yet is accepted here; running a scenario that uses the
#'   population then stops with an error naming the file, and
#'   [validateProject()] warns about it for each scenario that uses the
#'   population.
#'
#'   [saveProject()] saves the definition (the id and the file name), but does
#'   not copy or change the file.
#'
#'   [setPopulation()] does not change a population added this way. To read
#'   another file, add the population again with `overwrite = TRUE`.
#'
#'   To add a population that PK-Sim draws from demographics, use
#'   [addPopulation()]; to add one you built or changed in R, use
#'   [addPopulationObject()].
#'
#' @param project A `Project` object.
#' @param id Character, the id of the new population.
#' @param file Character, the name of the CSV file, relative to the
#'   populations folder, for example `"Adults.csv"`. The file must be in that
#'   folder or in one of its subfolders. An absolute path to a file in the
#'   populations folder is stored relative to that folder, so the project
#'   still works when it is moved.
#' @param overwrite Logical. `FALSE` (default): an id that already exists stops
#'   with an error. `TRUE`: the existing population is replaced.
#' @returns The `project` object, invisibly.
#' @seealso [addPopulation()] to add a population from demographics,
#'   [addPopulationObject()] to add a population from an
#'   [ospsuite::Population] object.
#' @examples
#' project <- loadProject(exampleProjectPath())
#' addPopulationFromCSV(project, "test_population", "TestPopulation.csv")
#' setScenario(
#'   project,
#'   "aciclovir_iv_population",
#'   population = "test_population"
#' )
#' @export
#' @family population
addPopulationFromCSV <- function(project, id, file, overwrite = FALSE) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addPopulationFromCSV(id, file, overwrite)
}

# Implementation behind `project$addPopulationFromCSV()` /
# `addPopulationFromCSV()`. Writes a `{type: "csv", file}` entry into the
# `populations` section. The file is not read here: the run path loads it and
# reports a missing one (`.resolveCsvPopulation()`), as for a csv entry read
# from disk.
#
# @keywords internal
# @noRd
.addPopulationFromCSV_impl <- function(
  self,
  private,
  id,
  file,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  .assertSingleId(id, "addPopulationFromCSV", "population")
  id <- .canonicalizeId(id)
  overwrite <- .validateOverwriteFlag(overwrite)
  file <- unname(.assertNonEmptyString(file, "file"))
  file <- .populationFileToStore(
    file,
    self$paths$populationsFolder,
    call = .call
  )

  .assertNoOverwriteClash(
    id,
    names(self$definitions$populations),
    "population",
    overwrite
  )

  populations <- private$.getSection("populations") %||% list()
  populations[[id]] <- .asPopulationSource(list(type = "csv", file = file))
  private$.setSection("populations", populations)
  # A replaced pending population must not stand in for the file.
  private$.dropPendingPopulation(id)
  invisible(self)
}

# The `file` a csv population entry stores, from the `file` the user typed.
#
# Backslashes become forward slashes, so a definition saved on Windows reads on
# every system; `fs`, which resolves the path when a scenario runs, already
# treats both as separators.
#
# A file outside the populations folder can never be read (the run path refuses
# it), so it is refused here, where it was typed, and so is the folder itself.
# An absolute path inside the folder is stored relative to it, so the saved
# definition does not depend on where the project lies on disk. The relative
# form is cut from the same lexically cleaned paths (`fs::path_abs()`) that
# `.pathEscapesRoot()` compares, so every file the containment check accepts
# gets a correct one. A leading `~` is expanded first, because `fs::path_abs()`
# keeps it and the check would read a path in the folder as outside it. A
# relative path is kept as typed.
#
# Without a populations folder there is nothing to check against or to be
# relative to; the run reports the missing folder.
#
# @keywords internal
# @noRd
.populationFileToStore <- function(file, populationsFolder, call) {
  file <- gsub("\\", "/", file, fixed = TRUE)
  if (is.null(populationsFolder)) {
    return(file)
  }
  isAbsolute <- fs::is_absolute_path(file)
  absFile <- .resolveProjectPath(
    if (isAbsolute) as.character(fs::path_expand(file)) else file,
    populationsFolder,
    "file",
    call = call
  )
  absRoot <- as.character(fs::path_abs(populationsFolder))
  # The containment check accepts the folder itself, but a run cannot load a
  # folder as a population.
  if (absFile == absRoot) {
    cli::cli_abort(messages$populationCsvFileIsFolder(), call = call)
  }
  if (!isAbsolute) {
    return(file)
  }
  rootPrefix <- if (endsWith(absRoot, "/")) absRoot else paste0(absRoot, "/")
  substring(absFile, nchar(rootPrefix) + 1L)
}

# The numeric fields a demographics population may leave out. They share one rule:
# a single finite number, or unset.
.populationOptionalNumericFields <- c(
  "proportionOfFemales",
  "weightMin",
  "weightMax",
  "heightMin",
  "heightMax",
  "ageMin",
  "ageMax",
  "BMIMin",
  "BMIMax",
  "seed"
)

# Every numeric field. `numberOfIndividuals` is required and must be a positive
# whole number, so it is checked on its own.
.populationNumericFields <- c(
  "numberOfIndividuals",
  .populationOptionalNumericFields
)

.populationStringFields <- c(
  "gender",
  "weightUnit",
  "heightUnit",
  "ageUnit",
  "BMIUnit",
  "population",
  "diseaseState",
  # The Excel importer writes `proteinOntogenies` on a population the same way
  # it does on an individual, so the authoring API must accept it too, else an
  # imported population cannot be re-authored or edited (#1158).
  "proteinOntogenies"
)

# Every field a demographics-spec population may carry. The order is the order
# the "Allowed: ..." part of an unknown-field error lists them in.
.populationFields <- c(
  "species",
  .populationNumericFields,
  .populationStringFields
)

# The population fields that hold several values; every other field holds one.
.populationSeveralValueFields <- "proteinOntogenies"

# Build one classed `Population` entry from its id and field list (`species`
# non-empty, `numberOfIndividuals` a positive whole number). Aborts naming the
# population on a problem.
#
# @keywords internal
# @noRd
.buildPopulationEntry <- function(id, fields, call = rlang::caller_env()) {
  errors <- character()
  species <- fields$species
  if (!.isNonEmptyString(species)) {
    errors <- c(errors, "species must be a non-empty string")
  }

  numberOfIndividuals <- fields$numberOfIndividuals
  if (
    !is.numeric(numberOfIndividuals) ||
      length(numberOfIndividuals) != 1L ||
      is.na(numberOfIndividuals) ||
      numberOfIndividuals <= 0 ||
      numberOfIndividuals != round(numberOfIndividuals)
  ) {
    errors <- c(errors, "numberOfIndividuals must be a positive whole number")
  }

  unknown <- setdiff(names(fields), .populationFields)
  if (length(unknown) > 0L) {
    errors <- c(
      errors,
      paste0(
        "unknown fields: ",
        paste(unknown, collapse = ", "),
        ". Allowed: ",
        paste(
          setdiff(.populationFields, c("species", "numberOfIndividuals")),
          collapse = ", "
        )
      )
    )
  }

  for (field in .populationOptionalNumericFields) {
    if (.isInvalidNumericField(fields[[field]])) {
      errors <- c(errors, paste0(field, " must be a single finite number"))
    }
  }
  if (
    !.isInvalidNumericField(fields$seed) && .isInvalidSeedField(fields$seed)
  ) {
    errors <- c(errors, "seed must be a whole number")
  }

  if (length(errors) > 0L) {
    cli::cli_abort(
      c(
        "Cannot add population {.val {id}}:",
        stats::setNames(errors, rep("x", length(errors)))
      ),
      call = call
    )
  }

  .assertProteinOntogenies(fields$proteinOntogenies, call = call)

  entry <- list(
    species = species,
    numberOfIndividuals = as.double(numberOfIndividuals)
  )
  for (field in .populationOptionalNumericFields) {
    coerced <- .coerceNumericField(fields[[field]])
    if (!is.null(coerced)) entry[[field]] <- coerced
  }
  for (field in .populationStringFields) {
    if (!is.null(fields[[field]])) entry[[field]] <- fields[[field]]
  }
  class(entry) <- c("Population", "list")
  entry
}

#' Remove one or more populations from a Project
#'
#' Removes the populations with these ids. An id that is not in the project is
#' skipped with a warning.
#'
#' @param project A `Project` object.
#' @param id Character vector of population ids to remove.
#' @returns The `project` object, invisibly.
#' @export
#' @family population
removePopulation <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removePopulation(id)
}

# Implementation behind `project$removePopulation()` / `removePopulation()`.
#
# @keywords internal
# @noRd
.removePopulation_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  toRemove <- .idsToRemove(
    id,
    names(self$definitions$populations),
    "population"
  )
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }
  for (one in toRemove) {
    .warnIfReferenced(self, "population", one)
  }
  populations <- private$.getSection("populations")
  populations[toRemove] <- NULL
  private$.setSection("populations", populations)
  # Drop the staged copy of a removed pending population (a no-op for any other
  # id), so it never outlives its section entry.
  for (one in toRemove) {
    private$.dropPendingPopulation(one)
  }
  invisible(self)
}

#' Change a population of a Project
#'
#' @description Changes fields of an existing population. Only the fields you
#'   pass in `...` change; every other field keeps its value.
#'
#'   It changes only populations defined by their demographics, added with
#'   [addPopulation()]. It stops with an error for:
#'   - a population added with [addPopulationObject()]: change the object in R
#'     and add it again with `addPopulationObject(..., overwrite = TRUE)`.
#'   - a population read from a CSV file: change the file, or add the
#'     population again with `addPopulationFromCSV(..., overwrite = TRUE)`.
#'
#' @param project A `Project` object.
#' @param id Character, the id of the population to change. The population must already
#'   exist.
#' @param ... Named fields to change: `species`, `numberOfIndividuals`,
#'   `population`, `proportionOfFemales`, `ageMin`, `ageMax`, `weightMin`,
#'   `weightMax`, `heightMin`, `heightMax`, `BMIMin`, `BMIMax`, `ageUnit`,
#'   `weightUnit`, `heightUnit`, `BMIUnit`, `gender`, `diseaseState`, `seed`,
#'   `proteinOntogenies`. Set an optional field to `NULL` to remove it. Any other field is an error.
#' @seealso [addPopulation()] for the meaning and accepted values of each field.
#'
#' @returns The `project` object, invisibly.
#' @export
#' @family population
setPopulation <- function(project, id, ...) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$setPopulation(id, ...)
}

# Implementation behind `project$setPopulation()` / `setPopulation()`.
#
# @keywords internal
# @noRd
.setPopulation_impl <- function(self, private, id, ..., .call) {
  rlang::local_error_call(.call)
  .assertSingleId(id, "setPopulation", "population")
  id <- .canonicalizeId(id)
  if (!id %in% names(self$definitions$populations)) {
    cli::cli_abort(
      messages$definitionsNotInProject("population", id, "addPopulation")
    )
  }
  # A `type` marks a population that is not defined by its demographics (an
  # object population or a CSV file), which has none of the fields this
  # function changes.
  entry <- self$definitions$populations[[id]]
  if (!is.null(entry$type)) {
    cli::cli_abort(
      messages$populationNotDemographics(
        id,
        entry$type,
        entry$file,
        isObject = !is.null(private$.pendingPopulations[[id]])
      )
    )
  }

  dots <- list(...)
  # An unknown field is left to the unknown-field error in `.setOnePopulation()`,
  # which lists the allowed fields, and an object given as `species` (a
  # Simulation, a data frame) to its "non-empty string" error, which names the
  # actual problem.
  dots <- .assertSingleValueFields(
    dots,
    except = c(
      .populationSeveralValueFields,
      setdiff(names(dots), .populationFields),
      if (is.object(dots$species)) "species"
    )
  )

  # Only the fields the caller supplied are changed (partial update).
  entry <- .setOnePopulation(self, id, dots, call = .call)

  populations <- private$.getSection("populations")
  populations[[id]] <- entry
  private$.setSection("populations", populations)
  invisible(self)
}

# Apply a partial-update field set to one existing population, returning the
# updated classed entry. Validates only the supplied fields. Aborts naming the
# population on a problem.
#
# @keywords internal
# @noRd
.setOnePopulation <- function(project, id, fields, call = rlang::caller_env()) {
  unknown <- setdiff(names(fields), .populationFields)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      messages$unknownFieldsToChange(
        "population",
        id,
        unknown,
        .populationFields
      ),
      call = call
    )
  }

  if ("species" %in% names(fields)) {
    species <- fields$species
    if (!.isNonEmptyString(species)) {
      cli::cli_abort("{.arg species} must be a non-empty string", call = call)
    }
  }
  if ("numberOfIndividuals" %in% names(fields)) {
    count <- fields$numberOfIndividuals
    if (
      !is.numeric(count) ||
        length(count) != 1L ||
        is.na(count) ||
        count <= 0 ||
        count != round(count)
    ) {
      cli::cli_abort(
        "{.arg numberOfIndividuals} must be a positive whole number",
        call = call
      )
    }
  }
  # A NULL and a supplied `NA` are allowed here: both clear the field via
  # `.coerceNumericField()` below.
  for (field in .populationOptionalNumericFields) {
    if (.isInvalidNumericField(fields[[field]])) {
      cli::cli_abort("{field} must be a single finite number", call = call)
    }
  }
  if (.isInvalidSeedField(fields$seed)) {
    cli::cli_abort("seed must be a whole number", call = call)
  }

  if ("proteinOntogenies" %in% names(fields)) {
    .assertProteinOntogenies(fields$proteinOntogenies, call = call)
  }

  entry <- project$definitions$populations[[id]]
  for (field in names(fields)) {
    if (field %in% .populationNumericFields) {
      entry[[field]] <- .coerceNumericField(fields[[field]])
    } else {
      entry[[field]] <- fields[[field]]
    }
  }
  class(entry) <- c("Population", "list")
  entry
}

# First half of writing the CSV file of every pending population: copy its staged
# file to a temporary file next to the file its entry names,
# `<populationsFolder>/<id>.csv`. Called from the save path before the tree is
# written. No population file changes here, so a save that aborts later leaves
# them as they were. `.commitPendingData()` moves the temporary files into
# place once the tree is written.
#
# Returns a list of the pending `ids`, their `temporaryFiles` and their
# `targetFiles`; the caller deletes the temporary files if the save aborts.
#
# Its errors are attributed to `call`, so a save that aborts here reads as
# `Error in saveProject()`.
#
# @keywords internal
# @noRd
.writePendingPopulations <- function(
  self,
  private,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  populations <- private$.getSection("populations")
  pendingIds <- names(private$.pendingPopulations)
  written <- list(
    ids = character(0),
    temporaryFiles = character(0),
    targetFiles = character(0)
  )
  if (length(pendingIds) == 0L) {
    return(written)
  }
  populationsFolder <- self$paths$populationsFolder
  if (is.null(populationsFolder)) {
    cli::cli_abort(
      messages$populationPersistNoPopulationsFolder(pendingIds[[1]])
    )
  }

  # Check every write before the first one. The add checks the files too, but the
  # folder can change after it.
  for (id in pendingIds) {
    .assertPopulationFileFree(
      id,
      populations[[id]]$file,
      populationsFolder,
      private$.pendingPopulationsOwnedFiles[[id]],
      atSave = TRUE,
      call = call
    )
    .assertStagedCopyExists(
      "population",
      id,
      private$.pendingPopulations[[id]],
      call = call
    )
  }

  if (!dir.exists(populationsFolder)) {
    dir.create(populationsFolder, recursive = TRUE, showWarnings = FALSE)
  }
  for (id in pendingIds) {
    targetFile <- .resolveProjectPath(
      populations[[id]]$file,
      populationsFolder,
      "file"
    )
    temporaryFile <- .copyNextToTarget(
      private$.pendingPopulations[[id]],
      targetFile,
      id
    )
    if (is.null(temporaryFile)) {
      unlink(written$temporaryFiles)
      cli::cli_abort(messages$unsavedDataWriteFailed(
        "population",
        id,
        targetFile
      ))
    }
    written$ids <- c(written$ids, id)
    written$temporaryFiles <- c(written$temporaryFiles, temporaryFile)
    written$targetFiles <- c(written$targetFiles, targetFile)
  }
  written
}
