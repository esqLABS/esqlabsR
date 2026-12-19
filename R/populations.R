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
  numericFields <- c(
    "numberOfIndividuals",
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
      if (field %in% numericFields) {
        val <- as.double(val)
      } else if (field == "proteinOntogenies") {
        # A JSON array is read as a list; the field is authored as a character
        # vector, so both shapes settle on the vector.
        val <- as.character(unlist(val))
      }
      popData[[field]] <- val
    }
    # A `type` field marks a non-demographics source (a `programmatic` runtime
    # sentinel or a `csv` file reference); those carry no species/age/weight, so
    # stamp them a source class that prints their source instead of empty
    # demographics. An entry with no `type` is the demographics spec, unchanged.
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

# Stamp a non-demographics population entry (a `programmatic` sentinel or a
# `csv` file reference) with `c("PopulationSource", "Population", "list")`.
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

# The optional `type` a population entry may carry. Absent means a demographics
# spec (the default, unchanged shape). `programmatic` is a runtime sentinel for
# an injected `ospsuite::Population`; `csv` references a population table file.
#
# @keywords internal
# @noRd
.populationSourceTypes <- c("programmatic", "csv")

# Required fields for a population entry, keyed by its `type`. A demographics
# spec (no `type`) needs `species`; a `csv` source needs `file`; a
# `programmatic` sentinel needs nothing (its object lives in the runtime store).
#
# @keywords internal
# @noRd
.populationEntryRequiredFields <- function(type) {
  switch(
    type %||% "spec",
    "spec" = "species",
    "csv" = "file",
    character(0)
  )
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
#' Per-entry checks: an optional `type` (`programmatic` / `csv`) must be
#' recognized; the type's required fields are present (`species` for a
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

    if (!is.null(pop$type) && !pop$type %in% .populationSourceTypes) {
      result$addCriticalError(
        "Data",
        paste0(
          "population '",
          id,
          "' has invalid type '",
          pop$type,
          "'. Must be one of: ",
          paste(.populationSourceTypes, collapse = ", "),
          " (or omitted for a demographics spec)."
        ),
        definitions = .definitionsOf("populations", id)
      )
      next
    }

    result <- .checkRequiredFields(
      pop,
      .populationEntryRequiredFields(pop$type),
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
      "File" = x$file %||%
        (if (identical(x$type, "programmatic")) {
          "resolved from the runtime store at run time"
        } else {
          ""
        })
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

#' Add one or more populations to a Project
#'
#' @description Add populations to `populations` definitions. Two forms:
#'
#' - A **demographics spec**: pass `species` and `numberOfIndividuals` (plus
#'   optional `...` fields). This vectorizes over a vector of ids (see the
#'   recycling rule under Details); `species`, `numberOfIndividuals`, and the
#'   `...` fields are scalar-per-definition (recycle/align), except
#'   `proteinOntogenies`, which is vector-valued-per-definition (applied whole to
#'   every population, or one vector per population via a length-`id` list).
#' - An **injected object**: pass a single id and an [ospsuite::Population]
#'   object in the `species` position. The object is stored in the R session
#'   and the scenario runs against it directly (a mutated or programmatically
#'   built population). `numberOfIndividuals` and `...` fields are not accepted
#'   for this form. It survives to disk only after [saveProject()], which
#'   freezes the sampled population to a `<id>.csv` file under the populations
#'   folder; rerun the code that built it to reproduce it in a new session.
#'
#' @inherit vectorizedAuthoring details
#'
#' @param project A `Project` object.
#' @param id Character vector of unique ids (the number of populations to add).
#'   Each is canonicalized to a safe, lowercase id (a warning names the result
#'   if it changed). For an injected [ospsuite::Population] object the id must
#'   be a single value.
#' @param species Character scalar (recycled) or the same length as `id`; or an
#'   [ospsuite::Population] object to inject (single id only).
#' @param numberOfIndividuals Positive number, scalar (recycled) or the same
#'   length as `id`. Omit when injecting a `Population` object.
#' @param ... Optional named fields:
#'   - `population`: the PK-Sim population to draw from, e.g.
#'     `"European_ICRP_2002"`.
#'   - `proportionOfFemales`: the percentage of women, from 0 to 100.
#'   - `ageMin`, `ageMax`, `weightMin`, `weightMax`, `heightMin`, `heightMax`,
#'     `BMIMin`, `BMIMax`: the ranges the individuals are drawn from. A range
#'     you leave out is not restricted.
#'   - `ageUnit`, `weightUnit`, `heightUnit`, `BMIUnit`: the units of these
#'     ranges. Without them, the PK-Sim default units are used.
#'   - `gender`, `diseaseState`: stored with the definition but not used yet:
#'     a scenario whose population sets either one stops with an error.
#'   - `seed`: a whole number given to the random number generator that PK-Sim
#'     uses to draw the individuals of the population. With a seed, every run
#'     draws the same individuals; without one, each run draws a new
#'     population, so results differ slightly from run to run. `set.seed()` has
#'     no effect on this draw, because PK-Sim draws the population, not R.
#'   - `proteinOntogenies`: the ontogenies to apply, one `"Protein:Ontogeny"`
#'     entry each (e.g. `c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")`), or the same
#'     pairs as one comma-separated string, as in the Excel sheets. The ontogeny
#'     name must be one of [ospsuite::StandardOntogeny]; this is checked when
#'     the scenario runs.
#'   - `overwrite`: `TRUE` to replace a population with the same id. By
#'     default (`FALSE`), adding an id that already exists is an error.
#'
#'   Any other field is an error.
#' @returns The `project` object, invisibly.
#' @export
#' @family population
addPopulation <- function(
  project,
  id,
  species,
  numberOfIndividuals = NULL,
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
  numberOfIndividuals = NULL,
  ...,
  .call
) {
  rlang::local_error_call(.call)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  n <- length(id)

  dots <- list(...)
  # `overwrite` arrives through `...`; pull it out (validated) before aligning
  # so it is not mistaken for a per-definition field.
  overwrite <- .validateOverwriteFlag(dots[["overwrite"]])
  dots[["overwrite"]] <- NULL

  # Injected-object form: an `ospsuite::Population` in the `species` position.
  # A real Population object is classed both "Population" and "DotNetWrapper";
  # require both so a plain demographics-spec list (also classed "Population")
  # and any other .NET object (a Simulation, an Individual) are excluded.
  if (inherits(species, "Population") && inherits(species, "DotNetWrapper")) {
    return(.addProgrammaticPopulation_impl(
      self,
      private,
      id,
      population = species,
      numberOfIndividuals = numberOfIndividuals,
      dots = dots,
      overwrite = overwrite,
      .call = .call
    ))
  }
  if (is.null(numberOfIndividuals)) {
    cli::cli_abort(
      "{.arg numberOfIndividuals} is required when adding a demographics-spec population."
    )
  }
  # `proteinOntogenies` is the one vector-valued-per-definition field (a whole
  # vector of ontogenies belongs to one population, never split across ids);
  # every other field is scalar-per-definition.
  wholeNames <- intersect("proteinOntogenies", names(dots))
  perDefinition <- .alignAuthoringArgs(
    id,
    scalarFields = c(
      list(species = species, numberOfIndividuals = numberOfIndividuals),
      dots[setdiff(names(dots), wholeNames)]
    ),
    wholeFields = dots[wholeNames]
  )

  .assertNoOverwriteClash(
    id,
    names(self$definitions$populations),
    "population",
    overwrite
  )
  call <- .call
  entries <- lapply(seq_len(n), function(i) {
    .buildPopulationEntry(id[[i]], perDefinition[[i]], call = call)
  })

  populations <- private$.getSection("populations") %||% list()
  for (i in seq_len(n)) {
    populations[[id[[i]]]] <- entries[[i]]
  }
  private$.setSection("populations", populations)
  invisible(self)
}

# Add a session-injected `ospsuite::Population`, keyed by a single id. Writes a
# `{type: "programmatic"}` sentinel into the `populations` section and stores
# the live object in the runtime store; the two are updated together (in-memory
# only). Aborts on stray demographics fields, which have no meaning for an
# already-built population object.
#
# @keywords internal
# @noRd
.addProgrammaticPopulation_impl <- function(
  self,
  private,
  id,
  population,
  numberOfIndividuals,
  dots,
  overwrite,
  .call
) {
  rlang::local_error_call(.call)
  if (length(id) != 1L) {
    cli::cli_abort(
      "A programmatic population is added one id at a time; {.arg id} must be a single value."
    )
  }
  stray <- names(dots)
  if (!is.null(numberOfIndividuals) || length(stray) > 0L) {
    drop <- if (length(stray)) {
      "{.arg numberOfIndividuals} and the other fields"
    } else {
      "{.arg numberOfIndividuals}"
    }
    cli::cli_abort(c(
      "Extra fields are not accepted when injecting a {.cls Population} object.",
      "i" = paste0(
        "An injected population already carries its own individuals; drop ",
        drop,
        "."
      )
    ))
  }

  .assertNoOverwriteClash(
    id,
    names(self$definitions$populations),
    "population",
    overwrite
  )

  sentinel <- .asPopulationSource(list(type = "programmatic"))
  populations <- private$.getSection("populations") %||% list()
  populations[[id]] <- sentinel
  private$.setSection("populations", populations)
  private$.programmaticPopulations[[id]] <- population
  invisible(self)
}

.populationNumericFields <- c(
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

# Build one classed `Population` entry from its id and per-definition field list,
# validating the same way the scalar path always has (`species` non-empty,
# `numberOfIndividuals` positive). Aborts naming the population on a problem.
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

  allowed <- c(
    "species",
    "numberOfIndividuals",
    .populationNumericFields,
    .populationStringFields
  )
  unknown <- setdiff(names(fields), allowed)
  if (length(unknown) > 0L) {
    errors <- c(
      errors,
      paste0(
        "unknown fields: ",
        paste(unknown, collapse = ", "),
        ". Allowed: ",
        paste(
          setdiff(allowed, c("species", "numberOfIndividuals")),
          collapse = ", "
        )
      )
    )
  }

  for (field in .populationNumericFields) {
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
  for (field in .populationNumericFields) {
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
#' Drop the populations with matching ids in one in-memory edit. Warns (and
#' skips) any id not present, and warns when a removed population is still
#' referenced.
#'
#' @param project A `Project` object.
#' @param id Character vector of population ids to remove. Each is
#'   canonicalized the same way [addPopulation()] canonicalizes it.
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
  .assertIdVector(id)
  id <- .canonicalizeId(id)

  missingIds <- setdiff(id, names(self$definitions$populations))
  if (length(missingIds) > 0L) {
    cli::cli_warn("population {.val {missingIds}} not found; no-op.")
  }
  toRemove <- intersect(id, names(self$definitions$populations))
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }
  for (one in toRemove) {
    .warnIfReferenced(self, "population", one)
  }
  populations <- private$.getSection("populations")
  populations[toRemove] <- NULL
  private$.setSection("populations", populations)
  # Drop any injected object under a removed id (a no-op for a non-programmatic
  # id), so the runtime store never outlives its section sentinel.
  for (one in toRemove) {
    private$.programmaticPopulations[[one]] <- NULL
  }
  invisible(self)
}

#' Change a population of a Project
#'
#' @description Changes fields of an existing population. Only the fields you
#'   pass in `...` change; every other field keeps its value. The values are
#'   checked as in [addPopulation()]. The populations in
#'   `project$definitions$populations` cannot be edited directly, so use this
#'   function to change one. The change is written to the definition files when
#'   you call [saveProject()]. Each call changes one population; to change
#'   several, call `setPopulation()` once for each. Several ids stop with an
#'   error.
#'
#' @param project A `Project` object.
#' @param id Character scalar, the id of the population to change, converted
#'   the same way [addPopulation()] converts it. The population must already
#'   exist.
#' @param ... Named fields to change: `species`, `numberOfIndividuals`, and
#'   the optional fields of [addPopulation()], with the same meaning. Every
#'   field except `proteinOntogenies` takes a single value. Set an optional
#'   field to `NULL` to remove it; for `seed`, each run then draws a new
#'   population again. Any other field is an error.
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
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  if (!id %in% names(self$definitions$populations)) {
    cli::cli_abort(c(
      "Cannot modify population {.val {id}}: it does not exist.",
      "i" = "Use {.fn addPopulation} to create it first."
    ))
  }

  dots <- list(...)
  # `proteinOntogenies` holds several values; every other known field holds
  # one. An unknown field is left to the unknown-field error in
  # `.setOnePopulation()`, which lists the allowed fields, and an object given
  # as `species` (a Simulation, a data frame) to its "non-empty string" error,
  # which names the actual problem.
  known <- c(
    "species",
    "numberOfIndividuals",
    .populationNumericFields,
    .populationStringFields
  )
  .assertSingleValueFields(
    dots,
    except = c(
      "proteinOntogenies",
      setdiff(names(dots), known),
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
  numericFields <- c("numberOfIndividuals", .populationNumericFields)
  stringFields <- c("species", .populationStringFields)
  allowed <- c(numericFields, stringFields)
  unknown <- setdiff(names(fields), allowed)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "Cannot modify population {.val {id}}:",
        "x" = "unknown fields: {.val {unknown}}. Allowed: {.val {allowed}}."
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
  for (field in .populationNumericFields) {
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
    if (field %in% numericFields) {
      entry[[field]] <- .coerceNumericField(fields[[field]])
    } else {
      # A value taken from a named vector (e.g. `populations["adult"]`) is
      # stored plain, as the definition file gives it back on reload.
      entry[[field]] <- unname(fields[[field]])
    }
  }
  class(entry) <- c("Population", "list")
  entry
}

# Persist every session-injected `Population` to a CSV file next to the project,
# so it survives a reload. Called from the save path before the tree is written:
# for each `programmatic` entry whose object is in the runtime store, write
# `<populationsFolder>/<id>.csv` and rewrite the section entry to a `csv` source
# pointing at that file. A programmatic sentinel with no object in the store (an
# orphan read from disk) is left untouched.
#
# Returns the character vector of persisted ids; the caller drops these from the
# runtime store only after the whole save commits, so an abort partway through
# the tree write leaves the injected population recoverable (worst case is an
# orphan CSV file, never lost data).
#
# Its own errors are attributed to `call`, so a save that aborts here reads as
# `Error in saveProject()`.
#
# @keywords internal
# @noRd
.persistProgrammaticPopulations <- function(
  self,
  private,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  populations <- private$.getSection("populations")
  toPersist <- names(which(vapply(
    populations,
    function(e) {
      identical(e$type, "programmatic")
    },
    logical(1)
  )))
  # Keep only sentinels that actually have a backing object in the runtime store.
  toPersist <- Filter(
    function(id) !is.null(private$.programmaticPopulations[[id]]),
    toPersist
  )
  if (length(toPersist) == 0) {
    return(character(0))
  }

  populationsFolder <- self$paths$populationsFolder
  if (is.null(populationsFolder)) {
    cli::cli_abort(messages$populationPersistNoPopulationsFolder(toPersist[[
      1
    ]]))
  }

  # Rewrite the section in memory BEFORE writing any CSV, so a save that aborts
  # (an unsafe id, or a file basename that collides with an existing population
  # file) never overwrites a file: every write below lands on a known-safe path.
  fileNames <- stats::setNames(paste0(toPersist, ".csv"), toPersist)
  for (id in toPersist) {
    populations[[id]] <- .asPopulationSource(list(
      type = "csv",
      file = fileNames[[id]]
    ))
  }
  # Same checks the serializer runs, up front: each id a safe filename segment,
  # and no `<id>.csv` colliding with an existing population file's basename.
  lapply(names(populations), .validateDefinitionTreeKey, "population")
  existingFiles <- vapply(
    populations,
    function(e) if (is.null(e$file)) NA_character_ else basename(e$file),
    character(1)
  )
  collisions <- intersect(
    fileNames,
    existingFiles[setdiff(names(populations), toPersist)]
  )
  if (length(collisions) > 0) {
    cli::cli_abort(messages$populationPersistIdCollision(collisions))
  }

  if (!dir.exists(populationsFolder)) {
    dir.create(populationsFolder, recursive = TRUE, showWarnings = FALSE)
  }
  for (id in toPersist) {
    filePath <- .resolveProjectPath(fileNames[[id]], populationsFolder, "file")
    ospsuite::exportPopulationToCSV(
      population = private$.programmaticPopulations[[id]],
      filePath = filePath
    )
  }

  private$.setSection("populations", populations)
  toPersist
}
