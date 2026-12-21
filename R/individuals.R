.individualNumericFields <- c("weight", "height", "age", "seed")

# Every field an individual definition may carry. The order is the order the
# "Allowed: ..." part of an unknown-field error lists them in.
.individualFields <- c(
  "species",
  "population",
  "gender",
  .individualNumericFields,
  "proteinOntogenies",
  "parameterSets"
)

# Parse ----
#
# Parse the `individuals` JSON array into a named list keyed by
# `id`. Like `.parsePopulations()`, every field except the key
# is passed through (unknown fields are preserved so newer-schema files
# round-trip); the known numeric fields are coerced via `as.double` and
# `parameterSets` / `proteinOntogenies` to a character vector (a JSON array is
# read as a list, and both are authored as character vectors). Each entry is
# stamped with `class = c("Individual", "list")` to enable S3 dispatch.
#
# @keywords internal
# @noRd
.parseIndividuals <- function(individualsData) {
  if (is.null(individualsData) || length(individualsData) == 0L) {
    return(list())
  }
  result <- list()
  for (entry in individualsData) {
    id <- .keyedTreeRecordId(entry, "id", "individual")
    .assertNoEmptyObjectFields(entry, "individual")
    indiv <- list()
    for (field in names(entry)) {
      if (field == "id") {
        next
      }
      val <- entry[[field]]
      if (is.null(val)) {
        next
      }
      if (field %in% .individualNumericFields) {
        val <- as.double(val)
      } else if (field %in% c("parameterSets", "proteinOntogenies")) {
        val <- as.character(unlist(val))
      }
      indiv[[field]] <- val
    }
    class(indiv) <- c("Individual", "list")
    result[[id]] <- indiv
  }
  result
}

# Section validation adapters ----
#
# Registered in `.validationAdapters` (R/validation.R) and called by
# `.runProjectValidation()`.

#' @keywords internal
#' @noRd
.individualsValidatorAdapter <- function(project) {
  .validateIndividuals(project$definitions$individuals)
}

#' Validate the `individuals` section of a Project
#'
#' Checks `species` is present, that a human individual has a `population`,
#' and warns when numeric fields (`weight`,
#' `height`, `age`) are non-numeric. `gender` is optional (without it, PK-Sim
#' uses its default gender for the species and population). Cross-references
#' to `parameterSets` are validated in `.validateCrossReferences()`.
#'
#' @param individuals Named list from `individuals` definitions.
#' @return validationResult.
#' @keywords internal
#' @noRd
.validateIndividuals <- function(individuals) {
  result <- validationResult$new()

  if (is.null(individuals) || length(individuals) == 0) {
    result$addWarning("Data", "No individuals defined")
    return(result)
  }

  requiredFields <- c("species")
  for (id in names(individuals)) {
    indiv <- individuals[[id]]

    result <- .checkRequiredFields(
      indiv,
      requiredFields,
      paste0("individual '", id, "'"),
      result,
      definitions = .definitionsOf("individuals", id)
    )

    if (.isHumanWithoutPopulation(indiv)) {
      result$addCriticalError(
        "Data",
        paste0(
          "Individual '",
          id,
          "' is human and needs a 'population', such as European_ICRP_2002"
        ),
        definitions = .definitionsOf("individuals", id)
      )
    }

    # `gender` is optional (without it, PK-Sim uses its default gender), but a
    # present gender must be a valid `GenderInt` token. This mirrors the
    # authoring check in `.buildIndividualEntry()` so a hand-authored JSON file
    # with an invalid gender (e.g. "" or "foo") is caught here rather than
    # deferring to an opaque PK-Sim error at run time.
    gender <- indiv[["gender"]]
    if (
      !is.null(gender) &&
        !(length(gender) == 1 && !is.na(gender) && gender %in% names(GenderInt))
    ) {
      result$addCriticalError(
        "Data",
        paste0(
          "Field 'gender' in individual '",
          id,
          "' must be one of ",
          paste(names(GenderInt), collapse = ", "),
          " (or omitted)"
        ),
        definitions = .definitionsOf("individuals", id)
      )
    }

    # A seed the parser could not read as a number is stored as `NA`; it is a
    # mistake in the file, not an unset field.
    if (
      !is.null(indiv$seed) &&
        (anyNA(indiv$seed) || .isInvalidSeedField(indiv$seed))
    ) {
      result$addCriticalError(
        "Data",
        paste0(
          "Field 'seed' in individual '",
          id,
          "' must be a whole number"
        ),
        definitions = .definitionsOf("individuals", id)
      )
    }

    for (numField in .individualNumericFields) {
      val <- indiv[[numField]]
      if (!is.null(val) && !is.na(val) && !is.numeric(val)) {
        result$addWarning(
          "Data Type",
          paste0(
            "Field '",
            numField,
            "' in individual '",
            id,
            "' should be numeric"
          )
        )
      }
    }
  }

  result
}

# Print ----

#' @exportS3Method
#' @noRd
print.Individual <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  ospsuite.utils::ospPrintItems(
    list(
      "Species" = x$species %||% "",
      "Population" = x$population %||% "",
      "Gender" = x$gender %||% "",
      "Weight" = x$weight %||% "",
      "Height" = x$height %||% "",
      "Age" = x$age %||% "",
      "Seed" = x$seed %||% "",
      "Parameter Sets" = paste(x$parameterSets, collapse = ", ")
    ),
    print_empty = TRUE
  )
  invisible(x)
}

# Public CRUD: individuals ----

#' Add one or more individuals to a Project
#'
#' Add individuals to `individuals` definitions, vectorizing over a vector of ids
#' (see the recycling rule under Details). Scalar-per-definition fields (`species`
#' and the `...` fields `population`, `gender`, `weight`, `height`, `age`,
#' `seed`) follow the recycle/align rule; `parameterSets` and
#' `proteinOntogenies` are vector-valued-per-definition (applied whole to every
#' individual, or one vector per individual via a length-`id` list).
#'
#' @inherit vectorizedAuthoring details
#'
#' @param project A `Project` object.
#' @param id Character vector of unique ids for the individuals (the number of
#'   individuals to add). Each is canonicalized to a safe, lowercase id (a
#'   warning names the result if it changed).
#' @param species Character scalar (recycled) or the same length as `id`,
#'   species name.
#' @param ... Optional named fields:
#'   - `population`: the PK-Sim population the individual belongs to, e.g.
#'     `"European_ICRP_2002"`. Required when `species` is `"Human"`; an
#'     animal species needs none.
#'   - `gender`: one of [ospsuite::Gender]. Without it, PK-Sim uses its
#'     default gender for the species and population, which is `"MALE"` for
#'     the human populations.
#'   - `weight`, `height`, `age`: numbers, in kg, cm and years. Without them,
#'     PK-Sim uses the values of its default individual for the species and
#'     population.
#'   - `seed`: a whole number given to the random number generator that PK-Sim
#'     uses to draw some organ parameters of the individual (for example organ
#'     volumes). With a seed, the individual is identical on every run; without
#'     one, these values differ very slightly from run to run.
#'   - `proteinOntogenies`: the ontogenies to apply, one `"Protein:Ontogeny"`
#'     entry each (e.g. `c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")`), or the same
#'     pairs as one comma-separated string, as in the Excel sheets. The ontogeny
#'     name must be one of [ospsuite::StandardOntogeny]; this is checked when
#'     the scenario runs.
#'   - `parameterSets`: the ids of the parameter sets applied to this
#'     individual.
#'   - `overwrite`: `TRUE` to replace an individual with the same id. By
#'     default (`FALSE`), adding an id that already exists is an error.
#'
#'   Any other field is an error.
#' @returns The `project` object, invisibly.
#' @export
#' @family individual
addIndividual <- function(project, id, species, ...) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addIndividual(id, species, ...)
}

# Implementation behind `project$addIndividual()` / `addIndividual()`.
#
# @keywords internal
# @noRd
.addIndividual_impl <- function(self, private, id, species, ..., .call) {
  rlang::local_error_call(.call)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  n <- length(id)

  dots <- list(...)
  # `overwrite` arrives through `...`; pull it out (validated) before aligning
  # so it is not mistaken for a per-definition field.
  overwrite <- .validateOverwriteFlag(dots[["overwrite"]])
  dots[["overwrite"]] <- NULL
  # `parameterSets` and `proteinOntogenies` are the vector-valued-per-definition
  # fields (a whole vector belongs to one individual, never split across ids);
  # everything else is scalar-per-definition. `species` is a positional formal,
  # not a `...` field.
  wholeNames <- intersect(
    c("parameterSets", "proteinOntogenies"),
    names(dots)
  )
  scalarDots <- dots[setdiff(names(dots), wholeNames)]
  perDefinition <- .alignAuthoringArgs(
    id,
    scalarFields = c(list(species = species), scalarDots),
    wholeFields = dots[wholeNames]
  )

  # Validate all N first (all-or-nothing): build every entry before folding any,
  # so an invalid definition in the batch writes nothing. A within-batch
  # duplicate id aborts unless overwriting, in which case the last one wins.
  .assertNoOverwriteClash(
    id,
    names(self$definitions$individuals),
    "individual",
    overwrite
  )
  call <- .call
  entries <- .collectCanonicalizedRefs(lapply(seq_len(n), function(i) {
    .buildIndividualEntry(self, id[[i]], perDefinition[[i]], call = call)
  }))

  # Fold all N into the section in memory, then ONE assignment triggers one
  # write-through.
  individuals <- private$.getSection("individuals") %||% list()
  for (i in seq_len(n)) {
    individuals[[id[[i]]]] <- entries[[i]]
  }
  private$.setSection("individuals", individuals)
  invisible(self)
}

# Build one classed `Individual` entry from its id and per-definition field list,
# validating the same way the scalar path always has (`species` required
# non-empty; `gender` optional, stored only when given; `parameterSets` a
# resolvable character vector). Aborts naming the individual on the first
# problem.
#
# @keywords internal
# @noRd
.buildIndividualEntry <- function(
  project,
  id,
  fields,
  call = rlang::caller_env()
) {
  errors <- character()
  unknown <- setdiff(names(fields), .individualFields)
  if (length(unknown) > 0L) {
    errors <- c(
      errors,
      paste0(
        "unknown fields: ",
        paste(unknown, collapse = ", "),
        ". Allowed: ",
        paste(.individualFields, collapse = ", ")
      )
    )
  }

  species <- fields$species
  if (!.isNonEmptyString(species)) {
    errors <- c(errors, "species must be a non-empty string")
  }
  if (.isHumanWithoutPopulation(fields)) {
    errors <- c(
      errors,
      "a human individual needs a population, such as \"European_ICRP_2002\""
    )
  }

  # `gender` is optional: without it, PK-Sim uses its default gender for the
  # species and population. A supplied gender must be a valid `GenderInt`
  # token.
  gender <- fields$gender
  if (!is.null(gender)) {
    if (!.isNonEmptyString(gender)) {
      errors <- c(errors, "gender must be a non-empty string")
    } else if (!(gender %in% names(GenderInt))) {
      errors <- c(
        errors,
        paste0(
          "gender must be one of ",
          paste(names(GenderInt), collapse = ", ")
        )
      )
    }
  }

  for (field in .individualNumericFields) {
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
        "Cannot add individual {.val {id}}:",
        stats::setNames(errors, rep("x", length(errors)))
      ),
      call = call
    )
  }

  .assertProteinOntogenies(fields$proteinOntogenies, call = call)

  entry <- list(species = species)
  for (field in c("gender", "population", "proteinOntogenies")) {
    if (!is.null(fields[[field]])) entry[[field]] <- fields[[field]]
  }
  for (field in .individualNumericFields) {
    coerced <- .coerceNumericField(fields[[field]])
    if (!is.null(coerced)) {
      entry[[field]] <- coerced
    }
  }
  if (!is.null(fields$parameterSets)) {
    if (!is.character(fields$parameterSets)) {
      cli::cli_abort(
        "{.arg parameterSets} must be a character vector of set ids",
        call = call
      )
    }
    sets <- .canonicalizeIdRef(fields$parameterSets)
    bad <- setdiff(sets, names(project$definitions$parameterSets %||% list()))
    if (length(bad) > 0L) {
      cli::cli_abort(
        c(
          "{.arg parameterSets} references undefined parameter sets:",
          "x" = "{.val {bad}}"
        ),
        call = call
      )
    }
    entry$parameterSets <- sets
  }
  class(entry) <- c("Individual", "list")
  entry
}

#' Remove one or more individuals from a Project
#'
#' Drop the individuals with matching ids in one in-memory edit. Warns (and
#' skips) any id not present, and warns when a removed individual is still
#' referenced.
#'
#' @param project A `Project` object.
#' @param id Character vector of individual ids to remove. Each is
#'   canonicalized the same way [addIndividual()] canonicalizes it.
#' @returns The `project` object, invisibly.
#' @export
#' @family individual
removeIndividual <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeIndividual(id)
}

# Implementation behind `project$removeIndividual()` / `removeIndividual()`.
#
# @keywords internal
# @noRd
.removeIndividual_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  .assertIdVector(id)
  id <- .canonicalizeId(id)

  missingIds <- setdiff(id, names(self$definitions$individuals))
  if (length(missingIds) > 0L) {
    cli::cli_warn("individual {.val {missingIds}} not found; no-op.")
  }
  toRemove <- intersect(id, names(self$definitions$individuals))
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }
  for (one in toRemove) {
    .warnIfReferenced(self, "individual", one)
  }
  individuals <- private$.getSection("individuals")
  individuals[toRemove] <- NULL
  private$.setSection("individuals", individuals)
  invisible(self)
}

#' Modify fields of an existing individual
#'
#' @description Changes one or more fields of the individual identified by
#'   `id`, in memory; write the change to the individual's definition file with
#'   [saveProject()]. The `individuals` definitions accessor is read-only, so this
#'   is the way to revise an existing individual in place.
#'
#'   Only the arguments you pass via `...` are changed; every other field
#'   keeps its current value. The values are checked as in
#'   [addIndividual()].
#'
#' @inherit vectorizedAuthoring details
#'
#' @param project A `Project` object.
#' @param id Character vector. Ids of the individuals to modify. Each is
#'   canonicalized the same way [addIndividual()] canonicalizes it, and must
#'   already exist in `individuals` definitions.
#' @param ... Named fields to change: `species`, and the optional fields of
#'   [addIndividual()] (`population`, `gender`, `weight`, `height`, `age`,
#'   `seed`, `proteinOntogenies`, `parameterSets`), with the same meaning.
#'   Set an optional field to `NULL` to remove it; for `seed`, the individual
#'   then varies slightly from run to run again, and for `gender`, PK-Sim uses
#'   its default gender for the species and population. A human individual
#'   keeps its `population`: removing it, or changing `species` to `"Human"`
#'   without one, is an error. Any other field is an error.
#'
#' @returns The `project` object, invisibly.
#' @export
#' @family individual
setIndividual <- function(project, id, ...) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$setIndividual(id, ...)
}

# Implementation behind `project$setIndividual()` / `setIndividual()`.
#
# @keywords internal
# @noRd
.setIndividual_impl <- function(self, private, id, ..., .call) {
  rlang::local_error_call(.call)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  n <- length(id)
  missingIds <- setdiff(id, names(self$definitions$individuals))
  if (length(missingIds) > 0L) {
    cli::cli_abort(c(
      "Cannot modify individual {.val {missingIds}}: it does not exist.",
      "i" = "Use {.fn addIndividual} to create it first."
    ))
  }

  dots <- list(...)
  .assertAuthoringFieldsNamed(dots)
  wholeNames <- intersect(
    c("parameterSets", "proteinOntogenies"),
    names(dots)
  )
  scalarDots <- dots[setdiff(names(dots), wholeNames)]
  perDefinition <- .alignAuthoringArgs(
    id,
    scalarFields = scalarDots,
    wholeFields = dots[wholeNames]
  )
  # Only the field names the caller actually supplied are applied (partial
  # update); the engine carries every supplied field for each definition.
  suppliedNames <- names(dots)

  call <- .call
  entries <- .collectCanonicalizedRefs(lapply(seq_len(n), function(i) {
    .setOneIndividual(
      self,
      id[[i]],
      perDefinition[[i]][suppliedNames],
      call = call
    )
  }))

  individuals <- private$.getSection("individuals")
  for (i in seq_len(n)) {
    individuals[[id[[i]]]] <- entries[[i]]
  }
  private$.setSection("individuals", individuals)
  invisible(self)
}

# Apply a partial-update field set to one existing individual, returning the
# updated classed entry. Validates only the supplied fields, matching the
# scalar partial-update contract. Aborts naming the individual on a problem.
#
# @keywords internal
# @noRd
.setOneIndividual <- function(project, id, fields, call = rlang::caller_env()) {
  unknown <- setdiff(names(fields), .individualFields)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "Cannot modify individual {.val {id}}:",
        "x" = "unknown fields: {.val {unknown}}. Allowed: {.val {.individualFields}}."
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
  # A NULL gender removes the field, as for every other optional field.
  if (!is.null(fields$gender)) {
    gender <- fields$gender
    if (!.isNonEmptyString(gender)) {
      cli::cli_abort("{.arg gender} must be a non-empty string", call = call)
    }
    if (!(gender %in% names(GenderInt))) {
      cli::cli_abort(
        "{.arg gender} must be one of {.val {names(GenderInt)}}",
        call = call
      )
    }
  }
  # A NULL and a supplied `NA` are allowed here: both clear the field via
  # `.coerceNumericField()` below.
  for (field in .individualNumericFields) {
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
  if ("parameterSets" %in% names(fields)) {
    if (!is.character(fields$parameterSets)) {
      cli::cli_abort(
        "{.arg parameterSets} must be a character vector of set ids",
        call = call
      )
    }
    fields$parameterSets <- .canonicalizeIdRef(fields$parameterSets)
    bad <- setdiff(
      fields$parameterSets,
      names(project$definitions$parameterSets %||% list())
    )
    if (length(bad) > 0L) {
      cli::cli_abort(
        c(
          "{.arg parameterSets} references undefined parameter sets:",
          "x" = "{.val {bad}}"
        ),
        call = call
      )
    }
  }

  entry <- project$definitions$individuals[[id]]
  for (field in names(fields)) {
    if (field %in% .individualNumericFields) {
      entry[[field]] <- .coerceNumericField(fields[[field]])
    } else {
      entry[[field]] <- fields[[field]]
    }
  }
  # Checked on the changed entry: removing the population and changing the
  # species to "Human" both leave a human individual without one.
  if (.isHumanWithoutPopulation(entry)) {
    cli::cli_abort(messages$humanIndividualWithoutPopulation(id), call = call)
  }
  class(entry) <- c("Individual", "list")
  entry
}

# TRUE for an individual of species "Human" without a population. PK-Sim
# cannot create a human individual without one, so the scenario would stop
# when it runs.
#
# @keywords internal
# @noRd
.isHumanWithoutPopulation <- function(indiv) {
  identical(indiv$species, ospsuite::Species$Human) &&
    !.isNonEmptyString(indiv$population)
}
