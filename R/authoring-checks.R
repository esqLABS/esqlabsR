# Checks shared by the authoring functions.
#
# Each `add*()` / `set*()` function adds or changes one definition per call:
# `.assertSingleId()` stops a call that gives several ids, and
# `.assertSingleValueFields()` stops a field that is not one value, except the
# fields the caller names as holding several (a reference list such as
# `parameterSets`, `proteinOntogenies`, `solverSettings`). The `remove*()`
# functions take a vector of ids, checked by `.assertIdVector()`, except
# `removePIParameter()` / `removePIOutputMapping()`, which take one id and also
# call `.assertSingleId()`.
# `addParameterEntry()` / `addInitialConditionEntry()` and their removals take
# several entries of one set, and `createScenariosFromPKML()` keeps its vector
# arguments; both check their own vectors.
#
# The other helpers here are the checks every `add*()` / `set*()` shares: the
# `overwrite` flag, the existing-id clash, unnamed fields, protein ontogenies,
# and the numeric fields of individuals and populations.

#' Rules shared by the functions that add, change and remove definitions
#'
#' @description Rules shared by the `add*()`, `set*()` and `remove*()`
#'   functions of a project.
#'
#' @details
#' Each `add*()` and `set*()` function adds or changes one definition per call.
#' To add several scenarios, call [addScenario()] once for each; several ids in
#' one call stop with an error that names the function. The `remove*()`
#' functions take a vector of ids and remove all of them in one call, except
#' [removePIParameter()] and [removePIOutputMapping()], which remove one
#' parameter or output mapping per call.
#' [addParameterEntry()], [addInitialConditionEntry()] and their `remove*()`
#' counterparts add or remove several entries of one set in one call, and
#' [createScenariosFromPKML()] creates several scenarios in one call.
#'
#' A field that holds several ids of one definition (a scenario's
#' `parameterSets`, `initialConditions` and `outputPaths`, an individual's or
#' an application's `parameterSets`, a parameter identification task's
#' `scenarios`, a plot grid's `plots`) takes them as a character vector or as a
#' list of ids, the form a definition file's list of ids is read into, so a
#' definition's own fields can be passed straight back. `NULL`, `character(0)`
#' and an empty list all mean there are none; only a plot grid must list at
#' least one plot.
#'
#' Every id that a scenario, individual, application, plot or plot grid refers
#' to is checked when you make the call: an id with no matching definition
#' stops with an error naming it, so a mistyped id shows up where you typed it
#' rather than at the next run. The scenarios a DataCombined uses are checked
#' later, by [validateProject()]. Add the definitions in the order they refer
#' to each other, for example [addIndividual()] before the [addScenario()] that
#' uses the individual. A scenario's errors also name the closest existing id,
#' as [validateProject()] does.
#'
#' Reading a project does not stop on such an id: [loadProject()] and
#' [importProjectFromExcel()] read a project whose references do not all
#' match a definition, and [validateProject()] reports all of them at once.
#'
#' A call that stops with an error leaves the project as it was. Changes reach
#' the definition files when you call [saveProject()].
#'
#' @name authoringRules
#' @keywords internal
NULL

# Validate an `id` argument: a non-empty character vector with no NA / empty
# element. A `remove*()` takes several ids; an `add*()` / `set*()` checks the
# count first with `.assertSingleId()`. Returns the value unchanged. The caller
# canonicalizes ids separately. `arg` names the argument
# in the abort, `call` attributes it to the public caller. With
# `allowEmpty = TRUE`, `id` may be `character(0)`: use this for an argument
# that selects ids, such as `sources` in `loadObservedData()`, where selecting
# none is a valid choice.
#
# @keywords internal
# @noRd
.assertIdVector <- function(
  id,
  arg = "id",
  allowEmpty = FALSE,
  call = rlang::caller_env()
) {
  if (!.isIdVector(id, allowEmpty = allowEmpty)) {
    cli::cli_abort(messages$idVectorInvalid(arg, allowEmpty), call = call)
  }
  invisible(id)
}

# Is `x` a character vector of ids, with no NA or empty element? With
# `allowEmpty = FALSE` it must also hold at least one id.
#
# @keywords internal
# @noRd
.isIdVector <- function(x, allowEmpty = FALSE) {
  is.character(x) &&
    (allowEmpty || length(x) > 0L) &&
    !anyNA(x) &&
    all(nzchar(x))
}

# Validate the `proteinOntogenies` value of one individual or population: a
# character vector of `"Protein:Ontogeny"` entries, or a single comma-joined
# string. `NULL` passes (an absent field). Anything else aborts here, at the
# authoring call: an `ospsuite::MoleculeOntogeny` object stored unchecked reaches
# `saveProject()` as an R6 object the JSON writer cannot serialize, which leaves
# the whole project unsaved. The pairs themselves are not checked, because a
# workbook cell is imported verbatim and the ontogeny name is validated against
# `ospsuite::StandardOntogeny` when the scenario runs.
#
# @keywords internal
# @noRd
.assertProteinOntogenies <- function(value, call = rlang::caller_env()) {
  if (is.null(value)) {
    return(invisible(value))
  }
  given <- if (!is.character(value)) {
    # Rendered here rather than in the catalog entry: an R6 object cannot be
    # interpolated into a message template, only described.
    cli::format_inline("{.obj_type_friendly {value}}")
  } else if (anyNA(value)) {
    "a character vector with a missing entry"
  } else if (!all(nzchar(trimws(value)))) {
    "a character vector with a blank entry"
  }
  if (!is.null(given)) {
    cli::cli_abort(messages$invalidProteinOntogenies(given), call = call)
  }
  invisible(value)
}

# Validate and normalize the `overwrite` flag of every `add*` authoring
# function, before the value is used. Called with the formal `overwrite`, or
# with the value pulled out of `...` by the functions that take their fields
# through `...` (addIndividual / addPopulation / addPlot / addPlotGrid). A
# non-scalar, missing or non-logical value aborts with one message, rather than
# a bare R condition error or a silent coercion. Returns the validated logical
# scalar; an absent flag (`NULL`) defaults to `FALSE`.
#
# @keywords internal
# @noRd
.validateOverwriteFlag <- function(value, call = rlang::caller_env()) {
  if (is.null(value)) {
    return(FALSE)
  }
  if (!is.logical(value) || length(value) != 1L || is.na(value)) {
    cli::cli_abort(messages$invalidOverwriteFlag(), call = call)
  }
  value
}

# The shared duplicate-collision guard for the overwrite-aware `add*` functions.
# When not overwriting, aborts on any id that already exists in the section,
# raising the shared `messages$definitionAlreadyExists()` so the wording stays
# identical across every `add*` site. When overwriting, the check is skipped
# (an existing id is replaced). `id` is the one id of an `add*()` call, or the
# new output-path ids of a `createScenariosFromPKML()` call, which cannot repeat
# (`.canonicalizeId()` stops on two names that convert to one id).
# `definition` is the singular label for the kind (e.g. "scenario", "parameter
# set"); `existingIds` is the section's current ids. `canOverwrite = FALSE` is
# for a caller without an `overwrite` argument, whose message cannot point to
# one.
#
# @keywords internal
# @noRd
.assertNoOverwriteClash <- function(
  id,
  existingIds,
  definition,
  overwrite,
  canOverwrite = TRUE,
  call = rlang::caller_env()
) {
  if (overwrite) {
    return(invisible(id))
  }
  clash <- intersect(id, existingIds)
  if (length(clash) > 0L) {
    cli::cli_abort(
      messages$definitionAlreadyExists(definition, clash, canOverwrite),
      call = call
    )
  }
  invisible(id)
}

# Abort when an authoring field arrived without a name. Every field an
# `add*_impl` / `set*_impl` handles is looked up by name, so an unnamed one would
# be dropped without a word. A field passed positionally arrives that way, since
# the `...` those functions forward carries no formals to match it against. With
# no named field at all R drops the names attribute entirely, so both that and a
# partially-named list are covered by testing for a blank name.
#
# @keywords internal
# @noRd
.assertAuthoringFieldsNamed <- function(fields, call = rlang::caller_env()) {
  if (length(fields) == 0L) {
    return(invisible(fields))
  }
  names <- names(fields) %||% rep("", length(fields))
  unnamed <- which(is.na(names) | names == "")
  if (length(unnamed) > 0L) {
    cli::cli_abort(messages$unnamedAuthoringFields(unnamed), call = call)
  }
  invisible(fields)
}

# Does a numeric authoring field mean "not set"? A length-1 `NA` of any type
# does: an empty cell read from a workbook arrives as `NA`, and the Excel import
# already reads such a cell as an absent field, so hand-authoring the same value
# has to agree with it. A value that is not `NA` but merely coerces to one
# (`"heavy"`) is a mistake, and the callers still abort on it.
#
# `NaN` is excluded even though `is.na(NaN)` is `TRUE`. No workbook cell reads as
# `NaN`; it arrives from a calculation that went wrong (`0 / 0`), which is the
# mistake case, not the unset one. Counting it as unset would let an add silently
# omit the field and a set silently clear whatever the field already held.
#
# @keywords internal
# @noRd
.isUnsetNumericField <- function(value) {
  length(value) == 1L && is.na(value) && !is.nan(value)
}

# Coerce a numeric authoring field for the set path, preserving the clears
# contract. A supplied `NULL`, and a supplied `NA` (see `.isUnsetNumericField()`),
# return `NULL` so `entry[[field]] <- NULL` deletes the key, clearing the optional
# field; any other value coerces with `as.double()`. This mirrors the add-path
# builders so both set-path loops (`.setOneIndividual()`, `.setOnePopulation()`)
# treat an unset numeric field as "clear it", not "store NA". Purely a coercion:
# it does not validate; validation happens in the `.setOne*` guards above the
# assignment loop.
#
# @keywords internal
# @noRd
.coerceNumericField <- function(value) {
  if (is.null(value) || .isUnsetNumericField(value)) {
    return(NULL)
  }
  as.double(value)
}

# Is a numeric authoring field set to something `.coerceNumericField()` cannot
# turn into a single finite number? A character such as `"45"` is fine; `"80kg"`
# coerces to `NA` and is a mistake. An absent field (`NULL`) and an unset one
# (`.isUnsetNumericField()`, which an empty workbook cell reads as) are not set
# at all, so neither is invalid. This is the shared rule behind both the add
# path, which collects the field name into an error list, and the set path,
# which aborts on the first one.
#
# @keywords internal
# @noRd
.isInvalidNumericField <- function(value) {
  if (is.null(value) || .isUnsetNumericField(value)) {
    return(FALSE)
  }
  coerced <- suppressWarnings(as.double(value))
  length(value) != 1L || is.na(coerced) || !is.finite(coerced)
}

# Is a `seed` authoring field set to something PK-Sim cannot take as a random
# seed? PK-Sim stores the seed as a 32-bit integer, so on top of the
# `.isInvalidNumericField()` rule the value must be a whole number within that
# range. An absent or unset field is not invalid: it means "draw a new seed".
#
# @keywords internal
# @noRd
.isInvalidSeedField <- function(value) {
  if (.isInvalidNumericField(value)) {
    return(TRUE)
  }
  if (is.null(value) || .isUnsetNumericField(value)) {
    return(FALSE)
  }
  coerced <- as.double(value)
  coerced != round(coerced) || abs(coerced) > .Machine$integer.max
}

# Abort when a function that takes one definition per call (every `add*()` /
# `set*()`, and `removePIParameter()` / `removePIOutputMapping()`) is given
# several ids. Checks the count only: the caller's own id check
# (`.assertIdVector()`) runs after it and keeps its own messages for an empty,
# missing or non-character id. A list of several ids, or of several scenario
# records, counts the same as a vector. Any other object is left to that check
# too, which names its type: the length of an environment, R6 object or classed
# list (one `Scenario` record, a data.frame) counts its bindings or fields, not
# ids.
#
# `fn` is the public function's name as a string, because `rlang::call_name()`
# gives `NULL` for a method call such as `project$addScenario()`. `definition`
# is the singular label of what the function adds, changes or removes (e.g.
# "scenario", "output path"). Returns `id` unchanged.
#
# @keywords internal
# @noRd
.assertSingleId <- function(id, fn, definition, call = rlang::caller_env()) {
  if ((is.atomic(id) || (is.list(id) && !is.object(id))) && length(id) > 1L) {
    cli::cli_abort(
      messages$singleDefinitionPerCall(fn, definition, length(id)),
      call = call
    )
  }
  invisible(id)
}

# Abort on the first field of `fields` (a named list of authoring fields) that
# does not hold one value. `NULL` (an absent field) and any atomic value of
# length 1, `NA` included, pass; a vector of another length, a list, or an
# object abort naming the field. The fields named in `except` (such as
# `parameterSets` or `proteinOntogenies`) may hold several values and are not
# checked here. The fields are checked by position, after
# `.assertAuthoringFieldsNamed()`, so a field without a name is reported rather
# than skipped.
#
# Returns `fields` with every value as a definition file stores it (see
# `.plainFieldValue()`), so the value in memory equals the one a reloaded
# project reads back. The fields named in `keepNames` (`solverSettings`, whose
# names are the settings) are returned as given. A `NULL` field stays in the
# list, so a `set*()` can still tell "clear it" from "leave it".
#
# @keywords internal
# @noRd
.assertSingleValueFields <- function(
  fields,
  except = character(),
  keepNames = character(),
  call = rlang::caller_env()
) {
  .assertAuthoringFieldsNamed(fields, call = call)
  for (i in seq_along(fields)) {
    if (names(fields)[[i]] %in% except) {
      next
    }
    value <- fields[[i]]
    if (is.null(value) || (is.atomic(value) && length(value) == 1L)) {
      next
    }
    cli::cli_abort(
      messages$authoringFieldNotSingleValue(names(fields)[[i]], value),
      call = call
    )
  }
  for (i in seq_along(fields)) {
    if (!names(fields)[[i]] %in% keepNames) {
      fields[i] <- list(.plainFieldValue(fields[[i]]))
    }
  }
  invisible(fields)
}

# An authoring value as a definition file stores it: without names, and a
# value with a table shape (a one-cell matrix) as a plain vector. A classed
# value (a factor, an object given where a value belongs) only loses its names,
# because `as.vector()` would turn it into another kind of value; a list keeps
# its elements and loses its names.
#
# @keywords internal
# @noRd
.plainFieldValue <- function(value) {
  if (is.atomic(value) && !is.object(value)) {
    return(as.vector(value))
  }
  unname(value)
}
