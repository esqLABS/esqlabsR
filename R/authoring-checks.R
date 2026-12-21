# Checks shared by the authoring functions.
#
# Each `add*()` / `set*()` function adds or changes one definition per call:
# `.assertSingleId()` stops a call that gives several ids, and
# `.assertSingleValueFields()` stops a field that is not one value, except the
# fields the caller names as holding several (a reference list such as
# `parameterSets`, `proteinOntogenies`, `solverSettings`). The `remove*()`
# functions take a vector of ids, checked by `.assertIdVector()`.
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
#' functions take a vector of ids and remove all of them in one call.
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
#' Every id a definition refers to is checked when you make the call: an id
#' with no matching definition stops with an error naming it, so a mistyped id
#' shows up where you typed it rather than at the next run. Add the definitions
#' in the order they refer to each other, for example [addIndividual()] before
#' the [addScenario()] that uses the individual. A scenario's errors also name
#' the closest existing id, as [validateProject()] does.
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

# Validate the `id` vector that sets N for a vectorized authoring call: a
# non-empty character vector with no NA / empty element. Returns the value
# unchanged. The caller canonicalizes ids separately. `arg` names the argument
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
  if (
    !is.character(id) ||
      (!allowEmpty && length(id) == 0L) ||
      any(is.na(id)) ||
      any(nchar(id) == 0)
  ) {
    if (allowEmpty) {
      cli::cli_abort(
        "{.arg {arg}} must be a character vector with no NA or empty element.",
        call = call
      )
    }
    cli::cli_abort(
      "{.arg {arg}} must be a non-empty character vector with no NA or \\
      empty element.",
      call = call
    )
  }
  invisible(id)
}

# Abort when a batch `add*` id vector repeats the same (canonical) id, naming
# the offenders. Batch `add*` functions fold each entry into the section keyed
# by its id, so a repeated id would silently overwrite the earlier entry rather
# than add a distinct one. `.canonicalizeId()` deliberately lets an identical
# repeat through (it aborts only on distinct pre-images that collapse together),
# so the within-batch guard is the caller's responsibility. Call after
# canonicalization so the check runs on the ids actually used as keys.
#
# @keywords internal
# @noRd
.assertNoDuplicateIds <- function(id, definition, call = rlang::caller_env()) {
  if (anyDuplicated(id) > 0L) {
    cli::cli_abort(
      "duplicate {definition} id{?s} in the batch: {.val {id[duplicated(id)]}}",
      call = call
    )
  }
  invisible(id)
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

# Validate and normalise the `overwrite` flag of every `add*` authoring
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
# When not overwriting, aborts on a within-batch duplicate id (via
# `.assertNoDuplicateIds()`) and then on any id that already exists in the
# section, raising the shared `messages$definitionAlreadyExists()` hint so the
# wording stays identical across every `add*` site. When overwriting, both
# checks are skipped (an existing id is replaced, an in-batch repeat resolves
# last-write-wins). `definition` is the singular label for the kind (e.g.
# "scenario", "parameter set"); `existingIds` is the section's current ids.
#
# @keywords internal
# @noRd
.assertNoOverwriteClash <- function(
  id,
  existingIds,
  definition,
  overwrite,
  call = rlang::caller_env()
) {
  if (overwrite) {
    return(invisible(id))
  }
  .assertNoDuplicateIds(id, definition, call = call)
  clash <- intersect(id, existingIds)
  if (length(clash) > 0L) {
    cli::cli_abort(
      messages$definitionAlreadyExists("{definition} {.val {clash}}"),
      call = call
    )
  }
  invisible(id)
}

# Recycle / align one scalar-per-definition field to N definitions. A length-1 value
# is recycled to all N; a length-N value is aligned by position; any other
# length aborts naming the field and the lengths. `NULL` passes through as
# `NULL` (an absent field stays absent, recycled to all N). A list of length N
# also aligns (so a per-definition scalar can be given as a length-N list).
#
# @keywords internal
# @noRd
.recycleField <- function(value, n, field, call = rlang::caller_env()) {
  if (is.null(value)) {
    return(rep(list(NULL), n))
  }
  len <- length(value)
  if (len == 1L) {
    return(rep(list(.element(value, 1L)), n))
  }
  if (len == n) {
    return(lapply(seq_len(n), function(i) .element(value, i)))
  }
  cli::cli_abort(
    c(
      if (n == 1L) {
        "{.arg {field}} must be length 1 (one id was given)."
      } else {
        "{.arg {field}} must be length 1 or length {n} (the number of ids)."
      },
      "x" = "It is length {len}."
    ),
    call = call
  )
}

# Resolve a whole-vector-per-definition field to N per-definition values. A length-N
# list aligns by position (one element per definition); any other value (a scalar,
# an atomic vector, or `NULL`) is applied verbatim to every definition. This is the
# "applied whole, never split positionally" rule for vector-valued fields.
#
# @keywords internal
# @noRd
.wholeField <- function(value, n) {
  if (is.list(value) && length(value) == n) {
    return(value)
  }
  rep(list(value), n)
}

# Align an id vector + named scalar/whole field lists into N per-definition field
# sets. `scalarFields` and `wholeFields` are named lists of argument values;
# each scalar field is recycled/aligned (rule 2), each whole field applied
# verbatim (rule 3). Returns a list of N named lists, one per definition, each
# carrying every supplied field (NULL fields preserved as NULL so an `add*`
# builder can tell "absent" from "present"). `call` attributes any length-error
# abort to the public caller.
#
# @keywords internal
# @noRd
.alignAuthoringArgs <- function(
  id,
  scalarFields = list(),
  wholeFields = list(),
  call = rlang::caller_env()
) {
  n <- length(id)
  perScalar <- lapply(names(scalarFields), function(nm) {
    .recycleField(scalarFields[[nm]], n, nm, call = call)
  })
  names(perScalar) <- names(scalarFields)
  perWhole <- lapply(names(wholeFields), function(nm) {
    .wholeField(wholeFields[[nm]], n)
  })
  names(perWhole) <- names(wholeFields)

  lapply(seq_len(n), function(i) {
    fields <- list()
    for (nm in names(perScalar)) {
      fields[nm] <- list(perScalar[[nm]][[i]])
    }
    for (nm in names(perWhole)) {
      fields[nm] <- list(perWhole[[nm]][[i]])
    }
    fields
  })
}

# Abort when a `set*()` field arrived without a name. Every field a `set*_impl`
# handles is looked up by name (the whole/scalar split, the alignment, the
# per-definition apply), so an unnamed one is invisible to all of them and would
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

# Extract element `i` of a vector or list, preserving the scalar shape. Used by
# `.recycleField` so a character vector yields a length-1 string and a list
# yields its i-th element.
#
# @keywords internal
# @noRd
.element <- function(value, i) {
  if (is.list(value)) {
    return(value[[i]])
  }
  value[[i]]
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

# Abort when an `add*()` / `set*()` function that takes one definition per call
# is given several ids. Checks the count only: the caller's own id check
# (`.assertIdVector()` or `.requireNonEmptyStringVector()`) runs after it and
# keeps its own messages for an empty, missing or non-character id. A list of
# several ids, or of several scenario records, counts the same as a vector. Any
# other object is left to that check too, which names its type: the length of
# an environment, R6 object or classed list (one `Scenario` record, a
# data.frame) counts its bindings or fields, not ids.
# `fn` is the public function's name as a string, because `rlang::call_name()`
# gives `NULL` for a method call such as `project$addScenario()`. `definition`
# is the singular label of what the function adds or changes (e.g. "scenario",
# "output path"). Returns `id` unchanged.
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
# than skipped. Returns `fields` unchanged.
#
# @keywords internal
# @noRd
.assertSingleValueFields <- function(
  fields,
  except = character(),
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
  invisible(fields)
}
