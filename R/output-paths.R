# Output paths section ----
#
# Parse + validate + mutate `outputPaths` definitions. The `outputPaths` JSON
# section is a named list mapping output-path ids to literal paths;
# parsing is shallow (no helpers needed beyond the parser default), so
# this file owns validation and mutation.

# Public CRUD: output paths ----

#' Add an output path definition to a Project
#'
#' @inherit authoringRules details
#' @param project A `Project` object.
#' @param id Character, the id of the new output path.
#' @param path Character, the full model path of the output in OSPS
#'   notation, e.g.
#'   `"Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"`.
#' @param overwrite Logical. `FALSE` (default): an id that already
#'   exists stops with an error. `TRUE`: the existing output path is replaced,
#'   and every scenario that records the id uses the new path.
#' @returns The `project` object, invisibly.
#' @export
#' @family outputPath
addOutputPath <- function(project, id, path, overwrite = FALSE) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addOutputPath(id, path, overwrite)
}

# Implementation behind `project$addOutputPath()` / `addOutputPath()`.
#
# @keywords internal
# @noRd
.addOutputPath_impl <- function(
  self,
  private,
  id,
  path,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  overwrite <- .validateOverwriteFlag(overwrite)
  .assertSingleId(id, "addOutputPath", "output path")
  .assertIdVector(id)
  path <- .checkedOutputPath(path)
  id <- .canonicalizeId(id)
  .assertNoOverwriteClash(
    id,
    names(self$definitions$outputPaths),
    "output path",
    overwrite
  )

  # Assigning by key replaces an existing id in place (only reachable when
  # overwriting).
  outputPaths <- private$.getSection("outputPaths") %||% list()
  outputPaths[[id]] <- path
  private$.setSection("outputPaths", outputPaths)
  invisible(self)
}

#' Remove one or more output paths from a Project
#'
#' Removes the output paths with these ids. An id that is not in the project is
#' skipped with a warning; a warning also names any scenario or parameter
#' identification task that still uses a removed output path.
#'
#' @param project A `Project` object.
#' @param id Character vector of output-path ids to remove. Each is converted
#'   the same way [addOutputPath()] converts it.
#' @returns The `project` object, invisibly.
#' @export
#' @family outputPath
removeOutputPath <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeOutputPath(id)
}

# Implementation behind `project$removeOutputPath()` / `removeOutputPath()`.
#
# @keywords internal
# @noRd
.removeOutputPath_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  .assertIdVector(id)
  id <- .canonicalizeId(id)

  missingIds <- setdiff(id, names(self$definitions$outputPaths))
  if (length(missingIds) > 0L) {
    cli::cli_warn(messages$removedIdsNotFound("output path", missingIds))
  }
  toRemove <- intersect(id, names(self$definitions$outputPaths))
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }
  for (one in toRemove) {
    .warnIfReferenced(self, "outputPath", one)
  }
  outputPaths <- private$.getSection("outputPaths")
  outputPaths <- outputPaths[setdiff(names(outputPaths), toRemove)]
  private$.setSection("outputPaths", outputPaths)
  invisible(self)
}

#' Change an output path definition of a Project
#'
#' @description Changes the model path of an existing output path definition. Scenarios
#'   that use the output path use the new path at once; the change is written
#'   to the output-path files when you call [saveProject()].
#'
#' @inherit authoringRules details
#' @param project A `Project` object.
#' @param id Character, the id of the output path to change. The output path must already
#'   exist.
#' @param path Character, the new full model path of the output in OSPS
#'   notation.
#'
#' @returns The `project` object, invisibly.
#' @export
#' @family outputPath
setOutputPath <- function(project, id, path) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$setOutputPath(id, path)
}

# Implementation behind `project$setOutputPath()` / `setOutputPath()`.
#
# @keywords internal
# @noRd
.setOutputPath_impl <- function(self, private, id, path, .call) {
  rlang::local_error_call(.call)
  .assertSingleId(id, "setOutputPath", "output path")
  .assertIdVector(id)
  path <- .checkedOutputPath(path)
  id <- .canonicalizeId(id)
  if (!id %in% names(self$definitions$outputPaths)) {
    cli::cli_abort(
      messages$definitionToChangeNotFound("output path", id, "addOutputPath")
    )
  }

  outputPaths <- private$.getSection("outputPaths")
  outputPaths[[id]] <- path
  private$.setSection("outputPaths", outputPaths)
  invisible(self)
}

# The `path` of `addOutputPath()` / `setOutputPath()`: one non-empty string,
# returned without the name a value picked from a named vector carries.
#
# @keywords internal
# @noRd
.checkedOutputPath <- function(path, call = rlang::caller_env()) {
  path <- .assertSingleValueFields(list(path = path), call = call)$path
  if (!.isNonEmptyString(path)) {
    cli::cli_abort(messages$outputPathNotString(), call = call)
  }
  path
}

# Section validation adapter ----

#' @keywords internal
#' @noRd
.outputPathsValidatorAdapter <- function(project) {
  .validateOutputPaths(project$definitions$outputPaths)
}

#' Validate the `outputPaths` section of a Project
#'
#' Checks for duplicate ids, empty literal paths, and warns when two ids
#' map to the same literal path (the round-trip lossiness flagged in the
#' Chapter 2 PR).
#'
#' @param outputPaths Named character vector / list from
#'   `outputPaths` definitions.
#' @return validationResult.
#' @keywords internal
#' @noRd
.validateOutputPaths <- function(outputPaths) {
  result <- validationResult$new()

  if (is.null(outputPaths) || length(outputPaths) == 0) {
    result$addWarning("Data", "No output paths defined")
    return(result)
  }

  result <- .checkNoDuplicates(
    names(outputPaths),
    "outputPathId",
    result,
    section = "outputPaths"
  )

  values <- unlist(outputPaths, use.names = FALSE)
  emptyIds <- names(outputPaths)[is.na(values) | values == ""]
  if (length(emptyIds) > 0) {
    result$addCriticalError(
      "Missing Fields",
      paste0(
        "Empty output path values for IDs: ",
        paste(emptyIds, collapse = ", ")
      ),
      definitions = .definitionsOf("outputPaths", emptyIds)
    )
  }

  dupeValues <- values[duplicated(values) & !is.na(values)]
  if (length(dupeValues) > 0) {
    result$addWarning(
      "Uniqueness",
      paste0(
        "Multiple IDs point to the same output path: ",
        paste(unique(dupeValues), collapse = ", ")
      )
    )
  }

  result
}

# Output-path reference matching ----

# Which output-path ids does a `path` value name?
#
# A DataCombined simulated entry's `path` carries either a literal model
# quantity path or an output-path id. The rules below settle which:
#   * a value carrying the OSP separator `|` is a model path in every case, so
#     it is never compared against ids (id canonicalization replaces `|`, so no
#     id can hold one);
#   * an exact key match names that one id;
#   * otherwise the comparison is the canonical one every other project
#     reference resolves with, so `Aciclovir_PVB` finds the stored
#     `aciclovir_pvb`.
#
# Returns zero, one, or (only from a hand-edited tree holding two ids that
# canonicalize alike) several ids.
#
# @keywords internal
# @noRd
.matchOutputPathIds <- function(path, outputPaths) {
  if (
    is.null(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(as.character(path))
  ) {
    return(character(0))
  }
  path <- as.character(path)
  if (grepl("|", path, fixed = TRUE)) {
    return(character(0))
  }
  ids <- names(outputPaths %||% list())
  if (length(ids) == 0L) {
    return(character(0))
  }
  if (path %in% ids) {
    return(path)
  }
  ids[.canonicalizeForCompare(ids) == .canonicalizeForCompare(path)]
}

# Resolve a `path` value to the literal model path to plot.
#
# Returns a list of the literal `path` and `fromId`, the id it was resolved
# from (`NULL` when the value is used verbatim). A value naming more than one id
# is ambiguous and aborts.
#
# @keywords internal
# @noRd
.resolveOutputPathValue <- function(
  path,
  outputPaths,
  call = rlang::caller_env()
) {
  matched <- .matchOutputPathIds(path, outputPaths)
  if (length(matched) == 0L) {
    return(list(path = path, fromId = NULL))
  }
  if (length(matched) > 1L) {
    cli::cli_abort(
      messages$ambiguousOutputPathRef(path, matched),
      call = call
    )
  }
  list(path = outputPaths[[matched]], fromId = matched)
}
