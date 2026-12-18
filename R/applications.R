# Applications: parse + mutation API for the `applications` and
# `parameterSets` references on applications.

# Print ----

#' @exportS3Method
#' @noRd
print.Application <- function(x, ...) {
  ospsuite.utils::ospPrintClass(x)
  ospsuite.utils::ospPrintItems(
    list(
      "Parameter Sets" = paste(x$parameterSets, collapse = ", ")
    ),
    print_empty = TRUE
  )
  invisible(x)
}

# Public CRUD: applications ----

#' Add one or more application protocols to a Project
#'
#' Add protocols to `applications` definitions, vectorizing over a vector of ids
#' (see the recycling rule under Details). `parameterSets` is
#' vector-valued-per-definition: it is applied whole to every protocol; to give a
#' different set per protocol, pass a list of the same length as `id` (one
#' character vector per protocol).
#'
#' @inherit vectorizedAuthoring details
#'
#' @param project A `Project` object.
#' @param id Character vector of unique protocol ids (the number of protocols
#'   to add). Each is canonicalized to a safe, lowercase id (a warning names
#'   the result if it changed).
#' @param parameterSets Optional character vector of set ids referencing
#'   `parameterSets` definitions, applied whole to every protocol. Defaults to
#'   `NULL`; `character(0)` and the empty list a definition file's `[]` reads as
#'   mean the same thing (there are none). Use a list of the same length as `id`
#'   for a per-protocol set.
#' @param overwrite Logical scalar. When `FALSE` (default), an id that already
#'   exists aborts. When `TRUE`, the existing protocol is replaced
#'   (last-write-wins).
#' @returns The `project` object, invisibly.
#' @export
#' @family application
addApplication <- function(
  project,
  id,
  parameterSets = NULL,
  overwrite = FALSE
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addApplication(id, parameterSets, overwrite)
}

# Implementation behind `project$addApplication()` / `addApplication()`.
#
# @keywords internal
# @noRd
.addApplication_impl <- function(
  self,
  private,
  id,
  parameterSets = NULL,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  overwrite <- .validateOverwriteFlag(overwrite)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  n <- length(id)
  perId <- .wholeField(parameterSets, n)

  .assertNoOverwriteClash(
    id,
    names(self$definitions$applications),
    "application",
    overwrite
  )
  call <- .call
  apps <- .collectCanonicalizedRefs(lapply(seq_len(n), function(i) {
    .buildApplicationEntry(self, perId[[i]], call = call)
  }))

  applications <- private$.getSection("applications") %||% list()
  for (i in seq_len(n)) {
    applications[[id[[i]]]] <- apps[[i]]
  }
  private$.setSection("applications", applications)
  invisible(self)
}

#' Remove one or more application protocols from a Project
#'
#' Drop the protocols with matching ids in one in-memory edit. Warns (and
#' skips) any id not present, and warns when a removed protocol is still
#' referenced.
#'
#' @param project A `Project` object.
#' @param id Character vector of application ids to remove. Each is
#'   canonicalized the same way [addApplication()] canonicalizes it.
#' @returns The `project` object, invisibly.
#' @export
#' @family application
removeApplication <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeApplication(id)
}

# Implementation behind `project$removeApplication()` / `removeApplication()`.
#
# @keywords internal
# @noRd
.removeApplication_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  .assertIdVector(id)
  id <- .canonicalizeId(id)

  missingIds <- setdiff(id, names(self$definitions$applications))
  if (length(missingIds) > 0L) {
    cli::cli_warn("application {.val {missingIds}} not found; no-op.")
  }
  toRemove <- intersect(id, names(self$definitions$applications))
  if (length(toRemove) == 0L) {
    return(invisible(self))
  }
  for (one in toRemove) {
    .warnIfReferenced(self, "application", one)
  }
  applications <- private$.getSection("applications")
  applications[toRemove] <- NULL
  private$.setSection("applications", applications)
  invisible(self)
}

#' Change the parameter sets of an application in a Project
#'
#' @description Replaces the parameter sets an application uses. The change is
#'   written to the definition files when you call [saveProject()]. Each call
#'   changes one application; to change several, call
#'   `setApplicationParameterSets()` once for each. Several ids stop with an
#'   error.
#'
#' @param project A `Project` object.
#' @param id Character scalar, the id of the application to change, converted
#'   the same way [addApplication()] converts it. The application must already
#'   exist.
#' @param parameterSets Ids of the parameter sets the application uses,
#'   replacing its current ones, from the project's `parameterSets`
#'   definitions, as a character vector or a list of ids (the form a definition
#'   file's list of ids is read as). Each id is converted the same way `id` is
#'   and must already be a parameter set of the project; an unknown id stops
#'   with an error. `NULL`, `character(0)` and an empty list remove all its
#'   parameter sets.
#' @returns The `project` object, invisibly.
#' @export
#' @family application
setApplicationParameterSets <- function(
  project,
  id,
  parameterSets
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$setApplicationParameterSets(id, parameterSets)
}

# Implementation behind `project$setApplicationParameterSets()` /
# `setApplicationParameterSets()`.
#
# @keywords internal
# @noRd
.setApplicationParameterSets_impl <- function(
  self,
  private,
  id,
  parameterSets,
  .call
) {
  rlang::local_error_call(.call)
  .assertSingleId(id, "setApplicationParameterSets", "application")
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  if (!id %in% names(self$definitions$applications)) {
    cli::cli_abort("application {.val {id}} not found")
  }
  resolved <- .resolveParameterSetRefs(self, parameterSets, call = .call)

  applications <- private$.getSection("applications")
  applications[[id]]$parameterSets <- resolved
  private$.setSection("applications", applications)
  invisible(self)
}

# Internal helpers ----

# Validate and canonicalize a `parameterSets` reference vector for an
# application, checking it is a character vector of ids that resolve against
# `parameterSets` definitions, and returning the canonicalized ids (`NULL` when
# there are none). The single source of truth for this check, shared by
# `.buildApplicationEntry()` (the add path) and `setApplicationParameterSets()`
# (the set path) so their messages cannot drift. `.canonicalizeIdRef()` runs
# inside `.canonicalizeVectorIdRef()`, so the caller's
# `.collectCanonicalizedRefs()` still surfaces any canonicalization warning.
#
# @keywords internal
# @noRd
.resolveParameterSetRefs <- function(
  project,
  sets,
  call = rlang::caller_env()
) {
  # `.canonicalizeVectorIdRef()` is the shared reference-list normalizer: it
  # flattens the list a JSON reader yields for an id array and reads a
  # zero-length value as "there are none" (returning `NULL`), so an
  # application's own written `parameterSets` field goes straight back in,
  # whether the project has one set, several, or none.
  sets <- .canonicalizeVectorIdRef(sets)
  if (is.null(sets)) {
    return(NULL)
  }
  if (!is.character(sets)) {
    cli::cli_abort(
      "{.arg parameterSets} must be a character vector of set ids",
      call = call
    )
  }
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
  sets
}

# Build one classed `Application` entry from its (optional) parameterSets
# references, validating the references resolve. Aborts on a problem.
#
# @keywords internal
# @noRd
.buildApplicationEntry <- function(
  project,
  parameterSets,
  call = rlang::caller_env()
) {
  app <- list()
  if (!is.null(parameterSets)) {
    app$parameterSets <- .resolveParameterSetRefs(
      project,
      parameterSets,
      call = call
    )
  }
  class(app) <- c("Application", "list")
  app
}

# Parse the `applications` JSON object. Each entry is stamped with
# `class = c("Application", "list")`. The current schema stores
# applications as a map of name -> object containing only
# `parameterSets`. The map is preserved verbatim except for the class
# attribute and a coercion of `parameterSets` to character.
#
# @keywords internal
# @noRd
.parseApplications <- function(appsData) {
  if (is.null(appsData) || length(appsData) == 0L) {
    return(structure(list(), names = character(0L)))
  }
  result <- list()
  for (id in names(appsData)) {
    entry <- appsData[[id]]
    app <- list()
    if (!is.null(entry$parameterSets)) {
      app$parameterSets <- as.character(unlist(entry$parameterSets))
    }
    class(app) <- c("Application", "list")
    result[[id]] <- app
  }
  result
}
