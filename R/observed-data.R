# Observed data: project-driven loader dispatch + section CRUD.
#
# Owns project$definitions$observedDataSources end-to-end. Called by:
#   - users via loadObservedData(project) — the public dispatcher.
#   - createDataCombined() and runPI() internally, through
#     project$loadObservedDataSets(), to load the data sets they use.
#   - validateProject() via .observedDataSourcesValidatorAdapter()
#   - users via the public addObservedDataSource / removeObservedDataSource
#     functions.
#
# The three declared source types in v2.0 Project.json are:
#   - excel  : ospsuite::loadDataSetsFromExcel via importer config
#   - pkml   : ospsuite::loadDataSetFromPKML
#   - programmatic : DataSets added at runtime via addObservedDataSource(project).
#                    The DataSet itself is not JSON-serializable, so it
#                    is held on the Project's private slot
#                    (.programmaticDataSets), keyed by its source id, and the
#                    JSON sentinel `{id: <source id>, type: "programmatic"}`
#                    is what survives a round-trip.
#
# Every declaration stores its id as its first field, and the section is a list
# named by those ids (`.observedDataSectionById()`).

# Print ----

#' @exportS3Method
#' @noRd
print.ObservedDataSource <- function(x, ...) {
  sheets <- unlist(x$sheets)
  # An Excel source that lists no sheets loads every sheet of its workbook.
  if (identical(x$type, "excel") && length(sheets) == 0L) {
    sheets <- "all sheets"
  }
  ospsuite.utils::ospPrintClass(x)
  ospsuite.utils::ospPrintItems(
    list(
      "Id" = x$id %||% "",
      "Type" = x$type %||% "",
      "File" = x$file %||% "",
      "Importer Configuration" = x$importerConfiguration %||% "",
      "Sheets" = paste(sheets, collapse = ", ")
    ),
    print_empty = TRUE
  )
  invisible(x)
}

# Section validation adapter ----

#' @keywords internal
#' @noRd
.observedDataSourcesValidatorAdapter <- function(project) {
  .validateObservedData(
    project$definitions$observedDataSources,
    project$paths$dataFolder
  )
}

# Single source of truth for observed-data source shape, shared by both
# validation entry points (`.validateObservedData`, the project validator
# adapter, and `.validateObservedDataEntry`, the load/add-time guard) so they
# can never disagree about which fields a source type requires.
#
# An Excel source needs its workbook and importer configuration; its `sheets`
# (the sheet names to import) are optional, since a missing or empty list loads
# every sheet. A `pkml` source is a single file and `programmatic` is a runtime
# sentinel with no source fields at all.
#
# @keywords internal
# @noRd
.observedDataValidTypes <- c("excel", "pkml", "programmatic")

.observedDataRequiredFields <- function(type) {
  switch(
    type,
    "excel" = c("file", "importerConfiguration"),
    "pkml" = "file",
    "programmatic" = character(0),
    character(0)
  )
}

# A field is "missing" when it is absent (`NULL`) or empty (`length 0`, e.g.
# `file = character()`). Both entry points use this one predicate so an
# empty-but-present required field is treated the same everywhere.
#
# @keywords internal
# @noRd
.observedDataFieldMissing <- function(entry, field) {
  val <- entry[[field]]
  is.null(val) || length(val) == 0L
}

#' Validate the `observedDataSources` section of a Project
#'
#' Per-entry checks: `type` is set and is one of `excel`, `pkml`,
#' `programmatic`; per-type required fields are present;
#' referenced files exist on disk (warnings only — missing files do
#' not block parsing).
#'
#' @param observedData List from `observedDataSources` definitions.
#' @param dataFolder Resolved absolute path to the project's data
#'   folder, or `NULL` when unset.
#' @return validationResult.
#' @keywords internal
#' @noRd
.validateObservedData <- function(observedData, dataFolder) {
  result <- validationResult$new()

  if (is.null(observedData) || length(observedData) == 0) {
    result$addWarning("Data", "No observed-data sources defined")
    return(result)
  }

  validTypes <- .observedDataValidTypes

  for (i in seq_along(observedData)) {
    entry <- observedData[[i]]
    entryLabel <- paste0("Observed-data source ", i)

    if (is.null(entry$type)) {
      result$addCriticalError(
        "Missing Fields",
        messages$observedDataMissingType(entryLabel)
      )
      next
    }

    if (!entry$type %in% validTypes) {
      result$addCriticalError(
        "Invalid Value",
        messages$observedDataInvalidType(
          entryLabel,
          entry$type,
          validTypes
        )
      )
      next
    }

    # Required-field list is the single source of truth shared with the
    # load/add path (`.validateObservedDataEntry`), so the two entry points
    # never disagree about which fields a source type needs.
    for (field in .observedDataRequiredFields(entry$type)) {
      if (.observedDataFieldMissing(entry, field)) {
        result$addCriticalError(
          "Missing Fields",
          messages$validatorObservedDataMissingField(
            entryLabel,
            entry$type,
            field
          )
        )
      }
    }

    # A source path that escapes the data folder is a critical error, matching
    # the abort `.resolveDataPath()` raises at load time, so `validateProject()`
    # does not report clean on a path the loader would reject. Otherwise file
    # existence is only a warning (a missing source does not block parsing).
    if (!is.null(dataFolder)) {
      if (!is.null(entry$file)) {
        if (.pathEscapesRoot(entry$file, dataFolder)) {
          result$addCriticalError(
            "Path Containment",
            messages$observedDataPathEscapes(entryLabel, entry$file)
          )
        } else {
          filePath <- file.path(dataFolder, entry$file)
          if (!file.exists(filePath)) {
            result$addWarning(
              "File Not Found",
              messages$validatorObservedDataFileNotFound(
                entryLabel,
                entry$file
              )
            )
          }
        }
      }
      if (
        identical(entry$type, "excel") && !is.null(entry$importerConfiguration)
      ) {
        if (.pathEscapesRoot(entry$importerConfiguration, dataFolder)) {
          result$addCriticalError(
            "Path Containment",
            messages$observedDataPathEscapes(
              entryLabel,
              entry$importerConfiguration
            )
          )
        } else {
          importerPath <- file.path(dataFolder, entry$importerConfiguration)
          if (!file.exists(importerPath)) {
            result$addWarning(
              "File Not Found",
              messages$observedDataImporterNotFound(
                entryLabel,
                entry$importerConfiguration
              )
            )
          }
        }
      }
    }
  }

  result
}

#' Load observed data declared in a Project
#'
#' @description
#' Load the [`ospsuite::DataSet`] objects that the observed-data sources of a
#' [Project][loadProject()] provide. See
#' `Project$definitions$observedDataSources` for the list of defined data
#' sources.
#'
#' A `programmatic` source whose `DataSet` is not in the R session is skipped,
#' with a warning naming its id; see [addObservedDataSource()] and
#' `vignette("how-to-use-observed-data")` for the source types.
#'
#' @param project A `Project` object (see [loadProject()]).
#' @param sources Character vector of the ids of the observed-data sources to
#'   load, or `NULL` (default) to load every source. `character(0)` returns an empty list.
#' @returns A named list of [`ospsuite::DataSet`] objects: those of the
#'   `excel` and `pkml` sources in the order the project declares
#'   them, followed by the `DataSet`s added in this session with
#'   [addObservedDataSource()]. Empty list when the project has no observed-data
#'   sources, or `sources` is `character(0)`.
#'
#' @examples
#' \dontrun{
#' project <- loadProject("path/to/Project.json")
#' dataSets <- loadObservedData(project)
#' # Only the data of one source
#' dataSets <- loadObservedData(project, sources = "aciclovir_timevaluesdata")
#' }
#' @export
loadObservedData <- function(project, sources = NULL) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$loadObservedData(sources)
}

# Implementation behind `project$loadObservedData()` / `loadObservedData()`.
# Reaches the runtime programmatic store and the names cache through its own
# `private` (handed in by the method), not through an accessor.
#
# @keywords internal
# @noRd
.loadObservedData_impl <- function(self, private, sources = NULL, .call) {
  rlang::local_error_call(.call)
  observedData <- private$.getSection("observedDataSources") %||% list()
  sectionIds <- names(observedData) %||% character()
  selected <- .selectObservedDataSources(sources, sectionIds, call = .call)
  if (length(selected) == 0L) {
    return(list())
  }
  allDataSets <- list()
  for (i in selected) {
    entry <- observedData[[i]]
    .validateObservedDataEntry(entry, i)
    loader <- .observedDataFileLoader(entry$type)
    if (is.null(loader)) {
      next
    }
    dataSets <- loader(entry, self$paths$dataFolder)
    # What a file source provides does not depend on the other sources, so its
    # names are kept even when they clash with another source's below.
    private$.observedDataNamesCache[[sectionIds[[i]]]] <- names(dataSets) %||%
      character(0)
    allDataSets <- .mergeObservedDataSets(allDataSets, dataSets)
  }
  # Merge the DataSets this session added, under their own names. The store is
  # keyed by source id.
  store <- private$.programmaticDataSets
  allDataSets <- .mergeObservedDataSets(
    allDataSets,
    .programmaticDataSetsByName(store[intersect(
      names(store),
      sectionIds[selected]
    )])
  )
  .warnUnresolvedProgrammatic(
    observedData[selected],
    names(private$.programmaticDataSets),
    .projectWarningKey(self),
    keySuffix = if (!is.null(sources)) "selected"
  )
  allDataSets
}

# Implementation behind `project$loadObservedDataSets()`: the observed data sets
# named `dataSetNames`, read from only the sources that can provide them. Used
# by `createDataCombined()` and `runPI()`, so a source whose data a figure or a
# parameter-identification task does not use cannot stop it.
#
# A session DataSet is matched by its current name. A file source whose names
# are cached is skipped when none of them is referenced; every other file source
# is read, tolerantly: a source that cannot be read is set aside, and its
# warnings and messages reach the user only when its data is used. A name still
# unresolved after that makes every source skipped on its cached names be read
# again, since a file rewritten outside R keeps its cached names.
#
# A name that stays unresolved aborts when some source could not be read (it is
# probably in that source); otherwise it is left out of the result, for the
# caller to report. Only referenced DataSets are merged, so a name two sources
# provide aborts only when it is referenced.
#
# @keywords internal
# @noRd
.loadObservedDataSets_impl <- function(self, private, dataSetNames, .call) {
  rlang::local_error_call(.call)
  referenced <- unique(as.character(dataSetNames))
  referenced <- referenced[!is.na(referenced) & nzchar(referenced)]
  if (length(referenced) == 0L) {
    return(list())
  }
  observedData <- private$.getSection("observedDataSources") %||% list()
  sectionIds <- names(observedData) %||% character()
  dataFolder <- self$paths$dataFolder
  store <- private$.programmaticDataSets
  sessionDataSets <- .programmaticDataSetsByName(
    store[intersect(names(store), sectionIds)]
  )
  sessionDataSets <- sessionDataSets[names(sessionDataSets) %in% referenced]

  # The referenced DataSets of each file source, by its position in the
  # section, so the result keeps the order the project declares them in.
  found <- vector("list", length(observedData))
  failed <- list()
  readSource <- function(i) {
    read <- .readFileSourceTolerantly(observedData[[i]], dataFolder, i)
    if (!is.null(read$error)) {
      failed[[sectionIds[[i]]]] <<- read$error
      return(invisible(NULL))
    }
    private$.observedDataNamesCache[[sectionIds[[i]]]] <- names(
      read$dataSets
    ) %||%
      character(0)
    used <- names(read$dataSets) %in% referenced
    if (any(used)) {
      .resignalConditions(read$conditions)
    }
    found[i] <<- list(read$dataSets[used])
    invisible(NULL)
  }
  unresolvedNames <- function() {
    setdiff(
      referenced,
      c(unlist(lapply(found, names)), names(sessionDataSets))
    )
  }

  skipped <- integer(0)
  for (i in seq_along(observedData)) {
    if (identical(observedData[[i]]$type, "programmatic")) {
      next
    }
    cachedNames <- private$.observedDataNamesCache[[sectionIds[[i]]]]
    if (!is.null(cachedNames) && !any(cachedNames %in% referenced)) {
      skipped <- c(skipped, i)
      next
    }
    readSource(i)
  }
  # As long as a name stays unresolved, every call reads the skipped sources
  # again, and a source that cannot be read is never cached, so it is read on
  # every call. Both cost only reads, and only while a reference is broken.
  if (length(unresolvedNames()) > 0L) {
    for (i in skipped) {
      readSource(i)
    }
  }

  unresolved <- unresolvedNames()
  if (length(unresolved) > 0L) {
    # Warned before the abort below: the data may be in a lost programmatic
    # source as well as in an unreadable file source.
    .warnUnresolvedProgrammatic(
      observedData,
      names(store),
      .projectWarningKey(self),
      keySuffix = "referenced"
    )
    if (length(failed) > 0L) {
      failedIds <- intersect(sectionIds, names(failed))
      cli::cli_abort(
        messages$observedDataSetsInUnreadableSources(unresolved, failedIds),
        parent = failed[[failedIds[[1]]]]
      )
    }
  }

  dataSets <- list()
  for (sourceDataSets in c(found, list(sessionDataSets))) {
    dataSets <- .mergeObservedDataSets(dataSets, sourceDataSets)
  }
  dataSets
}

# Signal again the warnings and messages `.readFileSourceTolerantly()` held
# back, as they were raised.
#
# @keywords internal
# @noRd
.resignalConditions <- function(conditions) {
  for (cnd in conditions) {
    if (inherits(cnd, "warning")) {
      warning(cnd)
    } else {
      message(cnd)
    }
  }
  invisible(NULL)
}

# The function that reads the data sets of an observed-data source of `type`,
# or `NULL` for a type that reads no file.
#
# @keywords internal
# @noRd
.observedDataFileLoader <- function(type) {
  switch(
    type %||% "",
    "excel" = .loadObservedExcel,
    "pkml" = .loadObservedPkml,
    NULL
  )
}

# A stable per-project key for once-per-session warning frequency ids, so a
# throttled warning fires once per project rather than once globally: two
# projects in the same session each get their own warning. Falls back to a
# constant for a session-only project (no file on disk to key on).
#
# @keywords internal
# @noRd
.projectWarningKey <- function(self) {
  self$info$projectFilePath %||% "session"
}

# The indices of the sources a load or a name lookup reads, in the order the
# project declares them: every source for `sources = NULL`, else the sources
# `sources` names. Ids are canonicalized and matched exactly, as
# `removeObservedDataSource()` does, and an id that names no source aborts.
#
# @keywords internal
# @noRd
.selectObservedDataSources <- function(
  sources,
  sectionIds,
  call = rlang::caller_env()
) {
  if (is.null(sources)) {
    return(seq_along(sectionIds))
  }
  .assertIdVector(sources, arg = "sources", allowEmpty = TRUE, call = call)
  sources <- .canonicalizeId(sources, call = call)
  matched <- match(sources, sectionIds)
  unknown <- unique(sources[is.na(matched)])
  if (length(unknown) > 0L) {
    cli::cli_abort(
      messages$observedDataUnknownSources(unknown, sectionIds),
      call = call
    )
  }
  sort(unique(matched))
}

# Warn about the selected `programmatic` sentinels that resolve to nothing. A
# sentinel's data lives only in the runtime store, so one read from disk (a
# reload, or a project opened elsewhere) has no backing DataSet and would
# silently vanish from a load or a name lookup. Warn by id so the drop is loud
# instead of surfacing later as an obscure dangling DataCombined reference.
#
# Loads and name lookups run often (on every `createDataCombined()` /
# `createPlots()`), so the warning is throttled to once per session per project
# (`projectKey`). A call that reads only some sources passes a `keySuffix`
# naming how it chose them (`"selected"` for chosen source ids, `"referenced"`
# for the sources of referenced data sets) and warns under a key of its own, so
# it never uses up the warning a full call gives about every such source.
#
# @keywords internal
# @noRd
.warnUnresolvedProgrammatic <- function(
  observedData,
  storeIds,
  projectKey,
  keySuffix = NULL
) {
  unresolved <- .unresolvedProgrammaticIds(observedData, storeIds)
  if (length(unresolved) == 0L) {
    return(invisible(NULL))
  }
  frequencyId <- paste0(
    "esqlabsR_observed_data_unresolved_programmatic_",
    projectKey
  )
  if (!is.null(keySuffix)) {
    frequencyId <- paste0(
      frequencyId,
      "_",
      keySuffix,
      "_",
      paste(sort(unresolved), collapse = "|")
    )
  }
  cli::cli_warn(
    messages$observedDataProgrammaticUnresolved(unresolved),
    .frequency = "once",
    .frequency_id = frequencyId
  )
  invisible(NULL)
}

# Ids of `programmatic` sentinels with no DataSet in the session's store, which
# is keyed by source id (their data was never added this session, or was lost
# across a reload).
#
# @keywords internal
# @noRd
.unresolvedProgrammaticIds <- function(observedData, storeIds) {
  isProgrammatic <- vapply(
    observedData %||% list(),
    \(e) identical(e$type, "programmatic"),
    logical(1)
  )
  ids <- names(observedData)[isProgrammatic]
  setdiff(ids, storeIds)
}

# The session's DataSets, which the store keeps under their source ids, named
# by their own current names: a `DataSet` can be renamed after it is added, and
# a load returns every data set under its name.
#
# @keywords internal
# @noRd
.programmaticDataSetsByName <- function(store) {
  stats::setNames(
    unname(store),
    vapply(store, \(ds) ds$name, character(1), USE.NAMES = FALSE)
  )
}

# The observed data-set names known without reading a file: the cached names of
# the file sources (`namesCache`) and the current names of the session's
# DataSets (`store`, keyed by source id) whose source is in `sectionIds`.
#
# @keywords internal
# @noRd
.knownObservedDataNames <- function(namesCache, store, sectionIds) {
  unique(c(
    unlist(namesCache, use.names = FALSE),
    names(.programmaticDataSetsByName(store[intersect(
      names(store),
      sectionIds
    )]))
  ))
}

# Merge a batch of loaded DataSets into the accumulator, aborting on a name
# collision instead of letting `c()` silently keep both (a duplicate name would
# then shadow the earlier set when the list is indexed by name). A batch can
# repeat a name itself: two session DataSets renamed to one name.
#' @keywords internal
#' @noRd
.mergeObservedDataSets <- function(
  accumulated,
  incoming,
  call = rlang::caller_env()
) {
  if (length(incoming) == 0) {
    return(accumulated)
  }
  .assertUniqueObservedDataNames(
    c(names(accumulated), names(incoming)),
    call = call
  )
  c(accumulated, incoming)
}

# Abort when a data-set name occurs more than once in `dataSetNames`, listing
# each repeated name once, in the order it first occurs.
#
# @keywords internal
# @noRd
.assertUniqueObservedDataNames <- function(
  dataSetNames,
  call = rlang::caller_env()
) {
  duplicates <- unique(dataSetNames[duplicated(dataSetNames, fromLast = TRUE)])
  if (length(duplicates) > 0) {
    cli::cli_abort(messages$observedDataNameCollision(duplicates), call = call)
  }
  invisible(dataSetNames)
}

#' Get the names of the observed data in a Project
#'
#' @description
#' Returns the names of the [`ospsuite::DataSet`] objects that
#' [loadObservedData()] returns for the same `sources`, in the same order. A
#' `DataCombined` refers to observed data by these names.
#'
#' Only the named sources are read, so a source you leave out cannot stop the
#' call, for example because its file is missing.
#'
#' The names inside a data file are remembered once it has been read, so asking
#' again for the same sources reads no file. Adding or replacing a source that
#' reads a file, removing a source, or changing the project's data folder makes
#' the next call read the files again; adding or replacing a `DataSet` keeps the
#' remembered names. A data file you change outside R keeps its remembered
#' names until it is read again, for example by [loadObservedData()], so until
#' then the two functions can differ for that file.
#'
#' @param project A `Project` object (see [loadProject()]).
#' @param sources Character vector of the ids of the observed-data sources to
#'   list, or `NULL` (default) to list every source. `character(0)` returns an
#'   empty character vector.
#' @returns A character vector of DataSet names: those of the `excel` and `pkml`
#'   sources in the order the project declares them, followed by those of the
#'   `DataSet`s added in this session with [addObservedDataSource()].
#'
#' @examples
#' \dontrun{
#' project <- loadProject("path/to/Project.json")
#' getObservedDataNames(project)
#' # Only the data sets of one source
#' getObservedDataNames(project, sources = "aciclovir_timevaluesdata")
#' }
#' @export
#' @family observedData
getObservedDataNames <- function(project, sources = NULL) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$getObservedDataNames(sources)
}

# Implementation behind `project$getObservedDataNames()` /
# `getObservedDataNames()`.
#
# Returns the names `.loadObservedData_impl()` would return for the same
# `sources`, in the same order, and aborts where it does, as long as no data
# file changed since its names were cached. The names of a file source are taken
# from the names cache, keyed by source id, once a lookup or a load has read
# them. A change to the observed-data sources or the data folder empties the
# cache; a file rewritten in place keeps its cached names until a load reads it
# again. The names of the session's DataSets are never cached: a DataSet can be
# renamed at any time, so its name is read from the DataSet itself.
#
# @keywords internal
# @noRd
.getObservedDataNames_impl <- function(self, private, sources = NULL, .call) {
  rlang::local_error_call(.call)
  observedData <- private$.getSection("observedDataSources") %||% list()
  sectionIds <- names(observedData) %||% character()
  selected <- .selectObservedDataSources(sources, sectionIds, call = .call)
  if (length(selected) == 0L) {
    return(character(0))
  }
  dataSetNames <- character(0)
  for (i in selected) {
    entry <- observedData[[i]]
    .validateObservedDataEntry(entry, i)
    sourceNames <- .observedDataFileSourceNames(
      self,
      private,
      sectionIds[[i]],
      entry,
      call = .call
    )
    if (is.null(sourceNames)) {
      next
    }
    dataSetNames <- c(dataSetNames, sourceNames)
    # Checked source by source, so a clash aborts before a later source is
    # read, as in a load.
    .assertUniqueObservedDataNames(dataSetNames, call = .call)
  }
  store <- private$.programmaticDataSets
  dataSetNames <- c(
    dataSetNames,
    vapply(
      store[intersect(names(store), sectionIds[selected])],
      \(ds) ds$name,
      character(1),
      USE.NAMES = FALSE
    )
  )
  .assertUniqueObservedDataNames(dataSetNames, call = .call)
  .warnUnresolvedProgrammatic(
    observedData[selected],
    names(private$.programmaticDataSets),
    .projectWarningKey(self),
    keySuffix = if (!is.null(sources)) "selected"
  )
  dataSetNames
}

# The data-set names of the file source `entry`, filed under `id`: taken from
# the names cache, or else read from its file and cached. A source that cannot
# be read aborts with its own error, attributed to `call`. `NULL` for a source
# that reads no file (a `programmatic` one).
#
# @keywords internal
# @noRd
.observedDataFileSourceNames <- function(
  self,
  private,
  id,
  entry,
  call = rlang::caller_env()
) {
  # The loaders attribute their errors to the frame that calls them.
  rlang::local_error_call(call)
  loader <- .observedDataFileLoader(entry$type)
  if (is.null(loader)) {
    return(NULL)
  }
  sourceNames <- private$.observedDataNamesCache[[id]]
  if (is.null(sourceNames)) {
    sourceNames <- names(loader(entry, self$paths$dataFolder)) %||%
      character(0)
    private$.observedDataNamesCache[[id]] <- sourceNames
  }
  sourceNames
}

# Public CRUD: observedDataSources ----

#' Add an observed-data source to a Project
#'
#' @description
#' Adds one observed-data source. `entry` is either an [`ospsuite::DataSet`]
#' object, or a list naming the file the data is read from:
#'
#' | `type` | required fields | optional fields |
#' | --- | --- | --- |
#' | `"excel"` | `file`, `importerConfiguration` | `sheets`, `id` |
#' | `"pkml"` | `file` | `id` |
#'
#' `file` and `importerConfiguration` are paths relative to the project's data
#' folder (`project$paths$dataFolder`). A file directly in that folder is
#' `"observed.xlsx"`, not `"Data/observed.xlsx"`; a file in a subfolder of it is
#' `"subfolder/observed.xlsx"`.
#'
#' `sheets` names the Excel sheets to import; the sheets listed in the importer
#' configuration are not used. Left out or empty, every sheet is imported, and
#' each one must then fit the importer configuration: a sheet that does not,
#' such as a sheet of notes, makes loading fail, so list the sheets instead.
#'
#' Every source has an id: the `id` argument, or the `id` field of a list
#' `entry`. Without either, the id is the `file` name without its extension, or
#' the name of the `DataSet` object. A `dataCombined` entry refers to the name
#' of a data set inside the source, not to this id.
#'
#' @details
#' [saveProject()] writes the source to its own file in the project's
#' definitions folder: `definitions/observed-data-sources/<id>.json` in the
#' default layout. This id is also what [removeObservedDataSource()] takes.
#'
#' With `overwrite = TRUE`, a source can only be replaced by one of the same
#' kind. A `DataSet` from your session cannot replace a source read from a
#' file, and the other way round. A `DataSet` in place of a file source would
#' leave that file in the data folder, no longer read, and a file source in
#' place of a `DataSet` would drop the `DataSet` you built in the session. To
#' switch kinds, remove the existing source with [removeObservedDataSource()]
#' first, then add the new one.
#'
#' A `DataSet` is stored as a `type = "programmatic"` source, and its data
#' stays in the R session until [saveProject()] writes it to `<id>.pkml` in the
#' data folder. Saving therefore needs a data folder. From then on it is a
#' `pkml` source with the same id.
#'
#' @param project A `Project` object.
#' @param entry An [`ospsuite::DataSet`], or a list with a `type` and that
#'   type's fields (see the table above).
#' @param id Character, the id of the new source. `NULL` (default) uses
#'   the `id` field of a list `entry`, or else takes the id from the source (see
#'   Description).
#' @param overwrite Logical. When `FALSE` (default), an id that already
#'   exists aborts. When `TRUE`, the source with that id is replaced, but only
#'   by one of the same kind (a `DataSet` by a `DataSet`, a list by a list); see
#'   Details.
#' @returns The `project` object, invisibly.
#' @examples
#' \dontrun{
#' project <- loadProject("path/to/Project.json")
#' # A PKML file in the data folder, filed under the id "laskin_iv".
#' addObservedDataSource(
#'   project,
#'   list(type = "pkml", file = "Laskin IV.pkml"),
#'   id = "laskin_iv"
#' )
#' # A DataSet built in R. Without an id, it takes the id "plasma_cohort_a"
#' # from its name.
#' dataSet <- ospsuite::DataSet$new(name = "Plasma cohort A")
#' addObservedDataSource(project, dataSet)
#' }
#' @export
#' @family observedData
addObservedDataSource <- function(
  project,
  entry,
  id = NULL,
  overwrite = FALSE
) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$addObservedDataSource(entry, id, overwrite)
}

# Implementation behind `project$addObservedDataSource()` / `addObservedDataSource()`.
# Reaches the runtime programmatic store and names cache through `private`.
#
# @keywords internal
# @noRd
.addObservedDataSource_impl <- function(
  self,
  private,
  entry,
  id = NULL,
  overwrite = FALSE,
  .call
) {
  rlang::local_error_call(.call)
  # Every other `add*` function takes the id second, so a call written that way
  # puts the id in `entry` and the source in `id`. Say to name `id` rather than
  # report a wrong-typed entry.
  if (is.character(entry) && (inherits(id, "DataSet") || is.list(id))) {
    cli::cli_abort(messages$observedDataIdPassedAsEntry())
  }
  # `inherits()` rather than `ospsuite.utils::isOfType()`, which is also TRUE
  # for a list of DataSets.
  isDataSet <- inherits(entry, "DataSet")
  if (!isDataSet) {
    if (!is.list(entry)) {
      cli::cli_abort(messages$observedDataEntryNotDataSetOrList())
    }
    if (is.null(entry$type)) {
      cli::cli_abort(messages$observedDataEntryMissingType())
    }
    validTypes <- c("excel", "pkml")
    if (!(entry$type %in% validTypes)) {
      cli::cli_abort(messages$observedDataInvalidEntryType(
        entry$type,
        validTypes
      ))
    }
    # Validate the full entry shape (per-type required fields), not just the
    # type, so an under-specified config entry is rejected at add time.
    .validateObservedDataEntry(
      entry,
      length(self$definitions$observedDataSources) + 1L,
      call = .call
    )
  }

  id <- .resolveObservedDataId(entry, id, isDataSet, call = .call)
  sources <- self$definitions$observedDataSources
  sectionIds <- names(sources) %||% character()
  .assertNoOverwriteClash(
    id,
    sectionIds,
    "observed-data source",
    overwrite,
    call = .call
  )
  idx <- match(id, sectionIds)
  replacing <- !is.na(idx)
  observedData <- private$.getSection("observedDataSources")

  if (isDataSet) {
    # Only a programmatic source can be replaced by a DataSet: a file source
    # replaced in place would leave its data file behind, unread.
    if (replacing && !identical(sources[[idx]]$type, "programmatic")) {
      cli::cli_abort(messages$observedDataNotReplaceableByDataSet(id))
    }
    name <- entry$name
    # Check the name against the data sets of the file sources and the
    # session's other DataSets. A file source whose names are not cached yet is
    # read now, and its names are cached. A source that cannot be read is
    # skipped rather than stopping the add, so a clash with a name inside it
    # aborts the next load instead (`.mergeObservedDataSets()`). The DataSet
    # this one replaces is left out by its id, so its name is free for its
    # replacement but stays taken when another DataSet has it too.
    namesCache <- private$.observedDataNamesCache
    namesCache <- c(
      namesCache,
      .readableObservedDataNames(
        observedData,
        setdiff(names(observedData), names(namesCache)),
        self$paths$dataFolder
      )
    )
    otherDataSets <- private$.programmaticDataSets
    otherDataSets[[id]] <- NULL
    knownNames <- .knownObservedDataNames(
      namesCache,
      otherDataSets,
      names(observedData)
    )
    if (name %in% knownNames) {
      cli::cli_abort(messages$observedDataSetNameExists(name))
    }
    # Saving writes `<id>.pkml` into the data folder, so a source already
    # reading its data from that file would lose it. The replaced source is
    # programmatic and reads no file.
    dataFolder <- self$paths$dataFolder
    savedFile <- paste0(id, ".pkml")
    sourceFiles <- .observedDataResolvedFiles(
      .observedDataSourceFiles(sources),
      dataFolder
    )
    readers <- names(sources)[
      sourceFiles %in% .observedDataResolvedFiles(savedFile, dataFolder)
    ]
    if (length(readers) > 0L) {
      cli::cli_abort(messages$observedDataAddFileCollision(savedFile, readers))
    }

    # Update the in-memory section and the runtime store together: under
    # explicit-save `.setSection()` does not touch disk.
    sentinel <- list(id = id, type = "programmatic")
    if (replacing) {
      observedData[[idx]] <- sentinel
    } else {
      observedData <- c(observedData, list(sentinel))
    }
    private$.setSection("observedDataSources", observedData)
    private$.programmaticDataSets[[id]] <- entry
    # The observedDataSources setter resets the names cache, so restore it after
    # the write: adding a DataSet changes no file source.
    private$.observedDataNamesCache <- namesCache
    return(invisible(self))
  }

  if (
    replacing &&
      (identical(sources[[idx]]$type, "programmatic") ||
        id %in% names(private$.programmaticDataSets))
  ) {
    # Replacing a programmatic sentinel in place would strand its `DataSet` in
    # the runtime store: nothing would write it at save and nothing would warn
    # that it vanished. The same holds for a source a failed save has already
    # rewritten as `pkml` while its DataSet is still held. Refuse, as the mirror
    # case (a `DataSet` replacing a file source) does.
    cli::cli_abort(messages$observedDataNotReplaceableByEntry(id))
  }
  # The data-set names inside a config source are known only by reading it, so
  # the observedDataSources setter empties the names cache, and the next lookup
  # reads every source.
  record <- unclass(entry)
  record$id <- id
  if (replacing) {
    observedData[[idx]] <- record
  } else {
    observedData <- c(observedData, list(record))
  }
  private$.setSection("observedDataSources", observedData)
  invisible(self)
}

# The id a source added with `addObservedDataSource()` is filed under. An id the
# user typed (the `id` argument, else the `id` field of a list entry) is
# canonicalized like every other definition id, with the standard warning when
# that changes it. Without one, the id is taken from the source (the `file`
# stem, or the DataSet name) and canonicalized silently, since the user typed
# none.
#
# @keywords internal
# @noRd
.resolveObservedDataId <- function(
  entry,
  id,
  isDataSet,
  call = rlang::caller_env()
) {
  typed <- id %||% (if (!isDataSet) entry[["id"]])
  if (!is.null(typed)) {
    .assertIdVector(typed, call = call)
    .assertNonEmptyString(typed, "id", call = call)
    return(.canonicalizeId(typed))
  }
  source <- if (isDataSet) entry$name else entry[["file"]]
  if (!.isNonEmptyString(source)) {
    cli::cli_abort(messages$observedDataNoIdSource(), call = call)
  }
  if (isDataSet) {
    .canonicalizeOneId(source)
  } else {
    .observedDataIdFromFile(source)
  }
}

#' Remove one or more observed-data sources from a Project
#'
#' Removes by the source's id. Accepts a
#' vector of ids and removes them all at once; [saveProject()] then deletes
#' their definition files.
#'
#' [createPlots()] or [runPI()] may fail if a referenced `DataSet` is removed.
#'
#' @param project A `Project` object.
#' @param id Character vector of ids of data source definitions.
#' @returns The `project` object, invisibly.
#' @export
#' @family observedData
removeObservedDataSource <- function(project, id) {
  ospsuite.utils::validateIsOfType(project, "Project")
  project$removeObservedDataSource(id)
}

# Implementation behind `project$removeObservedDataSource()` / `removeObservedDataSource()`.
#
# @keywords internal
# @noRd
.removeObservedDataSource_impl <- function(self, private, id, .call) {
  rlang::local_error_call(.call)
  .assertIdVector(id)
  id <- .canonicalizeId(id)
  observedData <- private$.getSection("observedDataSources")
  sectionIds <- names(observedData) %||% character()

  missingIds <- setdiff(id, sectionIds)
  if (length(missingIds) > 0L) {
    cli::cli_warn("Observed-data source {.val {missingIds}} not found; no-op.")
  }
  removedIds <- intersect(id, sectionIds)
  if (length(removedIds) == 0L) {
    return(invisible(self))
  }
  # Warn once per removed id that is still used. A `dataCombined` observed entry
  # and a PI output mapping name a data set, not a source, so each removed
  # source's data-set names are learned before the removal takes its DataSet out
  # of the session, and a file source is read only when some `dataCombined` or
  # PI task uses a data set at all.
  dcRefs <- .dataSetReferences(
    self$definitions$dataCombined,
    "observed",
    "dataSet"
  )
  piRefs <- .dataSetReferences(
    self$definitions$parameterIdentification,
    "outputMappings",
    "observedDataId"
  )
  if (length(dcRefs) > 0L || length(piRefs) > 0L) {
    for (removedId in removedIds) {
      .warnIfObservedDataReferenced(
        removedId,
        .observedDataSourceDataSetNames(
          observedData[[removedId]],
          match(removedId, sectionIds),
          private$.programmaticDataSets[[removedId]],
          self$paths$dataFolder
        ),
        dcRefs,
        piRefs
      )
    }
  }
  # A removed source takes its DataSet out of the session (the store is keyed by
  # source id). That includes a source a failed save has already rewritten as
  # `pkml` while its DataSet is still held.
  storedIds <- intersect(removedIds, names(private$.programmaticDataSets))
  observedData[removedIds] <- NULL
  private$.setSection("observedDataSources", observedData)
  for (storedId in storedIds) {
    private$.programmaticDataSets[[storedId]] <- NULL
  }
  invisible(self)
}

# Warn when a `dataCombined` observed entry or a PI output mapping still uses a
# data set of a removed source. Removal proceeds anyway, leaving the reference
# for createDataCombined() or runPI() to report, matching the
# .warnIfReferenced() convention of the other remove*() mutators.
#
# `dcRefs` and `piRefs` are `.dataSetReferences()` of the project, matched
# exactly against the source's `dataSetNames`, as createDataCombined() and
# runPI() look a data set up by its name. A name that a remaining source also
# provides is still reported: two sources providing one data-set name stop
# every load. `NULL` names (the source could not be read) check nothing, so a
# message says the uses were not checked.
#
# @keywords internal
# @noRd
.warnIfObservedDataReferenced <- function(id, dataSetNames, dcRefs, piRefs) {
  if (is.null(dataSetNames)) {
    cli::cli_inform(messages$observedDataRemovedNotChecked(id))
    return(invisible(NULL))
  }
  dcUsed <- dcRefs %in% dataSetNames
  if (any(dcUsed)) {
    cli::cli_warn(messages$observedDataRemovedUsedByDataCombined(
      id,
      unique(unname(dcRefs[dcUsed])),
      unique(names(dcRefs)[dcUsed])
    ))
  }
  piUsed <- piRefs %in% dataSetNames
  if (any(piUsed)) {
    cli::cli_warn(messages$observedDataRemovedUsedByPITasks(
      id,
      unique(unname(piRefs[piUsed])),
      unique(names(piRefs)[piUsed])
    ))
  }
  invisible(NULL)
}

# The data-set names that the definitions of one section reference, each named
# by the id of the definition holding it. `listField` is the field listing a
# definition's entries (a `dataCombined`'s `observed`, a PI task's
# `outputMappings`), `refField` the entry field naming the data set.
#
# @keywords internal
# @noRd
.dataSetReferences <- function(definitions, listField, refField) {
  definitions <- .unwrapDefinitionList(definitions) %||% list()
  refs <- character()
  for (defId in names(definitions)) {
    for (item in definitions[[defId]][[listField]] %||% list()) {
      ref <- as.character(item[[refField]])
      refs <- c(refs, stats::setNames(ref, rep(defId, length(ref))))
    }
  }
  refs
}

# The names of the data sets an observed-data source provides, or `NULL` when
# they cannot be learned. A DataSet held in the session under the source's id
# gives its current name, whatever the entry's type: a source a failed save has
# already rewritten as `pkml` still holds it. Otherwise a file source is read,
# and one that cannot be read (a missing file, for example) gives `NULL`, as in
# `.observedDataNamesForCrossReference()`, while a file holding no data set gives
# `character(0)`. A `programmatic` entry without its DataSet has no names to
# give. `entryIndex` is the position of `entry` in the section.
#
# @keywords internal
# @noRd
.observedDataSourceDataSetNames <- function(
  entry,
  entryIndex,
  dataSet,
  dataFolder
) {
  if (!is.null(dataSet)) {
    return(dataSet$name)
  }
  .readableFileSourceNames(entry, dataFolder, entryIndex)
}

# Internal helpers ----

# The data-set names a cross-reference can resolve against, or `NULL` when the
# project cannot be asked.
#
# A declaration's id names the declaration; what a parameter-identification
# output mapping references is the name of a data set INSIDE the source, which
# only the source knows, so answering means loading it. Reading an Excel or PKML
# source is the same kind of filesystem access the section validators already
# do. A load that fails returns `NULL`, since an unreadable source is the
# observedDataSources section's own finding rather than a dangling reference. `NULL`
# therefore means "unresolved", not "nothing defined".
#
# @keywords internal
# @noRd
.observedDataNamesForCrossReference <- function(project) {
  declarations <- project$definitions$observedDataSources %||% list()
  if (length(declarations) == 0L) {
    return(character(0))
  }
  tryCatch(
    suppressMessages(suppressWarnings(project$getObservedDataNames())),
    error = function(cnd) NULL
  )
}

# The id an observed-data source takes from its data file: the basename without
# its extension, canonicalized without a warning, since the user typed no id.
#
# @keywords internal
# @noRd
.observedDataIdFromFile <- function(file) {
  .canonicalizeOneId(tools::file_path_sans_ext(basename(file)))
}

# The `file` of every entry in the section as written (relative to the data
# folder, or absolute), `NA` for one that names none (a programmatic entry).
#
# @keywords internal
# @noRd
.observedDataSourceFiles <- function(observedData) {
  vapply(
    observedData %||% list(),
    \(e) if (.isNonEmptyString(e[["file"]])) e[["file"]] else NA_character_,
    character(1)
  )
}

# Where each of `files` (paths relative to the data folder, or absolute) lies,
# for comparing two names of one file: resolved against the data folder on the
# text alone (`.` and `..` removed, nothing on disk read) and lowercased,
# because Windows and macOS treat names differing only in case as one file.
# `NA` stays `NA`. A path that escapes the data folder resolves like any other
# instead of aborting: it is only compared here, and the load reports it.
# Without a data folder, relative paths resolve against the working directory,
# which keeps them comparable with each other.
#
# @keywords internal
# @noRd
.observedDataResolvedFiles <- function(files, dataFolder) {
  absRoot <- as.character(fs::path_abs(dataFolder %||% "."))
  vapply(
    files,
    function(file) {
      if (is.na(file)) {
        return(NA_character_)
      }
      tolower(.absoluteAgainstRoot(file, absRoot))
    },
    character(1),
    USE.NAMES = FALSE
  )
}

.validateObservedDataEntry <- function(
  entry,
  entryIndex,
  call = rlang::caller_env()
) {
  validTypes <- .observedDataValidTypes
  if (is.null(entry$type) || !(entry$type %in% validTypes)) {
    cli::cli_abort(
      messages$observedDataInvalidEntryType(
        entry$type %||% "<unset>",
        validTypes
      ),
      call = call
    )
  }
  # Same required-field spec and same "missing" rule as the project validator
  # (`.validateObservedData`), so an entry rejected there is rejected here too
  # rather than passing add/load and failing later under `validateProject()`.
  #
  # Every missing field is reported at once. Aborting on the first one made an
  # under-specified entry take one call per field to discover, although the
  # required set for each type is fixed and documented.
  required <- .observedDataRequiredFields(entry$type)
  missingFields <- required[vapply(
    required,
    function(field) .observedDataFieldMissing(entry, field),
    logical(1)
  )]
  if (length(missingFields) > 0L) {
    cli::cli_abort(
      messages$observedDataMissingFields(entryIndex, entry$type, missingFields),
      call = call
    )
  }
  invisible(TRUE)
}

.resolveDataPath <- function(file, dataFolder, fieldName = "file") {
  if (is.null(dataFolder)) {
    cli::cli_abort(messages$observedDataDataFolderNotDeclared(file))
  }
  # Reject a path that escapes the data folder before checking existence, so a
  # traversal attempt aborts clearly instead of as a misleading "not found".
  filePath <- .resolveProjectPath(file, dataFolder, fieldName)
  if (!file.exists(filePath)) {
    cli::cli_abort(messages$observedDataFileNotFound(filePath))
  }
  filePath
}

.loadObservedExcel <- function(entry, dataFolder, call = rlang::caller_env()) {
  filePath <- .resolveDataPath(entry$file, dataFolder, "file")
  importerPath <- .resolveDataPath(
    entry$importerConfiguration,
    dataFolder,
    "importerConfiguration"
  )
  importerConfig <- ospsuite::loadDataImporterConfiguration(
    configurationFilePath = importerPath
  )
  # The sheets come from the declaration only, never from the importer
  # configuration: with the configuration's own list cleared, a missing or empty
  # `sheets` makes ospsuite load every sheet of the workbook.
  importerConfig$sheets <- NULL
  sheets <- unlist(entry$sheets)
  loadSheets <- function() {
    ospsuite::loadDataSetsFromExcel(
      xlsFilePath = filePath,
      importerConfigurationOrPath = importerConfig,
      sheets = sheets
    )
  }
  if (length(sheets) > 0L) {
    return(loadSheets())
  }
  # Loading every sheet fails as a whole when one sheet does not fit the
  # importer configuration, and the ospsuite error names neither the source nor
  # the way out. Keep it as the cause: it names the sheet.
  tryCatch(
    loadSheets(),
    error = function(e) {
      cli::cli_abort(
        messages$observedDataExcelAllSheetsNotLoaded(entry$id, entry$file),
        parent = e,
        call = call
      )
    }
  )
}

.loadObservedPkml <- function(entry, dataFolder) {
  filePath <- .resolveDataPath(entry$file, dataFolder)
  ds <- ospsuite::loadDataSetFromPKML(filePath = filePath)
  stats::setNames(list(ds), ds$name)
}

# The data-set names inside the `excel` and `pkml` sources `ids` of the section
# `observedData` that can be read now, as a list named by source id, for the
# name check when a DataSet is added. A source that cannot be read is left out:
# the add must not stop on it, and the next load reports it.
#
# @keywords internal
# @noRd
.readableObservedDataNames <- function(observedData, ids, dataFolder) {
  readable <- list()
  for (id in ids) {
    sourceNames <- .readableFileSourceNames(
      observedData[[id]],
      dataFolder,
      match(id, names(observedData))
    )
    if (!is.null(sourceNames)) {
      readable[[id]] <- sourceNames
    }
  }
  readable
}

# The data-set names inside the file source `entry`, at position `entryIndex` of
# the section, or `NULL` when it reads no file or cannot be read (a missing
# file, for example). The read's warnings and messages are dropped: a caller
# that must not stop on a broken source leaves the report to the next load.
#
# @keywords internal
# @noRd
.readableFileSourceNames <- function(entry, dataFolder, entryIndex) {
  read <- .readFileSourceTolerantly(entry, dataFolder, entryIndex)
  if (is.null(read) || !is.null(read$error)) {
    return(NULL)
  }
  names(read$dataSets) %||% character(0)
}

# Read the file source `entry` without letting it stop or speak to the caller.
# Returns `NULL` for a source that reads no file (a `programmatic` one), else a
# list of `dataSets` (the DataSets read, `NULL` when the read failed), `error`
# (the condition the read aborted with, or `NULL`) and `conditions` (the
# warnings and messages the read signalled, held back so that the caller can
# pass them on only when it uses the data). The definition is checked first,
# and a malformed one (an unknown type, a missing field) counts as a failed
# read; `entryIndex`, the position of `entry` in the section, names it in that
# error.
#
# @keywords internal
# @noRd
.readFileSourceTolerantly <- function(entry, dataFolder, entryIndex) {
  if (identical(entry$type, "programmatic")) {
    return(NULL)
  }
  conditions <- list()
  keep <- function(cnd) {
    conditions[[length(conditions) + 1L]] <<- cnd
    rlang::cnd_muffle(cnd)
  }
  result <- tryCatch(
    withCallingHandlers(
      {
        .validateObservedDataEntry(entry, entryIndex)
        loader <- .observedDataFileLoader(entry$type)
        list(dataSets = loader(entry, dataFolder), error = NULL)
      },
      warning = keep,
      message = keep
    ),
    error = function(cnd) list(dataSets = NULL, error = cnd)
  )
  result$conditions <- conditions
  result
}

# Persist every session-added programmatic DataSet to a PKML file next to the
# project, so it survives a reload. Called from the save path before the tree is
# written: for each `programmatic` entry whose DataSet is in the runtime store,
# write `<dataFolder>/<id>.pkml` and rewrite the section entry to a `pkml` source
# reading that file, under the same id. A programmatic entry
# with no DataSet in the store (an orphan sentinel read from disk) is left
# untouched.
#
# Returns the character vector of persisted source ids; the caller drops these
# from the runtime store only after the whole save commits, so an abort partway
# through the tree write leaves the DataSet recoverable (worst case is an orphan
# PKML file, never lost data).
#
# Its errors are attributed to `call`, so a save that aborts here reads as
# `Error in saveProject()`.
#
# @keywords internal
# @noRd
.persistProgrammaticObservedData <- function(
  self,
  private,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  observedData <- private$.getSection("observedDataSources")
  sectionIds <- names(observedData) %||% character()
  toPersist <- which(
    vapply(
      observedData,
      \(e) identical(e$type, "programmatic"),
      logical(1)
    ) &
      sectionIds %in% names(private$.programmaticDataSets)
  )
  if (length(toPersist) == 0) {
    return(character(0))
  }

  persistedIds <- unname(sectionIds[toPersist])
  dataFolder <- self$paths$dataFolder
  if (is.null(dataFolder)) {
    cli::cli_abort(messages$observedDataPersistNoDataFolder(persistedIds[[1]]))
  }

  # Rewrite the whole section in memory and validate it clean BEFORE writing any
  # PKML file, so a save that aborts (an id that is not canonical, or a data
  # file another source reads) never overwrites an existing file: every write
  # below is known to land on a fresh, collision-free path. This upholds the all-or-nothing save contract for the on-disk data
  # files, not just the definition tree.
  fileNames <- paste0(persistedIds, ".pkml")
  for (i in seq_along(toPersist)) {
    observedData[[toPersist[[i]]]] <- list(
      id = persistedIds[[i]],
      type = "pkml",
      file = fileNames[[i]]
    )
  }
  # No write may land on a file another source reads its data from (whatever
  # that source's id). The paths are compared as `.observedDataResolvedFiles()`
  # resolves them: on the text alone, ignoring case. Two names for one file
  # through a symbolic or hard link are not detected.
  targetFiles <- .observedDataResolvedFiles(fileNames, dataFolder)
  otherFiles <- .observedDataResolvedFiles(
    .observedDataSourceFiles(observedData[-toPersist]),
    dataFolder
  )
  clashingFiles <- fileNames[targetFiles %in% otherFiles]
  if (length(clashingFiles) > 0) {
    cli::cli_abort(messages$observedDataPersistFileCollision(clashingFiles))
  }
  # The serializer's check, run up front: every id is canonical.
  .serializeObservedDataSet(observedData)

  # Materialize the folder (a from-scratch project may declare one that has no
  # directory on disk yet), then write each PKML now that the batch is safe.
  if (!dir.exists(dataFolder)) {
    dir.create(dataFolder, recursive = TRUE, showWarnings = FALSE)
  }
  for (i in seq_along(toPersist)) {
    filePath <- .resolveProjectPath(fileNames[[i]], dataFolder, "file")
    ospsuite::saveDataSetToPKML(
      private$.programmaticDataSets[[persistedIds[[i]]]],
      filePath
    )
  }

  private$.setSection("observedDataSources", observedData)
  # `.setSection("observedDataSources", ...)` already reset the names cache; the entries
  # still resolve to the same DataSet names (now from PKML), so a rebuild on the
  # next read is correct. The runtime-store entries stay until the whole save
  # commits (dropped by the caller after the tree write succeeds), so a save that
  # aborts mid-tree-write leaves the DataSet recoverable rather than lost.
  persistedIds
}
