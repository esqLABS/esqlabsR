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
# The source types are:
#   - excel  : ospsuite::loadDataSetsFromExcel via importer config
#   - pkml   : ospsuite::loadDataSetFromPKML
#
# A DataSet added with addObservedDataSource(project, <DataSet>) is a pending
# `pkml` source: its entry is `{id, type: "pkml", file: "<id>.pkml"}` from the
# add on, and a copy of the DataSet is staged in a temporary PKML file, held on
# the Project's private slot `.pendingObservedData` (source id -> staged path).
# Every read of a pending source reads the staged file, so each load returns
# new DataSet objects and a change to one never reaches the project.
# saveProject() copies the staged file to `<dataFolder>/<id>.pkml` and drops
# the staged copy once the whole save has succeeded; the entry never changes.
# `.pendingObservedDataPath()` is the one place that says whether a source is
# pending.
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

#' @param pendingIds Ids of the pending sources: `DataSet`s added in this
#'   session whose files `saveProject()` has not written yet.
#' @keywords internal
#' @noRd
.observedDataSourcesValidatorAdapter <- function(
  project,
  pendingIds = character()
) {
  .validateObservedData(
    project$definitions$observedDataSources,
    project$paths$dataFolder,
    pendingIds = pendingIds
  )
}

# The staged PKML file of a pending source, or `NULL` when the source with that
# id reads its data from the project's files. `pending` is the Project's
# `.pendingObservedData` (source id -> staged path).
#
# @keywords internal
# @noRd
.pendingObservedDataPath <- function(id, pending) {
  if (!.isNonEmptyString(id)) {
    return(NULL)
  }
  pending[[id]]
}

# Write a copy of `dataSet` to a temporary PKML file and return its path. The
# copy is what the project keeps: a `DataSet` cannot be cloned in R (its data
# is in a .NET object), and a PKML file is also exactly what `saveProject()`
# writes.
#
# @keywords internal
# @noRd
.stageDataSet <- function(dataSet) {
  path <- tempfile(pattern = "observed-data-", fileext = ".pkml")
  ospsuite::saveDataSetToPKML(dataSet, path)
  path
}

# The staged copy of a pending source is a temporary file, which the operating
# system can delete when the R session stays open for days. Say so, instead of
# a file error from ospsuite.
#
# @keywords internal
# @noRd
.assertStagedCopyExists <- function(
  id,
  stagedPath,
  call = rlang::caller_env()
) {
  if (!file.exists(stagedPath)) {
    cli::cli_abort(messages$observedDataStagedCopyMissing(id), call = call)
  }
  invisible(TRUE)
}

# Load one source: a pending source from its staged file, any other from the
# file its entry declares. Errors are attributed to `call`.
#
# @keywords internal
# @noRd
.loadObservedSource <- function(
  entry,
  dataFolder,
  stagedPath = NULL,
  call = rlang::caller_env()
) {
  if (!is.null(stagedPath)) {
    .assertStagedCopyExists(entry$id, stagedPath, call = call)
    ds <- ospsuite::loadDataSetFromPKML(filePath = stagedPath)
    return(stats::setNames(list(ds), ds$name))
  }
  switch(
    entry$type,
    "excel" = .loadObservedExcel(entry, dataFolder, call = call),
    "pkml" = .loadObservedPkml(entry, dataFolder)
  )
}

# Single source of truth for observed-data source shape, shared by both
# validation entry points (`.validateObservedData`, the project validator
# adapter, and `.validateObservedDataEntry`, the load/add-time guard) so they
# can never disagree about which fields a source type requires.
#
# An Excel source needs its workbook and importer configuration; its `sheets`
# (the sheet names to import) are optional, since a missing or empty list loads
# every sheet. A `pkml` source is a single file. A `DataSet` added in the
# session is a `pkml` source too (see the header of this file).
#
# @keywords internal
# @noRd
.observedDataValidTypes <- c("excel", "pkml")

.observedDataRequiredFields <- function(type) {
  switch(
    type,
    "excel" = c("file", "importerConfiguration"),
    "pkml" = "file",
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
#' Per-entry checks: `type` is set and is one of `excel`, `pkml`;
#' per-type required fields are present;
#' referenced files exist on disk (warnings only — missing files do
#' not block parsing). The file of a pending source (a `DataSet` added in this
#' session) is written only on save, so its absence is not reported.
#'
#' @param observedData List from `observedDataSources` definitions.
#' @param dataFolder Resolved absolute path to the project's data
#'   folder, or `NULL` when unset.
#' @param pendingIds Ids of the pending sources.
#' @return validationResult.
#' @keywords internal
#' @noRd
.validateObservedData <- function(
  observedData,
  dataFolder,
  pendingIds = character()
) {
  result <- validationResult$new()

  if (is.null(observedData) || length(observedData) == 0) {
    result$addWarning("Data", "No observed-data sources defined")
    return(result)
  }

  validTypes <- .observedDataValidTypes

  for (i in seq_along(observedData)) {
    entry <- observedData[[i]]
    entryLabel <- paste0("Observed-data source ", i)
    isPending <- isTRUE(entry$id %in% pendingIds)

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
          if (!isPending && !file.exists(filePath)) {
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
#' @param project A `Project` object (see [loadProject()]).
#' @param sources Character vector of the ids of the observed-data sources to
#'   load, or `NULL` (default) to load every source. `character(0)` returns an empty list.
#' @returns A named list of [`ospsuite::DataSet`] objects, in the order the
#'   project declares their sources. Empty list when the project has no
#'   observed-data sources, or `sources` is `character(0)`.
#'
#' @section Error type of Excel data:
#'   The importer configuration of an `excel` source gives one error type to
#'   every data set it loads. To set it per data set, fill an `Error type`
#'   column in the workbook with `ASD` (arithmetic standard deviation) or `GSD`
#'   (geometric standard deviation), in any letter case. An empty cell keeps
#'   the error type of the importer configuration. All rows of one data set
#'   need exactly the same text.
#'
#'   The loading stops with an error that names the data sets when a cell
#'   holds anything other than `ASD`, `GSD`, or nothing; when the rows of one
#'   data set differ; when a data set is `ASD` but the importer configuration
#'   itself is geometric; when the rows of a `GSD` data set use more than one
#'   unit for their errors (the `Measurement unit` column in the example
#'   project); and when only some of the loaded sheets have the column, or a
#'   header is spelled differently, such as `Error Type`. When the source lists
#'   no `sheets`, so every sheet is loaded, a sheet without the column is
#'   reported as a sheet that does not fit the importer configuration.
#'
#'   The column is read when the importer configuration lists it, as the one
#'   created by `initProject(type = "example")` does. A workbook without the
#'   column then loads with the error type of the configuration, and the data
#'   set names are the same as before the `Error type` line was added.
#'
#'   The `Error` values of an `ASD` data set are in the unit the importer
#'   configuration gives them (the `Measurement unit` column in the example
#'   project). A geometric standard deviation is a factor without a unit, so
#'   the `Error` values of a `GSD` data set are used as written, a value below
#'   1 or an empty `Error` cell counts as missing, and all rows of the data set
#'   must use one unit.
#'
#'   See `vignette("how-to-use-observed-data")` for the line to add to an
#'   importer configuration that does not list the column.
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
# Reaches the pending store and the names cache through its own `private`
# (handed in by the method), not through an accessor.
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
  dataFolder <- self$paths$dataFolder
  for (i in selected) {
    entry <- observedData[[i]]
    .validateObservedDataEntry(entry, i)
    stagedPath <- .pendingObservedDataPath(
      sectionIds[[i]],
      private$.pendingObservedData
    )
    # Taken before the read, so a file that changes during the read fails the
    # next check instead of passing it with the names of its older content.
    checksums <- .observedDataSourceChecksums(entry, dataFolder, stagedPath)
    dataSets <- .loadObservedSource(entry, dataFolder, stagedPath)
    # What a source provides does not depend on the other sources, so its names
    # are kept even when they clash with another source's below.
    private$.observedDataNamesCache[[sectionIds[[i]]]] <-
      .observedDataNamesRecord(names(dataSets), checksums)
    allDataSets <- .mergeObservedDataSets(allDataSets, dataSets)
  }
  allDataSets
}

# Implementation behind `project$loadObservedDataSets()`: the observed data sets
# named `dataSetNames`, read from only the sources that can provide them. Used
# by `createDataCombined()` and `runPI()`, so a source whose data a figure or a
# parameter-identification task does not use cannot stop it.
#
# A source whose names are cached, with its files unchanged since, is skipped
# when none of them is referenced; every other source is read, tolerantly: a
# source that cannot be read is set aside, and its warnings and messages reach
# the user only when its data is used. A pending source is read from its staged
# copy, as in a load.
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

  # The referenced DataSets of each source, by its position in the section, so
  # the result keeps the order the project declares them in.
  found <- vector("list", length(observedData))
  failed <- list()
  stagedPaths <- lapply(
    sectionIds,
    .pendingObservedDataPath,
    pending = private$.pendingObservedData
  )
  # Taken before any read, as in a load.
  checksums <- lapply(seq_along(observedData), function(i) {
    .observedDataSourceChecksums(
      observedData[[i]],
      dataFolder,
      stagedPaths[[i]]
    )
  })
  for (i in seq_along(observedData)) {
    cachedNames <- .rememberedObservedDataNames(
      private$.observedDataNamesCache,
      sectionIds[[i]],
      checksums[[i]]
    )
    if (!is.null(cachedNames) && !any(cachedNames %in% referenced)) {
      next
    }
    read <- .readFileSourceTolerantly(
      observedData[[i]],
      dataFolder,
      stagedPaths[[i]],
      i
    )
    # A source that cannot be read is not cached, so it is read on every call.
    if (!is.null(read$error)) {
      failed[[sectionIds[[i]]]] <- read$error
      next
    }
    private$.observedDataNamesCache[[sectionIds[[i]]]] <-
      .observedDataNamesRecord(names(read$dataSets), checksums[[i]])
    used <- names(read$dataSets) %in% referenced
    if (any(used)) {
      .resignalConditions(read$conditions)
    }
    found[i] <- list(read$dataSets[used])
  }

  unresolved <- setdiff(referenced, unlist(lapply(found, names)))
  if (length(unresolved) > 0L && length(failed) > 0L) {
    failedIds <- intersect(sectionIds, names(failed))
    cli::cli_abort(
      messages$observedDataSetsInUnreadableSources(unresolved, failedIds),
      parent = failed[[failedIds[[1]]]]
    )
  }

  dataSets <- list()
  for (sourceDataSets in found) {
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

# Merge a batch of loaded DataSets into the accumulator, aborting on a name
# collision instead of letting `c()` silently keep both (a duplicate name would
# then shadow the earlier set when the list is indexed by name).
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
#' [loadObservedData()] would return.
#'
#' @param project A `Project` object (see [loadProject()]).
#' @param sources Character vector of the ids of the observed-data sources to
#'   list, or `NULL` (default) to list every source. `character(0)` returns an
#'   empty character vector.
#' @returns A character vector of DataSet names, in the order the project
#'   declares their sources.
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
# `sources`, in the same order, and aborts where it does. Once a lookup or a
# load has read a source, its names are kept in the names cache, keyed by source
# id, with an MD5 checksum of every file they were read from. They are used
# only while each of those files still has its checksum, so a file changed,
# replaced or deleted outside R is read again. A change to the observed-data
# sources or the data folder empties the cache, except that adding a `DataSet`
# keeps the names of the other sources.
#
# @keywords internal
# @noRd
.getObservedDataNames_impl <- function(self, private, sources = NULL, .call) {
  rlang::local_error_call(.call)
  observedData <- private$.getSection("observedDataSources") %||% list()
  sectionIds <- names(observedData) %||% character()
  selected <- .selectObservedDataSources(sources, sectionIds, call = .call)
  dataSetNames <- character(0)
  for (i in selected) {
    entry <- observedData[[i]]
    .validateObservedDataEntry(entry, i)
    dataSetNames <- c(
      dataSetNames,
      .observedDataCachedNames(self, private, sectionIds[[i]], entry, .call)
    )
    # Checked source by source, so a clash aborts before a later source is
    # read, as in a load.
    .assertUniqueObservedDataNames(dataSetNames, call = .call)
  }
  dataSetNames
}

# The data-set names of the source `entry`, filed under `id`: taken from the
# names cache while its files are unchanged, or else read from the source and
# cached. A pending source is read from its staged copy. A source that cannot be
# read aborts with its own error, attributed to `call`.
#
# @keywords internal
# @noRd
.observedDataCachedNames <- function(
  self,
  private,
  id,
  entry,
  call = rlang::caller_env()
) {
  # The loaders attribute their errors to the frame that calls them.
  rlang::local_error_call(call)
  dataFolder <- self$paths$dataFolder
  stagedPath <- .pendingObservedDataPath(id, private$.pendingObservedData)
  checksums <- .observedDataSourceChecksums(entry, dataFolder, stagedPath)
  sourceNames <- .rememberedObservedDataNames(
    private$.observedDataNamesCache,
    id,
    checksums
  )
  if (is.null(sourceNames)) {
    dataSets <- .loadObservedSource(entry, dataFolder, stagedPath, call = call)
    sourceNames <- names(dataSets) %||% character(0)
    private$.observedDataNamesCache[[id]] <- .observedDataNamesRecord(
      sourceNames,
      checksums
    )
  }
  sourceNames
}

# An entry of the names cache: the data-set names of one source and the
# checksums of the files they were read from (`.observedDataSourceChecksums()`,
# taken before the read).
#
# @keywords internal
# @noRd
.observedDataNamesRecord <- function(dataSetNames, checksums) {
  list(names = as.character(dataSetNames), checksums = checksums)
}

# The data-set names the names cache `namesCache` holds for the source `id`, or
# `NULL` when it holds none or a file they were read from has changed since:
# `checksums` are those of the source's files now. Checksums that could not be
# taken (`NULL`) match nothing, so the source is read and reports its files.
#
# @keywords internal
# @noRd
.rememberedObservedDataNames <- function(namesCache, id, checksums) {
  record <- namesCache[[id]]
  if (
    is.null(record) ||
      is.null(checksums) ||
      !identical(record$checksums, checksums)
  ) {
    return(NULL)
  }
  record$names
}

# The MD5 checksum of every file the source `entry` is read from, named by the
# file's absolute path: the staged copy of a pending source (`stagedPath`),
# else the source's file and, for an Excel source, its importer configuration.
# The paths make a source read from another data folder differ too. `NULL` when
# a file cannot be named or read, which leaves reporting it to the read.
#
# @keywords internal
# @noRd
.observedDataSourceChecksums <- function(entry, dataFolder, stagedPath = NULL) {
  if (!is.null(stagedPath)) {
    paths <- stagedPath
  } else {
    files <- list(entry$file)
    if (identical(entry$type, "excel")) {
      files <- c(files, list(entry$importerConfiguration))
    }
    if (is.null(dataFolder) || !all(vapply(files, .isNonEmptyString, TRUE))) {
      return(NULL)
    }
    absRoot <- as.character(fs::path_abs(dataFolder))
    paths <- vapply(files, .absoluteAgainstRoot, "", absRoot = absRoot)
  }
  checksums <- tools::md5sum(paths)
  if (anyNA(checksums)) {
    return(NULL)
  }
  checksums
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
#' folder (`project$paths$dataFolder`).
#'
#' `sheets` names the Excel sheets to import; the sheets listed in the importer
#' configuration are not used. Left out or empty, every sheet is imported.
#'
#' Every source has an id: the `id` argument, or the `id` field of a list
#' `entry`. Without either, the id is the `file` name without its extension, or
#' the name of the `DataSet` object.
#'
#' @details
#' [saveProject()] writes the source to its own file in the project's
#' definitions folder: `definitions/observed-data-sources/<id>.json` in the
#' default layout.
#'
#' A `DataSet` becomes a `pkml` source: its entry is
#' `list(id = <id>, type = "pkml", file = "<id>.pkml")`, and [saveProject()]
#' saves the `DataSet` as a `pkml` in the data folder.
#'
#'
#' @param project A `Project` object.
#' @param entry An [`ospsuite::DataSet`], or a list with a `type` and that
#'   type's fields (see the table above).
#' @param id Character, the id of the new source. `NULL` (default) uses
#'   the `id` field of a list `entry`, or else takes the id from the source (see
#'   Description).
#' @param overwrite Logical. When `FALSE` (default), an id that already
#'   exists aborts. When `TRUE`, the source with that id is replaced.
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
# Reaches the pending store and names cache through `private`.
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
    if (!(entry$type %in% .observedDataValidTypes)) {
      cli::cli_abort(messages$observedDataInvalidEntryType(
        entry$type,
        .observedDataValidTypes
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
  # The sources this add leaves in place: all but the one it replaces.
  otherSources <- if (replacing) sources[-idx] else sources

  if (isDataSet) {
    .addPendingDataSet(self, private, entry, id, idx, otherSources)
    return(invisible(self))
  }

  # A config entry must not read the file a pending source is saved to: saving
  # would write the pending DataSet over it.
  dataFolder <- self$paths$dataFolder
  pending <- private$.pendingObservedData
  pendingIds <- intersect(names(otherSources), names(pending))
  if (.isNonEmptyString(entry[["file"]]) && length(pendingIds) > 0L) {
    pendingFiles <- .observedDataSourceFiles(otherSources[pendingIds])
    clashing <- pendingIds[
      .observedDataResolvedFiles(pendingFiles, dataFolder) %in%
        .observedDataResolvedFiles(entry[["file"]], dataFolder)
    ]
    if (length(clashing) > 0L) {
      cli::cli_abort(messages$observedDataEntryFileCollision(
        entry[["file"]],
        clashing
      ))
    }
  }
  # The data-set names inside a config source are known only by reading it, so
  # the observedDataSources setter empties the names cache, and the next lookup
  # reads every source.
  record <- unclass(entry)
  record$id <- id
  observedData <- private$.getSection("observedDataSources")
  if (replacing) {
    observedData[[idx]] <- record
  } else {
    observedData <- c(observedData, list(record))
  }
  private$.setSection("observedDataSources", observedData)
  # A config entry replacing a pending source drops its staged copy.
  stagedPath <- .pendingObservedDataPath(id, pending)
  if (!is.null(stagedPath)) {
    private$.pendingObservedData[[id]] <- NULL
    unlink(stagedPath)
  }
  invisible(self)
}

# Add a `DataSet` as a pending `pkml` source: the entry
# `{id, type: "pkml", file: "<id>.pkml"}` goes into the section and a copy of
# the DataSet is staged in a temporary PKML file, which `saveProject()` copies
# to `<dataFolder>/<id>.pkml`. `idx` is the position of the source this add
# replaces (`NA` for a new one), `otherSources` the sources it leaves in place.
# Every check runs before the section changes, so an abort changes nothing.
#
# @keywords internal
# @noRd
.addPendingDataSet <- function(
  self,
  private,
  dataSet,
  id,
  idx,
  otherSources,
  call = rlang::caller_env()
) {
  replacing <- !is.na(idx)
  dataFolder <- self$paths$dataFolder
  pending <- private$.pendingObservedData
  oldStagedPath <- .pendingObservedDataPath(id, pending)
  if (is.null(dataFolder)) {
    cli::cli_abort(messages$observedDataAddNoDataFolder(id), call = call)
  }
  savedFile <- paste0(id, ".pkml")
  if (replacing) {
    replaced <- self$definitions$observedDataSources[[idx]]
    canReplace <- .dataSetCanReplace(
      replaced,
      id,
      dataFolder,
      isPending = !is.null(oldStagedPath)
    )
    if (!canReplace) {
      cli::cli_abort(
        messages$observedDataNotReplaceableByDataSet(id),
        call = call
      )
    }
  }

  # The name must be free among the data sets of the sources this add leaves in
  # place. Their names are taken from the names cache while their files are
  # unchanged, and any other source is read now. A source that cannot be read
  # is skipped rather than stopping the add, so a clash with a name inside it
  # aborts the next load instead (`.mergeObservedDataSets()`).
  namesCache <- .readableObservedDataNames(
    otherSources,
    dataFolder,
    pending,
    private$.observedDataNamesCache
  )
  otherNames <- unlist(lapply(namesCache, `[[`, "names"), use.names = FALSE)
  if (dataSet$name %in% otherNames) {
    cli::cli_abort(
      messages$observedDataSetNameExists(dataSet$name),
      call = call
    )
  }

  # Saving writes `<id>.pkml` into the data folder, so no source left in place
  # may read its data from that file.
  readers <- names(otherSources)[
    .observedDataResolvedFiles(
      .observedDataSourceFiles(otherSources),
      dataFolder
    ) %in%
      .observedDataResolvedFiles(savedFile, dataFolder)
  ]
  if (length(readers) > 0L) {
    cli::cli_abort(
      messages$observedDataAddFileCollision(savedFile, readers),
      call = call
    )
  }

  stagedPath <- .stageDataSet(dataSet)
  record <- list(id = id, type = "pkml", file = savedFile)
  observedData <- private$.getSection("observedDataSources")
  if (replacing) {
    observedData[[idx]] <- record
  } else {
    observedData <- c(observedData, list(record))
  }
  private$.setSection("observedDataSources", observedData)
  private$.pendingObservedData[[id]] <- stagedPath
  if (!is.null(oldStagedPath)) {
    unlink(oldStagedPath)
  }
  # The observedDataSources setter empties the names cache, so restore it: the
  # sources left in place still provide the same data sets, and the staged copy
  # holds this DataSet under its name.
  namesCache[[id]] <- .observedDataNamesRecord(
    dataSet$name,
    .observedDataSourceChecksums(record, dataFolder, stagedPath)
  )
  private$.observedDataNamesCache <- namesCache
  invisible(self)
}

# Whether a `DataSet` may replace the existing source `entry` under the same
# `id` (with `overwrite = TRUE`). Saving the `DataSet` writes
# `<dataFolder>/<id>.pkml`, so it may replace:
#   - a pending source (`isPending`), whose file is not written yet;
#   - a `pkml` source reading `<id>.pkml`, the file a saved `DataSet` left.
# Any other source reads a file that would stay in the data folder, unread.
#
# @keywords internal
# @noRd
.dataSetCanReplace <- function(entry, id, dataFolder, isPending) {
  if (isPending) {
    return(TRUE)
  }
  if (!identical(entry$type, "pkml") || !.isNonEmptyString(entry$file)) {
    return(FALSE)
  }
  # Compared with case, unlike the collision checks: where names differing only
  # in case are two files, the save would leave the source's file unread.
  absRoot <- as.character(fs::path_abs(dataFolder))
  identical(
    .absoluteAgainstRoot(entry$file, absRoot),
    .absoluteAgainstRoot(paste0(id, ".pkml"), absRoot)
  )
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
  # source's data-set names are learned before the removal drops its staged
  # copy, and a source is read only when some `dataCombined` or PI task uses a
  # data set at all.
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
          .pendingObservedDataPath(removedId, private$.pendingObservedData),
          self$paths$dataFolder
        ),
        dcRefs,
        piRefs
      )
    }
  }
  # A removed pending source drops its staged copy. A data file a save already
  # wrote stays in the data folder: saving never deletes data files.
  pendingIds <- intersect(removedIds, names(private$.pendingObservedData))
  observedData[removedIds] <- NULL
  private$.setSection("observedDataSources", observedData)
  for (pendingId in pendingIds) {
    unlink(private$.pendingObservedData[[pendingId]])
    private$.pendingObservedData[[pendingId]] <- NULL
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
# they cannot be learned. A pending source is read from its staged copy
# (`stagedPath`), any other from its file. A source that cannot be read (a
# missing file or an invalid type, for example) gives `NULL`, as in
# `.observedDataNamesForCrossReference()`, while a file holding no data set
# gives `character(0)`.
#
# @keywords internal
# @noRd
.observedDataSourceDataSetNames <- function(entry, stagedPath, dataFolder) {
  if (is.null(stagedPath) && !isTRUE(entry$type %in% .observedDataValidTypes)) {
    return(NULL)
  }
  tryCatch(
    suppressMessages(suppressWarnings(as.character(names(
      .loadObservedSource(entry, dataFolder, stagedPath)
    )))),
    error = function(cnd) NULL
  )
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
# folder, or absolute), `NA` for one that names none.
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

  # The `Error type` column is read only when the importer configuration maps
  # it; otherwise the workbook loads untouched, whatever its columns.
  readsErrorType <- .errorTypeColumn %in% importerConfig$groupingColumns
  if (readsErrorType) {
    headers <- .sheetHeaders(filePath, sheets)
    readsErrorType <- .prepareErrorTypeColumn(
      importerConfig,
      entry,
      headers,
      importerPath,
      allSheets = length(sheets) == 0L,
      call = call
    )
  }
  loadSheets <- function() {
    ospsuite::loadDataSetsFromExcel(
      xlsFilePath = filePath,
      importerConfigurationOrPath = importerConfig,
      sheets = sheets
    )
  }
  if (length(sheets) > 0L) {
    dataSets <- loadSheets()
  } else {
    # Loading every sheet fails as a whole when one sheet does not fit the
    # importer configuration, and the ospsuite error names neither the source
    # nor the way out. Keep it as the cause: it names the sheet.
    dataSets <- tryCatch(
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
  if (readsErrorType) {
    .applyErrorTypes(
      dataSets,
      entry,
      importerConfig,
      filePath,
      headers,
      call = call
    )
  }
  dataSets
}

# The Excel column (and metadata id) that sets each data set's error type.
.errorTypeColumn <- "Error type"

# Adjust `importerConfig`, which maps the `Error type` column, before loading.
# Returns `TRUE` when the column is read.
#
# ospsuite fails on a mapped column that a sheet lacks, so when no requested
# sheet has the column the mapping is removed and the workbook loads with the
# configuration's error type. When only some sheets have it, or a header is
# spelled differently (`Error Type`), loading aborts: removing the mapping then
# would silently ignore the cells that are filled.
#
# With `allSheets` (the source lists no sheets, so every sheet is loaded), a
# sheet without the column is left to the load instead, which fails on it with
# the message for a sheet that does not fit the configuration: such a sheet is
# as likely a sheet of notes as a data sheet missing the column.
#
# @keywords internal
# @noRd
.prepareErrorTypeColumn <- function(
  importerConfig,
  entry,
  headers,
  importerPath,
  allSheets = FALSE,
  call = rlang::caller_env()
) {
  # Without a `namingConventions` value, ospsuite names data sets after every
  # metadata column, this one included, so mapping the column would rename
  # every data set. Drop it from that default pattern to keep the names of the
  # same configuration without the `Error type` line. A pattern the
  # configuration spells out is used as written. The parsed configuration
  # returns the default pattern as if it were written out, so the file itself
  # tells the two apart.
  configurationText <- paste(
    readLines(importerPath, warn = FALSE),
    collapse = " "
  )
  hasOwnPattern <- grepl(
    "<ImporterConfiguration[^>]*\\snamingConventions\\s*=\\s*(\"[^\"]+\"|'[^']+')",
    configurationText
  )
  if (!hasOwnPattern) {
    importerConfig$namingPattern <- .dropErrorTypeFromPattern(
      importerConfig$namingPattern
    )
  }

  hasColumn <- vapply(
    headers,
    function(header) .errorTypeColumn %in% header,
    logical(1)
  )
  if (length(hasColumn) > 0 && all(hasColumn)) {
    return(TRUE)
  }
  misspelled <- unique(unlist(lapply(headers, function(header) {
    header[
      header != .errorTypeColumn &
        .normalizeErrorTypeHeader(header) ==
          .normalizeErrorTypeHeader(.errorTypeColumn)
    ]
  })))
  if (!any(hasColumn) && length(misspelled) == 0) {
    # Removing the mapping leaves the pattern as it is, and a `{Error type}`
    # left in it would end up in the names as literal text.
    importerConfig$removeGroupingColumn(.errorTypeColumn)
    importerConfig$namingPattern <- .dropErrorTypeFromPattern(
      importerConfig$namingPattern
    )
    return(FALSE)
  }
  if (allSheets && length(misspelled) == 0) {
    return(TRUE)
  }
  cli::cli_abort(
    messages$observedDataErrorTypeColumnMissing(
      entry$file,
      entry$importerConfiguration,
      names(hasColumn)[!hasColumn],
      misspelled
    ),
    call = call
  )
}

# Header text with case and runs of spaces ignored, to spot an `Error type`
# header typed slightly differently.
#
# @keywords internal
# @noRd
.normalizeErrorTypeHeader <- function(header) {
  tolower(gsub("\\s+", " ", trimws(header)))
}

# Remove `{Error type}` from a naming pattern together with one separator next
# to it, so `{Route}_{Error type}_{Group Id}` becomes `{Route}_{Group Id}`.
#
# @keywords internal
# @noRd
.dropErrorTypeFromPattern <- function(pattern) {
  token <- paste0("[{]", .errorTypeColumn, "[}]")
  pattern <- gsub(paste0("[^{}]", token), "", pattern)
  gsub(paste0(token, "[^{}]?"), "", pattern)
}

# The header row of each requested sheet that exists in the workbook, by sheet
# name, as written: ospsuite matches headers exactly, spaces included. No
# requested sheets means every sheet of the workbook, as ospsuite then loads
# them all. A requested sheet missing from the workbook, or a file `readxl`
# cannot read, is left for ospsuite to report.
#
# @keywords internal
# @noRd
.sheetHeaders <- function(filePath, sheets) {
  sheets <- tryCatch(
    {
      workbookSheets <- readxl::excel_sheets(filePath)
      if (length(sheets) == 0L) {
        workbookSheets
      } else {
        intersect(sheets, workbookSheets)
      }
    },
    error = function(e) character(0)
  )
  lapply(stats::setNames(sheets, sheets), function(sheet) {
    names(readxl::read_excel(
      filePath,
      sheet = sheet,
      n_max = 0,
      trim_ws = FALSE,
      .name_repair = "minimal"
    ))
  })
}

# Set `yErrorType` of each loaded data set from its `Error type` metadata.
# `ASD` and `GSD` are accepted in any letter case; an empty cell leaves the
# importer configuration's error type. A geometric standard deviation is
# dimensionless, so ospsuite clears the error unit and keeps the values as
# written, with no conversion from the measurement unit.
#
# Aborts, naming the data sets, on:
# - different `Error type` cells in rows of one data set. ospsuite groups rows
#   by every metadata column, so such rows come back as separate data sets
#   that share all other metadata, the second one renamed with a `_1` suffix,
#   which would break references to the data set by name.
# - an unknown value.
# - `ASD` under a geometric configuration: ospsuite has already stored every
#   error value below 1 as missing, so the arithmetic values are lost.
# - a `GSD` data set whose rows use different error units (see
#   `.geometricSetsWithMixedUnits()`).
#
# @keywords internal
# @noRd
.applyErrorTypes <- function(
  dataSets,
  entry,
  importerConfig,
  filePath,
  headers,
  call = rlang::caller_env()
) {
  rawValues <- vapply(
    dataSets,
    function(ds) ds$metaData[[.errorTypeColumn]] %||% "",
    character(1)
  )
  codes <- toupper(trimws(rawValues))
  describe <- function(i) {
    list(
      name = dataSets[[i]]$name,
      sheet = dataSets[[i]]$metaData[["Sheet"]] %||% ""
    )
  }

  keys <- vapply(dataSets, .errorTypeSplitKey, character(1))
  splitKeys <- unique(keys[duplicated(keys)])
  if (length(splitKeys) > 0) {
    conflicts <- lapply(splitKeys, function(key) {
      members <- which(keys == key)
      c(describe(members[[1]]), list(values = unique(rawValues[members])))
    })
    cli::cli_abort(
      messages$observedDataErrorTypeConflict(entry$file, conflicts),
      call = call
    )
  }

  errorTypes <- c(
    ASD = ospsuite::DataErrorType$ArithmeticStdDev,
    GSD = ospsuite::DataErrorType$GeometricStdDev
  )
  unknown <- which(nzchar(codes) & !codes %in% names(errorTypes))
  if (length(unknown) > 0) {
    unknownValues <- lapply(unknown, function(i) {
      c(describe(i), list(value = rawValues[[i]]))
    })
    cli::cli_abort(
      messages$observedDataErrorTypeUnknown(entry$file, unknownValues),
      call = call
    )
  }

  if (
    any(codes == "ASD") &&
      identical(importerConfig$errorType, errorTypes[["GSD"]])
  ) {
    cli::cli_abort(
      messages$observedDataErrorTypeArithmeticInGeometric(
        entry$file,
        entry$importerConfiguration,
        lapply(which(codes == "ASD"), describe)
      ),
      call = call
    )
  }

  geometric <- which(codes == "GSD")
  if (length(geometric) > 0) {
    mixed <- .geometricSetsWithMixedUnits(
      dataSets[geometric],
      keys[geometric],
      importerConfig,
      filePath,
      headers
    )
    if (length(mixed) > 0) {
      cli::cli_abort(
        messages$observedDataErrorTypeMixedUnits(
          entry$file,
          importerConfig$errorUnit,
          lapply(geometric[mixed], describe)
        ),
        call = call
      )
    }
  }

  # A data set whose cell names the configuration's own type is already loaded
  # that way; the ospsuite setter is slow, so it is called only for a change.
  for (i in which(nzchar(codes))) {
    if (identical(errorTypes[[codes[[i]]]], importerConfig$errorType)) {
      next
    }
    dataSet <- dataSets[[i]]
    dataSet$yErrorType <- errorTypes[[codes[[i]]]]
    if (codes[[i]] == "GSD") {
      .dropInvalidGeometricErrors(dataSet)
    }
  }
  invisible(dataSets)
}

# An arithmetic import converts every `Error` value of a data set to the unit
# of its first row. For a `GSD` data set those values are unitless factors, so
# a data set whose rows give different error units would have some factors
# rescaled. Returns the positions in `geometricSets` of such data sets.
#
# Only a sheet whose error unit column holds more than one unit can contain
# one, so only those sheets are loaded once more, grouped by the unit column as
# well: a data set that then splits spans several units. Nothing to check when
# the configuration itself is geometric (its import converts no error), or when
# the error unit is a fixed unit rather than a column: then `errorUnit` returns
# that unit, not a header.
#
# @keywords internal
# @noRd
.geometricSetsWithMixedUnits <- function(
  geometricSets,
  geometricKeys,
  importerConfig,
  filePath,
  headers
) {
  unitColumn <- importerConfig$errorUnit
  if (
    identical(
      importerConfig$errorType,
      ospsuite::DataErrorType$GeometricStdDev
    ) ||
      is.null(unitColumn) ||
      !nzchar(unitColumn) ||
      unitColumn %in% importerConfig$groupingColumns
  ) {
    return(integer(0))
  }
  geometricSheets <- unique(vapply(
    geometricSets,
    function(ds) ds$metaData[["Sheet"]] %||% "",
    character(1)
  ))
  mixedSheets <- Filter(
    function(sheet) {
      header <- headers[[sheet]]
      if (!unitColumn %in% header) {
        return(FALSE)
      }
      # An empty unit cell counts as a unit of its own: ospsuite converts such
      # a row too.
      units <- readxl::read_excel(
        filePath,
        sheet = sheet,
        col_types = ifelse(header == unitColumn, "text", "skip"),
        trim_ws = FALSE,
        .name_repair = "minimal"
      )[[1]]
      length(unique(units)) > 1
    },
    geometricSheets
  )
  if (length(mixedSheets) == 0) {
    return(integer(0))
  }

  importerConfig$addGroupingColumn(unitColumn)
  on.exit(importerConfig$removeGroupingColumn(unitColumn), add = TRUE)
  byUnit <- ospsuite::loadDataSetsFromExcel(
    xlsFilePath = filePath,
    importerConfigurationOrPath = importerConfig,
    sheets = mixedSheets
  )
  unitKeys <- vapply(
    byUnit,
    function(ds) .errorTypeSplitKey(ds, ignore = unitColumn),
    character(1)
  )
  which(geometricKeys %in% unitKeys[duplicated(unitKeys)])
}

# A geometric standard deviation is a factor of at least 1. When the importer
# configuration itself is geometric, ospsuite stores a smaller value as missing
# (NaN); an arithmetic import keeps it. Applying the same rule here keeps a
# `GSD` data set equal to one loaded through a geometric configuration, and
# keeps a 0 from drawing an error bar to infinity.
#
# @keywords internal
# @noRd
.dropInvalidGeometricErrors <- function(dataSet) {
  errors <- dataSet$yErrorValues
  invalid <- !is.na(errors) & errors < 1
  if (any(invalid)) {
    errors[invalid] <- NaN
    dataSet$setValues(
      xValues = dataSet$xValues,
      yValues = dataSet$yValues,
      yErrorValues = errors
    )
  }
  invisible(dataSet)
}

# Everything ospsuite groups a data set by, except its `Error type` and the
# `ignore` columns: the sheet, the other metadata columns, and the molecular
# weight (a grouping column that is stored outside the metadata). Data sets
# with equal keys were one data set in the workbook.
#
# @keywords internal
# @noRd
.errorTypeSplitKey <- function(dataSet, ignore = character(0)) {
  metaData <- dataSet$metaData
  metaData[c(.errorTypeColumn, ignore)] <- NULL
  metaData <- metaData[order(names(metaData))]
  values <- vapply(
    metaData,
    function(value) paste(format(value), collapse = ","),
    character(1)
  )
  paste(
    c(
      paste(names(metaData), values, sep = "="),
      format(dataSet$molWeight %||% NA)
    ),
    collapse = "\u001f"
  )
}

.loadObservedPkml <- function(entry, dataFolder) {
  filePath <- .resolveDataPath(entry$file, dataFolder)
  ds <- ospsuite::loadDataSetFromPKML(filePath = filePath)
  stats::setNames(list(ds), ds$name)
}

# The data-set names inside the sources of `sources` that can be read now, for
# the name check when a DataSet is added: a list named by source id of names
# cache entries (`.observedDataNamesRecord()`). The names `namesCache` holds
# for a source are used while its files are unchanged; any other source is
# read, a pending one from its staged copy (`pending` is the Project's
# `.pendingObservedData`). A source that cannot be read is left out: the add
# must not stop on it, and the next load reports it.
#
# @keywords internal
# @noRd
.readableObservedDataNames <- function(
  sources,
  dataFolder,
  pending = list(),
  namesCache = list()
) {
  readable <- list()
  for (id in names(sources)) {
    stagedPath <- .pendingObservedDataPath(id, pending)
    checksums <- .observedDataSourceChecksums(
      sources[[id]],
      dataFolder,
      stagedPath
    )
    sourceNames <- .rememberedObservedDataNames(namesCache, id, checksums) %||%
      .observedDataSourceDataSetNames(sources[[id]], stagedPath, dataFolder)
    if (!is.null(sourceNames)) {
      readable[[id]] <- .observedDataNamesRecord(sourceNames, checksums)
    }
  }
  readable
}

# Read the source `entry` without letting it stop or speak to the caller: a
# pending source from its staged copy (`stagedPath`), any other from its file.
# Returns a list of `dataSets` (the DataSets read, `NULL` when the read failed),
# `error` (the condition the read aborted with, or `NULL`) and `conditions` (the
# warnings and messages the read signalled, held back so that the caller can
# pass them on only when it uses the data). The definition is checked first,
# and a malformed one (an unknown type, a missing field) counts as a failed
# read; `entryIndex`, the position of `entry` in the section, names it in that
# error.
#
# @keywords internal
# @noRd
.readFileSourceTolerantly <- function(
  entry,
  dataFolder,
  stagedPath,
  entryIndex
) {
  conditions <- list()
  keep <- function(cnd) {
    conditions[[length(conditions) + 1L]] <<- cnd
    rlang::cnd_muffle(cnd)
  }
  result <- tryCatch(
    withCallingHandlers(
      {
        .validateObservedDataEntry(entry, entryIndex)
        list(
          dataSets = .loadObservedSource(entry, dataFolder, stagedPath),
          error = NULL
        )
      },
      warning = keep,
      message = keep
    ),
    error = function(cnd) list(dataSets = NULL, error = cnd)
  )
  result$conditions <- conditions
  result
}

# First half of writing the data file of every pending source: copy its staged
# PKML file to a temporary file next to the file its entry names,
# `<dataFolder>/<id>.pkml`. Called from the save path before the tree is
# written. No data file changes here: a source saved earlier still reads its
# old data if the save aborts later. `.commitPendingObservedData()` moves the
# temporary files into place once the tree is written. The section does not
# change: a pending source is a `pkml` source from the add on.
#
# Returns a list of the pending `ids`, their `temporaryFiles` and their
# `targetFiles`; the caller deletes the temporary files if the save aborts.
#
# Its errors are attributed to `call`, so a save that aborts here reads as
# `Error in saveProject()`.
#
# @keywords internal
# @noRd
.writePendingObservedData <- function(
  self,
  private,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  observedData <- private$.getSection("observedDataSources")
  pendingIds <- intersect(
    names(observedData) %||% character(),
    names(private$.pendingObservedData)
  )
  written <- list(
    ids = character(0),
    temporaryFiles = character(0),
    targetFiles = character(0)
  )
  if (length(pendingIds) == 0L) {
    return(written)
  }
  dataFolder <- self$paths$dataFolder
  if (is.null(dataFolder)) {
    cli::cli_abort(messages$observedDataPersistNoDataFolder(pendingIds[[1]]))
  }

  # Check every write before the first one, so a save that aborts overwrites no
  # file. The add checks the same, but the data folder or another source can
  # change after it. The paths are compared as `.observedDataResolvedFiles()`
  # resolves them: on the text alone, ignoring case. Two names for one file
  # through a symbolic or hard link are not detected.
  fileNames <- .observedDataSourceFiles(observedData[pendingIds])
  otherIds <- setdiff(names(observedData), pendingIds)
  clashingFiles <- fileNames[
    .observedDataResolvedFiles(fileNames, dataFolder) %in%
      .observedDataResolvedFiles(
        .observedDataSourceFiles(observedData[otherIds]),
        dataFolder
      )
  ]
  if (length(clashingFiles) > 0L) {
    cli::cli_abort(messages$observedDataPersistFileCollision(clashingFiles))
  }

  # Materialize the folder (a project may declare one that has no directory on
  # disk yet), then write each file now that the batch is safe.
  if (!dir.exists(dataFolder)) {
    dir.create(dataFolder, recursive = TRUE, showWarnings = FALSE)
  }
  for (i in seq_along(pendingIds)) {
    targetFile <- .resolveProjectPath(fileNames[[i]], dataFolder, "file")
    .assertStagedCopyExists(
      pendingIds[[i]],
      private$.pendingObservedData[[pendingIds[[i]]]]
    )
    # A folder with the name of the data file cannot be replaced by the file.
    if (dir.exists(targetFile)) {
      unlink(written$temporaryFiles)
      cli::cli_abort(messages$observedDataPersistWriteFailed(
        pendingIds[[i]],
        targetFile
      ))
    }
    temporaryFile <- tempfile(
      pattern = paste0(".", pendingIds[[i]], "-"),
      tmpdir = dirname(targetFile),
      fileext = ".pkml.tmp"
    )
    copied <- file.copy(
      private$.pendingObservedData[[pendingIds[[i]]]],
      temporaryFile
    )
    if (!isTRUE(copied)) {
      unlink(c(written$temporaryFiles, temporaryFile))
      cli::cli_abort(messages$observedDataPersistWriteFailed(
        pendingIds[[i]],
        targetFile
      ))
    }
    written$ids <- c(written$ids, pendingIds[[i]])
    written$temporaryFiles <- c(written$temporaryFiles, temporaryFile)
    written$targetFiles <- c(written$targetFiles, targetFile)
  }
  written
}

# Second half: move each temporary file of `.writePendingObservedData()` over
# its target and drop the staged copy, so the source reads its file from now
# on. Called once the tree is written. A move within one folder replaces the
# target in one step; where it fails, the file is copied instead. The staged
# copy is dropped only when the target is a file. Saved data reads the same
# from the file as from the staged copy, so the names cache stays valid. Errors
# are attributed to `call`.
#
# @keywords internal
# @noRd
.commitPendingObservedData <- function(
  private,
  written,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  for (i in seq_along(written$ids)) {
    target <- written$targetFiles[[i]]
    moved <- !dir.exists(target) &&
      isTRUE(suppressWarnings(file.rename(written$temporaryFiles[[i]], target)))
    if (!moved && !dir.exists(target)) {
      moved <- isTRUE(file.copy(
        written$temporaryFiles[[i]],
        target,
        overwrite = TRUE
      ))
    }
    unlink(written$temporaryFiles[[i]])
    moved <- moved && file.exists(target) && !dir.exists(target)
    if (!moved) {
      cli::cli_abort(messages$observedDataPersistWriteFailed(
        written$ids[[i]],
        written$targetFiles[[i]]
      ))
    }
    unlink(private$.pendingObservedData[[written$ids[[i]]]])
    private$.pendingObservedData[[written$ids[[i]]]] <- NULL
  }
  invisible(NULL)
}
