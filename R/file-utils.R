#' Source all .R files located in a specific folder
#'
#' @param folderPath Path to the folder where .R files are located
#' @param recursive If `TRUE`, the contents of the sub-folders are also sourced,
#'   otherwise only the files located directly in the directory are considered.
#'   Default is `FALSE`.
#' @export
sourceAll <- function(folderPath, recursive = FALSE) {
  filesPaths <- list.files(folderPath, recursive = recursive)

  sourceFile <- function(filePath) {
    if (toupper(tools::file_ext(filePath)) == "R") {
      source(filePath, encoding = "UTF-8")
    }
    invisible()
  }

  invisible(lapply(file.path(folderPath, filesPaths), sourceFile))
}

#' Convert Windows filepaths for R
#'
#' Converts the Windows-like path (using `\`) from the clipboard to the form
#' readable by R (using` /`).
#'
#' @param path Path that will be converted. If `"clipboard"` (default), path is
#'   queried from clipboard.
#'
#' @returns String representation of a file path with `/` as separator.
#' @export
pathFromClipboard <- function(path = "clipboard") {
  y <- if (path == "clipboard") {
    clipr::read_clip()
  } else {
    cat("Please enter the path:\n\n")
    readline()
  }
  x <- chartr("\\", "/", y)
  clipr::write_clip(x, allow_non_interactive = TRUE)
  return(x)
}

#' Read XLSX files using `readxl::read_excel` with suppressed warnings
#'
#' @details Rows that are blank in every column are dropped. Stray cell
#'   formatting extends a sheet's used range past its last real row, so a
#'   workbook edited over time routinely reports trailing rows that hold
#'   nothing; `readxl` returns them as all-`NA` records. They carry no
#'   information a project could use, and a parser that takes each row for a
#'   definition would abort on the first of them for having no id. Dropping them
#'   at the one place every sheet is read keeps every parser out of the
#'   business of recognizing them.
#'
#' @param path Full path of an XLS/XLSX file
#' @param sheet Name or number of the sheet. If `NULL` (default), the first
#'   sheet of the file is used.
#' @param ... Any other parameters that can be passed to `readxl::read_excel`
#'
#' @returns A tibble with the contents of the excel sheet
#' @export
readExcel <- function(path, sheet = NULL, ...) {
  .dropBlankRows(readxl::read_excel(
    path,
    sheet,
    .name_repair = "unique_quiet",
    ...
  ))
}

# Read a workbook, and name it in the error when that fails. The reader's own
# error is kept as `parent`. A folder is refused before the reader sees it, which
# on Windows would warn first.
#
# @param path Path to the workbook.
# @param read The call that reads the workbook, such as `readExcel(path)`.
# @param call The frame the error is attributed to.
# @returns The value of `read`.
# @keywords internal
# @noRd
.readWorkbook <- function(path, read, call = rlang::caller_env()) {
  if (!fs::is_file(path)) {
    cli::cli_abort(messages$excelFileUnreadable(path), call = call)
  }
  tryCatch(
    read,
    error = function(e) {
      cli::cli_abort(
        messages$excelFileUnreadable(path),
        parent = e,
        call = call
      )
    }
  )
}

# The sheet names of the workbook at `path`.
#
# @keywords internal
# @noRd
.excelWorkbookSheets <- function(path, call = rlang::caller_env()) {
  .readWorkbook(path, readxl::excel_sheets(path), call = call)
}

# TRUE for each element of one parsed sheet column that holds no value. A
# `col_types = "list"` column comes back as a list, whose elements are tested
# one at a time.
# @keywords internal
# @noRd
.blankColumnCells <- function(x) {
  if (is.list(x)) {
    return(vapply(x, .isBlankCell, logical(1)))
  }
  is.na(x) | trimws(as.character(x)) == ""
}

# Drop the rows of a parsed sheet that are blank in every column.
#
# The kept rows' original positions are recorded in a `sheetRow` attribute (1 for
# the first row below the header), because dropping rows here is what makes a
# parsed-frame index untrue as a workbook coordinate: a parser that reports a row
# to the user reads the attribute rather than guessing at a header offset. It is
# an attribute rather than a column so no parser that loops over `names(data)`
# sees it, and it therefore does not survive subsetting the frame: read it
# straight off the value `readExcel()` returned.
# @keywords internal
# @noRd
.dropBlankRows <- function(data) {
  if (nrow(data) == 0L || ncol(data) == 0L) {
    return(data)
  }
  blank <- Reduce(`&`, lapply(data, .blankColumnCells))
  kept <- data[!blank, , drop = FALSE]
  attr(kept, "sheetRow") <- which(!blank)
  kept
}

#' Resolve a project-controlled path and require it to stay under its root
#'
#' @details A project file (`Project.json`, a scenario, an observed-data source)
#'   carries author-controlled path strings that are joined with a project
#'   folder and handed to a file loader. Without a check, a value such as
#'   `"../../../../etc/passwd"` resolves outside the project and the loader
#'   reads (or writes) a file the author never intended to expose. This helper
#'   resolves `path` relative to `root` and aborts unless the result stays
#'   inside `root`, so a traversal attempt is rejected with a clear error
#'   instead of the misleading "file not found" it would otherwise produce.
#'
#'   The containment check runs before any existence check, so callers can pass
#'   the returned path straight on to the loader and keep raising their own
#'   not-found error where a legitimate path simply does not exist yet.
#'
#'   Both the root and the candidate are made absolute with `fs::path_abs()`,
#'   which cleans `..` / `.` lexically without touching the filesystem. Using
#'   the same purely-lexical resolver on both sides is what makes the prefix
#'   comparison sound: mixing it with `normalizePath()` (which resolves
#'   symlinks, e.g. macOS `/var` -> `/private/var`) would leave the two sides
#'   on different prefixes and misread a legitimate path as an escape. It also
#'   means the root need not exist yet. Symlink resolution is intentionally not
#'   done here; the downstream loader resolves the returned path itself.
#'
#' @param path Author-controlled path, relative to `root`.
#' @param root Project folder the path must stay under. Need not exist yet;
#'   containment is checked lexically so a declared-but-not-created folder is
#'   fine.
#' @param fieldName Name of the project field `path` came from, used in the
#'   error message.
#' @param call The frame the error is attributed to. Defaults to this
#'   function's own frame.
#' @returns The resolved absolute path (a string), on success.
#' @keywords internal
#' @noRd
# TRUE when `path`, resolved relative to `root`, lands outside `root`. The
# non-aborting containment predicate shared by `.resolveProjectPath()` (which
# aborts on TRUE) and the validators (which record a finding on TRUE). Purely
# lexical: both sides are made absolute with `fs::path_abs()` (no symlink
# resolution) so `..` climbing above the root is detected without touching the
# filesystem and the root need not exist. The contained-child prefix is the
# root plus a separator, except when the root already ends in one (a filesystem
# root such as `/` or `D:/`), where appending another would double the
# separator and wrongly reject every legitimate child.
# @keywords internal
# @noRd
# Resolve `path` to an absolute location for containment testing. An absolute
# `path` resolves to itself; a relative one is joined onto `root`. Lexical
# only (`fs::path_abs()` cleans `..`/`.` without touching the filesystem).
# @keywords internal
# @noRd
.absoluteAgainstRoot <- function(path, absRoot) {
  if (fs::is_absolute_path(path)) {
    as.character(fs::path_abs(path))
  } else {
    as.character(fs::path_abs(fs::path(absRoot, path)))
  }
}

.pathEscapesRoot <- function(path, root) {
  # No root to contain against (an unset / not-yet-known folder): nothing can
  # "escape" it, so report not-escaping and let the caller's own not-declared
  # handling fire where a root is actually required.
  if (is.null(root) || length(root) != 1L || is.na(root) || !nzchar(root)) {
    return(FALSE)
  }
  absRoot <- as.character(fs::path_abs(root))
  absPath <- .absoluteAgainstRoot(path, absRoot)
  sep <- .Platform$file.sep
  rootPrefix <- if (endsWith(absRoot, sep)) absRoot else paste0(absRoot, sep)
  absPath != absRoot && !startsWith(absPath, rootPrefix)
}

.resolveProjectPath <- function(
  path,
  root,
  fieldName = "path",
  call = rlang::current_env()
) {
  absRoot <- as.character(fs::path_abs(root))
  if (.pathEscapesRoot(path, root)) {
    cli::cli_abort(
      messages$projectPathEscapesRoot(fieldName, path, root),
      call = call
    )
  }
  .absoluteAgainstRoot(path, absRoot)
}

# The one pattern for a `${VAR}` / `$VAR` reference in a path, shared by the
# expander and by the predicate that grants the containment exemption, so a
# reference one of them recognizes is always one the other acts on.
# @keywords internal
# @noRd
.envVarPathPattern <- "\\$\\{?([A-Za-z_][A-Za-z0-9_]*)\\}?"

# The variable names `path` references, in order (empty when it references
# none).
# @keywords internal
# @noRd
.envVarNamesInPath <- function(path) {
  matches <- regmatches(
    path,
    gregexpr(.envVarPathPattern, path, perl = TRUE)
  )[[1]]
  sub(.envVarPathPattern, "\\1", matches)
}

# TRUE when `path` embeds a `${VAR}` / `$VAR` reference that `.replaceEnvVarPath()`
# will actually expand. A path that does is the sanctioned way to name a
# location outside the project (shared-drive data, a models folder several
# projects share), so every containment check exempts it and judges the raw,
# pre-expansion value. One predicate rather than the regex repeated at each
# check, so the exemption cannot come to mean different things in different
# places.
#
# `$PATH` is deliberately never expanded, so it does not earn the exemption:
# granting it would let `$PATH/../../etc` stay literal and then resolve outside
# the root with no containment check having run on the result.
# @keywords internal
# @noRd
.declaresEnvVarPath <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    return(FALSE)
  }
  any(.envVarNamesInPath(path) != "PATH")
}

# Expand every `${VAR}` / `$VAR` reference in `path` against the environment,
# leaving an unset variable's reference in place and never touching `$PATH`.
# The one place the package's env-var-in-path contract lives, called by
# `.resolvePathValue()` and by the asset copy of the Excel import
# (`.copyExcelProjectAssets()`).
# @keywords internal
# @noRd
.replaceEnvVarPath <- function(path) {
  if (length(path) == 0L) {
    return(path)
  }
  m <- gregexpr(.envVarPathPattern, path, perl = TRUE)
  regmatches(path, m) <- lapply(regmatches(path, m), function(matches) {
    vapply(
      matches,
      function(match) {
        name <- sub(.envVarPathPattern, "\\1", match)
        if (identical(name, "PATH")) {
          return(match)
        }
        val <- Sys.getenv(name, unset = NA)
        if (is.na(val)) match else val
      },
      character(1)
    )
  })
  path
}

# The absolute path that a raw folder or file value of a project (`filePaths`
# or `excel` in `Project.json`, a row of `Project.xlsx`) names, as a plain
# character string. Environment variables are expanded first, then a relative
# value is resolved against `baseDir`; `""` names `baseDir` itself. The value
# is not checked to stay inside the project: that is left to the caller.
#
# `NULL` when the value is not set (`NULL`, zero-length, `NA`), and when it is
# relative and there is no `baseDir`: the R working directory is never used in
# its place.
# @keywords internal
# @noRd
.resolvePathValue <- function(value, baseDir) {
  if (length(value) == 0L || is.na(value)) {
    return(NULL)
  }
  expanded <- .replaceEnvVarPath(value)
  hasBaseDir <- length(baseDir) == 1L && !is.na(baseDir) && nzchar(baseDir)
  if (!hasBaseDir && !fs::is_absolute_path(expanded)) {
    return(NULL)
  }
  .absoluteAgainstRoot(expanded, baseDir)
}

#' Write data to excel
#'
#' @details Uses `writexl::write_xlsx` to write data to excel. If the folder
#'   does not exist, creates folder(s) recursively. If the file exists, it is
#'   overwritten.
#'
#' @param data Data frame or named list of data frames that will be sheets in
#'   the xlsx
#' @param path Path to the xlsx file
#' @inheritParams writexl::write_xlsx
#' @keywords internal
#' @noRd
.writeExcel <- function(data, path, col_names = TRUE) {
  # If the provided path to the output file targets a non-existent directory,
  # try to create the directory
  parentDir <- dirname(path)
  if (!file.exists(parentDir)) {
    dir.create(parentDir, recursive = TRUE)
  }

  writexl::write_xlsx(data, path = path, col_names = col_names)
}

#' Abort when a file is a Git LFS pointer rather than the file it stands for
#'
#' A pointer is a few lines of text opening with the LFS spec URL, so a `.pkml`
#' that is still one reaches the simulation backend as malformed XML and aborts
#' naming neither the file nor the reason. Projects that keep their models in LFS
#' are common enough that a clone without `git lfs pull` is worth naming.
#'
#' @param path The file about to be read.
#' @param call The frame the abort is attributed to.
#' @returns `NULL`, invisibly; called for the abort.
#' @keywords internal
#' @noRd
.assertNotLfsPointer <- function(path, call = rlang::caller_env()) {
  # A pointer file is a few hundred bytes at most, so the size check keeps a real
  # model (megabytes of XML) from being opened at all.
  if (!file.exists(path) || file.size(path) > 1024) {
    return(invisible(NULL))
  }
  firstLine <- tryCatch(
    readLines(path, n = 1L, warn = FALSE),
    error = function(e) character()
  )
  isPointer <- length(firstLine) == 1L &&
    startsWith(firstLine, "version https://git-lfs.github.com/spec/")
  if (isPointer) {
    cli::cli_abort(messages$gitLfsPointerFile(path), call = call)
  }
  invisible(NULL)
}

#' Guard a name that will be joined onto a directory
#'
#' A name that becomes a path via `file.path(dir, name)` must be a single plain
#' filename. One carrying a path separator, or `.` / `..`, would resolve outside
#' `dir` and write over whatever sits there.
#'
#' A value that is not a single non-empty string is a different mistake from one
#' that is a name but would escape `dir`, so the two are told apart: saying
#' "contains a path separator" of an empty string, an `NA`, or a number says
#' something untrue about it. What the value actually is is rendered here, once,
#' and handed to the message entry as `given`.
#'
#' @param name The name to check.
#' @param message A `messages` entry taking `(name, given)` and returning the
#'   abort text, so each caller names its own argument. `given` describes a value
#'   that is no name at all, and is `NULL` when the name is well-formed but
#'   would escape the directory.
#' @param call The frame the abort is attributed to; defaults to the caller, so
#'   the error reads as the public function the user actually called.
#' @returns `NULL`, invisibly; called for the abort.
#' @keywords internal
#' @noRd
.validateFilenameSegment <- function(
  name,
  message,
  call = rlang::caller_env()
) {
  given <- if (!is.character(name)) {
    cli::format_inline("{.obj_type_friendly {name}}")
  } else if (length(name) != 1L) {
    cli::format_inline("a character vector of length {length(name)}")
  } else if (is.na(name)) {
    "NA"
  } else if (!nzchar(name)) {
    "an empty string"
  }
  if (!is.null(given)) {
    cli::cli_abort(message(name, given), call = call)
  }
  if (grepl("[/\\]", name) || name %in% c(".", "..")) {
    cli::cli_abort(message(name, NULL), call = call)
  }
  invisible(NULL)
}

# TRUE when `a` and `b` name the same file or folder. Compared with
# `normalizePath()` rather than the lexical `fs::path_norm()`, so the same
# location reached by two spellings (relative and absolute, a symlinked root, a
# case-different drive letter) is recognized as one. A path that does not
# exist is compared as spelled after making it absolute.
#
# @keywords internal
# @noRd
.samePath <- function(a, b) {
  normalizePath(a, mustWork = FALSE) == normalizePath(b, mustWork = FALSE)
}

# Abort when the staged copy of the unsaved `kind` ("observed-data source",
# "population") `id` was deleted. The staged copy is a temporary file, which the
# operating system can delete when the R session stays open for days. Say so,
# instead of a file error from ospsuite.
#
# @keywords internal
# @noRd
.assertStagedCopyExists <- function(
  kind,
  id,
  stagedPath,
  call = rlang::caller_env()
) {
  if (!file.exists(stagedPath)) {
    cli::cli_abort(messages$unsavedDataStagedCopyMissing(kind, id), call = call)
  }
  invisible(TRUE)
}

# Copy `stagedFile` to a temporary file in the folder of `targetFile`, so
# `.moveOverTarget()` can later replace the target in one step. `id` is part of
# the temporary file's name. Returns the temporary file, or `NULL` when it could
# not be written.
#
# @keywords internal
# @noRd
.copyNextToTarget <- function(stagedFile, targetFile, id) {
  # A folder with the name of the target cannot be replaced by the file.
  if (dir.exists(targetFile)) {
    return(NULL)
  }
  temporaryFile <- tempfile(
    pattern = paste0(".", id, "-"),
    tmpdir = dirname(targetFile),
    fileext = paste0(".", tools::file_ext(targetFile), ".tmp")
  )
  if (!isTRUE(file.copy(stagedFile, temporaryFile))) {
    .deletePaths(temporaryFile)
    return(NULL)
  }
  temporaryFile
}

# Move `temporaryFile` over `targetFile`. A move within one folder replaces the
# target in one step; where it fails, the file is copied instead. The temporary
# file is gone afterwards. Returns whether the target is written.
#
# @keywords internal
# @noRd
.moveOverTarget <- function(temporaryFile, targetFile) {
  moved <- !dir.exists(targetFile) &&
    isTRUE(suppressWarnings(file.rename(temporaryFile, targetFile)))
  if (!moved && !dir.exists(targetFile)) {
    moved <- isTRUE(file.copy(temporaryFile, targetFile, overwrite = TRUE))
  }
  .deletePaths(temporaryFile)
  moved && file.exists(targetFile) && !dir.exists(targetFile)
}

# Second half of writing the data files of the unsaved definitions of one
# `kind` ("observed-data source", "population"): move each temporary file in
# `written` (the result of `.writePendingObservedData()` or
# `.writePendingPopulations()`) over its target, then call `drop(id)`, which
# drops the staged copy, so the definition reads its file from now on. Called
# once the tree is written. The staged copy is dropped only when the target is
# written (`.moveOverTarget()`). Errors are attributed to `call`.
#
# @keywords internal
# @noRd
.commitPendingData <- function(
  written,
  kind,
  drop,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  for (i in seq_along(written$ids)) {
    id <- written$ids[[i]]
    targetFile <- written$targetFiles[[i]]
    if (!.moveOverTarget(written$temporaryFiles[[i]], targetFile)) {
      cli::cli_abort(messages$unsavedDataWriteFailed(kind, id, targetFile))
    }
    drop(id)
  }
  invisible(NULL)
}

# Delete files or folders, taking each path literally. `unlink()` reads some
# characters as wildcards, so for a project in the folder `Trial[1]` it deletes
# the files of a project in `Trial1`. Use this for every path in a folder the
# user chose.
#
# @param paths The paths.
# @param ... Passed on to `unlink()`: `recursive`, `force`.
# @returns As `unlink()`: 0 for success, 1 for failure.
# @keywords internal
# @noRd
.deletePaths <- function(paths, ...) {
  # `unlink()` never deletes the home folder written as `~`. It cannot tell
  # once the `~` is expanded, so such a path is left out here.
  paths <- paths[paths != "~"]
  # `expand = FALSE` leaves a `~` as it is, so it is expanded here.
  unlink(path.expand(paths), ..., expand = FALSE)
}
