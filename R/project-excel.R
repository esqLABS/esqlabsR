# Excel <-> JSON bridge: public API ----

# Each import section is described by the config-file property that locates
# its workbook and a `parse(file, jsonData)` closure that reads that workbook
# and returns the updated `jsonData`. `importProjectFromExcel()` resolves each
# property, skips a section whose workbook is absent, and applies its closure,
# so every section shares one existence guard rather than repeating it. The
# closures keep each section's own (heterogeneous) sheet handling explicit.
#
# @param populationsFolder Absolute path of the project's populations folder, or
#   `NULL`.
# @param .call The call a closure's abort is reported against: the
#   `importProjectFromExcel()` the user ran, since the workbook is at fault.
#
# @keywords internal
# @noRd
.excelImportSections <- function(populationsFolder, .call) {
  list(
    # OutputPaths and Scenarios both live in the scenarios workbook.
    list(
      property = "scenariosFile",
      parse = function(file, jsonData) {
        sheets <- readxl::excel_sheets(file)
        if ("OutputPaths" %in% sheets) {
          outputPathsDf <- readExcel(file, sheet = "OutputPaths")
          outputPaths <- stats::setNames(
            as.character(outputPathsDf$OutputPath),
            as.character(outputPathsDf$OutputPathId)
          )
          jsonData$outputPaths <- as.list(outputPaths)
        }
        if ("Scenarios" %in% sheets) {
          scenarioDf <- readExcel(file, sheet = "Scenarios")
          scenarioDf <- dplyr::filter(scenarioDf, !is.na(Scenario_name))
          jsonData$scenarios <- .parseExcelScenarios(scenarioDf)
        }
        jsonData
      }
    ),
    # Model parameters: every sheet is a general parameter set.
    list(
      property = "modelParamsFile",
      parse = function(file, jsonData) {
        jsonData$parameterSets <- .withoutPlaceholderSet(
          .parseExcelParameterSheets(file)
        )
        jsonData
      }
    ),
    # Individuals: the biometrics sheet is the individuals section; every other
    # sheet is an individual parameter set. An individual names its sets in the
    # `ParameterSets` column of the biometrics sheet.
    list(
      property = "individualsFile",
      parse = function(file, jsonData) {
        sheets <- readxl::excel_sheets(file)
        if ("IndividualBiometrics" %in% sheets) {
          indivDf <- readExcel(file, sheet = "IndividualBiometrics")
          jsonData$individuals <- .parseExcelIndividuals(indivDf)
        }
        jsonData$individualParameterSets <- .parseExcelParameterSheets(
          file,
          sheetNames = setdiff(sheets, "IndividualBiometrics")
        )
        jsonData
      }
    ),
    list(
      property = "populationsFile",
      parse = function(file, jsonData) {
        jsonData$populations <- .parseExcelPopulationsWorkbook(
          file,
          populationsFolder
        )
        jsonData
      }
    ),
    # Applications: the protocols sheet is the applications section; every other
    # sheet is an application parameter set. An application names its sets in the
    # `ParameterSets` column of the protocols sheet.
    list(
      property = "applicationsFile",
      parse = function(file, jsonData) {
        sheets <- readxl::excel_sheets(file)
        if (!("ApplicationProtocols" %in% sheets)) {
          cli::cli_abort(
            messages$importApplicationsWithoutProtocols(file),
            call = .call
          )
        }
        applications <- .parseExcelApplications(
          readExcel(file, sheet = "ApplicationProtocols")
        )
        if (length(applications) > 0) {
          jsonData$applications <- applications
        }
        jsonData$applicationParameterSets <- .parseExcelParameterSheets(
          file,
          sheetNames = setdiff(sheets, "ApplicationProtocols")
        )
        jsonData
      }
    ),
    list(
      property = "initialConditionsFile",
      parse = function(file, jsonData) {
        jsonData$initialConditions <- .withoutPlaceholderSet(
          .parseExcelInitialConditions(file)
        )
        jsonData
      }
    ),
    list(
      property = "plotsFile",
      parse = function(file, jsonData) {
        jsonData$plots <- .parseExcelPlots(file)
        jsonData
      }
    ),
    list(
      property = "parameterIdentificationFile",
      parse = function(file, jsonData) {
        jsonData$parameterIdentification <-
          .parseExcelParameterIdentification(file, .call)
        jsonData
      }
    )
  )
}

# Abort when two parameter sheets, of one workbook or of two, give the same
# parameter-set id. Every sheet becomes a set keyed by its name, and all sets of
# a project share one list of ids, so nothing could tell which of the two a
# reference means. Wrapping quotes are stripped first, as
# `.canonicalizeProjectJsonIds()` does.
#
# @param jsonData The imported sections, whose parameter sets are still keyed by
#   sheet name.
# @param workbooks The file name of the workbook each parameter-set section was
#   read from, by section.
# @param .call The call the abort is reported against.
# @returns Nothing; called for its abort.
# @keywords internal
# @noRd
.checkParameterSheetIds <- function(jsonData, workbooks, .call) {
  sheets <- lapply(names(workbooks), \(section) names(jsonData[[section]]))
  workbookOf <- rep(unname(workbooks), lengths(sheets))
  sheets <- as.character(unlist(sheets))
  ids <- vapply(
    .stripWrappingQuotes(sheets),
    .canonicalizeOneId,
    character(1),
    USE.NAMES = FALSE
  )
  clashing <- unique(ids[duplicated(ids)])
  if (length(clashing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    messages$importParameterSheetIdsCollide(
      clashing,
      lapply(clashing, \(id) sheets[ids == id]),
      lapply(clashing, \(id) workbookOf[ids == id])
    ),
    call = .call
  )
}

#' Import project configuration from Excel files
#'
#' @description Imports the Excel configuration files of a project and writes
#'   them as a `Project.json` file and a `definitions/` folder. Open the result
#'   with [loadProject()].
#'
#'   The workbooks must be in the layout of esqlabsR 6, the one
#'   [exportProjectToExcel()] and [initProject()] write. In that layout the
#'   first sheet of `projectConfigPath` has a row with Property `schemaVersion`
#'   and Value `2.0`; a workbook without that row stops the import, and so does
#'   one with another value. Convert an esqlabsR 5 project with
#'   [convertProjectToV6()] instead.
#'
#'   The `DefaultSolverSettings` sheet of the workbook, when there is one,
#'   becomes the project's `defaultSolverSettings`. It is checked the way
#'   [loadProject()] checks `Project.json`: an unknown setting, a value of the
#'   wrong type, a setting named in two rows, or a value with no setting beside
#'   it stops the import and names the sheet. A workbook without the sheet gives
#'   a project without `defaultSolverSettings`.
#'
#'   `Populations.xlsx` lists the populations defined by their demographics in
#'   the `Demographics` sheet, and those read from a CSV file in the
#'   `CSVPopulations` sheet: the name of the population in `PopulationName` and
#'   the name of its file in the populations folder in `file`.
#'
#'   Each parameter sheet becomes a parameter set of the kind its workbook
#'   holds: every sheet of `ModelParameters.xlsx` becomes a general parameter
#'   set (`project$definitions$parameterSets`); every sheet of
#'   `Individuals.xlsx` other than `IndividualBiometrics` becomes an individual
#'   parameter set (`project$definitions$individualParameterSets`); every sheet
#'   of `Applications.xlsx` other than `ApplicationProtocols` becomes an
#'   application parameter set (`project$definitions$applicationParameterSets`).
#'   An individual applies the sets named in its `ParameterSets` cell in
#'   `IndividualBiometrics`, and an application those named in its
#'   `ParameterSets` cell in `ApplicationProtocols`. All parameter sets share one
#'   list of ids, so two parameter sheets with the same name, ignoring upper and
#'   lower case, stop the import, also when they are in different workbooks.
#'
#'   An empty sheet named `DefaultSet` in `ModelParameters.xlsx` or
#'   `InitialConditions.xlsx` is not imported.
#'
#' @param projectConfigPath Path to the project's top-level Excel file.
#'   Defaults to `"Project.xlsx"`.
#' @param outputDir Directory where the JSON project is created. If `NULL`
#'   (default), it is created in the same directory as the Excel file.
#' @param overwrite Logical. Guards against silently replacing an existing JSON
#'   project. With `overwrite = FALSE` (default), the import aborts when a
#'   project file or a non-empty `definitions/` tree already exists in
#'   `outputDir`. Pass `overwrite = TRUE` to replace the existing JSON project.
#' @param silent Logical. If `TRUE`, suppresses the import summary (the project
#'   written, its per-section definition counts, and the folders and files that
#'   could not be copied). Defaults to `FALSE`.
#' @param copyAssets Logical. Whether to copy the input folders the project
#'   references (models, data, csv populations) into `outputDir`, which is what
#'   makes the imported project runnable where it was written. Defaults to
#'   `TRUE`. From a data folder that is the project folder itself (`dataFolder`
#'   is `"."`), only the data workbook and its importer configuration are
#'   copied, and nothing else in that folder. Set it to `FALSE` when only the
#'   definitions are wanted and the assets would be wasted work, as when the
#'   import is only used for a comparison.
#' @param projectFileName Name of the project file the import writes in
#'   `outputDir`. Defaults to `"Project.json"`, the same name [initProject()]
#'   and [loadProject()] use, so an imported project opens like any other. Pass
#'   another name (for example `"MyStudy"`, or `"MyStudy.json"`) to label the
#'   project file after the study rather than by the generic name; a `.json`
#'   extension is appended when the name does not already end in one. It must be
#'   a plain filename, not a path.
#'
#'   This names the project file only. The `definitions/` tree beside it, and
#'   the copied `Models/` and `Data/` folders, are shared by whatever is in
#'   `outputDir`, so a second import into the same folder still replaces the
#'   first project rather than sitting alongside it. Give each project its own
#'   `outputDir`.
#'
#' @returns Invisibly returns the path to the created project file.
#' @export
#' @family projectPersistence
importProjectFromExcel <- function(
  projectConfigPath = "Project.xlsx",
  outputDir = NULL,
  overwrite = FALSE,
  silent = FALSE,
  copyAssets = TRUE,
  projectFileName = "Project.json"
) {
  ospsuite.utils::validateIsString(projectConfigPath)
  .assertNotNA(projectConfigPath, "projectConfigPath")
  .assertFlag(overwrite, "overwrite")
  .assertFlag(silent, "silent")
  .assertFlag(copyAssets, "copyAssets")
  .validateFilenameSegment(projectFileName, messages$invalidProjectFileName)

  # The import writes beside the Excel project unless told otherwise, and the
  # read half is handed that folder, so resolve it before reading.
  outputDir <- outputDir %||% dirname(fs::path_abs(projectConfigPath))

  # Both preconditions are checked before the read, so a call that cannot
  # proceed says why instead of first reporting on the contents of a workbook it
  # is not going to import. `.excelToProjectJson()` checks the source path too;
  # repeated here so a mistyped `projectConfigPath` is named before the
  # destination refusal, which would otherwise mask it whenever the default
  # `outputDir` already holds a project.
  if (!file.exists(projectConfigPath)) {
    cli::cli_abort(messages$fileNotFound(projectConfigPath))
  }

  # A file that is not Excel by its name or its first bytes is refused. Only
  # the format is checked here: the workbook is read after the destination
  # checks below, which a damaged `.xlsx` must not mask.
  if (
    !fs::is_file(projectConfigPath) ||
      is.na(readxl::excel_format(projectConfigPath))
  ) {
    cli::cli_abort(messages$excelFileUnreadable(projectConfigPath))
  }

  # Append `.json` rather than `fs::path_ext_set()`, which would *replace* an
  # existing extension: a dotted stem like `trial.v1` reads as an extension, so
  # setting it would strip the `.v1` and collapse `trial.v1` and `trial.v2` onto
  # one container.
  outputPath <- file.path(outputDir, .withJsonExtension(projectFileName))

  # Guard against silently replacing an existing JSON project. The import writes
  # the container and fully reconciles the `definitions/` tree (deleting any
  # definition authored only on the JSON side), so re-importing over a JSON
  # project the user has since edited would erase that work. Abort unless
  # `overwrite = TRUE` when the target container file already exists, or a
  # non-empty `definitions/` tree already sits in `outputDir`.
  definitionsDir <- file.path(outputDir, "definitions")
  hasDefinitionTree <- dir.exists(definitionsDir) &&
    any(grepl("\\.json$", list.files(definitionsDir, recursive = TRUE)))
  if (!overwrite && (file.exists(outputPath) || hasDefinitionTree)) {
    cli::cli_abort(messages$importWouldOverwriteProject(outputDir))
  }

  read <- .excelToProjectJson(projectConfigPath, projectDir = outputDir)
  jsonData <- read$jsonData
  pcDir <- read$pcDir
  filePathProps <- read$filePathProps
  conventionWorkbooks <- read$conventionWorkbooks

  # Build an in-memory project from the imported data by writing the inlined
  # JSON to a throwaway container and parsing it back. The container sits in a
  # fresh folder of its own: a section loads from `definitions/<kind>/` beside
  # the container whenever that folder exists, so a container written into
  # `outputDir` would read back the project already there instead of the
  # workbooks. `Project$new()` (not `loadProject()`) parses it without running
  # the cross-reference warning pass, so a project with dangling refs imports
  # quietly under `silent`.
  treelessDir <- tempfile("excel_import")
  dir.create(treelessDir)
  on.exit(unlink(treelessDir, recursive = TRUE), add = TRUE)
  treelessPath <- file.path(treelessDir, "Project.json")
  jsonText <- jsonlite::toJSON(
    jsonData,
    pretty = TRUE,
    auto_unbox = TRUE,
    digits = NA,
    null = "null"
  )
  writeLines(jsonText, treelessPath)
  importedProject <- Project$new(projectFilePath = treelessPath)

  # Write the imported project as a normal tree project: the slim
  # (`containerOnly`) `Project.json` container plus the `definitions/<kind>/`
  # tree, exactly what `saveProject()` and `initProject()` produce. There is one
  # canonical on-disk `Project.json` shape, so an imported project is
  # indistinguishable from any other tree project. Over an existing project the
  # tree writer deletes every definition file the workbooks do not define, so
  # the result holds the Excel state alone. The Excel sync check compares
  # the in-memory project against the workbook (see `.compareJsonToExcel()`), so
  # it needs no inlined container to diff against.
  .writeProjectTree(importedProject, outputDir, containerPath = outputPath)

  # The definitions reference models, data, and population files by a path
  # relative to the project folder, so importing into a different folder would
  # leave every one of those references dangling. Bring the referenced input
  # folders along, so the imported project runs where it was written.
  assets <- if (copyAssets) {
    .copyExcelProjectAssets(filePathProps, pcDir, outputDir, overwrite)
  } else {
    .noAssetsCopied
  }

  # Report what the import produced. Not gated on an interactive session: an
  # import run from a script is exactly the case where the call would otherwise
  # finish with no sign of what (or whether) anything was written. `silent` is
  # the way to turn it off.
  if (!silent) {
    inputFile <- .readablePath(projectConfigPath)
    outputFile <- .readablePath(outputPath)
    msg <- messages$importedProject(inputFile, outputFile)
    cli::cli_inform("{msg}")
    # The per-section counts, rendered by the project's own definitions block so
    # the summary and `print(project)` can never disagree about the labels. That
    # block prints to stdout, so it is captured and re-emitted verbatim on the
    # message stream, keeping the whole summary on one stream (and out of the way
    # of anything capturing the function's own output).
    cli::cli_verbatim(utils::capture.output(print(
      importedProject$definitions
    )))
    # The counts block lists only the sections that hold something, so the
    # sections that imported nothing are named here: a section that came out
    # empty is exactly what a reader has to see to notice that a workbook did
    # not arrive.
    empty <- .emptyProjectSections(importedProject)
    if (length(empty) > 0L) {
      msg <- messages$importEmptySections(empty)
      cli::cli_inform("{msg}")
    }
    # A workbook read under its conventional filename is content the project
    # does not declare, so a reader would otherwise have no way to know it was
    # imported.
    if (length(conventionWorkbooks) > 0L) {
      .informFormatted(messages$importUndeclaredWorkbooks(conventionWorkbooks))
    }
    if (length(assets$notCopied) > 0L) {
      msg <- messages$importUncopiedAssetFolders(assets$notCopied)
      cli::cli_warn("{msg}")
    }
    if (length(assets$notCopiedFiles) > 0L) {
      msg <- messages$importUncopiedAssetFiles(assets$notCopiedFiles)
      cli::cli_warn("{msg}")
    }
  }

  invisible(outputPath)
}

# Read an Excel project into the in-memory `Project.json` shape, doing all of
# the reading and none of the writing: every workbook the property sheet names
# is parsed into one inlined `jsonData` list with canonical ids, and nothing is
# created on disk. `importProjectFromExcel()` writes that list out as a project;
# `.compareJsonToExcel()` reads it to diff a live project against its workbooks
# without running an import.
#
# `projectDir` is where the project the workbooks describe lives (the import's
# `outputDir`). It anchors a relative `${VAR}` data folder, which is stored as
# the raw `${VAR}` and so re-expanded on every load: anchoring it to the Excel
# source instead would find a different folder after the import than before it.
#
# Returns the parsed data plus the pieces the writing half needs:
#   - jsonData            : the inlined project, ids canonicalized
#   - pcDir               : the Excel project's own folder
#   - filePathProps       : the live working folders, for the asset copy
#   - conventionWorkbooks : workbooks read under their conventional filename
#                           rather than one the property sheet names
#
# What this aborts on is a property of the workbook the caller named, so the
# aborts are attributed to the caller (`.call`) rather than to this helper, whose
# name means nothing to the reader. `importProjectFromExcel()` is the entrypoint
# a user actually calls, and its own preconditions abort under that name too, so
# threading the call keeps one import's whole error surface reading alike.
#
# @keywords internal
# @noRd
.excelToProjectJson <- function(
  projectConfigPath,
  projectDir,
  .call = rlang::caller_env()
) {
  rlang::local_error_call(.call)
  ospsuite.utils::validateIsString(projectConfigPath)

  if (!file.exists(projectConfigPath)) {
    cli::cli_abort(messages$fileNotFound(projectConfigPath))
  }

  # Read the Project.xlsx to get path settings. A corrupt or empty file makes
  # `readxl` raise a raw "zip file cannot be opened" error that names nothing
  # useful, so the workbook is opened through the check that names the path.
  .excelWorkbookSheets(projectConfigPath)
  pcExcel <- readExcel(projectConfigPath)
  pcDir <- dirname(fs::path_abs(projectConfigPath))

  # Build a lookup of Property -> Value from the Excel file
  pcProps <- stats::setNames(
    as.character(pcExcel$Value),
    as.character(pcExcel$Property)
  )

  # NULL-safe property lookup (single-bracket "[" returns NA when key absent
  # in named character; collapse that to NULL).
  prop <- function(name) {
    if (!(name %in% names(pcProps))) {
      return(NULL)
    }
    val <- pcProps[[name]]
    if (length(val) == 0 || is.na(val)) NULL else val
  }

  # The v6 layout states its schema version; a workbook without it is in the
  # esqlabsR 5 layout (or a hand-built one missing the row), which this reader
  # does not read.
  # A blank Value counts as a missing row. Excel stores a `2.0` typed into a
  # General cell as the number 2, which reads back as "2", so any spelling of
  # the number 2 is the version `2.0`; any other value names a layout this
  # reader does not know.
  schemaVersion <- prop("schemaVersion")
  if (is.null(schemaVersion) || !nzchar(trimws(schemaVersion))) {
    cli::cli_abort(messages$importNotV6Workbook(projectConfigPath))
  }
  if (!identical(suppressWarnings(as.numeric(schemaVersion)), 2)) {
    cli::cli_abort(messages$importUnsupportedSchemaVersion(
      projectConfigPath,
      schemaVersion
    ))
  }
  schemaVersion <- "2.0"

  # Read before any section, so an invalid setting aborts the read before
  # anything else is reported about the workbooks.
  defaultSolverSettings <- .readExcelDefaultSolverSettings(
    projectConfigPath,
    call = .call
  )

  # Read container metadata. `name` / `description` are top-level container
  # fields written by `exportProjectToExcel()`; read them back here so the
  # round trip restores them. An absent row (a workbook built by hand) or an
  # empty-string row (a project that carried no name/description on export)
  # both resolve to NULL, so a nameless project does not gain an empty name.
  emptyToNull <- function(x) if (is.null(x) || !nzchar(x)) NULL else x
  projectName <- emptyToNull(prop("name"))
  projectDescription <- emptyToNull(prop("description"))

  # Remove version and container metadata from file path properties
  pcProps <- pcProps[
    !names(pcProps) %in%
      c("schemaVersion", "esqlabsRVersion", "name", "description")
  ]

  configsFolder <- prop("configurationsFolder")
  if (!is.null(configsFolder)) {
    configsFolder <- .resolveConfigurationsFolder(
      configsFolder,
      pcDir,
      call = .call
    )
  }
  if (is.null(configsFolder) || !dir.exists(configsFolder)) {
    cli::cli_abort(messages$excelConfigurationsFolderWrong(projectConfigPath))
  }

  # Helper to resolve a config file path, contained under `configsFolder`.
  resolveConfigFile <- function(fileName, fieldName = "configuration file") {
    if (is.null(fileName) || is.na(fileName) || fileName == "") {
      return(NULL)
    }
    # Abort if the author-controlled filename escapes the configurations folder
    # (a `../`-climbing or absolute value); a legitimate missing file is left to
    # the caller's own existence check, so containment must run before that.
    resolved <- .resolveProjectPath(
      fileName,
      configsFolder,
      fieldName,
      call = .call
    )
    normalizePath(resolved, mustWork = FALSE)
  }

  # Build the JSON structure; schemaVersion comes from the Excel source.
  jsonData <- list(
    schemaVersion = schemaVersion,
    esqlabsRVersion = as.character(utils::packageVersion("esqlabsR"))
  )
  # Carry the container metadata through only when present, so a workbook
  # without `name` / `description` rows yields a project without them rather
  # than null-valued fields.
  if (!is.null(projectName)) {
    jsonData$name <- projectName
  }
  if (!is.null(projectDescription)) {
    jsonData$description <- projectDescription
  }
  # Likewise only when the workbook sets any, so a workbook without the sheet
  # yields a project without the field.
  if (!is.null(defaultSolverSettings)) {
    jsonData$defaultSolverSettings <- defaultSolverSettings
  }

  # Path properties from Project.xlsx split into the two container blocks: the
  # four live working folders (`filePaths`) and the seven Excel-bridge sheet
  # names (`excel`). Any other property is treated as a live working folder.
  pathProps <- as.list(pcProps)
  excelProps <- pathProps[names(pathProps) %in% .excelFilePathFields]
  filePathProps <- pathProps[!(names(pathProps) %in% .excelFilePathFields)]
  jsonData$filePaths <- filePathProps
  if (length(excelProps) > 0L) {
    jsonData$excel <- excelProps
  }

  # Every parameter-set section is there, also when its workbook is not.
  for (section in .parameterSetSectionNames()) {
    jsonData[[section]] <- list()
  }

  sections <- .excelImportSections(
    .resolvePathValue(filePathProps[["populationsFolder"]], pcDir),
    .call
  )

  # What the loop below read, and what it could not: a workbook the property sheet
  # names but that is not on disk is a section silently imported as empty, and a
  # workbook read under its conventional name that the property sheet never
  # mentions is content the project does not declare. Both are reported after the
  # loop, together with any workbook in the configurations folder nothing read.
  missingWorkbooks <- character()
  conventionWorkbooks <- character()
  readWorkbooks <- character()
  for (section in sections) {
    # When `Project.xlsx` does not name the workbook of a section (no row for
    # it, or an empty `Value` cell), look for the standard file name, such as
    # `Plots.xlsx`.
    named <- prop(section$property)
    file <- resolveConfigFile(
      named %||% .conventionalWorkbooks[[section$property]],
      fieldName = section$property
    )
    if (is.null(file)) {
      next
    }
    if (!file.exists(file)) {
      # Only a workbook the property sheet actually names: the conventional
      # filename is a fallback tried for every section, so most projects are
      # missing several of those by design.
      if (!is.null(named)) {
        missingWorkbooks <- c(missingWorkbooks, named)
      }
      next
    }
    readWorkbooks <- c(readWorkbooks, file)
    if (is.null(named)) {
      conventionWorkbooks <- c(conventionWorkbooks, basename(file))
    }
    # Opened here, once for every section, so a damaged workbook is named
    # rather than reported by whichever sheet read in `parse` reaches it first.
    .excelWorkbookSheets(file)
    jsonData <- section$parse(file, jsonData)
  }
  .checkParameterSheetIds(
    jsonData,
    vapply(
      c(
        parameterSets = "modelParamsFile",
        individualParameterSets = "individualsFile",
        applicationParameterSets = "applicationsFile"
      ),
      \(property) prop(property) %||% .conventionalWorkbooks[[property]],
      character(1)
    ),
    .call
  )
  if (length(missingWorkbooks) > 0L) {
    .warnFormatted(
      messages$importMissingWorkbooks(missingWorkbooks),
      "esqlabsR_importMissingWorkbooks"
    )
  }
  unconsumedWorkbooks <- .unconsumedExcelWorkbooks(
    configsFolder,
    c(projectConfigPath, readWorkbooks)
  )
  if (length(unconsumedWorkbooks) > 0L) {
    .warnFormatted(
      messages$importUnconsumedWorkbooks(unconsumedWorkbooks),
      "esqlabsR_importUnconsumedWorkbooks"
    )
  }

  # Observed data. The project records a single `dataFile` (an experimental-data
  # workbook) and a `dataImporterConfigurationFile` under `dataFolder`, not a
  # per-section workbook, so it is parsed outside the `sections` loop. The
  # importer reifies it as one `excel` observed-data definition keyed by the id
  # taken from the data file name, listing the workbook's sheets; the loader
  # resolves the `file` / `importerConfiguration` paths against `dataFolder`.
  jsonData <- .parseExcelObservedData(jsonData, prop, pcDir, projectDir)

  # Canonicalize every id (and every reference to one) so the imported project
  # uses safe, lowercase, single-path-segment ids. This is the same transform
  # the authoring API applies, run here because the definition-file tree keys files
  # by id and so requires canonical ids; applying it to definitions and
  # references together keeps foreign keys resolvable (a reference made from the
  # same Excel spelling as its definition still resolves). Excel ids that were
  # not already canonical (e.g. `Global`, `Aciclovir_PVB`) become `global`,
  # `aciclovir_pvb`.
  jsonData <- .canonicalizeProjectJsonIds(jsonData)
  jsonData <- .dataCombinedPathsAsOutputPathIds(jsonData)

  # An observed curve that names no data set is kept as authored, so a user who
  # can still supply the missing piece is not silently robbed of the row. But
  # nothing else would tell them why the freshly imported project is invalid, so
  # say it here rather than leaving it to be discovered at the next call. After
  # canonicalization, so the ids named are the ids the tree and
  # `validateProject()` use.
  .warnIncompleteObservedCurves(jsonData$dataCombined)

  list(
    jsonData = jsonData,
    pcDir = pcDir,
    filePathProps = filePathProps,
    conventionWorkbooks = conventionWorkbooks
  )
}

#' Export a Project to Excel files
#'
#' @description Writes a `Project` as Excel configuration files.
#'
#'   The output folder, and the names of the Excel files, are set in the `excel`
#'   settings of the project.
#'
#'   The top-level workbook is named after the project file, so a project loaded
#'   from `MyStudy.json` exports `MyStudy.xlsx`.
#'
#'   The project's `defaultSolverSettings` are written to a
#'   `DefaultSolverSettings` sheet of that workbook, one row per setting. A
#'   scenario's own `solverSettings` are not written and are lost on re-import.
#'
#' @param project A `Project` object.
#' @param outputDir Directory where the Excel files will be created. Defaults to
#'   the directory of the source JSON file.
#' @param overwrite Logical. If `TRUE`, existing Excel files are replaced. If
#'   `FALSE` (default), the export stops with an error when a file it would
#'   write already exists.
#' @param silent Logical. If `TRUE`, suppresses informational messages. Defaults
#'   to `FALSE`.
#'
#' @returns Invisibly returns the path to the created workbook.
#' @export
#' @family projectPersistence
exportProjectToExcel <- function(
  project,
  outputDir = NULL,
  overwrite = FALSE,
  silent = FALSE
) {
  ospsuite.utils::validateIsOfType(project, "Project")

  if (is.null(outputDir)) {
    outputDir <- project$info$projectDirPath %||% "."
  }

  # The side-car is named after the project file, so a project loaded from
  # `MyStudy.json` exports `MyStudy.xlsx`. That is the pairing `projectStatus()`
  # reads back, so exporting produces the workbook the status check then
  # compares against.
  workbookName <- .excelSideCarName(project$info$projectFilePath)
  projConfigPath <- file.path(outputDir, workbookName)

  # Resolved first, so a name the export cannot use stops it before anything is
  # written.
  files <- .excelExportFiles(project, outputDir)

  # Guard against silently overwriting existing workbooks. Every workbook is
  # written with `writexl::write_xlsx()`, which replaces the target file
  # wholesale, and the default `outputDir` is the project's own directory, so a
  # bare `exportProjectToExcel(project)` would overwrite the project's own
  # workbooks, hand-edits included.
  workbooks <- c(as.character(fs::path_abs(projConfigPath)), files)
  existing <- unname(workbooks[file.exists(workbooks)])
  if (!overwrite && length(existing) > 0L) {
    cli::cli_abort(messages$exportWouldOverwriteFiles(existing))
  }

  # Written before the workbooks, so a CSV file that cannot be written (open in
  # Excel, for instance) leaves them as they were.
  populationObjectFiles <- project$exportPopulationObjects(outputDir, overwrite)

  # --- Project.xlsx ---
  # Version metadata rows
  props <- c("schemaVersion", "esqlabsRVersion")
  vals <- c("2.0", as.character(utils::packageVersion("esqlabsR")))
  descs <- c(
    "Project structure schema version",
    "esqlabsR version used to generate this file"
  )

  # Container metadata rows. `name` and `description` are top-level container
  # fields; writing them here (and reading them back on import) keeps the
  # round trip lossless for the project's human-readable metadata.
  props <- c(props, "name", "description")
  vals <- c(vals, project$info$name %||% "", project$info$description %||% "")
  descs <- c(descs, "Project name", "Project description")

  # File path property rows. Both container blocks are written into the single
  # `Project.xlsx` Property table: the live working folders (`filePaths`) and
  # the Excel-bridge sheet names (`excel`). Re-importing reads them back and
  # re-splits them into the two blocks.
  #
  # An empty cell reads back as a value that is not set. A working folder stored
  # as `""` is set: it is the project folder itself, so it is written as `"."`,
  # which names the same folder.
  workingFolders <- c(
    "simulationsFolder",
    "dataFolder",
    "outputFolder",
    "populationsFolder"
  )
  pathPropsData <- c(.extractFilePathsData(project), .extractExcelData(project))
  pathPropsData <- .withDeclaredWorkbookProps(pathPropsData, project)
  for (propName in names(pathPropsData)) {
    props <- c(props, propName)
    value <- pathPropsData[[propName]]$value
    if (propName %in% workingFolders && identical(value, "")) {
      value <- "."
    }
    vals <- c(vals, value %||% "")
    descs <- c(descs, pathPropsData[[propName]]$description %||% "")
  }
  projConfigDf <- data.frame(
    Property = props,
    Value = vals,
    Description = descs,
    stringsAsFactors = FALSE
  )
  # The project's `defaultSolverSettings` go on a sheet of their own, after the
  # Property table (which every reader takes as the first sheet). Re-importing
  # reads them back, so the round trip keeps how the project solves.
  projSheets <- list(Project = projConfigDf)
  projSheets[[.defaultSolverSettingsSheet]] <- .defaultSolverSettingsToExcelDf(
    project$defaultSolverSettings
  )
  .writeExcel(projSheets, projConfigPath)

  # --- ModelParameters.xlsx ---
  # The general `parameterSets` section is exported as one workbook, one sheet
  # per set. Re-importing reads them all back into the same section. The
  # individual and application parameter sets go to Individuals.xlsx and
  # Applications.xlsx below.
  parameterSets <- project$definitions$parameterSets
  if (length(parameterSets) == 0L) {
    parameterSets <- .placeholderSet()
  }
  .writeExcel(
    .parameterStructuresToExcelSheets(parameterSets),
    files[["modelParamsFile"]]
  )

  # --- InitialConditions.xlsx ---
  # One sheet per initial-condition set. The tolerant columns (`Is Present`,
  # `Scale Divisor`, `Neg. Values Allowed`) are regenerated with defaults, so
  # they are not preserved across an export/import round-trip.
  initialConditions <- project$definitions$initialConditions
  if (length(initialConditions) == 0L) {
    initialConditions <- .placeholderSet()
  }
  .writeExcel(
    .initialConditionsToExcelSheets(initialConditions),
    files[["initialConditionsFile"]]
  )

  # --- Individuals.xlsx ---
  # The `IndividualBiometrics` sheet lists the individuals, and its
  # `ParameterSets` column names the sets each one uses. Every other sheet is an
  # individual parameter set. The biometrics sheet is written even when the
  # project has no individual.
  individuals <- .individualsToExcelDf(project$definitions$individuals)
  .writeExcel(
    c(
      list(IndividualBiometrics = individuals),
      .parameterStructuresToExcelSheets(
        project$definitions$individualParameterSets
      )
    ),
    files[["individualsFile"]]
  )

  # --- Populations.xlsx ---
  .writeExcel(
    .populationsToExcelSheets(project$definitions$populations),
    files[["populationsFile"]]
  )

  # --- Scenarios.xlsx ---
  outputPaths <- project$definitions$outputPaths
  scenSheets <- list(
    Scenarios = .scenarioConfigurationsToExcelDf(project$definitions$scenarios),
    OutputPaths = data.frame(
      OutputPathId = as.character(names(outputPaths)),
      OutputPath = as.character(unlist(outputPaths, use.names = FALSE)),
      stringsAsFactors = FALSE
    )
  )
  # The sheet has no solver-settings columns, so a scenario carrying a block
  # loses it here. Say which scenarios, rather than letting a re-import come
  # back quietly solving differently.
  withSolverSettings <- names(Filter(
    function(sc) length(sc$solverSettings) > 0L,
    project$definitions$scenarios
  ))
  if (length(withSolverSettings) > 0L) {
    .warnFormatted(
      messages$exportScenarioSolverSettings(withSolverSettings),
      "esqlabsR_exportScenarioSolverSettings"
    )
  }
  .writeExcel(scenSheets, files[["scenariosFile"]])

  # --- Applications.xlsx ---
  # The `ApplicationProtocols` sheet lists the applications, and its
  # `ParameterSets` column names the sets each one uses. Every other sheet is an
  # application parameter set. The protocols sheet is written even when the
  # project has no application.
  applications <- .applicationsToExcelDf(project$definitions$applications)
  .writeExcel(
    c(
      list(ApplicationProtocols = applications),
      .parameterStructuresToExcelSheets(
        project$definitions$applicationParameterSets
      )
    ),
    files[["applicationsFile"]]
  )

  # --- Plots.xlsx ---
  # The three plots sections are keyed lists; render each back to the Excel
  # sheet shape (`DataCombined` long-format, `plotConfiguration`, `plotGrids`)
  # so the export round-trips through `.parseExcelPlots()`.
  plotGrids <- .unwrapDefinitionList(project$definitions$plotGrids)
  # A grid's plot ids share one comma-separated cell. Join them with the
  # escapes the import reads back, so a comma inside an id does not split it.
  # A grid that names no plots keeps an empty cell.
  for (gridId in names(plotGrids)) {
    gridPlots <- plotGrids[[gridId]]$plots
    if (length(gridPlots) > 0L) {
      plotGrids[[gridId]]$plots <- .formatArrayToCommaList(gridPlots)
    }
  }
  plotSheets <- list(
    DataCombined = .dataCombinedToExcelDf(
      .unwrapDefinitionList(project$definitions$dataCombined)
    ),
    plotConfiguration = .plotEntriesToExcelDf(
      .unwrapDefinitionList(project$definitions$plots),
      .plotConfigurationSheetColumns
    ),
    plotGrids = .plotEntriesToExcelDf(plotGrids, .plotGridsSheetColumns)
  )
  .writeExcel(plotSheets, files[["plotsFile"]])

  # --- ParameterIdentification.xlsx ---
  # The nested PI section becomes three `taskId`-joined sheets, inverted on
  # import by `.parseExcelParameterIdentification()`.
  piSheets <- .parameterIdentificationToExcelSheets(
    .unwrapDefinitionList(project$definitions$parameterIdentification)
  )
  .writeExcel(piSheets, files[["parameterIdentificationFile"]])

  if (interactive() && !silent) {
    relPath <- fs::path_rel(projConfigPath, start = getwd())
    msg <- messages$restoredProjectConfiguration(
      project$info$projectFilePath %||% "Project",
      relPath
    )
    cli::cli_inform("{msg}")
  }
  # Not tied to an interactive session: these are data files beside the
  # workbooks, which the caller has no other sign of.
  if (!silent && length(populationObjectFiles) > 0L) {
    cli::cli_inform(messages$exportedPopulationFiles(
      basename(populationObjectFiles),
      .readablePath(dirname(populationObjectFiles[[1]]))
    ))
  }

  invisible(projConfigPath)
}

#' Write the unsaved population objects to the CSV files of an Excel export
#'
#' The files go to the populations folder as the exported workbook names it,
#' resolved against `outputDir`, so a project imported into `outputDir` finds
#' them. The objects stay unsaved. Each file is recorded as the population's own,
#' so a later `saveProject()` or a second export may replace it.
#'
#' Every check is made before anything is written. A file that another
#' population reads stops the export into any folder, because the individuals of
#' that population would change. In the populations folder of the project itself
#' the rule of `saveProject()` holds as well: a file that is not the
#' population's own is never replaced, whatever `overwrite` is.
#'
#' @param outputDir Directory the project is exported to.
#' @param overwrite Whether the export may replace existing files.
#' @returns Character vector of the absolute paths written, named by population
#'   id.
#' @keywords internal
#' @noRd
.exportPopulationObjects <- function(
  self,
  private,
  outputDir,
  overwrite,
  .call
) {
  rlang::local_error_call(.call)
  ids <- names(private$.pendingPopulations)
  if (length(ids) == 0L) {
    return(character())
  }
  # Read through `paths` first, which refuses a folder outside the project.
  ownFolder <- self$paths$populationsFolder
  folder <- .resolvePathValue(
    private$.filePathsData$populationsFolder$value,
    outputDir
  )
  if (is.null(folder)) {
    cli::cli_abort(messages$unsavedDataNoFolder("population", ids))
  }
  isOwnFolder <- .samePath(folder, ownFolder)

  populations <- private$.getSection("populations")
  files <- vapply(
    ids,
    \(id) .resolveProjectPath(populations[[id]]$file, folder, "file"),
    character(1)
  )
  for (id in ids) {
    .assertStagedCopyExists("population", id, private$.pendingPopulations[[id]])
    # In another folder, `overwrite` decides below whether an existing file may be
    # replaced.
    .assertPopulationFileFree(
      id,
      populations[[id]]$file,
      populations,
      folder,
      ownedFiles = if (isOwnFolder) {
        private$.pendingPopulationsOwnedFiles[[id]]
      } else {
        .existingDataFiles(files[[id]])
      },
      atSave = TRUE
    )
  }
  existing <- unlist(lapply(files, .existingDataFiles), use.names = FALSE)
  if (!overwrite && length(existing) > 0L) {
    cli::cli_abort(messages$exportWouldOverwriteFiles(existing))
  }

  for (id in ids) {
    fileFolder <- dirname(files[[id]])
    dir.create(fileFolder, recursive = TRUE, showWarnings = FALSE)
    temporaryFile <- .copyNextToTarget(
      private$.pendingPopulations[[id]],
      files[[id]],
      id
    )
    if (
      is.null(temporaryFile) || !.moveOverTarget(temporaryFile, files[[id]])
    ) {
      cli::cli_abort(messages$unsavedDataWriteFailed(
        "population",
        id,
        files[[id]]
      ))
    }
    private$.pendingPopulationsOwnedFiles[[id]] <- union(
      private$.pendingPopulationsOwnedFiles[[id]],
      .populationFilesRead(populations[[id]], fileFolder)
    )
  }
  files
}

# The standard folder and names of the Excel workbooks, by property. They are
# used for each name a project does not give, because the `excel` block of
# `Project.json` is optional.
#
# @keywords internal
# @noRd
.conventionalWorkbooks <- c(
  configurationsFolder = "Configurations/",
  modelParamsFile = "ModelParameters.xlsx",
  individualsFile = "Individuals.xlsx",
  populationsFile = "Populations.xlsx",
  scenariosFile = "Scenarios.xlsx",
  applicationsFile = "Applications.xlsx",
  plotsFile = "Plots.xlsx",
  parameterIdentificationFile = "ParameterIdentification.xlsx",
  initialConditionsFile = "InitialConditions.xlsx"
)

# The container path fields that belong to the Excel import/export bridge
# (the `excel` block).
.excelFilePathFields <- names(.conventionalWorkbooks)

#' The folder an Excel project keeps its workbooks in
#'
#' The `${VAR}` form is the sanctioned way to name a folder outside the project.
#'
#' @param folder The value of `configurationsFolder`.
#' @param baseDir The folder of the top-level workbook.
#' @param call The frame an error is attributed to.
#' @returns The absolute path of the folder.
#' @keywords internal
#' @noRd
.resolveConfigurationsFolder <- function(
  folder,
  baseDir,
  call = rlang::caller_env()
) {
  resolved <- if (.declaresEnvVarPath(folder)) {
    .resolvePathValue(folder, baseDir)
  } else {
    .resolveProjectPath(folder, baseDir, "configurationsFolder", call = call)
  }
  normalizePath(resolved, mustWork = FALSE)
}

# The folder and workbook names an export of a project uses: each value of its
# `excel` block, or the standard one where the block gives none.
#
# @keywords internal
# @noRd
.exportedWorkbookNames <- function(excel) {
  names <- .conventionalWorkbooks
  for (property in names(names)) {
    if (!.isBlankCell(excel[[property]])) {
      names[[property]] <- excel[[property]]
    }
  }
  names
}

#' Where an Excel export writes each workbook
#'
#' Takes the folder and the names from the `excel` block of the project, and the
#' standard ones (`.conventionalWorkbooks`) where the block gives none. Stops
#' on:
#'
#' - a folder with an environment variable that is not set, because the export
#'   would write to a folder other than the one meant,
#' - a name that leaves its folder,
#' - a name that does not end in `.xlsx`, because the import would read an
#'   `.xls` file in the wrong format,
#' - two workbooks with one path. Letter case is ignored in that comparison,
#'   because Windows and macOS do not tell such files apart.
#'
#' @param project The `Project` being exported.
#' @param outputDir The folder of the export, which holds the top-level workbook.
#' @param call The frame an error is attributed to.
#' @returns The absolute path of each of the eight workbooks, by property.
#' @keywords internal
#' @noRd
.excelExportFiles <- function(
  project,
  outputDir,
  call = rlang::caller_env()
) {
  names <- .exportedWorkbookNames(.excelToJson(project))
  folderName <- names[["configurationsFolder"]]
  variables <- setdiff(.envVarNamesInPath(folderName), "PATH")
  notSet <- variables[!nzchar(Sys.getenv(variables))]
  if (length(notSet) > 0L) {
    cli::cli_abort(
      messages$exportFolderVariableNotSet(folderName, notSet),
      call = call
    )
  }
  folder <- .resolveConfigurationsFolder(
    folderName,
    outputDir,
    call = call
  )
  workbooks <- names[names(names) != "configurationsFolder"]

  notXlsx <- workbooks[tolower(fs::path_ext(workbooks)) != "xlsx"]
  if (length(notXlsx) > 0L) {
    cli::cli_abort(
      messages$exportWorkbookNotXlsx(names(notXlsx), notXlsx),
      call = call
    )
  }

  files <- vapply(
    names(workbooks),
    function(property) {
      .resolveProjectPath(workbooks[[property]], folder, property, call = call)
    },
    character(1)
  )
  paths <- tolower(fs::path_abs(files))
  clashes <- split(workbooks, factor(paths, unique(paths)))
  clashes <- clashes[lengths(clashes) > 1L]
  if (length(clashes) > 0L) {
    cli::cli_abort(messages$exportWorkbooksShareFile(clashes), call = call)
  }

  files
}

#' Add the workbook-naming properties a project's containers leave unset
#'
#' The `Project.xlsx` Property table is where a project names its
#' experimental-data workbook (`dataFile`, with an optional
#' `dataImporterConfigurationFile`). A project imported from Excel carries those
#' rows in its container blocks, but a project authored in JSON keeps the data
#' source inside the observed-data definition itself. Writing only the container
#' blocks would then export a project that declares no observed data, and
#' re-importing it drops the section without a word, since the importer's
#' missing-data warning fires only for a `dataFile` that is declared. So derive
#' the missing rows from the definitions themselves.
#'
#' The table also names the folder with the workbooks and each workbook. The
#' export always writes all of them, so it always names all of them, with the
#' standard names (`.conventionalWorkbooks`) where the project gives none: the
#' import reads no workbook when the folder is not named, and reports a workbook
#' it reads without being named as one to rename or remove.
#'
#' A container value wins: only a property the containers leave blank is added.
#'
#' The Property table holds one experimental-data workbook, so a project
#' declaring several observed-data sources cannot state them all. The first
#' `excel` source is written and the rest are named in a warning.
#'
#' @param pathProps Property records collected from the container blocks, as
#'   `name -> list(value, description)`.
#' @param project A `Project` object.
#' @returns `pathProps` with the missing records added.
#' @keywords internal
#' @noRd
.withDeclaredWorkbookProps <- function(pathProps, project) {
  descriptions <- c(
    dataFile = paste(
      "Name of the excel file with experimental data.",
      "Must be located in the \"dataFolder\""
    ),
    dataImporterConfigurationFile = paste(
      "Name of data importer configuration file in xml format used to load",
      "the data. Must be located in the \"dataFolder\""
    )
  )
  blank <- function(name) .isBlankCell(pathProps[[name]]$value)

  observed <- .unwrapDefinitionList(
    project$definitions$observedDataSources
  ) %||%
    list()
  excelSources <- Filter(
    function(entry) identical(entry$type, "excel") && !.isBlankCell(entry$file),
    observed
  )
  if (blank("dataFile") && length(excelSources) > 0L) {
    primary <- excelSources[[1L]]
    pathProps$dataFile <- list(
      value = primary$file,
      description = descriptions[["dataFile"]]
    )
    if (!.isBlankCell(primary$importerConfiguration)) {
      pathProps$dataImporterConfigurationFile <- list(
        value = primary$importerConfiguration,
        description = descriptions[["dataImporterConfigurationFile"]]
      )
    }
  }

  # Every declaration the single `dataFile` row cannot carry: the remaining
  # `excel` sources, and every `pkml` one.
  declaredFile <- pathProps$dataFile$value
  unrepresented <- if (.isBlankCell(declaredFile)) {
    observed
  } else {
    Filter(
      function(entry) {
        !(identical(entry$type, "excel") && identical(entry$file, declaredFile))
      },
      observed
    )
  }
  if (length(unrepresented) > 0L) {
    .warnFormatted(
      messages$exportUndeclaredObservedData(
        vapply(
          unrepresented,
          \(e) e$id,
          character(1L),
          USE.NAMES = FALSE
        )
      ),
      "esqlabsR_exportUndeclaredObservedData"
    )
  }

  for (property in names(.conventionalWorkbooks)) {
    if (blank(property)) {
      pathProps[[property]] <- list(value = .conventionalWorkbooks[[property]])
    }
  }

  pathProps
}

# Compare an in-memory project against its Excel side-car and report whether
# they are in sync. Drives the Excel axis of `projectStatus()` (via
# `.projectSyncStatus()`), returning the
# `list(excel_in_sync = <logical>, details = <list>)` contract.
#
# The comparison is one-way and container-shape-independent: "would re-exporting
# the current in-memory project change the workbook?". Both sides are the same
# in-memory serialization (`.projectToJson()`) of a loaded project:
#   - memory side: the live `project`, so the comparison reflects the project as
#     it is now (unsaved edits included), not the on-disk container;
#   - Excel side: the side-car workbook read into a `Project` and serialized the
#     same way.
# Serializing both from an in-memory project (rather than reading a container
# file raw) is what makes the comparison container-shape-independent: a tree
# project's on-disk container keeps every section emptied (the tree owns them),
# so reading either container raw would blind the comparison and report false
# drift on every section. The volatile `esqlabsRVersion` is ignored.
#
# Nothing is written: a read-only question is answered by reading. The workbooks
# are parsed into an inlined container (`.excelToProjectJson()`) and that
# container is parsed into a `Project` directly, so a status check costs one
# workbook read rather than a whole definitions tree written to a temporary
# directory, re-read, and deleted.
#
# @keywords internal
# @noRd
.compareJsonToExcel <- function(project, projectConfigPath, silent = FALSE) {
  projectDir <- dirname(fs::path_abs(projectConfigPath))
  excelJson <- .excelToProjectJson(
    projectConfigPath,
    projectDir = projectDir
  )$jsonData

  # The container is parsed against a directory that does not exist, so every
  # section resolves to the one inlined in it. Pointing this at the real project
  # folder would instead resolve each section against the `definitions/` tree
  # sitting beside the workbooks, which is the very thing being compared: the
  # Excel side would read back the memory side and never report drift.
  treelessDir <- tempfile("excel_compare")
  excelProject <- Project$new(
    sections = .parseProjectSections(
      excelJson,
      jsonPath = file.path(treelessDir, "Project.json"),
      projectDirPath = treelessDir
    )
  )

  # Both sides go through `.projectToJson()`, so they are compared in one shape
  # regardless of how either container is stored on disk. The memory side is the
  # live `project`, so the comparison reflects unsaved edits too.
  originalJsonObj <- .projectToJson(project)
  currentJsonObj <- .projectToJson(excelProject)

  # Both sides canonicalize every id (via `.canonicalizeProjectJsonIds()`) so id
  # canonicalization is never counted as drift (which would make an otherwise
  # in-sync project report out-of-sync). An already-canonical id is unchanged,
  # so this is a no-op for a canonical project. Warnings are suppressed (an
  # in-place re-canonicalization of an already-canonical id emits none anyway).
  originalJsonObj <- suppressWarnings(
    .canonicalizeProjectJsonIds(originalJsonObj)
  )
  currentJsonObj <- suppressWarnings(
    .canonicalizeProjectJsonIds(currentJsonObj)
  )
  # The workbook side names a DataCombined output by its output-path id wherever
  # one id has that path, so the memory side is read the same way: a curve
  # written as the path and one written as that path's id show the same output.
  originalJsonObj <- .dataCombinedPathsAsOutputPathIds(originalJsonObj)
  currentJsonObj <- .dataCombinedPathsAsOutputPathIds(currentJsonObj)

  # A folder or workbook name that a side does not give stands for the standard
  # name, which is the one an export writes for it.
  originalJsonObj$excel <- as.list(.exportedWorkbookNames(
    originalJsonObj$excel
  ))
  currentJsonObj$excel <- as.list(.exportedWorkbookNames(currentJsonObj$excel))

  # Both sides are compared with their object keys in one order, because the
  # order a record's fields sit in carries no meaning and the round trip does not
  # preserve it: a sheet has one column order (the union of every record's
  # fields), so a record whose own fields are ordered differently comes back
  # reordered. Only named lists are sorted; an array's order is meaningful (a
  # task's parameter list) and is left as it is.
  originalJsonObj <- .sortJsonKeys(originalJsonObj)
  currentJsonObj <- .sortJsonKeys(currentJsonObj)

  # And in the same spirit for the sections held as arrays (`scenarios`,
  # `individuals`, `populations`, `observedDataSources`): which definition comes first
  # carries no meaning either. A tree project holds one file per definition, so
  # its order is the order the filesystem lists them in, while a workbook's is
  # the order its rows were typed. Only these top-level sections are reordered;
  # an array inside a definition keeps its order.
  originalJsonObj <- .sortJsonSections(originalJsonObj)
  currentJsonObj <- .sortJsonSections(currentJsonObj)

  # Finally, both sides are compared as the JSON they would be written as rather
  # than as the R values behind it, because `jsonlite` narrows a whole double to
  # an integer on the way back in: a `250` that reached one side through a file
  # and the other straight from a workbook is the same number stored as two
  # types. Encoding and decoding both sides the same way settles that, and
  # neither side touches disk to do it.
  originalJsonObj <- .asWrittenJson(originalJsonObj)
  currentJsonObj <- .asWrittenJson(currentJsonObj)

  # Remove esqlabsRVersion -- it changes with package updates and would cause
  # false out-of-sync reports
  originalJsonObj[["esqlabsRVersion"]] <- NULL
  currentJsonObj[["esqlabsRVersion"]] <- NULL

  if (identical(originalJsonObj, currentJsonObj)) {
    result <- list(
      excel_in_sync = TRUE,
      details = list()
    )
    if (!silent) {
      cli::cli_inform(messages$excelInSync())
    }
  } else {
    fileChanges <- list()
    dataChanges <- list()
    fileStatus <- list()

    originalFiles <- names(originalJsonObj)
    currentFiles <- names(currentJsonObj)

    missingFiles <- setdiff(originalFiles, currentFiles)
    for (file in missingFiles) {
      fileChanges[[file]] <- "Section missing in current Excel"
      fileStatus[[file]] <- "out-of-sync"
    }

    addedFiles <- setdiff(currentFiles, originalFiles)
    for (file in addedFiles) {
      fileChanges[[file]] <- "New section not present in snapshot"
      fileStatus[[file]] <- "out-of-sync"
    }

    commonFiles <- intersect(originalFiles, currentFiles)

    for (file in commonFiles) {
      if (!(file %in% names(fileStatus))) {
        fileStatus[[file]] <- "in-sync"
      }
      if (!identical(originalJsonObj[[file]], currentJsonObj[[file]])) {
        fileStatus[[file]] <- "out-of-sync"
        dataChanges[[file]] <- "data differs"
      }
    }

    differences <- list(
      file_status = fileStatus,
      file_changes = if (length(fileChanges) > 0) fileChanges else NULL,
      data_changes = if (length(dataChanges) > 0) dataChanges else NULL
    )

    result <- list(
      excel_in_sync = FALSE,
      details = differences
    )

    if (!silent) {
      cli::cli_warn(messages$excelNotInSync())

      cli::cli_h2("File Sync Status:")
      for (file in names(fileStatus)) {
        status_text <- fileStatus[[file]]
        if (status_text == "in-sync") {
          cli::cli_text(
            "{.green {cli::symbol$tick}} {file}: {status_text}"
          )
        } else {
          cli::cli_text(
            "{.red {cli::symbol$cross}} {file}: {status_text}"
          )
        }
      }

      cli::cli_h2("Suggested Actions:")
      cli::cli_text("To resolve these differences, you can:")
      cli::cli_ul()
      cli::cli_li(
        "{.run importProjectFromExcel(overwrite = TRUE)} - Update JSON from \\
        Excel files."
      )
      cli::cli_li(
        "{.run exportProjectToExcel(overwrite = TRUE)} - Recreate Excel files \\
        from JSON."
      )
      cli::cli_end()
    }
  }

  invisible(result)
}

# Sort the keys of every named list in a JSON-shaped structure, recursively, so
# two structures that differ only in field order compare equal. An unnamed list
# is an array, whose order is part of its meaning, so it is recursed into but not
# reordered. Sorted in the C locale so the order does not depend on the session's.
#
# @keywords internal
# @noRd
.sortJsonKeys <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  x <- lapply(x, .sortJsonKeys)
  names <- names(x)
  if (is.null(names) || anyNA(names) || !all(nzchar(names))) {
    return(x)
  }
  x[order(names, method = "radix")]
}

# Put every top-level array-shaped section in one order, so the two sides of the
# Excel comparison are not read as drifting over which definition comes first.
# Records are ordered by their own serialized content rather than by an id
# field, which needs no per-section knowledge and is exactly as discriminating:
# two sections holding the same records sort the same, and two holding different
# ones are reported as differing either way.
#
# Only the top level is touched. An array inside a definition (a PI task's
# parameter list) is ordered on purpose and left alone.
#
# @keywords internal
# @noRd
.sortJsonSections <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  for (name in names(x)) {
    section <- x[[name]]
    isArraySection <- is.list(section) &&
      length(section) > 1L &&
      is.null(names(section))
    if (!isArraySection) {
      next
    }
    # `digits = NA` for the same reason `.asWrittenJson()` passes it: the key has
    # to be as discriminating as the comparison it feeds. At jsonlite's default
    # of 4 decimal places two records differing only past that share a key, and
    # a stable sort then leaves each side in its own source order.
    keys <- vapply(
      section,
      function(record) {
        as.character(jsonlite::toJSON(
          record,
          auto_unbox = TRUE,
          digits = NA,
          null = "null"
        ))
      },
      character(1)
    )
    x[[name]] <- section[order(keys, method = "radix")]
  }
  x
}

# Re-read a serialized project as the JSON it would be written as. Encoding and
# decoding a value settles the storage type the way a written file would (a
# whole double comes back an integer), so two objects built along different
# routes are comparable on their content rather than on how they were built.
#
# @keywords internal
# @noRd
.asWrittenJson <- function(x) {
  jsonlite::fromJSON(
    jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA, null = "null"),
    simplifyVector = FALSE
  )
}

# Excel <-> JSON bridge: sync helper ----

#' Check a loaded project for unsaved changes and outdated Excel files
#'
#' @description Prints a report of how the `Project` in your R session
#'   compares to the files on disk, in two parts:
#'
#'   - project vs. saved files: whether the project carries changes that have
#'     not been saved with [saveProject()] yet. Reported as `NA` for a project
#'     that exists only in the R session, without a folder on disk.
#'   - project vs. Excel: when the project has a `Project.xlsx` Excel file,
#'     whether that file still matches the current project (one-way: would
#'     exporting again change it). Reported as `NA` when there is no Excel
#'     file or it cannot be read.
#'
#'   `projectStatus()` only reports; it never changes any files. To save your
#'   changes, call [saveProject()]; to bring the Excel files up to date, call
#'   [exportProjectToExcel()] or [importProjectFromExcel()].
#'
#' @param project A `Project` object.
#' @param silent Logical. If `TRUE`, suppresses the printed report and only
#'   returns the structured result (the same shape as `project$status`).
#'   Defaults to `FALSE`.
#'
#' @returns Invisibly, a `list(tree_in_sync, excel_in_sync, details)` (see
#'   the `status` field of [Project]).
#' @export
#' @family projectPersistence
#' @seealso [saveProject()], [exportProjectToExcel()],
#'   [importProjectFromExcel()].
#' @examples
#' \dontrun{
#' project <- loadProject("Project.json")
#' projectStatus(project) # readable report
#' project$status # the same information as a structured list
#' }
projectStatus <- function(project, silent = FALSE) {
  ospsuite.utils::validateIsOfType(project, "Project")
  invisible(.projectSyncStatus(project, silent = silent))
}

#' Two-axis sync-status engine behind `projectStatus()` and `project$status`
#'
#' Reports both sync axes of an explicit-save project:
#'   - memory vs. tree: whether there are unsaved in-memory edits, driven by
#'     the project's internal dirty bit;
#'   - memory vs. Excel: whether a configured `Project.xlsx` side-car is a stale
#'     export of the current project, reusing the `.compareJsonToExcel()`
#'     comparison (`NA` when there is no side-car or it cannot be read).
#'
#' @param project A `Project` object.
#' @param silent Logical. If `TRUE`, suppresses the printed report.
#' @returns Invisibly a named list with `tree_in_sync` (logical),
#'   `excel_in_sync` (logical, or `NA` when there
#'   is no Excel side-car to compare against, or when it cannot be
#'   read/compared) and `details` (per-axis differences, empty when both axes
#'   are in sync). When not `silent`, both axes are reported and a comparison
#'   failure surfaces a warning.
#' @keywords internal
#' @noRd
.projectSyncStatus <- function(project, silent = FALSE) {
  result <- list(tree_in_sync = NA, excel_in_sync = NA, details = list())

  # Axis 1: memory vs. tree. The dirty bit is the divergence signal.
  jsonPath <- project$info$projectFilePath
  result$tree_in_sync <- !project$isModified()
  if (!result$tree_in_sync) {
    result$details$tree <- "unsaved in-memory edits"
  }

  if (!silent) {
    if (result$tree_in_sync) {
      cli::cli_alert_success(messages$syncTreeClean())
    } else {
      cli::cli_alert_warning(messages$syncTreeDirty())
    }
  }

  # Axis 2: memory vs. Excel side-car.
  if (!file.exists(jsonPath)) {
    if (!silent) {
      cli::cli_alert_info(messages$syncNoExcel())
    }
    return(invisible(result))
  }

  # Derive the Excel side-car by swapping the extension to `.xlsx`. Using
  # `path_ext_set` (rather than a `.json`-only substitution) keeps the
  # derivation correct for a container with any extension, so such a project
  # does not mistake itself for its own Excel side-car.
  excelPath <- file.path(dirname(jsonPath), .excelSideCarName(jsonPath))
  if (!file.exists(excelPath)) {
    if (!silent) {
      cli::cli_alert_info(messages$syncNoExcel(excelPath))
    }
    return(invisible(result))
  }

  # A corrupt or unreadable Excel side-car cannot be compared. Report that
  # honestly as `NA` (the documented "cannot compare" state) rather than
  # claiming the project is in sync, and surface a warning in the non-silent
  # branch so the failure is not swallowed.
  compareError <- NULL
  excelStatus <- tryCatch(
    .compareJsonToExcel(
      project = project,
      projectConfigPath = excelPath,
      silent = TRUE
    ),
    error = function(e) {
      compareError <<- e
      NULL
    }
  )

  if (!is.null(compareError)) {
    result$excel_in_sync <- NA
    if (!silent) {
      cli::cli_warn(
        c(
          "Cannot compare the Excel configuration files to the project.",
          "i" = "The {.field excel_in_sync} status is reported as {.val NA}."
        ),
        parent = compareError
      )
    }
    return(invisible(result))
  }

  result$excel_in_sync <- isTRUE(excelStatus$excel_in_sync)
  if (!result$excel_in_sync) {
    result$details$excel <- excelStatus$details
  }

  if (!silent) {
    if (result$excel_in_sync) {
      cli::cli_inform(messages$excelInSync())
    } else {
      cli::cli_alert_warning("Excel files differ from the project.")
    }
  }

  invisible(result)
}

# Excel <-> JSON bridge: internal helpers ----

#' Canonicalize every id and id-reference in an imported `Project.json` list
#'
#' Runs `.canonicalizeOneId()` over the keyed-section ids (`outputPaths`,
#' parameter-set sections, `applications` map keys; the `id` field of the
#' scenario,
#' individual and population records) and over every reference to one (a scenario's
#' `individual`, `population`, `application`, `parameterSets`,
#' `outputPaths`; an individual's or application's `parameterSets`). The same
#' deterministic transform is applied to a definition and to a reference, so a
#' reference made from the same Excel spelling as its definition still resolves
#' after canonicalization. Used by `importProjectFromExcel()` so the imported
#' project carries safe, lowercase, single-path-segment ids that the definition
#' tree can key files by. Silent (no per-id warning): an Excel import renames in
#' bulk and the migrate-from-excel guide documents the renaming.
#'
#' @keywords internal
#' @noRd
.canonicalizeProjectJsonIds <- function(jsonData) {
  # Every id and reference is unquoted before it is canonicalized: a workbook
  # quotes a single-value cell as readily as a list one (`"AciclovirPVB"`), and
  # the quotes are the cell's syntax, not part of the name. Canonicalizing them
  # instead turns each one into `_`, so the id reads `_aciclovirpvb_` rather
  # than the name the modeller wrote. Unquoting here rather than at each of the
  # ~20 sheet readers is what keeps a definition and a reference on the same
  # transform, which is the property the rest of this function rests on.
  canonScalar <- function(x) {
    if (is.null(x)) {
      return(x)
    }
    .canonicalizeOneId(.stripWrappingQuotes(as.character(x)))
  }
  canonVec <- function(x) {
    if (is.null(x)) {
      return(x)
    }
    lapply(x, function(e) {
      .canonicalizeOneId(.stripWrappingQuotes(as.character(e)))
    })
  }
  canonNames <- function(section) {
    if (is.null(section) || length(section) == 0L) {
      return(section)
    }
    nms <- names(section)
    if (!is.null(nms)) {
      # Route the section's keyed ids through the collision-CHECKING path so
      # that two ids collapsing to the same canonical id abort the import
      # (matching interactive authoring), rather than letting a downstream
      # rename silently drop the second definition. `.canonicalizeId()` also warns
      # per changed id; an Excel import renames in bulk and the migrate guide
      # documents that, so the per-id warning is suppressed while the
      # collision abort is allowed to propagate.
      names(section) <- .silentlyCanonicalized(
        .canonicalizeId(.stripWrappingQuotes(nms))
      )
    }
    section
  }
  # A section that is an array of records carries no names for `canonNames()` to
  # check, yet the parse step keys it by each record's own id field
  # (`result[[id]] <- entry`) just the same. Two records whose ids canonicalize
  # alike therefore become one definition, built from the last of them, and the
  # earlier record is gone without a word. Run the section's ids through the same
  # collision-checking path for the abort alone; the per-record assignments below
  # still write each canonical id.
  checkRecordIds <- function(section, idField) {
    if (is.null(section)) {
      return(invisible(NULL))
    }
    ids <- vapply(
      section,
      function(record) {
        value <- record[[idField]]
        if (length(value) == 1L) as.character(value) else NA_character_
      },
      character(1)
    )
    .silentlyCanonicalized(
      .canonicalizeId(.stripWrappingQuotes(ids[!is.na(ids)]))
    )
    invisible(NULL)
  }

  jsonData$outputPaths <- canonNames(jsonData$outputPaths)
  for (section in .parameterSetSectionNames()) {
    jsonData[[section]] <- canonNames(jsonData[[section]])
  }
  jsonData$initialConditions <- canonNames(jsonData$initialConditions)
  jsonData$applications <- canonNames(jsonData$applications)

  if (!is.null(jsonData$applications)) {
    jsonData$applications <- lapply(jsonData$applications, function(app) {
      if (!is.null(app$parameterSets)) {
        app$parameterSets <- canonVec(app$parameterSets)
      }
      app
    })
  }

  if (!is.null(jsonData$scenarios)) {
    checkRecordIds(jsonData$scenarios, "id")
    jsonData$scenarios <- lapply(jsonData$scenarios, function(sc) {
      sc$id <- canonScalar(sc$id)
      sc$individual <- canonScalar(sc$individual)
      sc$population <- canonScalar(sc$population)
      sc$application <- canonScalar(sc$application)
      sc$parameterSets <- canonVec(sc$parameterSets)
      sc$initialConditions <- canonVec(sc$initialConditions)
      sc$outputPaths <- canonVec(sc$outputPaths)
      sc
    })
  }

  if (!is.null(jsonData$individuals)) {
    checkRecordIds(jsonData$individuals, "id")
    jsonData$individuals <- lapply(jsonData$individuals, function(ind) {
      ind$id <- canonScalar(ind$id)
      if (!is.null(ind$parameterSets)) {
        ind$parameterSets <- canonVec(ind$parameterSets)
      }
      ind
    })
  }

  if (!is.null(jsonData$populations)) {
    checkRecordIds(jsonData$populations, "id")
    jsonData$populations <- lapply(jsonData$populations, function(pop) {
      pop$id <- canonScalar(pop$id)
      pop
    })
  }

  # `.parseExcelPlots()` reads the three plot sheets of the plots workbook into
  # one nested `plots` object (`plots = {dataCombined, plotConfiguration,
  # plotGrids}`). A project holds them as three top-level sections
  # (`dataCombined`, `plots` the plot list, `plotGrids`), so lift the nested
  # object to those keys. A `plots` that is already the plot list (an array of
  # plot records, not an object with a `dataCombined` field) is left alone.
  nestedPlots <- jsonData$plots
  if (
    is.list(nestedPlots) &&
      !is.null(names(nestedPlots)) &&
      any(
        c("dataCombined", "plotConfiguration", "plotGrids") %in%
          names(nestedPlots)
      )
  ) {
    jsonData$dataCombined <- nestedPlots$dataCombined
    jsonData$plots <- nestedPlots$plotConfiguration
    jsonData$plotGrids <- nestedPlots$plotGrids
  }

  # The three plots sections each persist as a keyed definition tree that keys
  # files by each record's canonical `id`, so canonicalize those ids and every reference among the three together with the
  # same deterministic helper, so the migrated tree's inner cross-references
  # still resolve. A plot's `dataCombined` rows also reference a scenario by id;
  # canonicalize that so it resolves against the (canonicalized) scenario
  # definitions. The `dataSet` / `observedData` references name data sets inside
  # the observed-data sources, not source ids; a data-set name is matched
  # verbatim and never canonicalized, so they are deliberately left untouched.
  if (!is.null(jsonData$dataCombined)) {
    checkRecordIds(jsonData$dataCombined, "id")
    canonEntryScenario <- function(entry) {
      entry$scenario <- canonScalar(entry$scenario)
      entry
    }
    jsonData$dataCombined <- lapply(
      jsonData$dataCombined,
      function(dc) {
        dc$id <- canonScalar(dc$id)
        # Both entry blocks may name a scenario, and an observed row's `scenario`
        # is the same kind of reference as a simulated row's, so it gets the same
        # transform: leaving it at the Excel spelling would put two casings of one
        # scenario in a single definition file, and any check keyed on the
        # canonical id would miss the observed block.
        if (!is.null(dc$simulated)) {
          dc$simulated <- lapply(dc$simulated, canonEntryScenario)
        }
        if (!is.null(dc$observed)) {
          dc$observed <- lapply(dc$observed, canonEntryScenario)
        }
        dc
      }
    )
  }
  if (!is.null(jsonData$plots)) {
    checkRecordIds(jsonData$plots, "id")
    jsonData$plots <- lapply(
      jsonData$plots,
      function(plot) {
        plot$id <- canonScalar(plot$id)
        plot$dataCombined <- canonScalar(plot$dataCombined)
        plot
      }
    )
  }
  if (!is.null(jsonData$plotGrids)) {
    checkRecordIds(jsonData$plotGrids, "id")
    jsonData$plotGrids <- lapply(
      jsonData$plotGrids,
      function(grid) {
        grid$id <- canonScalar(grid$id)
        grid$plots <- canonVec(grid$plots)
        grid
      }
    )
  }

  # A parameter-identification task is keyed by its `id` (the definition-file id)
  # and references scenarios and output paths; canonicalize the task id and
  # every scenario / output-path reference it carries (at the task level and on
  # each parameter and output mapping) so the migrated tree's foreign keys
  # resolve. A mapping's `observedData` references observed data (verbatim
  # ids), and a parameter's / mapping's own `id` is an inner id, not an
  # definition-file id, so those are left untouched.
  if (!is.null(jsonData$parameterIdentification)) {
    checkRecordIds(jsonData$parameterIdentification, "id")
    # A mapping may name its output by the literal model path of a defined output
    # path rather than by that path's id (the form `PIOutputMapping()`
    # documents). Rewrite it to the id before the canonicalization below, which
    # would turn every `|`, space and paren of a model path into `_`: no id can
    # match the result, and it is the mangled string that would be persisted, so
    # the path the user wrote is not even recoverable from the output.
    # `jsonData$outputPaths` is keyed by canonical id by this point, so the
    # substituted id needs no further transform.
    jsonData$parameterIdentification <- .resolvePIOutputPathRefs(
      jsonData$parameterIdentification,
      jsonData$outputPaths
    )
    jsonData$parameterIdentification <- lapply(
      jsonData$parameterIdentification,
      function(task) {
        task$id <- canonScalar(task$id)
        task$scenarios <- canonVec(task$scenarios)
        if (!is.null(task$parameters)) {
          task$parameters <- lapply(task$parameters, function(param) {
            param$scenarios <- canonVec(param$scenarios)
            param
          })
        }
        if (!is.null(task$outputMappings)) {
          task$outputMappings <- lapply(task$outputMappings, function(mapping) {
            mapping$scenarios <- canonVec(mapping$scenarios)
            mapping$outputPath <- canonScalar(mapping$outputPath)
            mapping
          })
        }
        task
      }
    )
  }

  jsonData
}

#' The name of the Excel side-car that pairs with a project file
#'
#' A project and its Excel side-car are paired by name: `MyStudy.json` pairs
#' with `MyStudy.xlsx`. Both halves derive it here, so
#' [exportProjectToExcel()] writes the workbook [projectStatus()] then looks
#' for. A project with no file on disk has no name to derive one from, so it
#' falls back to the canonical `Project.xlsx`.
#'
#' @param projectFilePath The project's `info$projectFilePath`, possibly `NULL`.
#' @returns The side-car's file name, as a single string.
#' @keywords internal
#' @noRd
.excelSideCarName <- function(projectFilePath) {
  if (is.null(projectFilePath)) {
    return("Project.xlsx")
  }
  as.character(fs::path_ext_set(fs::path_file(projectFilePath), "xlsx"))
}

#' The project file name with a `.json` extension
#'
#' Adds the extension when it is missing, and leaves a name that already ends in
#' `.json` alone. Everything before it is kept verbatim, so a dotted stem
#' (`trial.v1`) stays distinct from its siblings.
#'
#' @param name A project file name.
#' @returns The name, ending in `.json`.
#' @keywords internal
#' @noRd
.withJsonExtension <- function(name) {
  if (identical(tolower(fs::path_ext(name)), "json")) {
    return(name)
  }
  paste0(name, ".json")
}

#' Spell a path the way it reads best from the working directory
#'
#' A path under the working directory is clearest relative to it. A path
#' somewhere else (a temp folder, another drive) relativizes into a long
#' `../../..` climb that is harder to read than the absolute path, so take
#' whichever spelling is shorter.
#'
#' @param path A file or directory path.
#' @returns The path as a single string.
#' @keywords internal
#' @noRd
.readablePath <- function(path) {
  relative <- as.character(fs::path_rel(path, start = getwd()))
  absolute <- as.character(fs::path_abs(path))
  if (nchar(relative) <= nchar(absolute)) relative else absolute
}

#' The working folders whose contents an imported project needs to run
#'
#' The input folders a definition can reference: models (under either the current
#' `simulationsFolder` key or the pre-6.0.0 `modelFolder` an Excel project still
#' spells it with), observed data, and csv populations. `outputFolder` is
#' deliberately absent: it holds results the project writes, not inputs it reads.
#'
#' @keywords internal
#' @noRd
.excelProjectAssetFolders <- c(
  "simulationsFolder",
  "modelFolder",
  "dataFolder",
  "populationsFolder"
)

# The result of an asset copy that copied nothing and skipped nothing, the
# shape `.copyExcelProjectAssets()` returns and the import summary reads.
# `copied` / `notCopied` are folder values copied whole or left out;
# `copiedFiles` / `notCopiedFiles` are the observed-data files copied on their
# own from a data folder that is the project folder, or kept because the output
# already holds them. The import summary names only `notCopied` and
# `notCopiedFiles`.
.noAssetsCopied <- list(
  copied = character(),
  notCopied = character(),
  copiedFiles = character(),
  notCopiedFiles = character()
)

#' Copy an Excel project's referenced input folders next to the imported project
#'
#' A definition references a model, a data file, or a csv population by a path
#' relative to the project folder, so importing into a folder other than the
#' Excel project's own leaves every such reference dangling. Copying the
#' referenced folders to the same relative location under `outputDir` makes those
#' paths resolve again, which is what makes the imported project runnable rather
#' than a definitions tree pointing at files that are not there.
#'
#' Whole folders are copied rather than only the individually referenced files,
#' because a folder also holds assets nothing names statically (an importer
#' configuration, a population csv chosen at run time, a model a scenario is
#' added for later).
#'
#' A folder value that resolves to the project folder itself is the exception;
#' see `.copyProjectFolderDataFiles()`.
#'
#' @param filePathProps The project's raw `filePaths` properties (folder values
#'   exactly as the Excel file spells them).
#' @param sourceDir Absolute path to the Excel project's folder.
#' @param outputDir Directory the JSON project was written to.
#' @param overwrite Whether the import was allowed to replace existing content.
#'   With `FALSE`, a target folder that already holds files is left as it is and
#'   reported, so the flag governs the assets as well as the definition tree.
#' @returns A `.noAssetsCopied`-shaped list. `notCopied` holds the folder values
#'   a definition may reference but that could not be copied (absent from the
#'   source project, naming a location outside it, or already present in the
#'   output when `overwrite` is `FALSE`). All fields are empty when the project
#'   was imported in place (nothing to copy).
#' @keywords internal
#' @noRd
.copyExcelProjectAssets <- function(
  filePathProps,
  sourceDir,
  outputDir,
  overwrite = FALSE
) {
  result <- .noAssetsCopied
  # Imported in place: the folders are already where the definitions expect
  # them, and no folder must be copied onto itself.
  if (.samePath(sourceDir, outputDir)) {
    return(result)
  }

  dataFolderIsProjectFolder <- FALSE
  copiedDirs <- character()
  for (field in .excelProjectAssetFolders) {
    value <- filePathProps[[field]]
    if (is.null(value) || is.na(value) || !nzchar(value)) {
      next
    }
    # An absolute folder deliberately points outside the project: it resolves the
    # same from the new location, so copying it would duplicate data the author
    # chose to keep in one place. A `${VAR}` that expands to an absolute path is
    # the same case. One that expands to a relative path is not: a relative path
    # is resolved against the project file, so it names a folder inside the
    # project and has to travel with it, under the expanded name the loader will
    # look for. An unset variable expands to itself, matches no folder, and is
    # reported below rather than skipped in silence.
    copyAs <- value
    if (.declaresEnvVarPath(value)) {
      copyAs <- .replaceEnvVarPath(value)
    }
    if (fs::is_absolute_path(copyAs)) {
      next
    }
    # A `../`-climbing value names something the project does not own. Copying it
    # would read outside the source project and, worse, write outside
    # `outputDir`, so it is contained the same way every other author-controlled
    # path in this file is (`.resolveProjectPath()`) and reported rather than
    # copied.
    if (.pathEscapesRoot(copyAs, sourceDir)) {
      result$notCopied <- c(result$notCopied, value)
      next
    }
    from <- fs::path_norm(fs::path(sourceDir, copyAs))
    # The project folder itself is never copied whole; see
    # `.copyProjectFolderDataFiles()`, called after this loop.
    if (.samePath(from, sourceDir)) {
      if (identical(field, "dataFolder")) {
        dataFolderIsProjectFolder <- TRUE
      }
      next
    }
    if (!fs::dir_exists(from)) {
      result$notCopied <- c(result$notCopied, value)
      next
    }
    to <- fs::path(outputDir, copyAs)
    # A target folder the user already put files in is theirs, not the import's
    # to replace: `overwrite = FALSE` means it here too, so a curated model or
    # data file placed in the output beforehand survives and is reported instead
    # of being silently replaced.
    if (
      !overwrite &&
        fs::dir_exists(to) &&
        length(fs::dir_ls(to, all = TRUE)) > 0L
    ) {
      result$notCopied <- c(result$notCopied, value)
      next
    }
    fs::dir_create(fs::path_dir(to))
    fs::dir_copy(from, to, overwrite = TRUE)
    result$copied <- c(result$copied, value)
    copiedDirs <- c(copiedDirs, as.character(fs::path_abs(to)))
  }
  if (dataFolderIsProjectFolder) {
    files <- .copyProjectFolderDataFiles(
      filePathProps,
      sourceDir,
      outputDir,
      overwrite,
      copiedDirs
    )
    result[names(files)] <- files
  }
  # `simulationsFolder` and `modelFolder` are two spellings of one folder, so a
  # project carrying both would report it twice.
  result$copied <- unique(result$copied)
  result$notCopied <- unique(result$notCopied)
  result
}

#' Copy the observed-data files of a data folder that is the project folder
#'
#' A `dataFolder` that resolves to the project folder itself (such as `"."`) is
#' never copied whole: that would bring the whole Excel project, workbooks
#' included, into the output. Only the two files the observed-data definition
#' reads travel, the data workbook (`dataFile`) and its importer configuration
#' (`dataImporterConfigurationFile`), each copied from `sourceDir` to the same
#' relative path under `outputDir`. No other file of the project folder is
#' copied.
#'
#' A file name left out is not reported:
#' - A name that climbs out of the project folder, or names no file: the
#'   observed-data import already warns about such a data workbook and writes no
#'   definition for it, and such an importer configuration cannot be read from
#'   the source project either.
#' - An absolute name: the definition keeps the absolute path, which names the
#'   file in the source project, so a copy would not be the file it names. The
#'   new project refuses that path as outside its data folder, just as it does
#'   for an absolute `dataFile` in a copied `Data/` folder.
#' - A file inside a folder this import has just copied whole (for example a
#'   `dataFile` of `Models/Simulations/x.xlsx`): it already traveled with that
#'   folder.
#'
#' @param filePathProps The project's raw `filePaths` properties.
#' @param sourceDir Absolute path to the project folder the files are read from.
#' @param outputDir Directory the files are copied to.
#' @param overwrite With `FALSE`, a file `outputDir` already holds is kept and
#'   reported rather than replaced.
#' @param copiedDirs Absolute paths of the folders under `outputDir` the same
#'   import has just copied.
#' @returns `list(copiedFiles, notCopiedFiles)`: the file names copied, and
#'   those kept because `outputDir` already holds a file of that name.
#' @keywords internal
#' @noRd
.copyProjectFolderDataFiles <- function(
  filePathProps,
  sourceDir,
  outputDir,
  overwrite,
  copiedDirs = character()
) {
  result <- list(copiedFiles = character(), notCopiedFiles = character())
  for (field in c("dataFile", "dataImporterConfigurationFile")) {
    file <- filePathProps[[field]]
    if (.isBlankCell(file)) {
      next
    }
    if (fs::is_absolute_path(file) || .pathEscapesRoot(file, sourceDir)) {
      next
    }
    from <- fs::path(sourceDir, file)
    if (!fs::is_file(from)) {
      next
    }
    to <- fs::path(outputDir, file)
    # Absolute, because `.pathEscapesRoot()` resolves a relative path against
    # the folder it is compared with, not against the working directory a
    # relative `outputDir` is spelled from.
    absoluteTo <- as.character(fs::path_abs(to))
    inCopiedDir <- any(vapply(
      copiedDirs,
      function(dir) !.pathEscapesRoot(absoluteTo, dir),
      logical(1)
    ))
    if (inCopiedDir) {
      next
    }
    if (!overwrite && fs::file_exists(to)) {
      result$notCopiedFiles <- c(result$notCopiedFiles, file)
      next
    }
    fs::dir_create(fs::path_dir(to))
    fs::file_copy(from, to, overwrite = TRUE)
    result$copiedFiles <- c(result$copiedFiles, file)
  }
  result
}

# The sheet of a workbook that has one sheet per set and no set to write. It
# shows the columns to fill in. The import leaves it out while it is empty.
#
# @keywords internal
# @noRd
.placeholderSetSheet <- "DefaultSet"

# One empty set with the name of the placeholder sheet, in the shape of a
# section that holds sets.
#
# @keywords internal
# @noRd
.placeholderSet <- function() {
  stats::setNames(list(list()), .placeholderSetSheet)
}

# The sets read from a workbook, by sheet name, without the placeholder sheet
# when it is empty.
#
# @keywords internal
# @noRd
.withoutPlaceholderSet <- function(sets) {
  if (length(sets[[.placeholderSetSheet]]) == 0L) {
    sets[[.placeholderSetSheet]] <- NULL
  }
  sets
}

#' The `.xlsx` workbooks under the configurations folder that nothing read
#'
#' Workbook resolution is driven entirely by the property sheet, so a workbook the
#' sheet does not name is never opened, however much content it holds: one tested
#' project kept a complete second, nested set of six workbooks (21 scenarios, 7
#' plots, 2 populations, ...) that imported as nothing at all, and the summary,
#' counting only what the root set produced, read as complete.
#'
#' @param configsFolder The resolved configurations folder.
#' @param readWorkbooks The absolute paths of the workbooks the import read.
#' @returns The unread workbooks as paths relative to `configsFolder`.
#' @keywords internal
#' @noRd
.unconsumedExcelWorkbooks <- function(configsFolder, readWorkbooks) {
  present <- list.files(
    configsFolder,
    pattern = "\\.xlsx$",
    recursive = TRUE,
    full.names = TRUE
  )
  # An Excel lock file (`~$Book.xlsx`) is not a workbook anyone authored.
  present <- present[!grepl("^~\\$", basename(present))]
  if (length(present) == 0L) {
    return(character())
  }
  normalize <- function(paths) normalizePath(paths, mustWork = FALSE)
  unread <- present[!(normalize(present) %in% normalize(readWorkbooks))]
  as.character(fs::path_rel(unread, configsFolder))
}

#' The sections of an imported project that hold no definition
#'
#' An empty parameter-set section other than the general one is left out: a
#' project often has no individual or application parameter sets.
#'
#' @param project The imported `Project`.
#' @returns The section names that are empty, sorted.
#' @keywords internal
#' @noRd
.emptyProjectSections <- function(project) {
  # Only the general parameter-set section counts: a project often has no set
  # of the other parameter-set sections, so their being empty says nothing
  # about a workbook that did not arrive.
  sections <- setdiff(
    names(project$definitions),
    setdiff(.parameterSetSectionNames(), "parameterSets")
  )
  empty <- vapply(
    sections,
    function(section) length(project$definitions[[section]]) == 0L,
    logical(1)
  )
  sort(sections[empty])
}

#' Parse parameter sheets from an Excel file into JSON structure
#'
#' A parameter workbook routinely carries a notes, organ-list, or fit-bounds
#' sheet beside its parameter sheets. Such a sheet is recognized by its columns
#' and skipped with a warning, so one of them does not stop a migration.
#'
#' A fit-bounds sheet authored by copying a real parameter sheet carries all four
#' columns, so it is a parameter sheet by the test above and its rows are read.
#' A row whose `Value` is text rather than a number (`lower`, `upper`) is skipped
#' with a warning naming the sheet, row and cell. Skipping the row rather than
#' the workbook is deliberate: nothing here can tell a deliberate note from a
#' typo in a real parameter, and the row is the smallest unit that can be lost.
#'
#' @param filePath Path to the Excel file
#' @param sheetNames Sheets to read. If NULL, reads all sheets.
#' @returns Named list of parameter arrays, keyed by sheet name and holding only
#'   the sheets that are parameter sheets. A caller that derives other
#'   definitions from these sheets (an application per protocol sheet, an
#'   individual's own override) must key them off these names rather than the
#'   workbook's, so nothing references a set that was skipped.
#' @keywords internal
#' @noRd
.parseExcelParameterSheets <- function(
  filePath,
  sheetNames = NULL
) {
  if (is.null(sheetNames)) {
    sheetNames <- readxl::excel_sheets(filePath)
  }
  result <- list()
  skipped <- character()
  # Parallel accumulators for the skipped rows, so one warning covers the whole
  # workbook rather than one per row.
  badSheets <- character()
  badRows <- integer()
  badValues <- character()
  for (sheet in sheetNames) {
    df <- readExcel(filePath, sheet = sheet)
    # The check belongs to the sheet, not the cell: a missing column reads as
    # `NULL`, which the row loop below would turn into an empty `containerPath`
    # / `parameterName` and a value-less entry rather than an error, so guarding
    # per cell would trade a loud abort for a silently corrupted section.
    if (!all(.parameterSheetColumns %in% names(df))) {
      skipped <- c(skipped, sheet)
      next
    }
    # Where each kept row sits in the workbook, so a row reported to the user can
    # be found there. Blank rows were dropped on read, which makes `i` untrue as a
    # workbook coordinate; the fallback covers a frame with no such record.
    sheetRow <- attr(df, "sheetRow") %||% seq_len(nrow(df))
    entries <- list()
    if (nrow(df) > 0) {
      for (i in seq_len(nrow(df))) {
        value <- df[["Value"]][[i]]
        if (.isUnusableNumericCell(value)) {
          badSheets <- c(badSheets, sheet)
          # +1 for the header, so the number is the row Excel shows.
          badRows <- c(badRows, sheetRow[[i]] + 1L)
          badValues <- c(badValues, as.character(value))
          next
        }
        entry <- list(
          containerPath = as.character(df[["Container Path"]][[i]]),
          parameterName = as.character(df[["Parameter Name"]][[i]]),
          # A blank cell stays an absent value, as it was before the check above.
          value = if (.isBlankCell(value)) NA_real_ else as.numeric(value),
          units = if (is.na(df[["Units"]][[i]]) || df[["Units"]][[i]] == "") {
            NULL
          } else {
            as.character(df[["Units"]][[i]])
          }
        )
        entries[[length(entries) + 1L]] <- entry
      }
    }
    # A sheet that had rows but kept none describes no parameter at all, so it
    # is left out rather than becoming an empty parameter set. A caller that
    # derives references to sheets (the conversion's applications and
    # individuals) takes them from the names of what this returns, so omitting
    # it also unlinks the references to it. A header-only sheet is a different
    # thing, a real set that happens to be empty, and still comes through.
    if (nrow(df) > 0 && length(entries) == 0L) {
      next
    }
    result[[sheet]] <- entries
  }
  if (length(skipped) > 0L) {
    .warnFormatted(
      messages$importSkippedNonParameterSheets(
        filePath,
        skipped,
        .parameterSheetColumns
      ),
      "esqlabsR_importSkippedNonParameterSheets"
    )
  }
  if (length(badRows) > 0L) {
    .warnFormatted(
      messages$importSkippedNonNumericRows(
        filePath,
        badSheets,
        badRows,
        badValues
      ),
      "esqlabsR_importSkippedNonNumericRows"
    )
  }
  result
}

#' Parse InitialConditions Excel file into JSON structure
#'
#' Reads `InitialConditions.xlsx` sheet by sheet and returns a named list
#' where each key is a sheet name (the initial-condition set id) and each value
#' is a list of records with fields `path`, `value`, and `unit`. The flat path
#' is built by joining `Container Path` and `Molecule Name` with `|`.
#'
#' Validation is shared with [readInitialConditionsFromXLS()] via the internal
#' `.readInitialConditionsRows()` reader, so a malformed Excel sheet (wrong
#' columns, invalid `Is Present`, blank path, missing value, blank unit) aborts
#' the import rather than serialising bad records into the JSON project.
#'
#' Only `path`, `value`, and `unit` are carried into the record. `Is Present`,
#' `Scale Divisor`, and `Neg. Values Allowed` are NOT preserved: `Is
#' Present=FALSE`/`0` rows are dropped at read time, and the other two columns
#' are unused by esqlabsR (the simulation consumes only path/value/unit). On an
#' Excel export they are regenerated with defaults (`Is Present=TRUE`, `Scale
#' Divisor=1`, `Neg. Values Allowed=FALSE`), so a non-default value in those
#' columns is not preserved across an Excel -> JSON -> Excel round-trip. Units
#' are mandatory for present molecules, so a record never carries a blank unit.
#'
#' @param filePath Path to the Excel file.
#' @param sheetNames Sheets to read. If NULL, reads all sheets.
#' @returns Named list of initial-conditions arrays.
#' @keywords internal
#' @noRd
.parseExcelInitialConditions <- function(filePath, sheetNames = NULL) {
  if (is.null(sheetNames)) {
    sheetNames <- readxl::excel_sheets(filePath)
  }
  rows <- .readInitialConditionsRows(filePath = filePath, sheets = sheetNames)

  result <- list()
  # Seed every requested sheet so empty sheets still surface as empty arrays.
  for (sheet in sheetNames) {
    result[[sheet]] <- list()
  }
  for (row in rows) {
    sheet <- row$sheet
    result[[sheet]][[length(result[[sheet]]) + 1L]] <- list(
      path = row$fullPath,
      value = row$value,
      unit = row$unit
    )
  }
  result
}

# The columns a Scenarios sheet must carry. `InitialConditions` and `Label` are
# newer, optional columns (an older sheet omits them), so they are not listed.
# Column access below uses `[[` (exact match) rather than `$` (partial match),
# so a renamed column (e.g. `OutputPathsId` for `OutputPathsIds`) is caught by
# the schema guard instead of silently resolving to a partial-prefix match or
# yielding NULL.
.scenarioSheetRequiredColumns <- c(
  "Scenario_name",
  "IndividualId",
  "PopulationId",
  "ModelParameterSheets",
  "ApplicationProtocol",
  "SimulationTime",
  "SimulationTimeUnit",
  "SteadyState",
  "SteadyStateTime",
  "SteadyStateTimeUnit",
  "ModelFile",
  "OutputPathsIds"
)

# Write the `path` of each simulated DataCombined curve as the id of its output
# path, when exactly one output-path definition has that exact path, so an
# imported curve names its output the way a scenario does. With no match the
# path is kept: a scenario without `outputPaths` simulates the model's own
# outputs, which have no id. With several matches it is kept too, since no one
# id is the right one. `jsonData` is a project container, with `dataCombined` as
# an array of records and `outputPaths` as an `id -> path` map. Runs after
# `.canonicalizeProjectJsonIds()`, so the ids written are the canonical ones.
#
# @keywords internal
# @noRd
.dataCombinedPathsAsOutputPathIds <- function(jsonData) {
  outputPaths <- jsonData$outputPaths
  if (length(jsonData$dataCombined) == 0L || length(outputPaths) == 0L) {
    return(jsonData)
  }
  ids <- names(outputPaths)
  paths <- vapply(
    outputPaths,
    function(path) {
      if (is.character(path) && length(path) == 1L) path else NA_character_
    },
    character(1)
  )
  asId <- function(entry) {
    path <- entry$path
    if (is.character(path) && length(path) == 1L) {
      match <- ids[!is.na(paths) & paths == path]
      if (length(match) == 1L) {
        entry$path <- match
      }
    }
    entry
  }
  jsonData$dataCombined <- lapply(jsonData$dataCombined, function(dc) {
    if (!is.null(dc$simulated)) {
      dc$simulated <- lapply(dc$simulated, asId)
    }
    dc
  })
  jsonData
}

#' Parse Scenarios Excel sheet into JSON structure
#' @param scenarioDf Data frame from the Scenarios sheet
#' @returns List of scenario objects
#' @keywords internal
#' @noRd
.parseExcelScenarios <- function(scenarioDf) {
  .requireExcelColumns(scenarioDf, .scenarioSheetRequiredColumns, "Scenarios")

  scenarios <- list()
  for (i in seq_len(nrow(scenarioDf))) {
    row <- scenarioDf[i, ]
    scenario <- list(
      id = as.character(row[["Scenario_name"]]),
      # `Label` is a newer column; an older Scenarios sheet omits it, and a blank
      # cell means the scenario has no label.
      label = if ("Label" %in% names(row)) {
        .naToNull(as.character(row[["Label"]]))
      },
      individual = .naToNull(as.character(row[["IndividualId"]])),
      population = .naToNull(as.character(row[["PopulationId"]])),
      parameterSets = .parseCommaListToArray(row[["ModelParameterSheets"]]),
      # `InitialConditions` is a newer column; an older Scenarios sheet omits it,
      # so guard the lookup rather than abort on its absence.
      initialConditions = .parseCommaListToArray(
        if ("InitialConditions" %in% names(row)) {
          row[["InitialConditions"]]
        } else {
          NA
        }
      ),
      application = .naToNull(as.character(row[["ApplicationProtocol"]])),
      simulationTime = .naToNull(as.character(row[["SimulationTime"]])),
      # A blank unit cell defaults to the hour `addScenario()` also defaults to,
      # rather than null, so the same blank cell means one unit whichever
      # entrypoint wrote the project (and an imported scenario is byte-identical
      # to the same scenario authored through the API).
      simulationTimeUnit = .naToDefault(
        as.character(row[["SimulationTimeUnit"]]),
        "h"
      ),
      steadyState = .naToNull(.toLogical(row[["SteadyState"]], "SteadyState")),
      # A blank steady-state time/unit defaults to the same values the
      # authoring API uses (`1000` / `"min"`), rather than null, so a project
      # round-tripped through the authoring API is byte-identical to the
      # imported one. The value is only used when `steadyState` is TRUE.
      steadyStateTime = .naToDefault(
        as.numeric(row[["SteadyStateTime"]]),
        1000
      ),
      steadyStateTimeUnit = .naToDefault(
        as.character(row[["SteadyStateTimeUnit"]]),
        "min"
      ),
      # `OverwriteFormulasInSS` is optional: a sheet converted from one without
      # it, or built by hand, omits it, so guard the lookup rather than abort
      # on its absence (matching `InitialConditions` above). An absent or blank
      # value defaults to FALSE.
      overwriteFormulasInSS = .naToNull(
        .toLogical(
          if ("OverwriteFormulasInSS" %in% names(row)) {
            row[["OverwriteFormulasInSS"]]
          } else {
            NA
          },
          "OverwriteFormulasInSS"
        )
      ),
      modelFile = as.character(row[["ModelFile"]]),
      outputPaths = .parseCommaListToArray(row[["OutputPathsIds"]])
    )
    scenarios[[i]] <- scenario
  }
  scenarios
}

#' Report the imported data combinations whose observed curve names no data set
#'
#' `.parseExcelDataCombinedSheet()` builds an observed entry for every row the
#' sheet marked `observed`, whatever its other cells hold, so a blank (or absent)
#' `dataSet` column yields an entry with nothing to resolve against. The entry is
#' left as authored, since the user may still be able to fill the cell, and the
#' one thing this owes them is saying so: `validateProject()` reports each such
#' entry as a critical error, and without this the first sign of it is that error
#' on a project they have not touched yet.
#'
#' @param dataCombined The parsed `dataCombined` section (an unnamed list).
#' @returns Nothing, called for its warning.
#' @keywords internal
#' @noRd
.warnIncompleteObservedCurves <- function(dataCombined) {
  incomplete <- vapply(
    dataCombined %||% list(),
    function(dc) {
      any(vapply(
        dc$observed %||% list(),
        function(entry) .isBlankCell(entry$dataSet),
        logical(1)
      ))
    },
    logical(1)
  )
  if (!any(incomplete)) {
    return(invisible(NULL))
  }
  ids <- vapply(
    dataCombined[incomplete],
    function(dc) as.character(dc$id),
    character(1)
  )
  .warnFormatted(
    messages$importIncompleteObservedCurves(ids),
    "esqlabsR_importIncompleteObservedCurves"
  )
}

#' Reify the project's experimental-data file as an observed-data definition
#'
#' The project configuration records a single `dataFile` under `dataFolder`
#' (optionally with a `dataImporterConfigurationFile`). This builds one `excel`
#' observed-data source from it, keyed by the id taken from the data file name
#' and listing the workbook's sheets, so a plot or PI mapping that references observed data has
#' something to resolve against. `file` and `importerConfiguration` are stored as
#' basenames; the loader resolves them under `dataFolder`. A no-op when no
#' `dataFile` is configured, or (with a warning) when its workbook is absent. A
#' `dataFolder` outside the project, or a `dataFile` outside `dataFolder`,
#' aborts naming the field. A `dataFolder` naming a `${VAR}` is the sanctioned
#' way to keep the data outside the project, so it is expanded and imported
#' normally.
#'
#' @param jsonData The accumulating project JSON list.
#' @param prop The `Property -> Value` lookup closure from the importer.
#' @param pcDir Absolute path to the project-configuration directory.
#' @param projectDir Directory the imported `Project.json` is written to. A
#'   relative path is resolved against the project file, so a `${VAR}` that
#'   expands to one is anchored here rather than at the Excel source, matching
#'   how the loader (`Project$.resolveWorkingFolder()`) will resolve the very
#'   same stored value.
#' @param .call The call an out-of-project path and an unreadable data workbook
#'   are reported against.
#' @returns `jsonData` with an `observedDataSources` section added when applicable.
#' @keywords internal
#' @noRd
.parseExcelObservedData <- function(
  jsonData,
  prop,
  pcDir,
  projectDir = pcDir,
  .call = rlang::caller_env()
) {
  dataFile <- prop("dataFile")
  if (is.null(dataFile) || is.na(dataFile) || dataFile == "") {
    return(jsonData)
  }
  dataFolderRaw <- prop("dataFolder") %||% "."
  dataFolder <- if (.declaresEnvVarPath(dataFolderRaw)) {
    # A `${VAR}` is the sanctioned way to keep the data outside the project (a
    # synced drive shared between projects), so it is expanded and exempt from
    # containment. Only the raw `${VAR}` is stored, so the same value is
    # expanded again on every load: a relative expansion must therefore be
    # anchored to the project file, not to the Excel source it was read from, or
    # the folder found here would not be the folder found after the import.
    .resolvePathValue(dataFolderRaw, projectDir)
  } else {
    .resolveProjectPath(dataFolderRaw, pcDir, "dataFolder", call = .call)
  }
  if (.pathEscapesRoot(dataFile, dataFolder)) {
    cli::cli_abort(
      messages$importDataFileOutsideDataFolder(dataFile),
      call = .call
    )
  }
  dataFilePath <- .absoluteAgainstRoot(
    dataFile,
    as.character(fs::path_abs(dataFolder))
  )
  if (!file.exists(dataFilePath)) {
    # Classed so a caller that expects a missing data file can handle just
    # this warning without swallowing others.
    cli::cli_warn(
      messages$importSkippedObservedData(dataFile),
      class = "esqlabsR_importSkippedObservedData"
    )
    return(jsonData)
  }

  importerConfig <- prop("dataImporterConfigurationFile")
  # The id is taken from the data file the way `addObservedDataSource()` takes it.
  #
  # `file` / `importerConfiguration` are stored as given (relative to
  # `dataFolder`), not truncated to a basename: the loader resolves them under
  # `dataFolder` (`.resolveDataPath()`), so a file in a subfolder would be lost
  # if only its basename were kept.
  id <- .observedDataIdFromFile(dataFile)
  entry <- list(
    id = id,
    type = "excel",
    file = dataFile,
    sheets = as.list(.excelWorkbookSheets(dataFilePath, call = .call))
  )
  if (
    !is.null(importerConfig) && !is.na(importerConfig) && importerConfig != ""
  ) {
    entry$importerConfiguration <- importerConfig
  }
  jsonData$observedDataSources <- stats::setNames(list(entry), id)
  jsonData
}

#' Parse the ApplicationProtocols Excel sheet into JSON structure
#'
#' One record per row keyed by `ApplicationId`. When the sheet carries a
#' `ParameterSets` column, its comma-separated cell becomes the record's
#' `parameterSets` array; a blank cell yields a record with no `parameterSets`.
#'
#' @param appsDf Data frame from the ApplicationProtocols sheet.
#' @returns Named list of application records (empty when `appsDf` has no rows).
#' @keywords internal
#' @noRd
.parseExcelApplications <- function(appsDf) {
  appsObj <- list()
  hasParameterSets <- "ParameterSets" %in% names(appsDf)
  for (i in seq_len(nrow(appsDf))) {
    id <- as.character(appsDf[["ApplicationId"]][[i]])
    appEntry <- list()
    if (hasParameterSets) {
      raw <- appsDf[["ParameterSets"]][[i]]
      if (!is.null(raw) && !is.na(raw) && nchar(as.character(raw)) > 0) {
        appEntry$parameterSets <- as.list(
          .parseCommaListToArray(as.character(raw))
        )
      }
    }
    appsObj[[id]] <- appEntry
  }
  appsObj
}

#' Parse IndividualBiometrics Excel sheet into JSON structure
#' @param indivDf Data frame from the IndividualBiometrics sheet
#' @returns List of individual objects
#' @keywords internal
#' @noRd
.parseExcelIndividuals <- function(indivDf) {
  .requireExcelColumns(
    indivDf,
    c("IndividualId", "Species", "Population"),
    "IndividualBiometrics"
  )
  individuals <- list()
  hasParameterSets <- "ParameterSets" %in% names(indivDf)
  for (i in seq_len(nrow(indivDf))) {
    row <- indivDf[i, ]
    # Cells are read with `[[`, not `$`: a sheet parsed by `readExcel()` is a
    # tibble, whose `$` warns about an unknown column, so a workbook omitting an
    # optional column (`Protein Ontogenies` on an individual with no ontogenies,
    # a biometric a hand-built sheet leaves out) would leak a raw tibble warning
    # to the user. `[[` yields `NULL` for an absent column, which `.naToNull()`
    # turns into an absent field. Matches `.parseExcelScenarios()` below.
    indiv <- list(
      id = as.character(row[["IndividualId"]]),
      species = as.character(row[["Species"]]),
      population = as.character(row[["Population"]]),
      # A blank Gender cell defaults to UNKNOWN (the only valid PK-Sim gender
      # for some animal species). A whitespace-only or empty-string cell counts
      # as blank too, not just an NA.
      gender = .blankToDefault(as.character(row[["Gender"]]), "UNKNOWN"),
      weight = .naToNull(as.numeric(row[["Weight [kg]"]])),
      height = .naToNull(as.numeric(row[["Height [cm]"]])),
      age = .naToNull(as.numeric(row[["Age [year(s)]"]])),
      seed = .naToNull(as.numeric(row[["Seed"]])),
      proteinOntogenies = .excelProteinOntogenies(row)
    )
    if (hasParameterSets) {
      raw <- row[["ParameterSets"]]
      if (!is.null(raw) && !is.na(raw) && nchar(as.character(raw)) > 0) {
        indiv$parameterSets <- as.list(
          .parseCommaListToArray(as.character(raw))
        )
      }
    }
    individuals[[i]] <- indiv
  }
  individuals
}

# The two sheets of `Populations.xlsx`, both required: the populations defined by
# their demographics and those read from a CSV file, one row each. With the
# columns each sheet must have.
.demographicsSheet <- "Demographics"
.csvPopulationsSheet <- "CSVPopulations"
.demographicsRequiredColumns <- c("PopulationName", "species", "population")
.csvPopulationsRequiredColumns <- c("PopulationName", "file")

#' Parse the populations workbook into JSON structure
#'
#' Both sheets are required and found by their names, ignoring case as Excel
#' does. Any other sheet is ignored.
#'
#' @param file Path to the populations workbook.
#' @param populationsFolder Absolute path to the project's populations folder,
#'   or `NULL` when the project names none.
#' @returns List of population objects, the demographics populations first.
#' @keywords internal
#' @noRd
.parseExcelPopulationsWorkbook <- function(file, populationsFolder = NULL) {
  sheets <- readxl::excel_sheets(file)
  readSheet <- function(name, columns) {
    sheet <- sheets[tolower(sheets) == tolower(name)]
    if (length(sheet) == 0L) {
      cli::cli_abort(
        messages$excelPopulationsSheetMissing(basename(file), name, columns),
        call = NULL
      )
    }
    readExcel(file, sheet = sheet)
  }
  demographics <- .parseExcelPopulations(
    readSheet(.demographicsSheet, .demographicsRequiredColumns)
  )
  csvPopulations <- .parseExcelCsvPopulations(
    readSheet(.csvPopulationsSheet, .csvPopulationsRequiredColumns),
    populationsFolder
  )

  # The project keeps one population per id, so an id in both sheets would drop
  # one of the two without a word. So would two rows of the CSV sheet.
  idsOf <- function(records) {
    vapply(records, \(record) record$id, character(1))
  }
  storedId <- function(id) .canonicalizeOneId(.stripWrappingQuotes(id))
  csvIds <- idsOf(csvPopulations)
  storedCsvIds <- vapply(csvIds, storedId, character(1))
  repeated <- duplicated(storedCsvIds) & !is.na(csvIds)
  if (any(repeated)) {
    cli::cli_abort(
      messages$excelCsvPopulationRepeated(unique(csvIds[repeated])),
      call = NULL
    )
  }
  inBoth <- storedCsvIds %in%
    vapply(idsOf(demographics), storedId, character(1)) &
    !is.na(csvIds)
  if (any(inBoth)) {
    cli::cli_abort(
      messages$excelPopulationInBothSheets(csvIds[inBoth]),
      call = NULL
    )
  }
  c(demographics, csvPopulations)
}

#' Parse the `CSVPopulations` sheet into JSON structure
#'
#' `file` is stored the way `addPopulationFromCSV()` stores it, and refused
#' where that function refuses it.
#'
#' @param csvDf Data frame from the `CSVPopulations` sheet.
#' @param populationsFolder Absolute path to the project's populations folder,
#'   or `NULL` when the project names none.
#' @returns List of population objects.
#' @keywords internal
#' @noRd
.parseExcelCsvPopulations <- function(csvDf, populationsFolder = NULL) {
  .requireExcelColumns(
    csvDf,
    .csvPopulationsRequiredColumns,
    .csvPopulationsSheet
  )
  ids <- as.character(csvDf[["PopulationName"]])
  files <- as.character(csvDf[["file"]])
  withoutFile <- !is.na(ids) & is.na(files)
  if (any(withoutFile)) {
    cli::cli_abort(
      messages$excelCsvPopulationWithoutFile(ids[withoutFile]),
      call = NULL
    )
  }
  lapply(seq_along(ids), function(i) {
    file <- tryCatch(
      .populationFileToStore(files[[i]], populationsFolder, call = NULL),
      error = function(e) {
        cli::cli_abort(
          messages$excelCsvPopulationFileRefused(ids[[i]]),
          parent = e,
          call = NULL
        )
      }
    )
    list(id = ids[[i]], type = "csv", file = file)
  })
}

#' Parse Populations Excel sheet into JSON structure
#' @param popDf Data frame from the Demographics sheet
#' @returns List of population objects
#' @keywords internal
#' @noRd
.parseExcelPopulations <- function(popDf) {
  .requireExcelColumns(
    popDf,
    .demographicsRequiredColumns,
    .demographicsSheet
  )
  populations <- list()
  for (i in seq_len(nrow(popDf))) {
    row <- popDf[i, ]
    # Cells are read with `[[` rather than `$`, for the reason given in
    # `.parseExcelIndividuals()` above: every demographic here is optional, and
    # `$` on a parsed sheet warns about a column the workbook omits.
    pop <- list(
      id = as.character(row[["PopulationName"]]),
      species = as.character(row[["species"]]),
      population = as.character(row[["population"]]),
      numberOfIndividuals = .naToNull(as.numeric(row[["numberOfIndividuals"]])),
      proportionOfFemales = .naToNull(as.numeric(row[["proportionOfFemales"]])),
      weightMin = .naToNull(as.numeric(row[["weightMin"]])),
      weightMax = .naToNull(as.numeric(row[["weightMax"]])),
      weightUnit = .naToNull(as.character(row[["weightUnit"]])),
      heightMin = .naToNull(as.numeric(row[["heightMin"]])),
      heightMax = .naToNull(as.numeric(row[["heightMax"]])),
      heightUnit = .naToNull(as.character(row[["heightUnit"]])),
      ageMin = .naToNull(as.numeric(row[["ageMin"]])),
      ageMax = .naToNull(as.numeric(row[["ageMax"]])),
      BMIMin = .naToNull(as.numeric(row[["BMIMin"]])),
      BMIMax = .naToNull(as.numeric(row[["BMIMax"]])),
      BMIUnit = .naToNull(as.character(row[["BMIUnit"]])),
      seed = .naToNull(as.numeric(row[["seed"]])),
      proteinOntogenies = .excelProteinOntogenies(row)
    )
    populations[[i]] <- pop
  }
  populations
}

#' Parse Plots Excel file into the project's nested plots JSON structure
#'
#' Maps the plot sheets `exportProjectToExcel()` writes onto the v2.0 plots
#' section so the import round-trips through the definition-file tree (which
#' keys files by each record's `id`). The `DataCombined` sheet is long-format
#' (one row per simulated/observed curve, grouped by `DataCombinedName`); the
#' `plotConfiguration` and `plotGrids` sheets key each row by `plotId` /
#' `plotGridId` and carry every other column under its field name. Only these
#' three sheets are plot sources; any other sheet is ignored. A row missing a
#' usable id is dropped (so a stray/blank row cannot abort the load).
#'
#' @param plotsFile Path to the Plots.xlsx file.
#' @returns Named list with `dataCombined` (nested), `plotConfiguration`, and
#'   `plotGrids` (arrays of records with canonical field names).
#' @keywords internal
#' @noRd
.parseExcelPlots <- function(plotsFile) {
  sheets <- readxl::excel_sheets(plotsFile)
  readSheet <- function(name) {
    if (!name %in% sheets) {
      return(NULL)
    }
    df <- readExcel(plotsFile, sheet = name)
    if (nrow(df) == 0) {
      return(NULL)
    }
    df
  }
  plotConfiguration <- .parseExcelPlotRecords(
    readSheet("plotConfiguration"),
    "plotId"
  )
  plotGrids <- .parseExcelPlotRecords(readSheet("plotGrids"), "plotGridId")
  .warnDuplicatePlotIds(plotConfiguration, "plotConfiguration")
  .warnDuplicatePlotIds(plotGrids, "plotGrids")

  list(
    dataCombined = .parseExcelDataCombinedSheet(readSheet("DataCombined")),
    plotConfiguration = plotConfiguration,
    plotGrids = plotGrids
  )
}

# Report the rows of a plots sheet that reuse an id an earlier row already used.
#
# Each plot and each grid is one definition keyed by its id, so a repeated id is
# one definition, built from the last row that carries it: the earlier row's whole
# plot is gone, and the reported count is the count of what survived, so nothing
# says a row went missing unless the workbook is counted by hand. The rows are not
# renamed apart, because a grid naming the id would then reach only one of them
# and the other plot would belong to no grid.
#
# Compared on the unquoted, canonical id, since that is the id the definitions
# end up keyed by: two rows spelling one id differently are as much of a
# collision as two spelling it the same, and a row that quotes the id names the
# same plot as a row that does not.
#
# @param records The parsed records of the sheet (an unnamed list).
# @param sheet The sheet name, for the warning.
# @returns Nothing, called for its warning.
# @keywords internal
# @noRd
.warnDuplicatePlotIds <- function(records, sheet) {
  if (length(records) == 0L) {
    return(invisible(NULL))
  }
  ids <- vapply(
    records,
    function(record) {
      .canonicalizeOneId(.stripWrappingQuotes(as.character(record[["id"]])))
    },
    character(1)
  )
  duplicated <- unique(ids[duplicated(ids)])
  if (length(duplicated) == 0L) {
    return(invisible(NULL))
  }
  .warnFormatted(
    messages$importDuplicatePlotIds(sheet, duplicated),
    "esqlabsR_importDuplicatePlotIds"
  )
}

# The numeric fields on a DataCombined simulated / observed curve. Their unit
# siblings (`xOffsetsUnits` / `yOffsetsUnits`) stay character and are not listed.
.dataCombinedNumericFields <- c(
  "xOffsets",
  "yOffsets",
  "xScaleFactors",
  "yScaleFactors"
)

# One plots cell, converted by the plot field table (`.plotFields`), the
# field-type contract `.dataCombinedNumericFields` gives the sibling section. A
# hand-maintained workbook routinely stores a number as text (`nsd` typed as
# `"1.96"`), which readxl reads as a string, so the imported definition would hold
# a string where the same field authored with `addPlot()` holds a number. A
# numeric field becomes a number when the cell holds a single number (a
# multi-value cell such as `"0, 24"` stays the string it is); a logical field
# becomes a logical. A cell that does not convert, and a field outside the table
# (a plot grid field, an unknown column), is returned as read, so validation
# reports a bad value instead of the import aborting on it.
#
# @keywords internal
# @noRd
.plotFieldValue <- function(field, value) {
  spec <- .plotFields[[field]]
  if (is.null(spec)) {
    return(value)
  }
  if (identical(spec$type, "logical") && !is.logical(value)) {
    return(tryCatch(.toLogical(value, field), error = function(e) value))
  }
  if (identical(spec$type, "number") && !is.numeric(value)) {
    numeric <- suppressWarnings(as.numeric(value))
    return(if (length(numeric) == 1L && !is.na(numeric)) numeric else value)
  }
  value
}

# Group the long-format DataCombined sheet (one row per simulated/observed
# curve, distinguished by the `dataType` column) into nested dataCombined
# records keyed by `id` (the `DataCombinedName` column). A row with
# no `DataCombinedName` is dropped.
#
# @keywords internal
# @noRd
.parseExcelDataCombinedSheet <- function(df) {
  if (is.null(df)) {
    return(list())
  }
  grouped <- list()
  for (i in seq_len(nrow(df))) {
    name <- .naToNull(df$DataCombinedName[[i]])
    if (is.null(name)) {
      next
    }
    # Group on the unquoted name, the name the definition ends up keyed by.
    # Grouping on the raw cell splits one combination in two whenever a sheet
    # spells its name both ways, and the two halves then land on one key, so
    # whichever is built first is overwritten and its curves are lost.
    name <- .stripWrappingQuotes(as.character(name))
    dataType <- .naToNull(df$dataType[[i]])
    entry <- list()
    for (col in names(df)) {
      if (col %in% c("DataCombinedName", "dataType")) {
        next
      }
      val <- .naToNull(df[[col]][[i]])
      if (!is.null(val)) {
        # The offset / scale-factor fields are numeric; a data.frame column that
        # also holds text in another row is read as character, so re-coerce
        # them so they round-trip as numbers rather than strings.
        if (col %in% .dataCombinedNumericFields) {
          val <- as.numeric(val)
        }
        entry[[col]] <- val
      }
    }
    if (is.null(grouped[[name]])) {
      grouped[[name]] <- list(
        id = name,
        simulated = list(),
        observed = list()
      )
    }
    if (identical(as.character(dataType), "observed")) {
      grouped[[name]]$observed <- c(grouped[[name]]$observed, list(entry))
    } else {
      grouped[[name]]$simulated <- c(grouped[[name]]$simulated, list(entry))
    }
  }
  unname(grouped)
}

# One record per row of a `plotConfiguration` or `plotGrids` sheet. The sheet's
# id column (`plotId` / `plotGridId`) becomes the record's `id`, placed where the
# column sits; every other filled cell keeps its column name. A row with no id
# is dropped.
#
# @keywords internal
# @noRd
.parseExcelPlotRecords <- function(df, idColumn) {
  if (is.null(df)) {
    return(list())
  }
  records <- list()
  for (i in seq_len(nrow(df))) {
    fields <- list()
    for (col in names(df)) {
      val <- .naToNull(df[[col]][[i]])
      if (is.null(val)) {
        next
      }
      field <- if (col == idColumn) "id" else col
      fields[[field]] <- .plotFieldValue(field, val)
    }
    if (is.null(fields$id)) {
      next
    }
    # A grid's membership is a multi-value cell, so decode it with the Excel
    # comma-list convention (`"A", "B, with comma"` as well as the backslash
    # escaping this package writes) into the list of plot ids the `plots` JSON
    # key holds. Splitting on the commas alone would keep a quoted cell's `"`
    # characters, which canonicalization then turns into `_`, so every member
    # of a quoted grid dangles.
    if (idColumn == "plotGridId" && !is.null(fields$plots)) {
      fields$plots <- as.list(
        .parseCommaListToArray(as.character(fields$plots))
      )
    }
    records[[length(records) + 1L]] <- fields
  }
  records
}

# Flatten the nested parameterIdentification section into Excel sheets.
# Three related sheets, joined by a `taskId` foreign key: `PITasks` (one row
# per task, the small `configuration` dict flattened to `config.<key>`
# columns), `PIParameters`, and `PIOutputMappings` (one row per nested
# record). `scenarios` arrays become comma-separated cells.
# `.parseExcelParameterIdentification()` inverts this. Returns a named list of
# the three data frames; one without a record has its columns and no row.
#
# @keywords internal
# @noRd
.parameterIdentificationToExcelSheets <- function(tasks) {
  taskRows <- list()
  paramRows <- list()
  mappingRows <- list()
  # A placeholder task with one empty parameter and one empty output mapping
  # comes last, so every sheet has all its columns whatever the tasks hold. Its
  # row is cut off each sheet below.
  placeholder <- list(
    id = NA,
    parameters = list(list(id = NA)),
    outputMappings = list(list(id = NA))
  )
  for (task in c(tasks, list(placeholder))) {
    taskRow <- list(
      taskId = task$id,
      scenarios = .formatArrayToCommaList(unlist(task$scenarios))
    )
    flatConfig <- .flattenPIConfiguration(task$configuration)
    for (key in names(flatConfig)) {
      taskRow[[paste0("config.", key)]] <- flatConfig[[key]] %||% NA
    }
    taskRows[[length(taskRows) + 1]] <- as.data.frame(
      taskRow,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    for (p in task$parameters) {
      paramRows[[length(paramRows) + 1]] <- as.data.frame(
        list(
          taskId = task$id,
          id = p$id,
          scenarios = .formatArrayToCommaList(unlist(p$scenarios)),
          path = p$path %||% NA,
          units = p$units %||% NA,
          minValue = p$minValue %||% NA,
          maxValue = p$maxValue %||% NA,
          startValue = p$startValue %||% NA
        ),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
    for (m in task$outputMappings) {
      mappingRows[[length(mappingRows) + 1]] <- as.data.frame(
        list(
          taskId = task$id,
          id = m$id,
          scenarios = .formatArrayToCommaList(unlist(m$scenarios)),
          outputPath = m$outputPath %||% NA,
          observedData = m$observedData %||% NA,
          scaling = m$scaling %||% NA,
          xOffset = m$xOffset %||% NA,
          yOffset = m$yOffset %||% NA,
          xFactor = m$xFactor %||% NA,
          yFactor = m$yFactor %||% NA,
          weight = if (is.null(m$weight)) {
            NA
          } else {
            .formatArrayToCommaList(unlist(m$weight))
          }
        ),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
  }
  toSheet <- function(rows) {
    utils::head(as.data.frame(dplyr::bind_rows(rows)), -1L)
  }
  list(
    PITasks = .withSheetColumns(toSheet(taskRows), .piTasksSheetColumns),
    PIParameters = toSheet(paramRows),
    PIOutputMappings = toSheet(mappingRows)
  )
}

# Invert `.parameterIdentificationToExcelSheets()` to the JSON PI array. Reads
# the three sheets and reassembles each task's nested `parameters` /
# `outputMappings` arrays (joined by `taskId`) and its `configuration` dict
# (from the `config.*` columns), producing the
# `{id, scenarios[], parameters[], outputMappings[], configuration}` shape
# `.parsePITasks()` consumes. Returns an unnamed list of PITask JSON objects.
#
# A workbook without the `PITasks` sheet has no task to join the other two
# sheets to, so it aborts naming the workbook, against `.call`, rather than
# importing nothing.
#
# @keywords internal
# @noRd
.parseExcelParameterIdentification <- function(
  piFile,
  .call = rlang::caller_env()
) {
  sheets <- readxl::excel_sheets(piFile)
  if (!("PITasks" %in% sheets)) {
    cli::cli_abort(messages$importPIWorkbookWithoutTasks(piFile), call = .call)
  }
  taskDf <- readExcel(piFile, sheet = "PITasks")
  paramDf <- if ("PIParameters" %in% sheets) {
    readExcel(piFile, sheet = "PIParameters")
  } else {
    NULL
  }
  mappingDf <- if ("PIOutputMappings" %in% sheets) {
    readExcel(piFile, sheet = "PIOutputMappings")
  } else {
    NULL
  }
  lapply(seq_len(nrow(taskDf)), function(i) {
    taskId <- as.character(taskDf$taskId[[i]])
    configCols <- grep("^config\\.", names(taskDf), value = TRUE)
    flatConfig <- list()
    for (col in configCols) {
      val <- .naToNull(taskDf[[col]][[i]])
      if (!is.null(val)) {
        flatConfig[[sub("^config\\.", "", col)]] <- val
      }
    }
    configuration <- .nestPIConfiguration(flatConfig)
    list(
      id = taskId,
      scenarios = as.list(.parseCommaListToArray(taskDf$scenarios[[i]])),
      parameters = .parseExcelPIRows(paramDf, taskId),
      outputMappings = .parseExcelPIRows(mappingDf, taskId),
      configuration = configuration
    )
  })
}

# The nested groups of a PI task's `configuration`: each holds its own option
# dict rather than a scalar, so flattening the configuration onto sheet columns
# has to carry the group name along and importing has to put it back.
#
# @keywords internal
# @noRd
.piConfigurationGroups <- c(
  "objectiveFunction",
  "algorithmOptions",
  "ciOptions",
  "simulationRunOptions"
)

# Flatten a PI task's `configuration` to the one-scalar-per-column shape a sheet
# can hold: a scalar setting keeps its name, an option inside a nested group
# becomes `<group>.<option>`. `.nestPIConfiguration()` inverts it, so a
# configuration survives an export and re-import as the nested object it is.
#
# @keywords internal
# @noRd
.flattenPIConfiguration <- function(configuration) {
  flat <- list()
  for (key in names(configuration %||% list())) {
    value <- configuration[[key]]
    if (is.list(value)) {
      for (option in names(value)) {
        flat[[paste0(key, ".", option)]] <- value[[option]]
      }
    } else {
      flat[[key]] <- value
    }
  }
  flat
}

# Rebuild the nested `configuration` object from the flat `config.*` cells
# `.flattenPIConfiguration()` wrote. Only a name whose first segment is one of the
# nested groups is split, and only on its first dot, so an option name that
# itself contains a dot stays one name.
#
# @keywords internal
# @noRd
.nestPIConfiguration <- function(flat) {
  configuration <- list()
  for (name in names(flat)) {
    group <- sub("\\..*$", "", name)
    if (group %in% .piConfigurationGroups && grepl(".", name, fixed = TRUE)) {
      option <- sub("^[^.]*\\.", "", name)
      configuration[[group]][[option]] <- flat[[name]]
    } else {
      configuration[[name]] <- flat[[name]]
    }
  }
  configuration
}

# Parse the PIParameters / PIOutputMappings rows for one task. Filters `df` to
# the rows whose `taskId` matches, drops the `taskId` bookkeeping column,
# splits `scenarios` (and `weight`, when present) back to arrays, and drops NA
# cells so optional fields stay absent.
#
# @keywords internal
# @noRd
.parseExcelPIRows <- function(df, taskId) {
  if (is.null(df) || nrow(df) == 0) {
    return(list())
  }
  rows <- df[as.character(df$taskId) == taskId, , drop = FALSE]
  if (nrow(rows) == 0) {
    return(list())
  }
  cols <- setdiff(names(rows), "taskId")
  lapply(seq_len(nrow(rows)), function(i) {
    record <- list()
    for (col in cols) {
      val <- .naToNull(rows[[col]][[i]])
      if (is.null(val)) {
        next
      }
      record[[col]] <- if (col %in% c("scenarios", "weight")) {
        as.list(.parseCommaListToArray(val))
      } else {
        val
      }
    }
    record
  })
}

# Rewrite each PI output mapping whose `outputPath` is a full OSPS path (rather
# than an output-path id) to the id of the `outputPaths` definition with that
# value, so the reference resolves. A value with no matching definition is left
# as-is (the cross-reference validator then reports it, which is the honest
# signal that the sheet names a path no output-path defines).
# `.canonicalizeProjectJsonIds()` runs this on raw incoming data, so nothing here
# aborts on a malformed record; every gap is left for the section validators to
# report on the loaded project.
#
# @keywords internal
# @noRd
.resolvePIOutputPathRefs <- function(tasks, outputPaths) {
  if (length(tasks) == 0L || length(outputPaths) == 0L) {
    return(tasks)
  }
  # value -> id, so a full path can be looked up back to its output-path id. Only
  # a scalar entry carries a model path to match on; a malformed one is skipped
  # rather than aborting on a length-1 coercion, so it reaches the validator.
  scalar <- vapply(outputPaths, \(x) length(x) == 1L, logical(1))
  if (!any(scalar)) {
    return(tasks)
  }
  valueToId <- stats::setNames(
    names(outputPaths)[scalar],
    vapply(outputPaths[scalar], as.character, character(1))
  )
  lapply(tasks, function(task) {
    task$outputMappings <- lapply(task$outputMappings, function(mapping) {
      path <- mapping$outputPath
      # Scalar-only for the same reason the map is: a multi-length reference has
      # no single value to look up, and testing it would abort the `&&`.
      if (length(path) == 1L && path %in% names(valueToId)) {
        mapping$outputPath <- valueToId[[path]]
      }
      mapping
    })
    task
  })
}

# Render the nested `dataCombined` keyed list back to the long-format
# `DataCombined` sheet (one row per simulated/observed curve, the `dataType`
# column distinguishing them, the `DataCombinedName` column the list key). The
# canonical-field export round-trips through `.parseExcelDataCombinedSheet()`.
#
# @keywords internal
# @noRd
.dataCombinedToExcelDf <- function(dataCombined) {
  rows <- list()
  for (id in names(dataCombined)) {
    dc <- dataCombined[[id]]
    addRows <- function(entries, dataType) {
      for (entry in entries) {
        row <- c(
          list(DataCombinedName = id, dataType = dataType),
          entry
        )
        rows[[length(rows) + 1L]] <<- row
      }
    }
    addRows(dc$simulated, "simulated")
    addRows(dc$observed, "observed")
  }
  .withSheetColumns(.recordsToExcelDf(rows), .dataCombinedSheetColumns)
}

# Render a keyed list of plot / grid entries (each a named list of canonical
# fields) back to one data.frame row per entry. Each field is a column named
# after it, except the `id` field: it goes to the sheet's own id column, the
# first of `columns` (`plotId` on the plotConfiguration sheet, `plotGridId` on
# the plotGrids sheet), which `.parseExcelPlots()` reads back as the id. The
# sheet has every one of `columns`, also without entries.
#
# @keywords internal
# @noRd
.plotEntriesToExcelDf <- function(entries, columns) {
  records <- unname(lapply(entries, function(e) {
    names(e)[names(e) == "id"] <- columns[[1L]]
    class(e) <- "list"
    e
  }))
  .withSheetColumns(.recordsToExcelDf(records), columns)
}

# The columns every export writes to the `DataCombined`, `plotConfiguration`,
# `plotGrids` and `PITasks` sheets, in this order, with or without rows. They are
# the common fields; the columns of any other field a definition uses follow
# them. The first column of a plots sheet holds the id.
.dataCombinedSheetColumns <- c(
  "DataCombinedName",
  "dataType",
  "label",
  "scenario",
  "path",
  "dataSet",
  "group",
  "xOffsets",
  "xOffsetsUnits",
  "yOffsets",
  "yOffsetsUnits",
  "xScaleFactors",
  "yScaleFactors"
)
.plotConfigurationSheetColumns <- c(
  "plotId",
  "dataCombined",
  "plotType",
  "title",
  "xUnit",
  "yUnit",
  "xAxisScale",
  "yAxisScale",
  "xValuesLimits",
  "yValuesLimits",
  "aggregation",
  "quantiles",
  "nsd",
  "foldDistance",
  "subtitle"
)
.plotGridsSheetColumns <- c("plotGridId", "plots", "title", "subtitle")
.piTasksSheetColumns <- c(
  "taskId",
  "scenarios",
  paste0(
    "config.",
    c(
      "algorithm",
      "ciMethod",
      "printEvaluationFeedback",
      "autoEstimateCI",
      "simulationRunOptions.numberOfCores",
      "simulationRunOptions.checkForNegativeValues",
      "objectiveFunction.type",
      "objectiveFunction.residualWeightingMethod",
      "objectiveFunction.robustMethod",
      "objectiveFunction.scaleVar",
      "objectiveFunction.linScaleCV",
      "objectiveFunction.logScaleSD"
    )
  )
)

# Put the common columns of a sheet first, in their order, adding an empty one
# for each that `df` does not have. The other columns of `df` follow.
#
# @keywords internal
# @noRd
.withSheetColumns <- function(df, columns) {
  for (column in setdiff(columns, names(df))) {
    df[[column]] <- rep(NA, nrow(df))
  }
  df[c(columns, setdiff(names(df), columns))]
}

# Bind a list of named-list records into a single data.frame, padding missing
# fields with NA across rows. Returns a data frame without columns for zero
# records.
#
# @keywords internal
# @noRd
.recordsToExcelDf <- function(records) {
  allCols <- unique(unlist(lapply(records, names)))
  # A column every record holds a single number in is written as numbers, so a
  # number survives the round trip as a number: collapsing it to text would make
  # the field come back as a string on the next import and report the project as
  # out of sync with its own workbook. A column mixing text and numbers is
  # written as text, both because a single Excel column has one type and because
  # binding a character cell to a numeric one below would abort the export.
  numericCols <- allCols[vapply(
    allCols,
    function(col) {
      values <- Filter(
        Negate(is.null),
        lapply(records, function(rec) rec[[col]])
      )
      length(values) > 0L &&
        all(vapply(
          values,
          function(v) is.numeric(v) && length(v) == 1L,
          logical(1)
        ))
    },
    logical(1)
  )]
  rowDfs <- lapply(records, function(rec) {
    cells <- lapply(allCols, function(col) {
      val <- rec[[col]]
      if (col %in% numericCols) {
        val %||% NA_real_
      } else if (is.null(val)) {
        NA
      } else {
        paste(val, collapse = ", ")
      }
    })
    names(cells) <- allCols
    as.data.frame(cells, stringsAsFactors = FALSE, check.names = FALSE)
  })
  as.data.frame(
    dplyr::bind_rows(rowDfs),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

#' Convert parameter sets to Excel sheet data frames
#'
#' Each set is a `parameterSets` section entry: a list of records shaped
#' `list(containerPath, parameterName, value, units)`. `.parameterSetToStructure()`
#' collapses that record list into the parallel `list(paths, values, units)`
#' vectors this writer needs (and returns `NULL` for an empty set), so the
#' exported sheet carries the set's values, paths, and units.
#'
#' @param parameterSets Named list of `parameterSets` section entries.
#' @returns Named list of data frames suitable for Excel sheets
#' @keywords internal
#' @noRd
.parameterStructuresToExcelSheets <- function(parameterSets) {
  sheets <- list()
  for (name in names(parameterSets)) {
    params <- .parameterSetToStructure(parameterSets[[name]])
    if (is.null(params) || length(params$paths) == 0) {
      sheets[[name]] <- data.frame(
        `Container Path` = character(0),
        `Parameter Name` = character(0),
        Value = numeric(0),
        Units = character(0),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      next
    }
    splitPaths <- lapply(
      params$paths,
      .splitParameterPathIntoContainerAndName
    )
    sheets[[name]] <- data.frame(
      `Container Path` = vapply(
        splitPaths,
        function(x) x$containerPath,
        character(1)
      ),
      `Parameter Name` = vapply(
        splitPaths,
        function(x) x$parameterName,
        character(1)
      ),
      Value = params$values,
      Units = params$units,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }
  sheets
}

#' Convert initial-conditions structures to Excel sheet data frames
#'
#' The record carries only `path`, `value`, and `unit`, so the `Is Present`,
#' `Scale Divisor`, and `Neg. Values Allowed` columns are emitted as fixed
#' defaults (`TRUE`, `1`, `FALSE`); these columns are not preserved across an
#' Excel -> JSON -> Excel round-trip.
#'
#' @param initialConditions Named list of initial-conditions sets (each set is a
#'   list of records with fields `path`, `value`, `unit`).
#' @returns Named list of data frames suitable for Excel sheets.
#' @keywords internal
#' @noRd
.initialConditionsToExcelSheets <- function(initialConditions) {
  sheets <- list()
  for (name in names(initialConditions)) {
    entries <- initialConditions[[name]]
    if (is.null(entries) || length(entries) == 0L) {
      sheets[[name]] <- data.frame(
        `Container Path` = character(0),
        `Molecule Name` = character(0),
        `Is Present` = logical(0),
        Value = numeric(0),
        Units = character(0),
        `Scale Divisor` = numeric(0),
        `Neg. Values Allowed` = logical(0),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      next
    }
    splitPaths <- lapply(entries, function(e) {
      parts <- strsplit(e$path, "|", fixed = TRUE)[[1]]
      list(
        containerPath = paste(parts[-length(parts)], collapse = "|"),
        moleculeName = parts[[length(parts)]]
      )
    })
    sheets[[name]] <- data.frame(
      `Container Path` = vapply(
        splitPaths,
        function(x) x$containerPath,
        character(1)
      ),
      `Molecule Name` = vapply(
        splitPaths,
        function(x) x$moleculeName,
        character(1)
      ),
      `Is Present` = rep(TRUE, length(entries)),
      Value = vapply(entries, function(e) as.double(e$value), double(1)),
      Units = vapply(entries, function(e) e$unit %||% "", character(1)),
      `Scale Divisor` = rep(1, length(entries)),
      `Neg. Values Allowed` = rep(FALSE, length(entries)),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }
  sheets
}

#' Convert individuals data to an IndividualBiometrics data frame
#' @param individuals Named list of IndividualCharacteristics objects
#' @returns A data frame with one row per individual; with no individual, a
#'   frame with the columns and no row.
#' @keywords internal
#' @noRd
.individualsToExcelDf <- function(individuals) {
  if (length(individuals) == 0L) {
    # The columns of a placeholder row, without the row.
    placeholder <- list(placeholder = list(species = NA, gender = NA))
    return(.individualsToExcelDf(placeholder)[0L, ])
  }
  rows <- list()
  for (indivId in names(individuals)) {
    ic <- individuals[[indivId]]
    ontoStr <- .formatOntogeniesToCell(ic$proteinOntogenies)
    pSetsStr <- .formatArrayToCommaList(ic$parameterSets)

    rows[[length(rows) + 1]] <- data.frame(
      IndividualId = indivId,
      Species = as.character(ic$species),
      Population = as.character(ic$population %||% NA),
      Gender = as.character(ic$gender),
      `Weight [kg]` = as.double(ic$weight %||% NA),
      `Height [cm]` = as.double(ic$height %||% NA),
      `Age [year(s)]` = as.double(ic$age %||% NA),
      Seed = as.double(ic$seed %||% NA),
      `Protein Ontogenies` = ontoStr,
      ParameterSets = pSetsStr,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, rows)
}

#' Convert applications data to an ApplicationProtocols data frame
#' @param applications Named list of application records
#' @returns A data frame with one row per application; with no application, a
#'   frame with the columns and no row.
#' @keywords internal
#' @noRd
.applicationsToExcelDf <- function(applications) {
  rows <- list(data.frame(
    ApplicationId = character(0),
    ParameterSets = character(0),
    stringsAsFactors = FALSE
  ))
  for (appId in names(applications)) {
    ac <- applications[[appId]]
    pSetsStr <- .formatArrayToCommaList(ac$parameterSets)

    rows[[length(rows) + 1]] <- data.frame(
      ApplicationId = appId,
      ParameterSets = pSetsStr,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, rows)
}

#' Convert the populations section to the sheets of the populations workbook
#'
#' Both sheets are always written, because the import requires them.
#'
#' @param populations Named list of population definitions.
#' @returns Named list of data frames, one per sheet.
#' @keywords internal
#' @noRd
.populationsToExcelSheets <- function(populations) {
  isCsv <- vapply(populations, \(p) identical(p$type, "csv"), logical(1))
  sheets <- list()
  sheets[[.demographicsSheet]] <- .populationsToExcelDf(populations[!isCsv])
  csvPopulations <- populations[isCsv]
  sheets[[.csvPopulationsSheet]] <- data.frame(
    PopulationName = as.character(names(csvPopulations)),
    file = vapply(
      csvPopulations,
      \(p) as.character(p$file %||% NA),
      character(1),
      USE.NAMES = FALSE
    ),
    stringsAsFactors = FALSE
  )
  sheets
}

#' Convert the demographics populations to the Demographics sheet
#' @param populations Named list of demographics populations.
#' @returns A data frame, with all columns and no rows without populations.
#' @keywords internal
#' @noRd
.populationsToExcelDf <- function(populations) {
  if (length(populations) == 0L) {
    # The columns of a placeholder row, without the row.
    placeholder <- list(placeholder = list(species = NA))
    return(.populationsToExcelDf(placeholder)[0L, ])
  }
  rows <- list()
  for (popId in names(populations)) {
    popData <- populations[[popId]]
    ontoStr <- .formatOntogeniesToCell(popData$proteinOntogenies)

    rows[[length(rows) + 1]] <- data.frame(
      PopulationName = popId,
      species = as.character(popData$species),
      population = as.character(popData$population %||% NA),
      numberOfIndividuals = as.double(popData$numberOfIndividuals %||% NA),
      proportionOfFemales = as.double(popData$proportionOfFemales %||% NA),
      weightMin = as.double(popData$weightMin %||% NA),
      weightMax = as.double(popData$weightMax %||% NA),
      weightUnit = as.character(popData$weightUnit %||% NA),
      heightMin = as.double(popData$heightMin %||% NA),
      heightMax = as.double(popData$heightMax %||% NA),
      heightUnit = as.character(popData$heightUnit %||% NA),
      ageMin = as.double(popData$ageMin %||% NA),
      ageMax = as.double(popData$ageMax %||% NA),
      BMIMin = as.double(popData$BMIMin %||% NA),
      BMIMax = as.double(popData$BMIMax %||% NA),
      BMIUnit = as.character(popData$BMIUnit %||% NA),
      seed = as.double(popData$seed %||% NA),
      `Protein Ontogenies` = ontoStr,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, rows)
}

#' Convert Scenario objects to an Excel data frame
#' @param scenarioConfigs Named list of Scenario objects
#' @returns A data frame, with all columns and no rows without scenarios.
#' @keywords internal
#' @noRd
.scenarioConfigurationsToExcelDf <- function(scenarioConfigs) {
  if (length(scenarioConfigs) == 0L) {
    # The columns of a placeholder row, without the row.
    placeholder <- list(
      placeholder = list(id = NA, simulationType = "Individual")
    )
    return(.scenarioConfigurationsToExcelDf(placeholder)[0L, ])
  }
  rows <- list()
  for (name in names(scenarioConfigs)) {
    sc <- scenarioConfigs[[name]]
    paramSetsStr <- .formatArrayToCommaList(sc$parameterSets)
    initialConditionsStr <- .formatArrayToCommaList(sc$initialConditions)
    # simulationTime -> string representation
    simTimeStr <- NA
    if (!is.null(sc$simulationTime)) {
      intervals <- vapply(
        sc$simulationTime,
        function(interval) {
          paste(interval, collapse = ", ")
        },
        character(1)
      )
      simTimeStr <- paste(intervals, collapse = "; ")
    }
    # outputPaths -> the ids are the names of `sc$outputPaths` (a named vector
    # of id -> resolved path). Export those names directly rather than
    # reverse-looking-them-up by path value: two distinct ids may resolve to the
    # same literal path, and a value-based `match()` would collapse them to one
    # id and drop the other.
    outputPathIdsStr <- NA
    if (!is.null(sc$outputPaths)) {
      ids <- names(sc$outputPaths)
      ids <- ids[!is.na(ids) & nzchar(ids)]
      if (length(ids) > 0) {
        outputPathIdsStr <- .formatArrayToCommaList(ids)
      }
    }

    # Write the steady-state time back in the unit it was given in.
    #
    # The unit says whether there is a real time to write. A scenario that names
    # no steady-state time parses to a null unit; one that names a time gets
    # both, whatever the `steadyState` flag says. So write the pair whenever a
    # unit is there. That covers a scenario running steady state, and one that
    # only holds a time it is not using right now. The JSON writer keeps that
    # second value (`.scenarioToJson()`), so blanking the cells here would
    # drop it.
    #
    # With no unit, leave both cells blank. Writing the parser's default instead
    # would invent a steady-state setup nobody asked for, and re-import would
    # read it back as real.
    #
    # The value itself is not second-guessed: whatever the record holds is what
    # goes out, `0` included. Nothing constrains the sign, and `.scenarioToJson()`
    # writes the same value, so testing it here would only make the two writers
    # disagree about which times are worth keeping.
    ssTime <- NA
    ssTimeUnit <- NA
    if (
      (isTRUE(sc$steadyState) || !is.null(sc$steadyStateTimeUnit)) &&
        !is.null(sc$steadyStateTime) &&
        !is.na(sc$steadyStateTime)
    ) {
      ssTimeUnit <- sc$steadyStateTimeUnit %||% "min"
      ssTime <- ospsuite::toUnit(
        quantityOrDimension = ospsuite::ospDimensions$Time,
        values = sc$steadyStateTime,
        targetUnit = ssTimeUnit
      )
    }

    rows[[length(rows) + 1]] <- data.frame(
      Scenario_name = sc$id,
      Label = if (.isNonEmptyString(sc$label)) sc$label else NA_character_,
      IndividualId = sc$individual %||% NA,
      PopulationId = if (sc$simulationType == "Population") {
        sc$population
      } else {
        NA
      },
      ModelParameterSheets = paramSetsStr,
      InitialConditions = initialConditionsStr,
      ApplicationProtocol = sc$application %||% NA,
      SimulationTime = simTimeStr,
      SimulationTimeUnit = sc$simulationTimeUnit %||% NA,
      SteadyState = sc$steadyState %||% FALSE,
      SteadyStateTime = ssTime,
      SteadyStateTimeUnit = ssTimeUnit,
      OverwriteFormulasInSS = sc$overwriteFormulasInSS %||% FALSE,
      ModelFile = sc$modelFile %||% NA,
      OutputPathsIds = outputPathIdsStr,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, rows)
}

#' Extract private .filePathsData from a Project (the live working folders)
#' @param project Project object
#' @returns Named list of property data
#' @keywords internal
#' @noRd
.extractFilePathsData <- function(project) {
  project$rawFilePaths()
}

#' Extract private .excelData from a Project (the Excel-bridge sheet names)
#' @param project Project object
#' @returns Named list of property data (empty when no Excel side-car)
#' @keywords internal
#' @noRd
.extractExcelData <- function(project) {
  project$rawExcel()
}

# The sheet of the project workbook that carries the project's
# `defaultSolverSettings`, one row per setting. It sits after the Property
# table, which every reader takes by position as the first sheet.
.defaultSolverSettingsSheet <- "DefaultSolverSettings"

# What the `Description` column says beside each setting. A setting without an
# entry gets an empty description.
.solverSettingDescriptions <- c(
  absTol = "Absolute tolerance",
  relTol = "Relative tolerance",
  h0 = "Initial step size",
  hMin = "Smallest step size the solver may take",
  hMax = "Largest step size the solver may take",
  mxStep = "Maximum number of internal steps per output interval",
  useJacobian = "Whether the analytic Jacobian is used (TRUE or FALSE)",
  checkForNegativeValues = "Whether the solver checks for negative values (TRUE or FALSE)"
)

# Write one solver setting as the text of a `Value` cell. The column holds every
# setting, so it is text, and the text must read back as the same value
# (`.excelCellToSolverSetting()`): a number in the shortest form that parses
# back to the identical double, a count with no exponent.
# @keywords internal
# @noRd
.solverSettingToExcelText <- function(field, value) {
  switch(
    .solverSettingType(field),
    number = {
      for (digits in 15:17) {
        text <- format(value, digits = digits)
        if (as.numeric(text) == value) {
          break
        }
      }
      text
    },
    count = format(value, scientific = FALSE),
    flag = as.character(value),
    asis = paste(as.character(value), collapse = ", ")
  )
}

# The `DefaultSolverSettings` sheet for a project, or NULL when the project
# sets no solver setting (NULL, an empty list, or only NULL entries).
# @keywords internal
# @noRd
.defaultSolverSettingsToExcelDf <- function(solverSettings) {
  solverSettings <- Filter(Negate(is.null), solverSettings)
  if (length(solverSettings) == 0L) {
    return(NULL)
  }
  fields <- names(solverSettings)
  values <- character(length(fields))
  descriptions <- character(length(fields))
  for (i in seq_along(fields)) {
    values[[i]] <- .solverSettingToExcelText(fields[[i]], solverSettings[[i]])
    if (fields[[i]] %in% names(.solverSettingDescriptions)) {
      descriptions[[i]] <- .solverSettingDescriptions[[fields[[i]]]]
    }
  }
  data.frame(
    Setting = fields,
    Value = values,
    Description = descriptions,
    stringsAsFactors = FALSE
  )
}

# Turn one `Value` cell back into a solver setting, by the setting's type tag. A
# cell the modeler typed as an Excel number or boolean keeps its type; text,
# which is what the export writes, is parsed. A value that does not parse is
# returned as it is, never as NA, so `.checkSolverSettings()` reports it.
# @keywords internal
# @noRd
.excelCellToSolverSetting <- function(field, cell) {
  if (!is.character(cell)) {
    return(cell)
  }
  text <- trimws(cell)
  number <- suppressWarnings(as.numeric(text))
  flag <- switch(toupper(text), "TRUE" = TRUE, "FALSE" = FALSE, NULL)
  switch(
    .solverSettingType(field),
    number = ,
    count = if (!is.na(number)) number else cell,
    flag = flag %||% cell,
    asis = if (!is.na(number)) number else flag %||% cell
  )
}

# Read the project's `defaultSolverSettings` from the `DefaultSolverSettings`
# sheet of the project workbook. Returns NULL when the workbook has no such
# sheet or the sheet sets nothing, which is how a workbook exported before the
# sheet existed reads.
#
# The record is checked with the rules and the message `Project.json` gets
# (`.readDefaultSolverSettings()`), plus the two mistakes only a sheet can
# make: a setting named in two rows, and a value with no setting beside it. A
# row with a setting but no value is a setting left unset.
# @keywords internal
# @noRd
.readExcelDefaultSolverSettings <- function(
  projectConfigPath,
  call = rlang::caller_env()
) {
  sheet <- .defaultSolverSettingsSheet
  if (!(sheet %in% readxl::excel_sheets(projectConfigPath))) {
    return(NULL)
  }
  # Cell by cell, so a number or a boolean typed into the sheet keeps its type
  # instead of the whole column being guessed as one.
  df <- readExcel(projectConfigPath, sheet = sheet, col_types = "list")
  .requireExcelColumns(df, c("Setting", "Value"), sheet)

  problems <- character()
  record <- list()
  sheetRows <- attr(df, "sheetRow")
  for (i in seq_len(nrow(df))) {
    settingCell <- df$Setting[[i]]
    valueCell <- df$Value[[i]]
    if (.isBlankCell(valueCell)) {
      next
    }
    if (.isBlankCell(settingCell)) {
      problems <- c(
        problems,
        paste0(
          "defaultSolverSettings has a value with no setting in row ",
          sheetRows[[i]] + 1L,
          " of the ",
          sheet,
          " sheet"
        )
      )
      next
    }
    field <- trimws(as.character(settingCell))
    if (field %in% names(record)) {
      problems <- c(
        problems,
        paste0(
          "defaultSolverSettings sets '",
          field,
          "' in more than one row"
        )
      )
      next
    }
    record[[field]] <- .excelCellToSolverSetting(field, valueCell)
  }

  problems <- c(
    problems,
    .checkSolverSettings(record, label = "defaultSolverSettings")
  )
  if (length(problems) > 0L) {
    msg <- messages$invalidDefaultSolverSettings(
      problems,
      projectConfigPath,
      sheet = sheet
    )
    cli::cli_abort(msg$bullets, .envir = msg$envir, call = call)
  }
  if (length(record) == 0L) NULL else record
}

#' Is a single Excel cell empty?
#'
#' Empty means any of: the sheet has no such column (which reads as `NULL` or a
#' zero-length value), the cell is `NA`, or it holds only whitespace.
#'
#' The bare `is.na(x) || x == ""` this replaces is only safe on a cell that
#' exists. On an absent column it evaluates to `NA`, and `if (NA)` aborts the
#' whole parse with `missing value where TRUE/FALSE needed`, a message that
#' names neither the sheet nor the column. A hand-maintained sheet routinely
#' lacks a column the parser reads, so the test lives here once rather than
#' being re-derived per cell.
#'
#' @param x A single cell value.
#' @returns `TRUE` when the cell carries no usable value. A value of length
#'   other than one is empty too: it is not a cell.
#' @keywords internal
#' @noRd
.isBlankCell <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x)) {
    return(TRUE)
  }
  trimws(as.character(x)) == ""
}

#' Does a cell that must hold a number hold something else?
#'
#' The rule for every numeric Excel cell in one place: a blank cell is allowed
#' (an absent value), and a non-blank cell must coerce to a number. Text, and a
#' comma-decimal such as `1,5`, do not.
#'
#' @param x A single cell value.
#' @returns `TRUE` only for a non-blank cell that is not a number.
#' @keywords internal
#' @noRd
.isUnusableNumericCell <- function(x) {
  !.isBlankCell(x) && is.na(suppressWarnings(as.numeric(x)))
}

#' Emit a pre-built, still-unglued warning
#'
#' Every import warning that names something a modeller wrote (a sheet name, a
#' definition id, a task name) has to survive a `{`/`}` in that text, so its
#' message builder returns the templates unglued together with an environment
#' binding their variables and the emitting call hands both to one `cli_warn()`:
#' each template is then glue-parsed exactly once, and a value is only ever
#' reached through a variable, never parsed. This owns that emit so the contract
#' is honored the same way by every such warning.
#'
#' @param warning A `list(bullets =, envir =)` from the `messages` catalog.
#' @param class Condition class for the emitted warning.
#' @returns Nothing, called for its warning.
#' @keywords internal
#' @noRd
.warnFormatted <- function(warning, class) {
  cli::cli_warn(warning$bullets, class = class, .envir = warning$envir)
}

#' Emit an unglued catalog message as an informational message
#'
#' The `cli_inform()` sibling of `.warnFormatted()`, for a catalog entry that
#' returns its templates unglued for the same reason (a filename it names is free
#' text that can contain `{`/`}`).
#'
#' @param message A `list(bullets =, envir =)` from the `messages` catalog.
#' @returns Nothing, called for its message.
#' @keywords internal
#' @noRd
.informFormatted <- function(message) {
  cli::cli_inform(message$bullets, .envir = message$envir)
}

#' Abort when a parsed sheet lacks a column the parser requires
#'
#' An absent optional column is normal and read as `NULL`. An absent *required*
#' one has no such reading: the field would come out zero-length and fail later
#' on a value that names nothing, so name the sheet and the columns here instead.
#'
#' @param df A parsed sheet.
#' @param required Column names the parser requires.
#' @param sheet Sheet name, for the message.
#' @returns `df`, invisibly.
#' @keywords internal
#' @noRd
.requireExcelColumns <- function(df, required, sheet) {
  # The workbook is at fault, not the function that read it, and this helper's
  # name means nothing to the reader; attribute the abort to no function.
  rlang::local_error_call(NULL)
  columns <- setdiff(required, names(df))
  if (length(columns) > 0L) {
    cli::cli_abort(messages$excelSheetMissingRequiredColumns(sheet, columns))
  }
  invisible(df)
}

#' Convert NA to NULL for JSON serialization
#' @keywords internal
#' @noRd
.naToNull <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NULL)
  }
  if (length(x) == 1L && is.na(x)) {
    return(NULL)
  }
  x
}

#' Read one row's protein-ontogeny declaration
#'
#' The `Protein Ontogenies` cell holds `Protein:Ontogeny,Protein:Ontogeny`, as
#' [exportProjectToExcel()] writes it. It is split into one entry per ontogeny,
#' which is the shape `addIndividual()` and `addPopulation()` store: an imported
#' definition and a hand-authored one holding the same ontogenies are then the
#' same file, so an Excel round trip of an authored project reports no drift.
#'
#' @param row One row of the sheet.
#' @returns A character vector of `Protein:Ontogeny` entries, one per ontogeny,
#'   or `NULL` when the row declares no ontogenies.
#' @keywords internal
#' @noRd
.excelProteinOntogenies <- function(row) {
  entries <- .splitProteinOntogenies(row[["Protein Ontogenies"]])
  if (length(entries) == 0L) {
    return(NULL)
  }
  entries
}

#' Replace an absent/`NA` single cell with a default, else keep the value
#' @keywords internal
#' @noRd
.naToDefault <- function(x, default) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1L && is.na(x))) {
    return(default)
  }
  x
}

#' Replace an absent/`NA`/blank single cell with a default, else keep the value
#'
#' Like `.naToDefault()`, but a cell holding only whitespace (or an empty
#' string) counts as blank too. Use it where an empty cell must become a real
#' value rather than an invalid empty string.
#' @keywords internal
#' @noRd
.blankToDefault <- function(x, default) {
  x <- .naToDefault(x, default)
  if (length(x) == 1L && !is.na(x) && nchar(trimws(x)) == 0) {
    return(default)
  }
  x
}

#' Coerce a single Excel logical cell tolerantly to `TRUE`/`FALSE`/`NA`
#'
#' Bare `as.logical()` only recognises `"TRUE"`/`"FALSE"`/`"T"`/`"F"`; a
#' hand-edited Excel sheet may store a boolean as `1`/`0`, `Yes`/`No`, or
#' `true`/`false`, all of which `as.logical()` silently turns into `NA` (which
#' then defaults to `FALSE` downstream, flipping the meaning). This helper accepts those common
#' spellings, case-insensitively, and aborts on a genuinely unparseable value
#' naming the field so a typo is caught rather than silently dropped. A blank
#' cell (`NA` / empty string) stays `NA` (the field is absent).
#'
#' @param x A length-1 cell value (logical, numeric, or character).
#' @param field Name of the field, used in the abort message.
#' @returns A length-1 logical (`TRUE`, `FALSE`, or `NA`).
#' @keywords internal
#' @noRd
.toLogical <- function(x, field) {
  if (is.null(x) || length(x) == 0L || is.na(x)) {
    return(NA)
  }
  if (is.logical(x)) {
    return(x)
  }
  if (is.numeric(x)) {
    if (x == 1) {
      return(TRUE)
    }
    if (x == 0) {
      return(FALSE)
    }
  } else {
    token <- tolower(trimws(as.character(x)))
    if (token == "") {
      return(NA)
    }
    if (token %in% c("true", "t", "yes", "y", "1")) {
      return(TRUE)
    }
    if (token %in% c("false", "f", "no", "n", "0")) {
      return(FALSE)
    }
  }
  cli::cli_abort(c(
    "Cannot interpret {.field {field}} value {.val {x}} as a logical.",
    "i" = "Use a boolean-like value \\
    ({.val TRUE}/{.val FALSE}, {.val 1}/{.val 0}, {.val Yes}/{.val No})."
  ))
}

#' Format a character vector as a comma-separated Excel-bridge cell
#'
#' Identifiers containing commas (or backslashes) are escaped so that
#' `.parseCommaListToArray()` reverses cleanly. The escape rule:
#' `\\` for a literal backslash, `\,` for a literal comma. List items
#' are joined with `", "`.
#'
#' @param x Character vector.
#' @returns A length-1 string, or `NA_character_` if `x` is empty.
#' @keywords internal
#' @noRd
.formatArrayToCommaList <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }
  escaped <- gsub("\\", "\\\\", x, fixed = TRUE)
  escaped <- gsub(",", "\\,", escaped, fixed = TRUE)
  paste(escaped, collapse = ", ")
}

#' Format a protein-ontogeny field as a single `Protein Ontogenies` cell
#'
#' Deliberately not `.formatArrayToCommaList()`: the ontogeny reader splits the
#' cell on plain commas and joins with none, so escaping a comma or padding the
#' separator would make the cell unreadable on the way back in. An entry cannot
#' contain a comma (it is a `Protein:Ontogeny` pair), so nothing needs escaping.
#'
#' @param x The field's value: a character vector of entries, a single
#'   comma-joined string, a list, or `NULL`.
#' @returns A length-1 string, or `NA_character_` when no ontogenies are set.
#' @keywords internal
#' @noRd
.formatOntogeniesToCell <- function(x) {
  entries <- .splitProteinOntogenies(x)
  if (length(entries) == 0L) {
    return(NA_character_)
  }
  paste(entries, collapse = ",")
}

#' Parse a comma-separated string into a character vector, or NULL
#'
#' Two conventions for protecting a comma inside a value are honored, so both
#' the values this package writes and the quoted cells of a converted or
#' hand-built workbook parse:
#'   - backslash escaping (`.formatArrayToCommaList()`'s output): `\\` is a
#'     literal backslash and `\,` a literal comma.
#'   - double-quote wrapping (the esqlabsR 5 `"A", "B", "C, with comma"` cell,
#'     which a converted workbook keeps): a comma inside a quoted run is
#'     literal, and the wrapping quotes are stripped from the token.
#'
#' @keywords internal
#' @noRd
.parseCommaListToArray <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || x == "") {
    return(NULL)
  }
  raw <- as.character(x)
  # Walk the string character by character, tracking escape state (previous
  # character was an unescaped backslash) and quote state (inside a `"..."`
  # run). Split on a comma only when it is neither escaped nor quoted; collapse
  # `\\` to `\` and `\,` to `,`; drop the wrapping quotes.
  chars <- strsplit(raw, "", fixed = TRUE)[[1]]
  parts <- character()
  current <- ""
  escape <- FALSE
  inQuote <- FALSE
  for (ch in chars) {
    if (escape) {
      current <- paste0(current, ch)
      escape <- FALSE
    } else if (ch == "\\") {
      escape <- TRUE
    } else if (ch == "\"") {
      inQuote <- !inQuote
    } else if (ch == "," && !inQuote) {
      parts <- c(parts, current)
      current <- ""
    } else {
      current <- paste0(current, ch)
    }
  }
  parts <- c(parts, current)
  parts <- trimws(parts)
  parts[nzchar(parts)]
}

#' Drop the double quotes wrapping a single-value cell
#'
#' The same quoting convention `.parseCommaListToArray()` honors for a list cell
#' also reaches columns holding one value, so a name is as likely to be written
#' `"AciclovirPVB"` as `AciclovirPVB` and both mean the name without the quotes.
#' Only the outermost pair is a quoting artifact, so a quote anywhere else stays
#' part of the value, and a cell that was never quoted is returned untouched.
#'
#' @param x One cell value.
#' @returns `x` without its wrapping pair of double quotes, or `x` as given when
#'   it is not a quoted string.
#' @keywords internal
#' @noRd
.stripWrappingQuotes <- function(x) {
  if (!is.character(x)) {
    return(x)
  }
  sub('^"(.*)"$', "\\1", x)
}
