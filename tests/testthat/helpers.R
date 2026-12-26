# =============================================================================
# Test Helper Functions
# =============================================================================
#
# Test fixtures live under `tests/testthat/data/`:
#
#   - flat files (pkml, single xlsx sheets, csvs) for unit-level tests.
#     Reached via getTestDataFilePath().
#
#   - TestProject/        canonical JSON-first test project. Reached via
#                         testProject().
#
#   - TestProjectExcel/   legacy Excel-shape project kept for round-trip
#                         tests of the Excel import / export bridge.
#                         Reached via testProjectExcelPath() (the entry .xlsx).
#
#   - TestProjectExcelLegacy/
#                         pre-5.6 Excel project, carrying the workbook shapes
#                         real legacy projects have rather than the modern
#                         spelling of each. Reached via
#                         localLegacyExcelProject().
#
# None of the three project fixtures holds its model: they all run the example
# project's `Aciclovir.pkml` (testModelPath()), which each helper above copies
# into the throwaway copy it makes. A test that reads a fixture in place
# therefore sees no model.
#
# For a writable, throwaway project use with_temp_project(), which calls
# initProject(type = "example", createExcel = TRUE) in a temp dir.

#' Get path to a file in `tests/testthat/data/`.
getTestDataFilePath <- function(fileName = "") {
  testthat::test_path("data", fileName)
}

#' Path to the Aciclovir model the project fixtures run: the example project's.
#'
#' It resolves into `inst/` under `devtools::test()` and into the installed
#' package under `R CMD check`. Never write to it; copy it first.
testModelPath <- function() {
  file.path(
    dirname(exampleProjectPath()),
    "Models",
    "Simulations",
    "Aciclovir.pkml"
  )
}

#' Copy the test model into a copied fixture's `Models/Simulations/` folder and
#' return the project directory.
.addTestModel <- function(projectDir) {
  copied <- file.copy(
    testModelPath(),
    file.path(projectDir, "Models", "Simulations", "Aciclovir.pkml")
  )
  stopifnot(copied)
  projectDir
}

#' Load the canonical test `Project` from a throwaway copy.
#'
#' Saving a loaded project (`saveProject()`) writes to its
#' `definitions/<kind>/` tree. To keep the version-controlled fixture pristine
#' and tests isolated from one another, the fixture is copied to a temporary
#' directory and the project is loaded from the copy. The copy is removed when
#' the calling test finishes.
testProject <- function(envir = parent.frame()) {
  loadProject(file.path(.copyTestProjectDir(envir), "Project.json"))
}

#' An empty project in a temporary folder.
#'
#' Its `Project.json` holds only the schema version, so the project has no
#' definitions, no working folders and no Excel files. The folder is removed
#' when the calling test ends.
localEmptyProject <- function(envir = parent.frame()) {
  projectDir <- withr::local_tempdir(.local_envir = envir)
  projectFile <- file.path(projectDir, "Project.json")
  jsonlite::write_json(
    list(schemaVersion = "2.0"),
    projectFile,
    auto_unbox = TRUE
  )
  Project$new(projectFile)
}

#' Pin the print and precision options a numeric snapshot depends on.
#'
#' A snapshot of tabular output formats differently under another `digits` or
#' `pillar.sigfig`, so a block taking one calls this first. Scoped to the
#' calling frame with `withr::local_options()`, so nothing leaks past the test.
.localSnapshotOptions <- function(.local_envir = parent.frame()) {
  withr::local_options(
    tibble.width = Inf,
    pillar.min_title_chars = Inf,
    pillar.sigfig = 4,
    digits = 4,
    scipen = 999,
    .local_envir = .local_envir
  )
}

#' The observed data set the test project's Aciclovir scenario is fitted against.
#'
#' The name is long and appears in most parameter-identification fixtures, so
#' name it once here rather than pasting the literal into each test.
testObservedDataId <- paste0(
  "Laskin 1982.Group A_Aciclovir_1_Human_MALE_",
  "PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_"
)

#' Build a `PIParameter` for the test project's EHC parameter.
#'
#' Defaults describe the standard fixture; pass any `PIParameter()` argument to
#' override just that one, so a test shows only what it varies.
testPIParameter <- function(...) {
  do.call(
    PIParameter,
    utils::modifyList(
      list(
        id = "EHC",
        scenarios = "testscenario",
        path = "Organism|Liver|EHC continuous fraction",
        minValue = 0.5,
        maxValue = 1.0,
        startValue = 0.8
      ),
      list(...)
    )
  )
}

#' Build a `PIOutputMapping` for the test project's peripheral venous blood.
#'
#' Overrides work the same way as [testPIParameter()].
testPIOutputMapping <- function(...) {
  do.call(
    PIOutputMapping,
    utils::modifyList(
      list(
        id = "PVB",
        scenarios = "testscenario",
        outputPath = "aciclovir_pvb",
        observedData = testObservedDataId
      ),
      list(...)
    )
  )
}

#' Build a `PITask` over the test project's Aciclovir scenario.
#'
#' Defaults to one [testPIParameter()] and one [testPIOutputMapping()].
#' Overrides work the same way as [testPIParameter()].
testPITask <- function(...) {
  do.call(
    PITask,
    utils::modifyList(
      list(
        id = "t",
        scenarios = "testscenario",
        parameters = list(testPIParameter()),
        outputMappings = list(testPIOutputMapping()),
        configuration = list(algorithm = "BOBYQA")
      ),
      list(...)
    )
  )
}

# The Aciclovir PKML fixture that lives INSIDE a copied test project (under its
# own `simulationsFolder`). Use this, rather than `pkmlFixture` (a copy outside
# any project), when a test builds an on-disk `testProject()` and calls
# `createScenariosFromPKML()`, so the stored `modelFile` stays inside the
# project and does not trip the out-of-folder warning.
pkmlInProject <- function(project) {
  file.path(project$paths$simulationsFolder, "Aciclovir.pkml")
}

#' Copy the canonical TestProject fixture, with the test model, to a throwaway
#' directory and return that directory. Cleaned up when the calling test
#' finishes.
.copyTestProjectDir <- function(envir = parent.frame()) {
  src <- testthat::test_path("data", "TestProject")
  dest <- withr::local_tempdir("TestProject_", .local_envir = envir)
  file.copy(
    list.files(src, full.names = TRUE),
    dest,
    recursive = TRUE
  )
  .addTestModel(dest)
}

#' Load a throwaway copy of the canonical test `Project` whose definition file
#' `definitions/<section>/<id>.json` carries `fields`, the way a hand-edited
#' or older file does.
#'
#' `fields` is a named list: each element adds a field to the definition or
#' replaces the one it has, before the project is loaded. The copy is removed
#' when the calling test finishes.
.projectWithDefinitionFields <- function(
  section,
  id,
  fields,
  envir = parent.frame()
) {
  projectDir <- .copyTestProjectDir(envir)
  file <- file.path(projectDir, "definitions", section, paste0(id, ".json"))
  definition <- utils::modifyList(jsonlite::read_json(file), fields)
  jsonlite::write_json(definition, file, auto_unbox = TRUE, pretty = TRUE)
  loadProject(file.path(projectDir, "Project.json"))
}

#' Load the bundled example `Project` from a throwaway copy.
#'
#' Like [testProject()], the bundled example is copied to a temporary
#' directory before loading so that saving edits (`saveProject()`) never
#' touches the version-controlled fixture under `inst/extdata`. The copy is
#' removed when the calling test finishes.
exampleProject <- function(envir = parent.frame()) {
  src <- dirname(exampleProjectPath())
  dest <- withr::local_tempdir("Example_", .local_envir = envir)
  file.copy(list.files(src, full.names = TRUE), dest, recursive = TRUE)
  loadProject(file.path(dest, "Project.json"))
}

#' Load a throwaway copy of the bundled example `Project` with extra plot grid
#' files, written as a modeller may hand-edit them.
#'
#' `plots` is a named list: each name is a grid id, and each value is what
#' `jsonlite` writes as that grid's `plots` field (`NULL` writes `null`,
#' `list()` writes `[]`, `list("p1", "p2")` a list of plot ids).
#' The project is then loaded again from disk.
exampleProjectWithGridFiles <- function(plots, envir = parent.frame()) {
  project <- exampleProject(envir)
  gridsDir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "plot-grids"
  )
  for (id in names(plots)) {
    jsonlite::write_json(
      list(id = id, plots = plots[[id]]),
      file.path(gridsDir, paste0(id, ".json")),
      auto_unbox = TRUE,
      null = "null",
      pretty = TRUE
    )
  }
  loadProject(project$info$projectFilePath)
}

#' Write `project` as a tree project (`Project.json` plus `definitions/`) into
#' a fresh temporary folder and load it back from there.
#'
#' The in-memory state is written, unsaved edits included, and the folder the
#' project was loaded from is left alone, so a test can check that every
#' section survives the definition-file writer and parser without touching the
#' source. The folder is removed when the calling test finishes.
.reloadThroughTree <- function(project, envir = parent.frame()) {
  dir <- withr::local_tempdir("Reloaded_", .local_envir = envir)
  loadProject(.writeProjectTree(project, dir))
}

#' Write `project` as one inline project file (every section in `Project.json`,
#' no `definitions/` tree) into a fresh temporary folder and load it back.
#'
#' The single-file counterpart of [.reloadThroughTree()]: the in-memory state is
#' written, unsaved edits included, and the source folder is left alone. The
#' folder is removed when the calling test finishes.
.reloadThroughInlineFile <- function(project, envir = parent.frame()) {
  path <- file.path(
    withr::local_tempdir("Inline_", .local_envir = envir),
    "Project.json"
  )
  .saveProjectJson(project, path)
  loadProject(path)
}

#' One row of an Excel `Scenarios` sheet, with every required column present.
#'
#' Named arguments override a column's value; passing `NULL` drops the column
#' entirely, which is how a test builds a sheet that omits or misspells one.
scenarioSheetRow <- function(...) {
  row <- list(
    Scenario_name = "s1",
    IndividualId = NA_character_,
    PopulationId = NA_character_,
    ModelParameterSheets = NA_character_,
    ApplicationProtocol = NA_character_,
    SimulationTime = NA_character_,
    SimulationTimeUnit = NA_character_,
    SteadyState = NA,
    SteadyStateTime = NA_real_,
    SteadyStateTimeUnit = NA_character_,
    OverwriteFormulasInSS = NA,
    ModelFile = "m.pkml",
    OutputPathsIds = "op1"
  )
  overrides <- list(...)
  for (column in names(overrides)) {
    row[[column]] <- overrides[[column]]
  }
  row <- row[!vapply(row, is.null, logical(1))]
  data.frame(row, stringsAsFactors = FALSE)
}

#' Copy an Excel project fixture into `dir`, with the test model, and return
#' `dir`.
#'
#' Both Excel fixtures are esqlabsR 5 projects with a scenario that sets
#' `ReadPopulationFromCSV`, which the import does not read. The copy is therefore
#' adjusted: such a scenario uses a population `<PopulationId>_CSV` of the
#' `CSVPopulations` sheet that reads the same `<PopulationId>.csv`. The
#' Demographics sheet stays as it is. Every test that imports a fixture gets it
#' through here.
.copyExcelFixture <- function(name, dir) {
  file.copy(
    list.files(testthat::test_path("data", name), full.names = TRUE),
    dir,
    recursive = TRUE
  )
  .addTestModel(dir)

  populations <- character()
  editWorkbookSheets(
    file.path(dir, "Configurations", "Scenarios.xlsx"),
    function(sheets) {
      scenarios <- sheets$Scenarios
      readsCsv <- which(scenarios$ReadPopulationFromCSV)
      populations <<- unique(scenarios$PopulationId[readsCsv])
      scenarios$PopulationId[readsCsv] <- paste0(
        scenarios$PopulationId[readsCsv],
        "_CSV"
      )
      sheets$Scenarios <- scenarios
      sheets
    }
  )
  stopifnot(length(populations) > 0L)
  editWorkbookSheets(
    file.path(dir, "Configurations", "Populations.xlsx"),
    function(sheets) {
      sheets$CSVPopulations <- data.frame(
        PopulationName = paste0(populations, "_CSV"),
        file = paste0(populations, ".csv")
      )
      sheets
    }
  )
  dir
}

#' A writable copy of the `TestProjectExcel` fixture, with the test model,
#' returning its directory.
#'
#' The Excel-bridge tests import, export and re-import in place, so they need a
#' throwaway copy rather than the version-controlled fixture. The copy is
#' removed when the calling test finishes.
localExcelProjectDir <- function(envir = parent.frame()) {
  projectDir <- file.path(
    withr::local_tempdir(.local_envir = envir),
    "TestProjectExcel"
  )
  dir.create(projectDir)
  .copyExcelFixture("TestProjectExcel", projectDir)
}

#' A writable copy of `TestProjectExcel` whose data folder is the project folder.
#'
#' The data workbook and its importer configuration sit beside
#' `ProjectConfiguration.xlsx` instead of in `Data/`, and the workbook says
#' `dataFolder = "."`. Returns the project directory.
localExcelProjectWithRootData <- function(envir = parent.frame()) {
  projectDir <- localExcelProjectDir(envir = envir)
  dataDir <- file.path(projectDir, "Data")
  file.rename(
    list.files(dataDir, full.names = TRUE),
    file.path(projectDir, list.files(dataDir))
  )
  unlink(dataDir, recursive = TRUE)

  configPath <- file.path(projectDir, "ProjectConfiguration.xlsx")
  config <- readExcel(configPath)
  config$Value[config$Property == "dataFolder"] <- "."
  .writeExcel(config, configPath)
  projectDir
}

#' The lines of an import summary about assets that were not copied.
#'
#' Evaluates `expr` (an `importProjectFromExcel()` call), muffling its messages
#' and warnings, and returns those that report a folder or file as not copied,
#' a warning prefixed with `Warning:`. Snapshotting only these
#' lines keeps a change in the fixture's definition counts out of the snapshot.
importAssetLines <- function(expr) {
  shown <- character()
  withCallingHandlers(
    expr,
    message = function(cnd) {
      shown <<- c(shown, conditionMessage(cnd))
      invokeRestart("muffleMessage")
    },
    warning = function(cnd) {
      shown <<- c(shown, paste("Warning:", conditionMessage(cnd)))
      invokeRestart("muffleWarning")
    }
  )
  trimws(grep("not copied", shown, value = TRUE, fixed = TRUE))
}

#' Export a project to Excel and read it back, returning the re-imported one.
#'
#' The two temporary directories (the workbook set, and the JSON project built
#' from it) are removed when the calling test finishes.
#'
#' The workbook set is written to a scratch directory, so the data folder the
#' exported `dataFile` names is not beside it and the re-import reports the data
#' workbook as missing and skips the observed data; the re-imported project then
#' has one reference it cannot resolve. Both warnings are muffled here because
#' neither says anything about the section under test; every other warning is
#' left to surface. Two tests assert them directly rather than calling this
#' helper.
excelRoundTrip <- function(project, envir = parent.frame()) {
  excelOut <- withr::local_tempdir(.local_envir = envir)
  exportProjectToExcel(project, outputDir = excelOut, silent = TRUE)
  jsonOut <- withr::local_tempdir(.local_envir = envir)
  .muffleRoundTripDataWarnings({
    reimportedJson <- importProjectFromExcel(
      file.path(excelOut, "Project.xlsx"),
      outputDir = jsonOut,
      silent = TRUE
    )
    loadProject(reimportedJson)
  })
}

#' Evaluate `expr`, dropping only the two warnings a round trip through a
#' scratch directory always raises: the skipped observed data (its workbook is
#' not beside the exported workbooks) and the cross-reference left unresolved
#' by that skip.
.muffleRoundTripDataWarnings <- function(expr) {
  withCallingHandlers(
    expr,
    esqlabsR_importSkippedObservedData = function(w) {
      invokeRestart("muffleWarning")
    },
    warning = function(w) {
      if (grepl("unresolved cross-reference", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

#' The `Property -> Value` table of an exported `Project.xlsx`, as a named
#' character vector. This is the lookup the importer reads the workbook back
#' through, so a test asserting what a project declares reads it the same way.
excelProjectProperties <- function(workbookPath) {
  table <- as.data.frame(readxl::read_excel(workbookPath))
  stats::setNames(
    as.character(table$Value),
    as.character(table$Property)
  )
}

#' Path to the `ProjectConfiguration.xlsx` of a throwaway copy of the
#' `TestProjectExcel` fixture, used by Excel-bridge round-trip tests.
#'
#' A copy rather than the fixture itself, because `importProjectFromExcel()`
#' copies the project's folders, the model among them, into its `outputDir`, and
#' the fixture holds no model. The copy is removed when the calling test
#' finishes.
testProjectExcelPath <- function(envir = parent.frame()) {
  file.path(localExcelProjectDir(envir), "ProjectConfiguration.xlsx")
}

# Legacy Excel fixture (issue #1213) ----
#
# `TestProjectExcelLegacy/` is a pre-5.6 project: two-column `Protein` +
# `Ontogeny` ontogenies, no `OverwriteFormulasInSS` column, quoted multi-value
# cells, a populations CSV folder under the configurations folder, and the 5.x
# parameter-identification sheet layout. The sibling `TestProjectExcel/` fixture
# has the modern spelling of every one of those, so it cannot reproduce what the
# importer does with the legacy ones.
#
# `data-raw/TestProjectExcelLegacy.R` regenerates the workbooks and documents
# each legacy trait.

#' Copy the legacy Excel fixture to a throwaway directory and return it.
#'
#' Like the other project fixtures, the committed fixture holds no `.pkml`: the
#' test model is copied into the throwaway project's `Models/Simulations/`, so
#' the copy is a complete, runnable project.
#'
#' The copy is removed when the calling test finishes. Mutate one workbook of it
#' with [editWorkbookSheets()] to derive a per-defect variant.
localLegacyExcelProject <- function(envir = parent.frame()) {
  .copyExcelFixture(
    "TestProjectExcelLegacy",
    withr::local_tempdir("LegacyExcel_", .local_envir = envir)
  )
}

#' Path to the legacy fixture's entry workbook inside a copied project.
legacyExcelProjectPath <- function(projectDir) {
  file.path(projectDir, "ProjectConfiguration.xlsx")
}

#' Rewrite one workbook in place, through a function of all its sheets.
#'
#' Reads every sheet of `path` into a named list of data frames, passes that list
#' to `edit`, and writes the result back. Keeping the whole workbook in the round
#' trip is what makes a variant a *single* change: writing only the edited sheet
#' would silently drop the workbook's other sheets, so the variant would differ
#' from the base in more than the one dimension it means to.
#'
#' Note that this loses the original cell formatting (it is a `readxl` read
#' followed by a `writexl` write), which no importer behaviour depends on. A
#' column's *type* does survive, so an edit that replaces a numeric column with a
#' character one does store text cells.
editWorkbookSheets <- function(path, edit) {
  sheetNames <- readxl::excel_sheets(path)
  sheets <- lapply(sheetNames, function(sheet) {
    as.data.frame(
      readxl::read_excel(path, sheet = sheet, .name_repair = "minimal"),
      check.names = FALSE
    )
  })
  writexl::write_xlsx(edit(stats::setNames(sheets, sheetNames)), path)
  invisible(path)
}

#' Import a copied legacy Excel project and load the result.
#'
#' @returns A list of
#'   - `project`: the loaded `Project`.
#'   - `outputDir`: where the JSON project was written (removed when the calling
#'     test finishes), for assertions about which asset folders travelled.
#'   - `warnings`: every warning message the import raised.
#'
#' The warnings are collected rather than suppressed because most of what these
#' tests pin is *silence*: an import that drops something without a word. A test
#' asserts that no collected warning mentions its own subject, which starts
#' failing as soon as a fix adds one. Gating on the subject rather than using a
#' bare `expect_no_warning()` keeps each test's assertion about its own defect,
#' since a variant may legitimately raise an unrelated warning (a skipped sheet,
#' an unresolved cross-reference) that has nothing to do with what it pins.
importLegacyExcelProject <- function(
  projectDir,
  silent = TRUE,
  ...,
  envir = parent.frame()
) {
  outputDir <- withr::local_tempdir("LegacyOut_", .local_envir = envir)
  warnings <- character()
  collect <- function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }
  jsonPath <- withCallingHandlers(
    importProjectFromExcel(
      legacyExcelProjectPath(projectDir),
      outputDir = outputDir,
      silent = silent,
      ...
    ),
    warning = collect
  )
  project <- withCallingHandlers(loadProject(jsonPath), warning = collect)
  list(project = project, outputDir = outputDir, warnings = warnings)
}

#' Redact the throwaway-project absolute prefix from a quoted path in an error
#' message so an `expect_snapshot()` is stable across runs, keeping the
#' project-relative `definitions/...` tail that carries the meaning. Used as the
#' `transform` of snapshots whose error names an absolute definition-file path in a
#' temp directory.
.redactTmpPath <- function(lines) {
  gsub("'[^']*/(definitions(/[^']*)?)'", "'<project>/\\1'", lines)
}

#' Redact the folder of a TestProject copy (see `.copyTestProjectDir()`) from a
#' quoted path in a message, keeping the part inside the project, so an
#' `expect_snapshot()` of a message naming a model or population file is the
#' same on every machine and run: `'/tmp/RtmpAb/TestProject_1f/Populations'`
#' becomes `'<project>/Populations'`. Backslashes in the kept part become `/`,
#' so a Windows path gives the same snapshot.
.redactTestProjectDir <- function(lines) {
  lines <- gsub("'[^']*[/\\\\]TestProject_[^/\\\\']*", "'<project>", lines)
  redacted <- gregexpr("'<project>[^']*'", lines)
  regmatches(lines, redacted) <- lapply(
    regmatches(lines, redacted),
    function(paths) gsub("\\\\", "/", paths)
  )
  lines
}

#' Redact a whole quoted absolute path that lives under the session temp
#' directory, so an `expect_snapshot()` of a message naming a per-run temp path
#' (a source file, a target directory) is stable across runs. Both the temp
#' root and the random per-run basename vary run to run, so the whole quoted
#' path is collapsed to `'<tmp-path>'`. Used as the
#' `transform` of snapshots whose message names such a path with no meaningful
#' project-relative tail.
#'
#' Redaction is restricted to quoted paths under `tempdir()`: a quoted absolute
#' path elsewhere is left intact, so a meaningful assertion on a real path is
#' never silently hidden. Separators are normalized to `/` first (so a Windows
#' backslash path matches), and both a Unix (`/tmp/...`) and a drive-prefixed
#' Windows (`C:/...`) temp path are matched, whether a separator is written as
#' one slash or doubled (macOS `tempdir()` carries a `//`).
.redactTmpDir <- function(lines) {
  # Normalize backslashes to forward slashes so a Windows path (in the message
  # or in `tempdir()`) matches the same pattern as a Unix one.
  lines <- gsub("\\\\", "/", lines)
  tmp <- gsub("\\\\", "/", tempdir())
  # Anchor the match to the escaped `tempdir()` prefix, so only a quoted path
  # that actually starts under `tempdir()` is redacted. On Windows `tempdir()`
  # already carries the drive letter (`C:/...`), so escaping it verbatim also
  # matches the drive-prefixed form a message reports; a Unix path starts with
  # `/tmp/...`. Either way, an unrelated absolute path is left intact.
  #
  # Every separator in the prefix matches one or more slashes. On macOS
  # `TMPDIR` ends in `/`, so `tempdir()` reads `/var/folders/.../T//RtmpXXXX`,
  # while a message prints the path made absolute with `fs::path_abs()`, which
  # collapses the double slash; the other way round must match too.
  tmp <- gsub("/+", "/", tmp)
  prefix <- gsub("/", "/+", .escapeRegex(tmp), fixed = TRUE)
  gsub(paste0("'", prefix, "[^']*'"), "'<tmp-path>'", lines)
}

#' Redact what comes before a folder `Study` in a quoted path, keeping the part
#' inside it, so an `expect_snapshot()` of a message naming a file in a temporary
#' `Study` folder is the same on every machine and run.
.redactStudyDir <- function(lines) {
  lines <- gsub("\\\\", "/", lines)
  gsub("'[^']*/Study(/[^']*)?'", "'<tmp>/Study\\1'", lines)
}

#' Redact every quoted absolute path ending in a `Project.xlsx` workbook, so an
#' `expect_snapshot()` of the unreadable-workbook error is stable across runs.
#'
#' `.redactTmpDir()` cannot do this job: it anchors on `tempdir()`, and the
#' `readxl` error chained onto that abort names the path as `utils::unzip()`
#' resolved it, which never starts with `tempdir()` — on macOS it is the
#' `/private`-prefixed symlink target, and on Windows it is the long user name
#' with backslash separators (`C:\\Users\\runneradmin\\...`) where `tempdir()`
#' reports the 8.3 short name with forward slashes (`C:/Users/RUNNER~1/...`).
#' Matching on the workbook basename instead catches every spelling. A separator
#' before the basename is required, so the bare `'Project.xlsx'` the advice
#' bullet mentions is left intact; either separator counts, since the two ends of
#' one chained error do not agree on which one they use.
.redactProjectWorkbookPath <- function(lines) {
  gsub("'[^']*[/\\\\]Project\\.xlsx'", "'<tmp-path>/Project.xlsx'", lines)
}

#' Escape the regex metacharacters in a literal string so it can be embedded in
#' a pattern as a fixed prefix.
.escapeRegex <- function(x) {
  gsub("([.^$*+?()\\[\\]{}|\\\\])", "\\\\\\1", x, perl = TRUE)
}

#' Extract axis ranges from plots
#'
#' @description
#' Extracts the x and y axis ranges from a list of plots for testing purposes.
#'
#' @param p List of plots where each element contains plot objects.
#'
#' @returns List containing x and y axis ranges for each plot group.
#'
#' @examples
#' \dontrun{
#' # Extract ranges from sensitivity plots
#' ranges <- extractAxisRange(sensitivity_plots)
#' }
extractAxisRange <- function(p) {
  pn <- names(p)

  axisRanges <- purrr::map(pn, function(n) {
    pbs <- purrr::map(seq_along(p[[n]]), ~ ggplot2::ggplot_build(p[[n]][[.x]]))
    xRanges <- purrr::map(pbs, ~ .x$layout$panel_params[[1]]$x.range)
    yRanges <- purrr::map(pbs, ~ .x$layout$panel_params[[1]]$y.range)
    list(
      xRange = unlist(xRanges),
      yRange = unlist(yRanges)
    )
  })
  names(axisRanges) <- pn

  return(axisRanges)
}

#' Summarize sensitivity calculation data
#'
#' @description
#' Creates summary statistics for sensitivity calculation results filtered by parameter paths.
#'
#' @param data Data frame containing sensitivity calculation results.
#' @param path Vector of parameter paths to filter the data by.
#'
#' @returns List containing:
#'   - `charColumnSummary`: Summary of character columns (unique values)
#'   - `numericColumnSummary`: Summary statistics for numeric columns
#'
#' @examples
#' \dontrun{
#' # Summarize PK data for specific parameters
#' summary <- summarizer(results$pkData, parameterPaths[1:3])
#' }
summarizer <- function(data, path) {
  data <- dplyr::filter(data, ParameterPath %in% path)

  list(
    "charColumnSummary" = dplyr::select(data, where(is.character)) |>
      purrr::map_dfr(unique),
    "numericColumnSummary" = dplyr::select(data, where(is.numeric)) |>
      purrr::map_dfr(\(x) as.list(summary(x)), .id = "column")
  )
}

#' Create a temporary project location for testing
#'
#' @description
#' Creates a temporary directory with an initialized esqlabsR project for testing.
#' Uses `withr::defer()` to ensure proper cleanup after the test.
#'
#' @param projectName Optional name for the project. If provided, uses this name in the temporary directory pattern.
#' @param overwrite Whether to overwrite existing project files. Defaults to TRUE.
#'
#' @returns A list containing:
#'   - `path`: Path to the temporary project directory
#'   - `project`: `Project` object loaded from the initialized `Project.json`
#'
#' @examples
#' \dontrun{
#' temp_project <- with_temp_project()
#' temp_project$path
#' temp_project$project
#' }
with_temp_project <- function(projectName = NULL, overwrite = TRUE) {
  prefix <- if (is.null(projectName)) {
    "esqlabsR_test_"
  } else {
    paste0("esqlabsR_", projectName, "_")
  }
  # `local_tempdir()` creates the directory and, scoped to the calling test's
  # frame, removes it when that test exits (even on error).
  temp_dir <- withr::local_tempdir(prefix, .local_envir = parent.frame())

  initProject(
    destination = temp_dir,
    type = "example",
    createExcel = TRUE,
    overwrite = overwrite
  )
  project <- loadProject(file.path(temp_dir, "Project.json"))

  list(
    path = temp_dir,
    project = project
  )
}

# White-box test hooks onto the `Project` internal seam.
#
# The read/write seam (`.getSection`, `.setSection`, the lifecycle markers) is a
# set of `private$` methods on the class, reachable only from within a method of
# the instance, never from a free function. Tests that need to seed raw section
# state (often deliberately invalid, to exercise a validator) or assert on the
# dirty/validation bits reach the live private environment through
# `.__enclos_env__`, the standard R6 white-box test hook. These wrappers keep
# that reach in one documented place instead of scattering it across the suite;
# they are test-only and never part of the package surface.
.projectSeam <- function(project) {
  project$.__enclos_env__$private
}
.getSection <- function(project, kind) {
  .projectSeam(project)$.getSection(kind)
}
.setSection <- function(project, kind, value) {
  .projectSeam(project)$.setSection(kind, value)
}
.markModified <- function(project) {
  .projectSeam(project)$.markModified()
}
.markValidated <- function(project) {
  .projectSeam(project)$.markValidated()
}
.isModified <- function(project) {
  .projectSeam(project)$.isModified()
}
.isValidated <- function(project) {
  .projectSeam(project)$.isValidated()
}
# Seed a read-only info backing field (`.schemaVersion` / `.esqlabsRVersion`)
# through the private seam, standing in for the load machinery. A local binds
# the seam environment first: `.projectSeam(project)$.field <- value` would ask
# R for a `.projectSeam<-` replacement function, which does not exist.
.setInfoField <- function(project, field, value) {
  seam <- .projectSeam(project)
  seam[[paste0(".", field)]] <- value
  invisible(project)
}

# Builds a minimal in-memory `Project` for validation/serialization tests:
# all section fields default to empty, and `...` overrides named fields so a
# test can target one section without loading the full TestProject fixture.
# The section accessors are read-only from the handle, so sections are written
# through the internal `.setSection()` seam the authoring methods use
# (this is test setup standing in for an authoring call, not end-user code).
.fakeProject <- function(...) {
  project <- Project$new(
    sections = .parseProjectSections(
      list(schemaVersion = "2.0"),
      jsonPath = NULL,
      projectDirPath = NULL
    )
  )
  # `schemaVersion` / `esqlabsRVersion` are read-only on the object surface
  # (managed by the load/save machinery, not by users), so seed the backing
  # fields through the private seam the load machinery uses, standing in for a
  # load here.
  .setInfoField(project, "schemaVersion", "2.0")
  .setInfoField(project, "esqlabsRVersion", NA_character_)
  sections <- c(
    "outputPaths",
    "scenarios",
    .parameterSetSectionNames(),
    "initialConditions",
    "individuals",
    "populations",
    "applications",
    "observedDataSources",
    "dataCombined",
    "plots",
    "plotGrids"
  )
  for (section in sections) {
    .setSection(project, section, list())
  }
  overrides <- list(...)
  for (nm in names(overrides)) {
    .setSection(project, nm, overrides[[nm]])
  }
  project
}

# Observed-data fixtures ----

# A DataSet named "Digitized plasma", as digitized from a published figure.
digitizedPlasmaDataSet <- function() {
  ds <- ospsuite::DataSet$new(name = "Digitized plasma")
  ds$setValues(xValues = c(0, 0.5, 1, 2), yValues = c(0, 3.8, 4.1, 2.3))
  ds
}

# Declare a `pkml` source in the project's data folder holding one DataSet
# named "Digitized plasma". Returns the path of its PKML file.
.addDigitizedPkmlSource <- function(project) {
  ds <- ospsuite::DataSet$new(name = "Digitized plasma")
  ds$setValues(xValues = c(0, 1, 2), yValues = c(0, 4.1, 2.3))
  filePath <- file.path(project$paths$dataFolder, "digitized_plasma.pkml")
  ospsuite::saveDataSetToPKML(ds, filePath)
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "digitized_plasma.pkml")
  )
  filePath
}

# A project whose full load fails: next to the Excel source it declares a
# DataSet named "Digitized plasma" added in the session as
# `digitized_plasma_session`, a PKML source `digitized_plasma` holding a data
# set of that same name, and a PKML source `cohort_b_export` whose file was
# never exported. The DataSet is added before the PKML source: added after it,
# it would abort, since adding a DataSet reads the sources it can.
.projectWithBrokenSources <- function(envir = parent.frame()) {
  project <- testProject(envir)
  addObservedDataSource(
    project,
    digitizedPlasmaDataSet(),
    id = "digitized_plasma_session"
  )
  .addDigitizedPkmlSource(project)
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b_export.pkml")
  )
  project
}

# Count the observed-data files read while the calling test runs: the PKML
# files and Excel workbooks esqlabsR asks ospsuite to load, by base name, in the
# order they are read. A file that is missing is not counted, since the load
# stops before ospsuite is asked. Returns a function giving the names read so
# far.
.localObservedDataReads <- function(envir = parent.frame()) {
  reads <- character(0)
  loadPkml <- ospsuite::loadDataSetFromPKML
  loadExcel <- ospsuite::loadDataSetsFromExcel
  testthat::local_mocked_bindings(
    loadDataSetFromPKML = function(filePath, ...) {
      reads <<- c(reads, basename(filePath))
      loadPkml(filePath, ...)
    },
    loadDataSetsFromExcel = function(xlsFilePath, ...) {
      reads <<- c(reads, basename(xlsFilePath))
      loadExcel(xlsFilePath, ...)
    },
    .package = "ospsuite",
    .env = envir
  )
  \() reads
}

# Save `dataSet` to `file` in the project's data folder and declare it as the
# `pkml` source `id`.
.addPkmlSource <- function(project, id, dataSet, file = paste0(id, ".pkml")) {
  ospsuite::saveDataSetToPKML(
    dataSet,
    file.path(project$paths$dataFolder, file)
  )
  addObservedDataSource(project, list(type = "pkml", file = file), id = id)
}

# A DataSet named "Cohort B plasma", the data of a second study cohort.
cohortBPlasmaDataSet <- function() {
  ds <- ospsuite::DataSet$new(name = "Cohort B plasma")
  ds$setValues(xValues = c(0, 1, 4), yValues = c(0, 2.9, 1.2))
  ds
}

# The sorted ids of each parameter-set section of `project`, keyed by section.
parameterSetSectionIds <- function(project) {
  lapply(
    .parameterSetSectionNames(),
    \(section) sort(names(project$definitions[[section]]) %||% character())
  )
}

# Make one scenario of `project` impossible to write and save: the save stops
# while it writes the definitions, after it has copied each unsaved DataSet and
# population next to its data file. Expects that the save leaves the listing of
# `folder` as it was. Returns the scenarios as they were, so a test can restore
# them with `.setSection()`.
.saveAbortingAfterPersist <- function(project, folder) {
  scenarios <- .getSection(project, "scenarios")
  # A steady state without a time unit stops the save when it writes the
  # scenarios.
  broken <- scenarios
  broken[[1]]$steadyState <- TRUE
  broken[[1]]$steadyStateTimeUnit <- NULL
  .setSection(project, "scenarios", broken)

  before <- list.files(folder, all.files = TRUE)
  expect_error(saveProject(project), "steadyStateTimeUnit")
  expect_identical(list.files(folder, all.files = TRUE), before)
  scenarios
}

# The checksum of every file under `dir`, to show that a call changed none.
.fileChecksums <- function(dir) {
  tools::md5sum(list.files(dir, recursive = TRUE, full.names = TRUE))
}

# Population fixtures ----

# A real ospsuite::Population of two adults sampled by PK-Sim from `population`.
.populationObject <- function(
  population = ospsuite::HumanPopulation$Asian_Tanaka_1996
) {
  pc <- ospsuite::createPopulationCharacteristics(
    species = ospsuite::Species$Human,
    population = population,
    numberOfIndividuals = 2L,
    proportionOfFemales = 50
  )
  ospsuite::createPopulation(pc)$population
}

# Writes `entry` (a list with a `type`) as population `id` of `project`, for an
# entry no authoring function writes, such as one of an unknown type.
.setPopulationEntry <- function(project, id, entry) {
  populations <- .getSection(project, "populations")
  populations[[id]] <- .asPopulationSource(entry)
  .setSection(project, "populations", populations)
}
