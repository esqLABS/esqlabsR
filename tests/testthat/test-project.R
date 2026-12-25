test_that("Project$new() without a project file aborts", {
  expect_snapshot(Project$new(), error = TRUE)
})

test_that("Project$new(path) loads a v2.0 JSON file", {
  project <- Project$new(
    testthat::test_path("data", "TestProject", "Project.json")
  )
  expect_s3_class(project, "Project")
  expect_equal(project$info$schemaVersion, "2.0")
  expect_false(.isValidated(project))
})

test_that("asList round-trips with .projectToJson", {
  project <- testProject()
  expect_identical(project$asList, .projectToJson(project))
})

test_that("ProjectConfiguration() wrapper emits lifecycle warning and returns Project", {
  withr::local_options(lifecycle_verbosity = "warning")
  expect_warning(
    project <- ProjectConfiguration(
      testthat::test_path("data", "TestProject", "Project.json")
    ),
    class = "lifecycle_warning_deprecated"
  )
  expect_s3_class(project, "Project")
})
test_that("project$paths$simulationsFolder resolves a relative path against projectDirPath", {
  project <- loadProject(
    system.file(
      "extdata",
      "projects",
      "Example",
      "Project.json",
      package = "esqlabsR",
      mustWork = TRUE
    )
  )
  expect_equal(
    project$paths$simulationsFolder,
    fs::path_abs(file.path(project$info$projectDirPath, "Models/Simulations"))
  )
})

test_that("project$excel$configurationsFolder resolves a relative path against projectDirPath", {
  project <- loadProject(
    system.file(
      "extdata",
      "projects",
      "Example",
      "Project.json",
      package = "esqlabsR",
      mustWork = TRUE
    )
  )
  expect_equal(
    project$excel$configurationsFolder,
    fs::path_abs(file.path(project$info$projectDirPath, "Configurations"))
  )
})

test_that("project$paths$populationsFolder resolves relative to projectDirPath", {
  project <- loadProject(
    system.file(
      "extdata",
      "projects",
      "Example",
      "Project.json",
      package = "esqlabsR",
      mustWork = TRUE
    )
  )
  expect_equal(
    project$paths$populationsFolder,
    fs::path_abs(file.path(project$info$projectDirPath, "Populations"))
  )
})

test_that("project$paths$dataFolder resolves relative to projectDirPath", {
  project <- loadProject(
    system.file(
      "extdata",
      "projects",
      "Example",
      "Project.json",
      package = "esqlabsR",
      mustWork = TRUE
    )
  )
  expect_equal(
    project$paths$dataFolder,
    fs::path_abs(file.path(project$info$projectDirPath, "Data"))
  )
})

test_that("project$paths$dataFolder is NULL when filePaths.dataFolder is unset", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = structure(list(), names = character(0)),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list()
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)
  expect_null(project$paths$dataFolder)
})

test_that("project path fields are writable after the merger", {
  project <- testProject()

  project$paths$simulationsFolder <- "AnotherModels"
  expect_match(project$paths$simulationsFolder, "AnotherModels$")
})

test_that("project$paths and project$excel expand environment variables", {
  project <- testProject()
  sharedDir <- withr::local_tempdir()
  withr::local_envvar(
    ESQLABSR_TEST_ABS = sharedDir,
    ESQLABSR_TEST_REL = "Shared"
  )
  project$paths$dataFolder <- "${ESQLABSR_TEST_ABS}/Data"
  project$excel$configurationsFolder <- "${ESQLABSR_TEST_REL}/Configurations"
  project$excel$scenariosFile <- "Scenarios.xlsx"

  expect_identical(
    project$paths$dataFolder,
    fs::path_abs(file.path(sharedDir, "Data"))
  )
  expect_identical(
    project$excel$scenariosFile,
    fs::path_abs(file.path(
      project$info$projectDirPath,
      "Shared",
      "Configurations",
      "Scenarios.xlsx"
    ))
  )
})

test_that("an empty folder value reads as the project folder", {
  project <- testProject()
  project$paths$dataFolder <- ""
  project$excel$configurationsFolder <- ""

  projectDir <- fs::path_abs(project$info$projectDirPath)
  expect_identical(project$paths$dataFolder, projectDir)
  expect_identical(project$excel$configurationsFolder, projectDir)
})

# The error comes from R itself, so its text is not checked: what matters is that
# the value does not read as a folder that is not set.
test_that("a path field with several values stops when it is read", {
  project <- testProject()
  project$paths$dataFolder <- c("Data", "Other")
  project$excel$scenariosFile <- c("Scenarios.xlsx", "Other.xlsx")

  expect_error(project$paths$dataFolder)
  expect_error(project$excel$scenariosFile)
})

test_that("an Excel file name reads as NULL without a configurations folder, unless it is absolute", {
  project <- testProject()
  plotsFile <- file.path(withr::local_tempdir(), "Plots.xlsx")
  project$excel$configurationsFolder <- NULL
  project$excel$scenariosFile <- "Scenarios.xlsx"
  project$excel$plotsFile <- plotsFile

  expect_null(project$excel$scenariosFile)
  expect_identical(project$excel$plotsFile, fs::path_abs(plotsFile))
})

test_that("loadProject() returns an internal Project from the bundled example", {
  project <- exampleProject()

  expect_s3_class(project, "Project")
  expect_s3_class(project, "R6")
  expect_identical(project$info$schemaVersion, "2.0")
  expect_identical(project$info$esqlabsRVersion, "6.0.0")
})

test_that("loadProject() captures jsonPath and projectDirPath", {
  path <- exampleProjectPath()
  project <- loadProject(path)

  expect_identical(
    normalizePath(project$info$projectFilePath, winslash = "/"),
    normalizePath(path, winslash = "/")
  )
  expect_identical(
    project$info$projectDirPath,
    dirname(project$info$projectFilePath)
  )
})

test_that("loadProject() resolves the working-folder paths against the project dir", {
  project <- exampleProject()
  dir <- project$info$projectDirPath

  # `project$paths$<folder>` returns the stored value resolved against the
  # project directory (raw on write, resolved on read).
  expect_identical(
    project$paths$simulationsFolder,
    fs::path_abs(file.path(dir, "Models/Simulations/"))
  )
  expect_identical(
    project$paths$dataFolder,
    fs::path_abs(file.path(dir, "Data/"))
  )
  # The stored (verbatim) values are still reachable through the internal
  # raw reader the JSON writer and Excel exporter use.
  expect_identical(
    project$rawFilePaths()$simulationsFolder$value,
    "Models/Simulations/"
  )
})

test_that("loadProject() splits the Excel-bridge sheet names into the excel group", {
  project <- exampleProject()
  dir <- project$info$projectDirPath

  # The Excel-bridge sheet names live in the separate `excel` group, resolved
  # against the (resolved) configurations folder.
  expect_identical(
    project$excel$configurationsFolder,
    fs::path_abs(file.path(dir, "Configurations/"))
  )
  expect_identical(
    project$rawExcel()$configurationsFolder$value,
    "Configurations/"
  )
})

test_that("loadProject() preserves outputPaths as a named list", {
  project <- exampleProject()

  expect_type(project$definitions$outputPaths, "list")
  expect_named(
    project$definitions$outputPaths,
    c("aciclovir_pvb", "aciclovir_fat_cell"),
    ignore.order = TRUE
  )
  expect_identical(
    project$definitions$outputPaths$aciclovir_pvb,
    "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
  )
})

test_that("loadProject() parses scenarios into Scenario objects keyed by name", {
  project <- exampleProject()

  expect_type(project$definitions$scenarios, "list")
  expect_length(project$definitions$scenarios, 3L)
  expect_named(
    project$definitions$scenarios,
    c("aciclovir_iv", "aciclovir_iv_population", "aciclovir_iv_steadystate")
  )

  first <- project$definitions$scenarios[["aciclovir_iv"]]
  expect_s3_class(first, "Scenario")
  expect_identical(first$id, "aciclovir_iv")
  expect_identical(first$individual, "adult_male")
  expect_null(first$population)
  expect_identical(first$parameterSets, c("global", "aciclovir"))
})

test_that("loadProject() preserves parameterSets as a single named list of sets", {
  project <- exampleProject()

  # The three former parameter-set kinds (model / individual / application)
  # now share one `parameterSets` map keyed by set id.
  expect_named(
    project$definitions$parameterSets,
    c(
      "global",
      "aciclovir",
      "adult_male_default",
      "aciclovir_iv_250mg_default"
    ),
    ignore.order = TRUE
  )
  expect_length(project$definitions$parameterSets$global, 1L)
  expect_identical(
    project$definitions$parameterSets$global[[1L]]$parameterName,
    "EHC continuous fraction"
  )
  expect_identical(
    project$definitions$parameterSets$adult_male_default[[1L]]$parameterName,
    "GFR"
  )
  expect_identical(
    project$definitions$parameterSets$aciclovir_iv_250mg_default[[
      1L
    ]]$parameterName,
    "Dose"
  )
})

test_that("loadProject() reads initialConditions and the binding is read-only", {
  project <- testProject()
  # The TestProject fixture carries one initial-condition set referenced by a
  # scenario; the binding surfaces it keyed by set id.
  expect_true(
    "testinitialset" %in% names(project$definitions$initialConditions)
  )
  set <- project$definitions$initialConditions$testinitialset
  expect_s3_class(set, "InitialConditionSet")
  expect_identical(set[[1L]]$path, "Organism|VenousBlood|Plasma|Aciclovir")

  expect_error(project$definitions$initialConditions <- list(), "read-only")
})

test_that("a project with no initial-conditions tree surfaces an empty section", {
  blank <- loadProject(system.file(
    "extdata",
    "projects",
    "Blank",
    "Project.json",
    package = "esqlabsR"
  ))
  expect_identical(
    .unwrapDefinitionList(blank$definitions$initialConditions),
    list()
  )
})

test_that("loadProject() preserves individuals as a named list keyed by id", {
  project <- exampleProject()

  expect_named(project$definitions$individuals, "adult_male")
  ind <- project$definitions$individuals[["adult_male"]]
  expect_s3_class(ind, "Individual")
  expect_identical(ind$gender, "MALE")
  expect_identical(ind$parameterSets, "adult_male_default")
})

test_that("loadProject() preserves populations as a named list keyed by id", {
  project <- exampleProject()

  expect_named(
    project$definitions$populations,
    c("european_adults", "test_population")
  )
  pop <- project$definitions$populations[["european_adults"]]
  expect_s3_class(pop, "Population")
  expect_identical(pop$numberOfIndividuals, 50)
})

test_that("loadProject() preserves applications as a named list keyed by protocol name", {
  project <- exampleProject()

  expect_named(project$definitions$applications, "aciclovir_iv_250mg")
  app <- project$definitions$applications[["aciclovir_iv_250mg"]]
  expect_s3_class(app, "Application")
  expect_identical(app$parameterSets, "aciclovir_iv_250mg_default")
})

test_that("loadProject() preserves the observedDataSources section", {
  project <- exampleProject()

  expect_length(project$definitions$observedDataSources, 1L)
  source <- project$definitions$observedDataSources[[1L]]
  expect_identical(source$type, "excel")
  expect_identical(source$file, "Aciclovir_TimeValuesData.xlsx")
  expect_identical(source$sheets, list("Laskin 1982.Group A"))
})

test_that("loadProject() parses plots into three top-level keyed sections", {
  project <- exampleProject()

  # dataCombined: named list keyed by id (no `id` field on entries)
  expect_named(project$definitions$dataCombined, "aciclovir_individual")
  dc <- project$definitions$dataCombined$aciclovir_individual
  expect_named(dc, c("simulated", "observed"), ignore.order = TRUE)
  expect_length(dc$simulated, 1L)
  expect_length(dc$observed, 1L)
  # plots / plotGrids: keyed lists, each entry a classed named list of its
  # rationalized fields.
  expect_named(project$definitions$plots, "p1")
  expect_named(project$definitions$plotGrids, "individual_diagnostics")
  p1 <- project$definitions$plots$p1
  expect_s3_class(p1, "Plot")
  expect_identical(p1$id, "p1")
  expect_identical(p1$dataCombined, "aciclovir_individual")
  grid <- project$definitions$plotGrids$individual_diagnostics
  expect_s3_class(grid, "PlotGrid")
  expect_identical(grid$id, "individual_diagnostics")
})

test_that("loadProject() rejects a missing schemaVersion", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(list(esqlabsRVersion = "6.0.0"), tmp, auto_unbox = TRUE)

  expect_error(
    loadProject(tmp),
    "Unsupported schemaVersion"
  )
})

test_that("loadProject() rejects a non-2.0 schemaVersion", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(schemaVersion = "1.0", esqlabsRVersion = "5.0.0"),
    tmp,
    auto_unbox = TRUE
  )

  expect_error(
    loadProject(tmp),
    "Unsupported schemaVersion"
  )
})

test_that("loadProject() rejects a missing file", {
  expect_error(
    loadProject(tempfile(fileext = ".json")),
    "(does not exist|not found)"
  )
})

test_that("loadProject() wraps a non-JSON file with file context", {
  tmp <- withr::local_tempfile(fileext = ".json")
  writeLines("this is not valid json {", tmp)

  # The path is environment-specific, so match the wrapping message; the
  # underlying jsonlite lexical error is attached as the parent.
  expect_error(
    loadProject(tmp),
    "Failed to parse.*as JSON"
  )
})

test_that("loadProject() rejects a non-string path", {
  expect_error(
    loadProject(NULL),
    "must be a single non-empty, non-NA string"
  )
  expect_error(
    loadProject(c("a.json", "b.json")),
    "must be a single non-empty, non-NA string"
  )
  expect_error(
    loadProject(""),
    "must be a single non-empty, non-NA string"
  )
})

test_that("loadProject() defaults missing optional sections to empty lists", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(schemaVersion = "2.0", esqlabsRVersion = "6.0.0"),
    tmp,
    auto_unbox = TRUE
  )

  project <- loadProject(tmp)

  # Section accessors wrap the stored list in a printable DefinitionList; unwrap
  # to assert the underlying absent-vs-empty shape the parser produced.
  # A project with no `filePaths` block stores an unnamed empty list.
  expect_identical(project$rawFilePaths(), list())
  expect_identical(
    .unwrapDefinitionList(project$definitions$outputPaths),
    list()
  )
  expect_identical(.unwrapDefinitionList(project$definitions$scenarios), list())
  expect_identical(
    .unwrapDefinitionList(project$definitions$parameterSets),
    list()
  )
  expect_identical(
    .unwrapDefinitionList(project$definitions$individuals),
    list()
  )
  expect_identical(
    .unwrapDefinitionList(project$definitions$populations),
    list()
  )
  expect_identical(
    .unwrapDefinitionList(project$definitions$applications),
    structure(list(), names = character(0L))
  )
  expect_identical(
    .unwrapDefinitionList(project$definitions$observedDataSources),
    list()
  )
  expect_identical(
    .unwrapDefinitionList(project$definitions$dataCombined),
    list()
  )
  expect_identical(.unwrapDefinitionList(project$definitions$plots), list())
  expect_identical(.unwrapDefinitionList(project$definitions$plotGrids), list())
})

test_that("Project$print() renders the example project through ospPrint*", {
  project <- exampleProject()

  # `print()` shows file locations relative to the project directory, so the
  # output carries no machine-specific absolute path and needs no redaction or
  # width override to stay reproducible across operating systems.
  expect_snapshot(print(project))
})

# Container rework: metadata, definitionsFolder, the filePaths/excel split,
# and defaultSolverSettings.

test_that("loadProject() exposes name and description metadata", {
  project <- exampleProject()
  expect_identical(project$info$name, "Example")
  expect_identical(project$info$description, "Aciclovir IV PK example project")
})

test_that("name and description are writable and persist on saveProject()", {
  project <- exampleProject()
  project$info$name <- "Renamed"
  project$info$description <- "A new description"
  expect_identical(project$info$name, "Renamed")
  expect_identical(project$info$description, "A new description")

  # The edit stays in memory until an explicit save.
  expect_true(.isModified(project))
  expect_false(identical(
    loadProject(project$info$projectFilePath)$info$name,
    "Renamed"
  ))

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$info$name, "Renamed")
  expect_identical(reloaded$info$description, "A new description")
})

test_that("filePaths holds only the four live working folders", {
  project <- exampleProject()
  expect_named(
    project$rawFilePaths(),
    c("simulationsFolder", "populationsFolder", "dataFolder", "outputFolder"),
    ignore.order = TRUE
  )
})

test_that("a legacy `modelFolder` key loads as `simulationsFolder`", {
  # A pre-6.0.0 project (or an Excel-imported one) carries the old key
  # `modelFolder`; the loader accepts it and stores it under the current name
  # so the project resolves without a manual edit.
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      esqlabsRVersion = "6.0.0",
      filePaths = list(
        modelFolder = "Models/Simulations/",
        dataFolder = "Data/",
        outputFolder = "Results/"
      ),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list()
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)

  expect_true("simulationsFolder" %in% names(project$rawFilePaths()))
  expect_false("modelFolder" %in% names(project$rawFilePaths()))
  expect_match(project$paths$simulationsFolder, "Models/Simulations$")
})

test_that("both `modelFolder` and `simulationsFolder` keys warn and use the current name", {
  # A hand-edited file could carry both keys; the current one wins with a
  # warning rather than letting iteration order decide silently.
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(
        modelFolder = "Legacy",
        simulationsFolder = "Models/Simulations/",
        dataFolder = "Data/",
        outputFolder = "Results/"
      ),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list()
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  expect_warning(
    project <- loadProject(tmp),
    "both the legacy"
  )
  expect_match(project$paths$simulationsFolder, "Models/Simulations$")
})

test_that("a working folder resolving outside the project directory is rejected", {
  # The containment fix must also cover the folder roots themselves: an
  # absolute (or `../`-escaping) folder value from an untrusted `Project.json`
  # would otherwise be an attacker-chosen "root" that trivially contains any
  # leaf path.
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(
        simulationsFolder = "Models/Simulations/",
        dataFolder = "/etc",
        outputFolder = "Results/"
      ),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list()
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)
  # The folder resolves lazily on read; reading the escaping one aborts.
  expect_error(project$paths$dataFolder, "outside the project folder")
  # A contained sibling folder still resolves.
  expect_match(project$paths$simulationsFolder, "Models/Simulations$")
})

test_that("a definitionsFolder pointing outside the project directory is rejected", {
  # The definitions folder feeds the two paths that delete files
  # (`.writeDefinitionTree()` prunes its `<kind>/` subfolders, and
  # `.clearProjectArtifacts()` unlinks the folder), so an escaping value from an
  # untrusted `Project.json` must never reach either. Unlike the working folders
  # this one is a single folder name, so it is rejected outright rather than
  # resolved and contained.
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      definitionsFolder = "../..",
      outputPaths = structure(list(), names = character(0)),
      scenarios = list()
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  expect_error(loadProject(tmp), "single folder name")
})

test_that("setting definitionsFolder to an escaping value is rejected", {
  project <- localEmptyProject()

  expect_error(
    project$paths$definitionsFolder <- "../elsewhere",
    "single folder name"
  )
  expect_error(project$paths$definitionsFolder <- "a/b", "single folder name")
  expect_error(project$paths$definitionsFolder <- "", "empty string")
  # A plain rename is the legitimate use and still works.
  project$paths$definitionsFolder <- "defs"
  expect_identical(project$paths$definitionsFolder, "defs")
  # `NULL` means "unset", so it passes the guard and the default is reachable
  # again after a rename.
  project$paths$definitionsFolder <- NULL
  expect_identical(project$paths$definitionsFolder, "definitions")
})

test_that("a working folder set via an environment variable is allowed outside the project", {
  # `${VAR}` is the sanctioned way to place a folder outside the project tree
  # (e.g. shared-drive data), so it is exempt from the containment check.
  withr::local_envvar(ESQLABSR_TEST_DATA = withr::local_tempdir())
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(
        simulationsFolder = "Models/Simulations/",
        dataFolder = "${ESQLABSR_TEST_DATA}/Aciclovir",
        outputFolder = "Results/"
      ),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list()
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)
  expect_match(project$paths$dataFolder, "Aciclovir$")
})

test_that("excel exposes the seven Excel-bridge sheet-name fields", {
  project <- exampleProject()
  expect_named(
    project$rawExcel(),
    c(
      "configurationsFolder",
      "modelParamsFile",
      "individualsFile",
      "populationsFile",
      "scenariosFile",
      "applicationsFile",
      "plotsFile"
    ),
    ignore.order = TRUE
  )
  expect_identical(
    project$rawExcel()$modelParamsFile$value,
    "ModelParameters.xlsx"
  )
})

test_that("the excel field group cannot be replaced wholesale", {
  project <- exampleProject()
  expect_error(project$excel <- list(), "cannot be replaced")
})

test_that("a from-scratch project carries no excel block", {
  project <- localEmptyProject()
  expect_length(project$rawExcel(), 0L)
})

test_that("definitionsFolder defaults to 'definitions' and is reported", {
  project <- exampleProject()
  expect_identical(project$paths$definitionsFolder, "definitions")
})

test_that("a legacy flat-filePaths Project.json loads and splits the fields", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      esqlabsRVersion = "6.0.0",
      filePaths = list(
        simulationsFolder = "Models/",
        configurationsFolder = "Configurations/",
        modelParamsFile = "ModelParameters.xlsx",
        dataFolder = "Data/",
        outputFolder = "Results/"
      ),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list()
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)

  expect_named(
    project$rawFilePaths(),
    c("simulationsFolder", "dataFolder", "outputFolder"),
    ignore.order = TRUE
  )
  expect_named(
    project$rawExcel(),
    c("configurationsFolder", "modelParamsFile"),
    ignore.order = TRUE
  )
})

test_that("definitionsFolder honors a non-default tree location", {
  # Write a tree project under a custom definitions folder, then load it.
  # Re-pointing the folder is a pure in-memory change now (no clone, no
  # materialized-tree guard), so set it directly on the loaded project.
  src <- exampleProject()
  src$paths$definitionsFolder <- "defs"
  dir <- withr::local_tempdir("custom_defs_")
  .writeProjectTree(src, dir)

  expect_true(dir.exists(file.path(dir, "defs", "scenarios")))
  expect_false(dir.exists(file.path(dir, "definitions")))

  reloaded <- loadProject(file.path(dir, "Project.json"))
  expect_identical(reloaded$paths$definitionsFolder, "defs")
  expect_length(reloaded$definitions$scenarios, 3L)
})

test_that("changing definitionsFolder is a pure in-memory change", {
  # Under explicit-save re-pointing the folder is always allowed; it only
  # changes where the next saveProject() writes, so it sets the dirty bit and
  # touches nothing on disk.
  temp <- with_temp_project()
  project <- temp$project
  expect_true(dir.exists(file.path(temp$path, "definitions")))

  project$paths$definitionsFolder <- "other-defs"
  expect_identical(project$paths$definitionsFolder, "other-defs")
  expect_true(.isModified(project))
  # No tree moved on disk until a save.
  expect_true(dir.exists(file.path(temp$path, "definitions")))
  expect_false(dir.exists(file.path(temp$path, "other-defs")))
})

test_that("the tree wins over a conflicting non-empty inline Project.json section", {
  # A tree project never writes an inline copy of a section, so a non-empty
  # inline section that disagrees with the tree can only arise from hand-editing
  # the Project.json. Construct that conflicting state directly and assert the
  # loader takes the tree value and ignores the stale inline copy.
  project <- testProject()
  jsonPath <- project$info$projectFilePath
  treeDir <- file.path(dirname(jsonPath), "definitions", "scenarios")
  expect_true(dir.exists(treeDir))

  raw <- jsonlite::fromJSON(jsonPath, simplifyVector = FALSE)
  expect_length(raw$scenarios, 0L)

  # Inject a conflicting inline scenario for an id that also lives in the tree,
  # giving it a different modelFile than the tree definition carries.
  treeModelFile <- project$definitions$scenarios[["testscenario"]]$modelFile
  raw$scenarios <- list(
    list(
      id = "testscenario",
      modelFile = "INLINE_SHOULD_NOT_WIN.pkml"
    )
  )
  writeLines(
    jsonlite::toJSON(raw, auto_unbox = TRUE, null = "null", pretty = TRUE),
    jsonPath
  )

  reloaded <- loadProject(jsonPath)
  expect_identical(
    reloaded$definitions$scenarios[["testscenario"]]$modelFile,
    treeModelFile
  )
  expect_false(
    identical(
      reloaded$definitions$scenarios[["testscenario"]]$modelFile,
      "INLINE_SHOULD_NOT_WIN.pkml"
    )
  )
})

test_that("saveProject() writes an empty-sections container yet the tree restores them on reload", {
  treeSections <- c(
    "scenarios",
    "individuals",
    "populations",
    "parameterSets",
    "applications",
    "outputPaths",
    "observedDataSources",
    "dataCombined",
    "plots",
    "plotGrids",
    "parameterIdentification"
  )
  project <- exampleProject()
  before <- vapply(
    treeSections,
    \(s) length(project$definitions[[s]]),
    integer(1)
  )
  expect_gt(sum(before), 0L)

  # After a container-metadata edit and save, the container holds only the
  # container itself; the tree owns the sections, so they are not re-inlined.
  project$info$name <- "RenamedX"
  saveProject(project)
  onDisk <- jsonlite::fromJSON(
    project$info$projectFilePath,
    simplifyVector = FALSE
  )
  expect_identical(onDisk$name, "RenamedX")
  expect_false(is.null(onDisk$filePaths))
  for (s in treeSections) {
    expect_length(onDisk[[s]], 0L)
  }

  # Reload restores every section from the tree, and the metadata edit stuck.
  reloaded <- loadProject(project$info$projectFilePath)
  after <- vapply(
    treeSections,
    \(s) length(reloaded$definitions[[s]]),
    integer(1)
  )
  expect_identical(after, before)
  expect_identical(reloaded$info$name, "RenamedX")
})

test_that("Project$print() omits zero-count definition sections", {
  project <- localEmptyProject()
  addScenario(project, "s1", modelFile = "m.pkml")

  # Only the populated `Scenarios` section prints under `Definitions`; the
  # eleven empty sections produce no `• Label: 0` line. A from-scratch project
  # also has no working folders and no Excel side-car, so neither the `Paths`
  # nor the `Excel` header appears.
  expect_snapshot(print(project))
})

test_that("Project$print() hides the Excel section and says a project has no definitions yet", {
  project <- localEmptyProject()

  # A from-scratch JSON-only project has no metadata bullets, no working
  # folders, and no Excel side-car, so `Paths` carries only the definitions
  # folder and no `Excel` header appears. `Definitions` still prints, reporting
  # that the project holds nothing yet.
  expect_snapshot(print(project))
})

test_that("printing the definitions accessor of an empty project says it is empty", {
  project <- localEmptyProject()

  # `project$definitions` renders through the same block `Project$print()` uses,
  # so a fresh project reports that it holds no definitions instead of printing
  # nothing at all.
  expect_snapshot(print(project$definitions))
})

test_that("defaultSolverSettings round-trips and defaults to NULL", {
  project <- testProject()
  expect_null(project$defaultSolverSettings)

  project$defaultSolverSettings <- list(
    relTol = 1e-6,
    checkForNegativeValues = TRUE
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$defaultSolverSettings$relTol, 1e-6)
  expect_true(reloaded$defaultSolverSettings$checkForNegativeValues)
})

test_that("defaultSolverSettings is checked when the project file is read", {
  # Left unchecked, an unknown setting or a wrong type would be dropped in
  # silence by `.applySolverSettings()` and change how every scenario solves.
  project <- testProject()
  path <- project$info$projectFilePath
  container <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  container$defaultSolverSettings <- list(reltol = 1e-6, relTol = -1)
  jsonlite::write_json(container, path, auto_unbox = TRUE, pretty = TRUE)

  expect_error(loadProject(path), "unknown setting")
  expect_error(loadProject(path), "must be a single non-negative number")
  # The abort names the file, since a hand-edit is what puts it there.
  expect_error(loadProject(path), "Project.json")
})

test_that("a sound defaultSolverSettings loads", {
  project <- testProject()
  path <- project$info$projectFilePath
  container <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  container$defaultSolverSettings <- list(relTol = 1e-6, useJacobian = FALSE)
  jsonlite::write_json(container, path, auto_unbox = TRUE, pretty = TRUE)

  expect_equal(
    loadProject(path)$defaultSolverSettings,
    list(relTol = 1e-6, useJacobian = FALSE)
  )
})

test_that("assigning defaultSolverSettings is checked too", {
  # The other door into the field: without the check the value would sit in
  # memory, save to the project file, and be dropped by every run that read it.
  project <- testProject()

  expect_error(
    project$defaultSolverSettings <- list(reltol = 1e-6),
    "unknown setting"
  )
  expect_error(
    project$defaultSolverSettings <- list(mxStep = 1.5),
    "must be a single whole number"
  )
  expect_null(project$defaultSolverSettings)

  project$defaultSolverSettings <- list(relTol = 1e-6)
  expect_identical(project$defaultSolverSettings, list(relTol = 1e-6))
  project$defaultSolverSettings <- NULL
  expect_null(project$defaultSolverSettings)
})

test_that("a project file's run options are reported and dropped", {
  # `numberOfCores` and `showProgress` name how a run is executed, which is a
  # `runScenarios()` argument rather than project data. A file written before
  # the split carries them under the old key.
  project <- testProject()
  path <- project$info$projectFilePath
  container <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  container$defaultSimulationRunOptions <- list(
    numberOfCores = 2,
    relTol = 1e-6
  )
  jsonlite::write_json(container, path, auto_unbox = TRUE, pretty = TRUE)

  expect_warning(
    reloaded <- loadProject(path),
    "run option",
    class = "esqlabsR_runOptionsInProjectFile"
  )
  # The solver half survives under the new name; the run option is gone.
  expect_equal(reloaded$defaultSolverSettings, list(relTol = 1e-6))

  # The advice is what the reader acts on, so the wording is pinned: naming a
  # function that has no `simulationRunOptions` argument would send them to an
  # error.
  expect_snapshot(invisible(loadProject(path)))
})

test_that("an Excel-bridge file field write targets the excel block", {
  project <- localEmptyProject()
  project$excel$configurationsFolder <- "Configurations"
  project$excel$modelParamsFile <- "X.xlsx"
  expect_match(project$excel$modelParamsFile, "X\\.xlsx$")
  expect_identical(project$rawExcel()$modelParamsFile$value, "X.xlsx")
})

test_that(".markValidated leaves the validation cache set until the next mutation", {
  project <- testProject()
  .markValidated(project)
  expect_true(.isValidated(project))

  # A mutation clears the validation cache so runScenarios()/createPlots()
  # re-validate the new shape.
  .markModified(project)
  expect_false(.isValidated(project))
})

test_that("a fresh project starts unvalidated", {
  project <- testProject()
  expect_false(.isValidated(project))
})

test_that("addScenario() invalidates the validation cache", {
  project <- testProject()
  .markValidated(project)
  expect_true(.isValidated(project))

  addScenario(project, "new", modelFile = "m.pkml")

  expect_false(.isValidated(project))
})

test_that("setScenario() invalidates the validation cache", {
  project <- testProject()
  .markValidated(project)

  setScenario(project, "testscenario", modelFile = "Aciclovir.pkml")

  expect_false(.isValidated(project))
  expect_s3_class(project$definitions$scenarios[["testscenario"]], "Scenario")
})

test_that("a section-entry authoring write invalidates the validation cache", {
  project <- testProject()
  .markValidated(project)
  setIndividual(project, "indiv1", weight = 81)

  expect_false(.isValidated(project))
  expect_identical(project$definitions$individuals[["indiv1"]]$weight, 81)
})

test_that("an extracted Scenario is a copy and cannot mutate the project silently", {
  project <- testProject()
  .markValidated(project)
  sc <- project$definitions$scenarios[["testscenario"]]
  sc$modelFile <- "HIJACKED.pkml"

  # Reading and mutating a copy is not a project mutation.
  expect_true(.isValidated(project))
  expect_false(
    identical(
      project$definitions$scenarios[["testscenario"]]$modelFile,
      "HIJACKED.pkml"
    )
  )
})

# Section accessors are read-only ----

test_that("a whole-section assignment through a section accessor is rejected", {
  project <- testProject()
  expect_snapshot(error = TRUE, project$definitions$scenarios <- list())
})

test_that("a subscript assignment through a section accessor is rejected", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    project$definitions$scenarios[["aciclovir_iv"]] <- Scenario(
      id = "aciclovir_iv",
      modelFile = "m.pkml"
    )
  )
})

test_that("a nested field assignment through a section accessor is rejected", {
  project <- testProject()
  # The most insidious form: `project$definitions$scenarios[["x"]]$field <- v` desugars to
  # the same read-modify-write the subscript form does, so it is rejected too.
  expect_snapshot(
    error = TRUE,
    project$definitions$scenarios[["testscenario"]]$individual <- "indiv1"
  )
})

test_that("a negative-index assignment through a section accessor is rejected", {
  project <- testProject()
  expect_snapshot(error = TRUE, project$definitions$scenarios[-1] <- list())
})

test_that("the read-only block applies to every section accessor", {
  project <- testProject()
  sections <- c(
    "outputPaths",
    "scenarios",
    "parameterSets",
    "initialConditions",
    "individuals",
    "populations",
    "applications",
    "observedDataSources",
    "dataCombined",
    "plots",
    "plotGrids",
    "parameterIdentification"
  )
  for (section in sections) {
    expect_error(
      eval(bquote(project$definitions[[.(section)]] <- list())),
      "read-only"
    )
  }
})

test_that("sub-element and negative-index assignment are rejected on every section accessor", {
  project <- testProject()
  # The scenarios section is covered by its own dedicated blocks above; the
  # DefinitionList replacement methods (`[[<-`/`[<-`/`$<-`) dispatch purely on
  # the shared wrapper class (the kind only feeds the message text), so a loop
  # over the other ten sections asserts they traverse the same read-only path.
  sections <- c(
    "outputPaths",
    "parameterSets",
    "initialConditions",
    "individuals",
    "populations",
    "applications",
    "observedDataSources",
    "dataCombined",
    "plots",
    "plotGrids",
    "parameterIdentification"
  )
  for (section in sections) {
    expect_error(
      eval(bquote(project$definitions[[.(section)]][["new_id"]] <- list())),
      "read-only"
    )
    expect_error(
      eval(bquote(project$definitions[[.(section)]][-1] <- list())),
      "read-only"
    )
  }
})

test_that("reading a record, editing the copy, and re-submitting it is the supported edit loop", {
  project <- testProject()
  # The canonical edit loop: the accessor returns a detached copy; mutating it
  # does not touch the project, and the change lands only when re-submitted
  # through an authoring function.
  sc <- project$definitions$scenarios[["testscenario"]]
  sc$modelFile <- "Edited.pkml"
  expect_false(
    identical(
      project$definitions$scenarios[["testscenario"]]$modelFile,
      "Edited.pkml"
    )
  )
  setScenario(project, "testscenario", modelFile = "Edited.pkml")
  expect_identical(
    project$definitions$scenarios[["testscenario"]]$modelFile,
    "Edited.pkml"
  )
})

# Under explicit-save, `.setSection()` does not serialize on write, so a
# structurally bad record is accepted in memory but must abort the save: the
# serialize-in-memory-first guarantee in `.writeDefinitionTree()` (driven by
# `saveProject()`) rejects a wrong-typed reference field and an unknown field.
test_that("saveProject() rejects a wrong-typed scalar reference field", {
  project <- testProject()
  scenarios <- .getSection(project, "scenarios")
  scenarios[["testscenario"]]$individual <- list(a = 1)
  .setSection(project, "scenarios", scenarios)
  expect_error(
    saveProject(project),
    "individual.*single string"
  )
})

test_that("saveProject() rejects an NA reference field", {
  # NULL is the only "no reference" value; an NA would reach the lookups.
  project <- testProject()
  scenarios <- .getSection(project, "scenarios")
  scenarios[["testscenario"]]["application"] <- list(NA_character_)
  .setSection(project, "scenarios", scenarios)
  expect_error(
    saveProject(project),
    "application.*single string"
  )
})

test_that("saveProject() rejects an unknown field on a record", {
  project <- testProject()
  scenarios <- .getSection(project, "scenarios")
  scenarios[["testscenario"]]$totallyBogusField <- "nonsense"
  .setSection(project, "scenarios", scenarios)
  expect_error(
    saveProject(project),
    "unknown field"
  )
})

test_that("info$projectFilePath is the loaded path and is read-only", {
  path <- exampleProjectPath()
  project <- loadProject(path)
  expect_identical(
    normalizePath(project$info$projectFilePath, winslash = "/"),
    normalizePath(path, winslash = "/")
  )
  expect_snapshot(
    error = TRUE,
    project$info$projectFilePath <- "elsewhere.json"
  )
})

test_that("projectStatus() reports a clean bound project on both axes", {
  project <- testProject()

  # A freshly loaded, bound project with no Excel side-car: the tree axis is in
  # sync (no unsaved edits), the Excel axis is NA (nothing to compare).
  status <- projectStatus(project, silent = TRUE)
  expect_true(status$tree_in_sync)
  expect_identical(status$excel_in_sync, NA)
  expect_identical(status$details, list())
})

test_that("projectStatus() reports unsaved edits on the tree axis", {
  project <- testProject()
  addOutputPath(project, "dirtypath", "Organism|A|Concentration in container")

  status <- projectStatus(project, silent = TRUE)
  expect_false(status$tree_in_sync)
})

# No clone ----

test_that("Project is not cloneable", {
  project <- testProject()
  # `cloneable = FALSE` removes the `clone` method entirely.
  expect_null(project$clone)
})

# project$status ----

test_that("project$status returns the two-axis structured shape", {
  project <- testProject()
  expect_named(project$status, c("tree_in_sync", "excel_in_sync", "details"))
})

test_that("project$status is read-only", {
  project <- testProject()
  expect_snapshot(error = TRUE, project$status <- list())
})

# Dirty bit and print marker ----

# The print output carries per-run temp-dir prefixes (the JSON path and the
# resolved working-folder paths); redact everything up to and including the
# throwaway `TestProject_<hash>` directory so the class line's marker and the
# section structure stay reviewable and portable.
.redactJsonPathLine <- function(lines) {
  gsub(".*(TestProject_[^/]+)", "<tmp>", lines)
}

# A save stamps the running package version into the project, so the version
# line of a saved project's print output tracks `DESCRIPTION` rather than the
# fixture. Redact it on top of the path redaction, so the snapshot survives a
# version bump.
.redactVersionAndJsonPathLine <- function(lines) {
  gsub(
    "(\\* esqlabsR Version: ).*",
    "\\1<version>",
    .redactJsonPathLine(lines)
  )
}

test_that("print() shows the unsaved-changes marker after an edit", {
  project <- testProject()
  addOutputPath(project, "markerpath", "Organism|A|Concentration in container")
  expect_snapshot(print(project), transform = .redactJsonPathLine)
})

test_that("print() shows no marker on a freshly loaded or saved project", {
  project <- testProject()
  # Freshly loaded: clean.
  expect_snapshot(print(project), transform = .redactJsonPathLine)

  addOutputPath(project, "markerpath", "Organism|A|Concentration in container")
  saveProject(project)
  # After saving: clean again.
  expect_snapshot(print(project), transform = .redactVersionAndJsonPathLine)
})

# DefinitionList section-accessor printing ----

test_that("a section accessor prints a count and the definition names", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$individuals))
  expect_snapshot(print(project$definitions$parameterSets))
})

test_that("an empty section accessor prints zero definitions", {
  project <- .fakeProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$individuals))
})

test_that("print on a section accessor returns the value invisibly", {
  project <- testProject()
  expect_invisible(print(project$definitions$individuals))
  returned <- withr::with_output_sink(
    withr::local_tempfile(),
    print(project$definitions$individuals)
  )
  expect_s3_class(returned, "DefinitionList")
})

test_that("a wrapped section accessor still behaves as a list", {
  project <- testProject()
  indivs <- project$definitions$individuals
  expect_type(indivs, "list")
  expect_length(indivs, 1L)
  expect_named(indivs, "indiv1")
  expect_s3_class(indivs[["indiv1"]], "Individual")
  # c() and named extraction are transparent.
  expect_length(c(indivs, list(extra = 1)), 2L)
})

test_that("the stored section stays a plain list (no DefinitionList class)", {
  project <- testProject()
  # Reading wraps, but the backing private store is plain: a round-trip
  # through a mutator and saveProject() persists and reloads identically.
  stored <- .unwrapDefinitionList(project$definitions$individuals)
  expect_false(inherits(stored, "DefinitionList"))

  addIndividual(project, "extra", species = "Human", gender = "MALE")
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_true("extra" %in% names(reloaded$definitions$individuals))
  expect_false(inherits(
    .unwrapDefinitionList(reloaded$definitions$individuals),
    "DefinitionList"
  ))
})

test_that("the three plots sections each print a count and ids", {
  project <- exampleProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$plots))
  expect_snapshot(print(project$definitions$plotGrids))
  expect_snapshot(print(project$definitions$dataCombined))
})

# Printing reads no files, so a working folder the loader refuses is still worth
# showing. A project whose data sits on a synced drive outside the project
# carries such a folder, and aborting here made an imported project impossible
# to inspect even though the import itself had succeeded (#1182).
test_that("print() shows an out-of-project working folder instead of aborting", {
  dir <- withr::local_tempdir()
  outside <- withr::local_tempdir()
  jsonPath <- file.path(dir, "Project.json")
  writeLines(
    jsonlite::toJSON(
      list(
        schemaVersion = "2.0",
        filePaths = list(dataFolder = outside)
      ),
      auto_unbox = TRUE,
      pretty = TRUE
    ),
    jsonPath
  )
  project <- suppressWarnings(loadProject(jsonPath))

  printed <- paste(utils::capture.output(print(project)), collapse = "")
  expect_match(printed, outside, fixed = TRUE)

  # Reaching the folder is what still refuses: printing is not a way around the
  # containment guard, only a way to see what the project declares.
  expect_error(project$paths$dataFolder, "resolves outside the project folder")
})

# A `${VAR}` survives expansion untouched when the variable is unset, so the
# variable itself is what gets printed rather than a path invented around it.
test_that("print() shows an unset ${VAR} working folder as the variable", {
  dir <- withr::local_tempdir()
  jsonPath <- file.path(dir, "Project.json")
  writeLines(
    jsonlite::toJSON(
      list(
        schemaVersion = "2.0",
        filePaths = list(dataFolder = "${ESQLABSR_UNSET_IN_TESTS}/Data")
      ),
      auto_unbox = TRUE,
      pretty = TRUE
    ),
    jsonPath
  )
  project <- suppressWarnings(loadProject(jsonPath))

  printed <- paste(utils::capture.output(print(project)), collapse = "")
  expect_match(printed, "${ESQLABSR_UNSET_IN_TESTS}", fixed = TRUE)
})
