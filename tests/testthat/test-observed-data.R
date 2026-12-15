# Tests for the project-driven loadObservedData() dispatcher.

test_that("loadObservedData errors on non-Project input", {
  expect_error(
    loadObservedData("not a project"),
    "expected <Project>"
  )
})

test_that("loadObservedData returns empty list when observedDataSources is NULL", {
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
  expect_identical(loadObservedData(project), list())
})

test_that("loadObservedData returns empty list when observedDataSources is empty array", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = structure(list(), names = character(0)),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list()
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)
  expect_identical(loadObservedData(project), list())
})

test_that("loadObservedData loads excel observed data from TestProject", {
  project <- testProject()
  result <- loadObservedData(project)
  expect_type(result, "list")
  expect_true(length(result) >= 1)
  expect_true(all(vapply(result, inherits, logical(1), "DataSet")))
})

# Excel sources without a sheet list (#1371) ----

# The test project's workbook holds two sheets the importer configuration can
# read, while its declaration lists only the Laskin 1982 one. Without a sheet
# list, the glucose sheet loads as well, ahead of it in workbook order.
allFixtureSheetNames <- c(
  "ESQ-ID-001_Glucose_001-002_Human_MALE_Venous Blood_PLASMA_Dapa 5 mg QD_po_",
  testObservedDataId
)

test_that("an excel source added without sheets loads every sheet", {
  project <- testProject()
  removeObservedDataSource(project, "aciclovir_timevaluesdata")

  addObservedDataSource(
    project,
    list(
      type = "excel",
      file = "Aciclovir_TimeValuesData.xlsx",
      importerConfiguration = "esqlabs_dataImporter_configuration.xml"
    )
  )

  # Nothing is stored for the omitted field.
  expect_equal(
    unclass(project$definitions$observedDataSources[[1]]),
    list(
      id = "aciclovir_timevaluesdata",
      type = "excel",
      file = "Aciclovir_TimeValuesData.xlsx",
      importerConfiguration = "esqlabs_dataImporter_configuration.xml"
    )
  )
  expect_identical(names(loadObservedData(project)), allFixtureSheetNames)
  expect_false(isAnyCriticalErrors(validateProject(project)))
})

test_that("an excel source without sheets names itself when a sheet does not fit", {
  projectDir <- .copyTestProjectDir()
  project <- loadProject(file.path(projectDir, "Project.json"))
  dataFolder <- project$paths$dataFolder
  # The fixture workbook plus a sheet of study notes, which has none of the
  # columns the importer configuration maps.
  fixture <- file.path(dataFolder, "Aciclovir_TimeValuesData.xlsx")
  sheetNames <- readxl::excel_sheets(fixture)
  workbook <- lapply(sheetNames, \(sheet) readxl::read_excel(fixture, sheet))
  names(workbook) <- sheetNames
  workbook$Notes <- data.frame(
    Note = "Plasma concentrations digitized from Laskin et al. 1982, Figure 2"
  )
  writexl::write_xlsx(workbook, file.path(dataFolder, "aciclovir_notes.xlsx"))
  removeObservedDataSource(project, "aciclovir_timevaluesdata")
  source <- list(
    type = "excel",
    file = "aciclovir_notes.xlsx",
    importerConfiguration = "esqlabs_dataImporter_configuration.xml"
  )
  addObservedDataSource(project, source)

  cnd <- expect_error(loadObservedData(project), class = "rlang_error")
  expect_identical(rlang::call_name(cnd$call), "loadObservedData")
  expect_snapshot(cat(rlang::cnd_message(cnd, inherit = FALSE)))
  # The ospsuite error stays attached as the cause, since it names the sheet.
  expect_match(conditionMessage(cnd$parent), "'Notes'")
  # Reading only the names hits the same sheet, under the function called.
  cnd <- expect_error(getObservedDataNames(project), class = "rlang_error")
  expect_identical(rlang::call_name(cnd$call), "getObservedDataNames")

  # Listing the sheets, as the error suggests, leaves the notes out.
  addObservedDataSource(
    project,
    c(source, list(sheets = sheetNames)),
    overwrite = TRUE
  )
  expect_identical(names(loadObservedData(project)), allFixtureSheetNames)
})

test_that("an excel definition file with an empty sheet list loads every sheet", {
  projectDir <- .copyTestProjectDir()
  definitionFile <- file.path(
    projectDir,
    "definitions",
    "observed-data-sources",
    "aciclovir_timevaluesdata.json"
  )
  definition <- jsonlite::read_json(definitionFile)
  definition$sheets <- list()
  jsonlite::write_json(definition, definitionFile, auto_unbox = TRUE)

  project <- loadProject(file.path(projectDir, "Project.json"))

  expect_identical(names(loadObservedData(project)), allFixtureSheetNames)
})

test_that("an excel source with a non-character sheet name fails to load", {
  project <- testProject()
  addObservedDataSource(
    project,
    list(
      type = "excel",
      file = "Aciclovir_TimeValuesData.xlsx",
      importerConfiguration = "esqlabs_dataImporter_configuration.xml",
      sheets = list(2)
    ),
    overwrite = TRUE
  )
  # The error comes from ospsuite, which names the top-level call of the
  # session rather than `loadObservedData()`, so a snapshot would differ
  # between test runners.
  expect_error(loadObservedData(project), "character")
})

test_that("loadObservedData and getObservedDataNames error when an entry has invalid type", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "."),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(list(
        id = "x",
        type = "invalid_type",
        file = "x"
      ))
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)
  expect_snapshot(error = TRUE, {
    loadObservedData(project)
    getObservedDataNames(project)
  })
})

test_that("a DataSet added in the session passes validation", {
  project <- testProject()
  scratch <- ospsuite::DataSet$new(name = "Scratch measurement")
  addObservedDataSource(project, entry = scratch)

  expect_false(
    validateProject(project)$observedDataSources$hasCriticalErrors()
  )
})

test_that("loadObservedData errors when excel entry is missing required fields", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "."),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(list(
        id = "x",
        type = "excel",
        file = "x.xlsx"
      ))
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)
  expect_snapshot(error = TRUE, loadObservedData(project))
})

test_that("loadObservedData errors when a pkml source file is missing", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "."),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(
        list(id = "no_such_file", type = "pkml", file = "no-such-file.pkml")
      )
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)
  # The message names the file under the temporary project folder.
  expect_snapshot(
    error = TRUE,
    loadObservedData(project),
    transform = \(x) {
      gsub("'[^']*[/\\\\]no-such-file", "'<dataFolder>/no-such-file", x)
    }
  )
})

test_that("loadObservedData errors when an excel source file is missing", {
  project <- testProject()
  unlink(file.path(project$paths$dataFolder, "Aciclovir_TimeValuesData.xlsx"))

  # The message names the file under the temporary project folder.
  expect_snapshot(
    error = TRUE,
    loadObservedData(project),
    transform = \(x) gsub("'[^']*[/\\\\]Data[/\\\\]", "'<data>/", x)
  )
})

test_that("loadObservedData errors when the importer configuration of an excel source is missing", {
  project <- testProject()
  unlink(
    file.path(
      project$paths$dataFolder,
      "esqlabs_dataImporter_configuration.xml"
    )
  )

  # The message names the file under the temporary project folder.
  expect_snapshot(
    error = TRUE,
    loadObservedData(project),
    transform = \(x) gsub("'[^']*[/\\\\]Data[/\\\\]", "'<data>/", x)
  )
})

test_that("loadObservedData rejects an observed-data file that escapes the data folder", {
  # A malicious project points `file` outside its own folder. The traversal is
  # rejected before the not-found check, so the error names the escape rather
  # than a misleading "file not found".
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "Data"),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(
        list(id = "passwd", type = "pkml", file = "../../../../etc/passwd")
      )
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)
  # The message names the data folder under the temporary project folder.
  expect_snapshot(
    error = TRUE,
    loadObservedData(project),
    transform = \(x) gsub("'[^']*[/\\\\]Data'", "'<project>/Data'", x)
  )
})

test_that("loadObservedData loads pkml observed data", {
  tmpDir <- withr::local_tempdir()
  file.copy(testModelPath(), file.path(tmpDir, "Aciclovir.pkml"))
  jsonPath <- file.path(tmpDir, "Project.json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "."),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(
        list(id = "aciclovir", type = "pkml", file = "Aciclovir.pkml")
      )
    ),
    jsonPath,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(jsonPath)
  # Aciclovir.pkml is a model, not a dataset; this expects ospsuite to error
  # gracefully. We only assert dispatch reached the pkml branch.
  expect_error(loadObservedData(project))
})

test_that("loadObservedData aborts on a name collision across sources", {
  tmpDir <- withr::local_tempdir()
  # Two PKML files, each holding a DataSet named "Dup".
  for (i in 1:2) {
    ds <- ospsuite::DataSet$new(name = "Dup")
    ds$setValues(xValues = c(0, 1), yValues = c(i, i + 1))
    ospsuite::saveDataSetToPKML(
      ds,
      file.path(tmpDir, paste0("dup", i, ".pkml"))
    )
  }
  jsonPath <- file.path(tmpDir, "Project.json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "."),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(
        list(id = "dup1", type = "pkml", file = "dup1.pkml"),
        list(id = "dup2", type = "pkml", file = "dup2.pkml")
      )
    ),
    jsonPath,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(jsonPath)
  expect_error(
    loadObservedData(project),
    "Duplicate observed-data set name"
  )
})

test_that("a change to a DataSet after the add does not change the project", {
  project <- testProject()
  plasma <- ospsuite::DataSet$new(name = "Plasma cohort A")
  plasma$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, entry = plasma)
  plasma$name <- "Plasma cohort A, corrected"
  plasma$setValues(xValues = c(0, 1), yValues = c(5, 6))

  loaded <- loadObservedData(project)
  expect_identical(names(loaded), c(testObservedDataId, "Plasma cohort A"))
  expect_equal(loaded[["Plasma cohort A"]]$yValues, c(1, 2), tolerance = 1e-6)
  # Nor does a change to a loaded copy.
  loaded[["Plasma cohort A"]]$name <- "Renamed copy"
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Plasma cohort A")
  )
})

test_that("a changed DataSet added again with overwrite replaces the project's copy", {
  project <- testProject()
  plasma <- ospsuite::DataSet$new(name = "Plasma cohort A")
  plasma$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, entry = plasma)
  plasma$name <- "Plasma cohort A, corrected"
  plasma$setValues(xValues = c(0, 1), yValues = c(5, 6))

  addObservedDataSource(
    project,
    entry = plasma,
    id = "plasma_cohort_a",
    overwrite = TRUE
  )

  loaded <- loadObservedData(project)
  expect_identical(
    names(loaded),
    c(testObservedDataId, "Plasma cohort A, corrected")
  )
  expect_equal(
    loaded[["Plasma cohort A, corrected"]]$yValues,
    c(5, 6),
    tolerance = 1e-6
  )
})

test_that("addObservedDataSource rejects an entry that is neither a DataSet nor a list with a type", {
  project <- testProject()
  expect_snapshot(error = TRUE, {
    addObservedDataSource(project, entry = 42)
    addObservedDataSource(project, entry = list(file = "a.pkml"))
  })
  expect_length(project$definitions$observedDataSources, 1L)
})

test_that("addObservedDataSource asks for `id =` when the id comes before the source", {
  project <- testProject()
  scratch <- ospsuite::DataSet$new(name = "Scratch measurement")
  expect_snapshot(error = TRUE, {
    addObservedDataSource(project, "scratch", scratch)
    addObservedDataSource(
      project,
      "laskin_iv",
      list(type = "pkml", file = "laskin_iv.pkml")
    )
  })
  expect_length(project$definitions$observedDataSources, 1L)
})

test_that("addObservedDataSource takes the source without naming it", {
  project <- testProject()
  addObservedDataSource(
    project,
    ospsuite::DataSet$new(name = "Scratch measurement")
  )
  expect_true(
    "scratch_measurement" %in% names(project$definitions$observedDataSources)
  )
})

test_that("addObservedDataSource rejects a script entry", {
  project <- testProject()
  expect_snapshot(
    addObservedDataSource(
      project,
      entry = list(type = "script", file = "make_dataset.R")
    ),
    error = TRUE
  )
})

test_that("loadObservedData errors when dataFolder is not declared", {
  tmpDir <- withr::local_tempdir()
  jsonPath <- file.path(tmpDir, "Project.json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = structure(list(), names = character(0)),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(list(id = "x", type = "pkml", file = "x.pkml"))
    ),
    jsonPath,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(jsonPath)
  expect_snapshot(error = TRUE, loadObservedData(project))
})

test_that(".observedDataIdFromFile takes the canonical file stem without a warning", {
  expect_no_warning(
    ids <- c(
      .observedDataIdFromFile("Aciclovir_TimeValuesData.xlsx"),
      .observedDataIdFromFile("sub/My Data, v2.xlsx")
    )
  )
  expect_identical(ids, c("aciclovir_timevaluesdata", "my_data__v2"))
})

test_that("addObservedDataSource appends a valid config entry", {
  project <- testProject()
  before <- length(project$definitions$observedDataSources)
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "extra.pkml")
  )
  expect_length(project$definitions$observedDataSources, before + 1L)
  added <- project$definitions$observedDataSources[[before + 1L]]
  # The entry is classed as an ObservedDataSource (a transparent list wrapper
  # for printing); compare the fields, not the class.
  expect_s3_class(added, "ObservedDataSource")
  expect_equal(
    unclass(added),
    list(id = "extra", type = "pkml", file = "extra.pkml")
  )
})

test_that("addObservedDataSource rejects an under-specified config entry, naming every gap at once", {
  # An Excel source needs two fields; both are named in one error (#1213).
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addObservedDataSource(
      project,
      entry = list(type = "excel", file = "x.xlsx")
    )
  )
  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, entry = list(type = "excel"))
  )
  expect_length(project$definitions$observedDataSources, 1L)
})

test_that("a DataSet whose id is taken aborts, and overwrite replaces it under the same name", {
  project <- testProject()
  ds1 <- ospsuite::DataSet$new(name = "prog_ds")
  ds2 <- ospsuite::DataSet$new(name = "prog_ds")
  addObservedDataSource(project, entry = ds1)
  expect_snapshot(error = TRUE, addObservedDataSource(project, entry = ds2))

  # The name of the DataSet being replaced is free for its replacement.
  ds2$setValues(xValues = c(0, 1), yValues = c(7, 8))
  addObservedDataSource(project, entry = ds2, overwrite = TRUE)
  expect_equal(
    loadObservedData(project)[["prog_ds"]]$yValues,
    c(7, 8),
    tolerance = 1e-6
  )
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "prog_ds")
  )
})

# Adding a DataSet without reading the other sources ----

test_that("addObservedDataSource with a DataSet reads no other source's file and prints nothing", {
  project <- testProject()
  # A source whose PKML file is not exported yet. Adding it also clears the
  # data-set names found when the project was loaded.
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b_export.pkml")
  )
  expect_silent(
    addObservedDataSource(
      project,
      entry = ospsuite::DataSet$new(name = "Scratch measurement")
    )
  )
  expect_true(
    "scratch_measurement" %in% names(project$definitions$observedDataSources)
  )
})

test_that("addObservedDataSource checks a DataSet name against the names already loaded", {
  project <- testProject()
  .addDigitizedPkmlSource(project)
  suppressWarnings(suppressMessages(getObservedDataNames(project)))
  readFiles <- character(0)
  loadDataSetFromPKML <- ospsuite::loadDataSetFromPKML
  local_mocked_bindings(
    loadDataSetFromPKML = function(filePath, ...) {
      readFiles <<- c(readFiles, basename(filePath))
      loadDataSetFromPKML(filePath, ...)
    },
    .package = "ospsuite"
  )

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(
      project,
      ospsuite::DataSet$new(name = "Digitized plasma"),
      id = "digitized_plasma_rerun"
    )
  )
  # The PKML file is unchanged since its names were read, so the add did not
  # read it again.
  expect_identical(readFiles, character(0))
})

test_that("a DataSet name known under another id aborts, also with overwrite", {
  project <- testProject()
  plasma <- ospsuite::DataSet$new(name = "Plasma cohort A")
  plasma$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, plasma, id = "pilot")
  rerun <- ospsuite::DataSet$new(name = "Plasma cohort A")
  rerun$setValues(xValues = c(0, 1), yValues = c(3, 4))

  expect_snapshot(error = TRUE, {
    addObservedDataSource(project, rerun, id = "main")
    addObservedDataSource(project, rerun, id = "main", overwrite = TRUE)
  })
  expect_identical(
    names(project$definitions$observedDataSources),
    c("aciclovir_timevaluesdata", "pilot")
  )
})

test_that("a DataSet saved earlier is replaced with overwrite under the same name", {
  # Adding a source clears the data-set names, and this one's file does not
  # exist, so no read can fill them again.
  project <- testProject()
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b_export.pkml")
  )
  scratch <- ospsuite::DataSet$new(name = "Scratch measurement")
  scratch$setValues(xValues = c(0, 1, 3), yValues = c(0, 6, 2))
  addObservedDataSource(project, entry = scratch)
  suppressMessages(saveProject(project))
  scratch$setValues(xValues = c(0, 1, 3), yValues = c(0, 7, 3))

  expect_snapshot(error = TRUE, addObservedDataSource(project, entry = scratch))
  addObservedDataSource(project, entry = scratch, overwrite = TRUE)
  suppressMessages(saveProject(project))

  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(
    loadObservedData(reloaded, "scratch_measurement")[[
      "Scratch measurement"
    ]]$yValues,
    c(0, 7, 3),
    tolerance = 1e-6
  )
})

test_that("addObservedDataSource refuses a DataSet whose PKML file another source reads", {
  # Saving the DataSet would write `<id>.pkml` into the data folder, the data
  # file of a source filed under another id.
  project <- testProject()
  addObservedDataSource(
    project,
    entry = list(id = "cohort_b_lab", type = "pkml", file = "cohort_b.pkml")
  )

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(
      project,
      entry = ospsuite::DataSet$new(name = "Cohort B")
    )
  )
})

test_that("addObservedDataSource compares data files by where they lie", {
  project <- testProject()
  dataFolder <- project$paths$dataFolder
  # Other spellings of `<id>.pkml` in the data folder, read by sources filed
  # under other ids. On Windows and macOS a name differing only in case is the
  # same file.
  sameFile <- list(
    "Cohort C" = "./cohort_c.pkml",
    "Cohort D" = "sub/../cohort_d.pkml",
    "Cohort E" = file.path(dataFolder, "cohort_e.pkml"),
    "Cohort F" = "COHORT_F.PKML"
  )
  for (name in names(sameFile)) {
    addObservedDataSource(
      project,
      list(type = "pkml", file = sameFile[[name]]),
      id = sub("cohort ", "lab_", tolower(name))
    )
  }
  # Different files: one in a subfolder, one unrelated, one outside the data
  # folder (which the next load reports, not the add).
  addObservedDataSource(
    project,
    entry = list(id = "lab_g", type = "pkml", file = "sub/cohort_g.pkml")
  )
  addObservedDataSource(
    project,
    entry = list(id = "infusion", type = "pkml", file = "Infusion study.pkml")
  )
  addObservedDataSource(
    project,
    entry = list(id = "shared", type = "pkml", file = "../shared/cohort_h.pkml")
  )

  # The error names the source that reads the file.
  for (name in names(sameFile)) {
    expect_error(
      addObservedDataSource(
        project,
        entry = ospsuite::DataSet$new(name = name)
      ),
      paste0(
        "would be saved to .*, the data file of source \"",
        sub("cohort ", "lab_", tolower(name)),
        "\""
      ),
      info = name
    )
  }
  for (name in c("Cohort G", "Cohort H")) {
    expect_no_error(addObservedDataSource(
      project,
      entry = ospsuite::DataSet$new(name = name)
    ))
  }
})

test_that("a DataSet name inside a source not loaded yet aborts the add", {
  project <- testProject()
  state <- .projectSeam(project)
  .addDigitizedPkmlSource(project)

  expect_error(
    addObservedDataSource(
      project,
      ospsuite::DataSet$new(name = "Digitized plasma"),
      id = "digitized_plasma_rerun"
    ),
    "already provides a data set named"
  )
  expect_false(
    "digitized_plasma_rerun" %in% names(project$definitions$observedDataSources)
  )
  # The add keeps the names of every source it read, and its own.
  addObservedDataSource(
    project,
    entry = ospsuite::DataSet$new(name = "Scratch measurement")
  )
  expect_identical(
    lapply(state$.observedDataNamesCache, `[[`, "names"),
    list(
      aciclovir_timevaluesdata = testObservedDataId,
      digitized_plasma = "Digitized plasma",
      scratch_measurement = "Scratch measurement"
    )
  )
})

test_that("a source that cannot be read does not stop a DataSet add", {
  # The add skips the missing file, so a clash with a name inside it surfaces
  # at the next load.
  project <- testProject()
  state <- .projectSeam(project)
  pkmlPath <- .addDigitizedPkmlSource(project)
  unlink(pkmlPath)

  expect_no_error(addObservedDataSource(
    project,
    entry = ospsuite::DataSet$new(name = "Scratch measurement")
  ))
  expect_true(
    "scratch_measurement" %in% names(project$definitions$observedDataSources)
  )
  # The names of the missing source stay unknown.
  expect_identical(
    lapply(state$.observedDataNamesCache, `[[`, "names"),
    list(
      aciclovir_timevaluesdata = testObservedDataId,
      scratch_measurement = "Scratch measurement"
    )
  )
  # A clash with a source that can be read is still caught.
  expect_error(
    addObservedDataSource(
      project,
      ospsuite::DataSet$new(name = testObservedDataId),
      id = "excel_rerun"
    ),
    "already provides a data set named"
  )
})

# Loading selected sources ----

test_that("loadObservedData loads only the selected sources", {
  project <- .projectWithBrokenSources()

  expect_no_warning(
    result <- loadObservedData(
      project,
      sources = c("digitized_plasma_session", "aciclovir_timevaluesdata")
    )
  )

  # The sources in the order the project declares them, not the order
  # `sources` names them in. The Excel sheet is read here with ospsuite
  # directly.
  dataFolder <- project$paths$dataFolder
  excelDataSets <- ospsuite::loadDataSetsFromExcel(
    xlsFilePath = file.path(dataFolder, "Aciclovir_TimeValuesData.xlsx"),
    importerConfigurationOrPath = file.path(
      dataFolder,
      "esqlabs_dataImporter_configuration.xml"
    ),
    sheets = "Laskin 1982.Group A"
  )
  expected <- c(
    excelDataSets,
    list("Digitized plasma" = digitizedPlasmaDataSet())
  )
  expect_identical(names(expected), c(testObservedDataId, "Digitized plasma"))
  expect_named(result, names(expected))
  expect_equal(
    ospsuite::dataSetToDataFrame(result),
    ospsuite::dataSetToDataFrame(expected)
  )
})

test_that("loadObservedData reads a selected PKML source and no other", {
  project <- .projectWithBrokenSources()

  result <- loadObservedData(project, sources = "digitized_plasma")

  # Only the data set the PKML file holds: the DataSet of the same name added in
  # this session is not added, which would abort the load on the duplicate name.
  expect_named(result, "Digitized plasma")
  expect_equal(
    result[["Digitized plasma"]]$yValues,
    c(0, 4.1, 2.3),
    tolerance = 1e-6
  )
})

test_that("loadObservedData with no sources selected returns an empty list", {
  project <- .projectWithBrokenSources()

  expect_identical(loadObservedData(project, sources = character(0)), list())
})

test_that("loadObservedData aborts on an unknown source id, listing the ids", {
  project <- .projectWithBrokenSources()

  expect_snapshot(
    error = TRUE,
    loadObservedData(
      project,
      sources = c("aciclovir_timevaluesdata", "laskin_po")
    )
  )

  emptyProject <- testProject()
  removeObservedDataSource(emptyProject, "aciclovir_timevaluesdata")
  expect_snapshot(
    error = TRUE,
    emptyProject$loadObservedData(sources = "laskin_po")
  )
})

test_that("loadObservedData rejects sources that are not source ids", {
  project <- testProject()
  expect_snapshot(error = TRUE, {
    loadObservedData(project, sources = NA_character_)
    loadObservedData(project, sources = 1L)
    loadObservedData(project, sources = "")
  })
})

# Declare a `pkml` source `laskin_iv` whose file holds the data set of
# digitizedPlasmaDataSet().
.addLaskinIvSource <- function(project) {
  ospsuite::saveDataSetToPKML(
    digitizedPlasmaDataSet(),
    file.path(project$paths$dataFolder, "laskin_1982_iv.pkml")
  )
  addObservedDataSource(
    project,
    list(type = "pkml", file = "laskin_1982_iv.pkml"),
    id = "laskin_iv"
  )
}

test_that("loadObservedData canonicalizes a source id as removeObservedDataSource does", {
  project <- testProject()
  .addLaskinIvSource(project)

  expect_snapshot(result <- loadObservedData(project, sources = "Laskin IV"))
  expect_equal(
    ospsuite::dataSetToDataFrame(result),
    ospsuite::dataSetToDataFrame(digitizedPlasmaDataSet())
  )
})

test_that("a source named twice is loaded once", {
  project <- testProject()
  .addLaskinIvSource(project)

  result <- loadObservedData(project, sources = c("laskin_iv", "laskin_iv"))
  expect_equal(
    ospsuite::dataSetToDataFrame(result),
    ospsuite::dataSetToDataFrame(digitizedPlasmaDataSet())
  )
})

test_that("loadObservedData aborts on two spellings of one source id", {
  project <- testProject()
  .addLaskinIvSource(project)

  expect_snapshot(
    error = TRUE,
    loadObservedData(project, sources = c("Laskin_IV", "laskin_iv"))
  )
})

test_that("loadObservedData returns selected sources in the order the project declares them", {
  project <- testProject()
  cohortB <- ospsuite::DataSet$new(name = "Cohort B plasma")
  cohortB$setValues(xValues = c(0, 1, 4), yValues = c(0, 2.9, 1.2))
  ospsuite::saveDataSetToPKML(
    digitizedPlasmaDataSet(),
    file.path(project$paths$dataFolder, "laskin_1982_iv.pkml")
  )
  ospsuite::saveDataSetToPKML(
    cohortB,
    file.path(project$paths$dataFolder, "cohort_b.pkml")
  )
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "laskin_1982_iv.pkml")
  )
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b.pkml")
  )

  result <- loadObservedData(
    project,
    sources = c("cohort_b", "laskin_1982_iv")
  )
  expect_named(result, c("Digitized plasma", "Cohort B plasma"))
})

# Listing the data-set names of selected sources ----

test_that("getObservedDataNames lists the names loadObservedData returns for the same sources", {
  project <- .projectWithBrokenSources()

  # The Excel source, the PKML source and the session DataSet are each listed
  # alone. The duplicate name of the PKML source and the session DataSet, and
  # the missing file of `cohort_b_export`, stop none of these calls.
  for (selected in c(
    "aciclovir_timevaluesdata",
    "digitized_plasma",
    "digitized_plasma_session"
  )) {
    expect_identical(
      getObservedDataNames(project, sources = selected),
      names(loadObservedData(project, sources = selected)),
      info = selected
    )
  }
})

test_that("getObservedDataNames lists a DataSet in the order the project declares its source", {
  project <- testProject()
  addObservedDataSource(
    project,
    entry = ospsuite::DataSet$new(name = "Scratch measurement")
  )
  .addDigitizedPkmlSource(project)
  selected <- c("digitized_plasma", "scratch_measurement")

  dataSetNames <- getObservedDataNames(project, sources = selected)

  expect_identical(dataSetNames, c("Scratch measurement", "Digitized plasma"))
  expect_identical(
    dataSetNames,
    names(loadObservedData(project, sources = selected))
  )
})

test_that("overwriting a source forgets the data-set names found in its file", {
  project <- testProject()
  .addDigitizedPkmlSource(project)
  expect_identical(
    getObservedDataNames(project, sources = "digitized_plasma"),
    "Digitized plasma"
  )
  cohortB <- ospsuite::DataSet$new(name = "Cohort B plasma")
  cohortB$setValues(xValues = c(0, 1, 4), yValues = c(0, 2.9, 1.2))
  ospsuite::saveDataSetToPKML(
    cohortB,
    file.path(project$paths$dataFolder, "cohort_b.pkml")
  )

  addObservedDataSource(
    project,
    list(type = "pkml", file = "cohort_b.pkml"),
    id = "digitized_plasma",
    overwrite = TRUE
  )

  expect_identical(
    getObservedDataNames(project, sources = "digitized_plasma"),
    "Cohort B plasma"
  )
})

test_that("getObservedDataNames aborts on a named source that cannot be read", {
  project <- .projectWithBrokenSources()

  # The message names the file under the temporary project folder.
  expect_snapshot(
    error = TRUE,
    getObservedDataNames(
      project,
      sources = c("aciclovir_timevaluesdata", "cohort_b_export")
    ),
    transform = \(x) gsub("'[^']*[/\\\\]Data[/\\\\]", "'<data>/", x)
  )
})

test_that("getObservedDataNames canonicalizes a source id as loadObservedData does", {
  project <- testProject()
  .addLaskinIvSource(project)

  expect_snapshot(
    dataSetNames <- getObservedDataNames(project, sources = "Laskin IV")
  )
  expect_identical(dataSetNames, "Digitized plasma")
  expect_snapshot(
    error = TRUE,
    getObservedDataNames(project, sources = c("Laskin_IV", "laskin_iv"))
  )
})

test_that("the data-set names of a source are read from its file once", {
  project <- testProject()
  .addLaskinIvSource(project)
  .addDigitizedPkmlSource(project)
  readFiles <- character(0)
  loadDataSetFromPKML <- ospsuite::loadDataSetFromPKML
  local_mocked_bindings(
    loadDataSetFromPKML = function(filePath, ...) {
      readFiles <<- c(readFiles, basename(filePath))
      loadDataSetFromPKML(filePath, ...)
    },
    .package = "ospsuite"
  )

  getObservedDataNames(project, sources = "laskin_iv")
  getObservedDataNames(project, sources = "laskin_iv")
  # A load caches the names of the sources it reads, too, and keeps those of
  # the others.
  loadObservedData(project, sources = "digitized_plasma")
  getObservedDataNames(project, sources = "digitized_plasma")
  getObservedDataNames(project, sources = "laskin_iv")

  expect_identical(readFiles, c("laskin_1982_iv.pkml", "digitized_plasma.pkml"))
})

test_that("getObservedDataNames reads a data file again once it changes", {
  project <- testProject()
  pkmlPath <- .addDigitizedPkmlSource(project)
  expect_identical(
    getObservedDataNames(project, sources = "digitized_plasma"),
    "Digitized plasma"
  )

  # The file is exported again, holding a corrected data set under a new name.
  corrected <- ospsuite::DataSet$new(name = "Digitized plasma, corrected")
  corrected$setValues(xValues = c(0, 1, 2), yValues = c(0, 4.3, 2.2))
  ospsuite::saveDataSetToPKML(corrected, pkmlPath)
  expect_identical(
    getObservedDataNames(project, sources = "digitized_plasma"),
    "Digitized plasma, corrected"
  )

  # Once the file is deleted, both functions stop with the same error.
  unlink(pkmlPath)
  namesError <- expect_error(
    getObservedDataNames(project, sources = "digitized_plasma"),
    "source file not found"
  )
  loadError <- expect_error(
    loadObservedData(project, sources = "digitized_plasma"),
    "source file not found"
  )
  expect_identical(conditionMessage(namesError), conditionMessage(loadError))
})

test_that("a DataSet name is checked against a data file changed since it was read", {
  project <- testProject()
  pkmlPath <- .addDigitizedPkmlSource(project)
  getObservedDataNames(project, sources = "digitized_plasma")
  cohortB <- ospsuite::DataSet$new(name = "Cohort B plasma")
  cohortB$setValues(xValues = c(0, 1, 4), yValues = c(0, 2.9, 1.2))
  ospsuite::saveDataSetToPKML(cohortB, pkmlPath)

  expect_error(
    addObservedDataSource(
      project,
      ospsuite::DataSet$new(name = "Cohort B plasma"),
      id = "cohort_b_rerun"
    ),
    "already provides a data set named .Cohort B plasma"
  )
})

test_that("names found by separate calls still abort on a name two sources provide", {
  project <- testProject()
  .addDigitizedPkmlSource(project)
  .addLaskinIvSource(project)

  expect_identical(
    getObservedDataNames(project, sources = "digitized_plasma"),
    "Digitized plasma"
  )
  expect_identical(
    getObservedDataNames(project, sources = "laskin_iv"),
    "Digitized plasma"
  )
  expect_snapshot(error = TRUE, getObservedDataNames(project))
})

test_that("changing the data folder forgets the data-set names found so far", {
  project <- testProject()
  .addDigitizedPkmlSource(project)
  expect_identical(
    getObservedDataNames(project, sources = "digitized_plasma"),
    "Digitized plasma"
  )
  # The revised data folder holds a PKML file of the same name with another
  # data set.
  revisedFolder <- file.path(project$info$projectDirPath, "Data_revised")
  dir.create(revisedFolder)
  revised <- ospsuite::DataSet$new(name = "Digitized plasma, revised")
  revised$setValues(xValues = c(0, 1, 2), yValues = c(0, 3.9, 2.4))
  ospsuite::saveDataSetToPKML(
    revised,
    file.path(revisedFolder, "digitized_plasma.pkml")
  )

  project$paths$dataFolder <- "Data_revised"

  expect_identical(
    getObservedDataNames(project, sources = "digitized_plasma"),
    "Digitized plasma, revised"
  )
})

test_that("addObservedDataSource overwrite = TRUE replaces a config entry in place", {
  project <- testProject()
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "sub1/obs.pkml")
  )
  before <- length(project$definitions$observedDataSources)
  # A second entry with the same file name takes the same id and replaces the
  # first, keeping the section length unchanged and taking the new directory.
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "sub2/obs.pkml"),
    overwrite = TRUE
  )
  expect_length(project$definitions$observedDataSources, before)
  expect_identical(
    unclass(project$definitions$observedDataSources[["obs"]]),
    list(id = "obs", type = "pkml", file = "sub2/obs.pkml")
  )
})

# Files with one name, in other folders or with another extension, give one id,
# so the second source needs an `id` of its own.
test_that("sources whose files share a name take one id, and the second add aborts", {
  project <- testProject()
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "dirA/obs.pkml")
  )
  addObservedDataSource(
    project,
    entry = list(
      type = "excel",
      file = "data.xlsx",
      importerConfiguration = "esqlabs_dataImporter_configuration.xml",
      sheets = list("Laskin 1982.Group A")
    )
  )

  expect_snapshot(error = TRUE, {
    addObservedDataSource(
      project,
      entry = list(type = "pkml", file = "dirB/obs.pkml")
    )
    addObservedDataSource(
      project,
      entry = list(type = "pkml", file = "data.pkml")
    )
  })
  addObservedDataSource(
    project,
    list(type = "pkml", file = "data.pkml"),
    id = "data_pkml"
  )
  expect_identical(
    names(project$definitions$observedDataSources),
    c("aciclovir_timevaluesdata", "obs", "data", "data_pkml")
  )
})

# Under explicit-save, addObservedDataSource() writes nothing into the project
# folder: the DataSet becomes a pending `pkml` source, and its copy is staged
# outside the project until saveProject().
test_that("addObservedDataSource adds a pending pkml source and writes nothing", {
  project <- testProject()
  state <- .projectSeam(project)
  ds <- ospsuite::DataSet$new(name = "InMemorySet")
  ds$setValues(xValues = c(1, 2), yValues = c(3, 4))

  addObservedDataSource(project, entry = ds)
  expect_identical(
    unclass(project$definitions$observedDataSources[["inmemoryset"]]),
    list(id = "inmemoryset", type = "pkml", file = "inmemoryset.pkml")
  )
  expect_named(state$.pendingObservedData, "inmemoryset")
  # Neither its PKML file nor its definition file is written.
  expect_identical(
    file.exists(c(
      file.path(project$paths$dataFolder, "inmemoryset.pkml"),
      file.path(
        project$info$projectDirPath,
        "definitions",
        "observed-data-sources",
        "inmemoryset.json"
      )
    )),
    c(FALSE, FALSE)
  )
})

# saveProject() writes a pending DataSet to <id>.pkml under the data folder, so
# the data survives a reload under the DataSet's own name.
test_that("saveProject writes a pending DataSet to PKML and it round-trips", {
  project <- testProject()
  state <- .projectSeam(project)
  ds <- ospsuite::DataSet$new(name = "RoundTripSet")
  ds$setValues(xValues = c(0, 1, 2), yValues = c(5, 6, 7))
  ds$xDimension <- ospsuite::ospDimensions$Time

  addObservedDataSource(project, entry = ds)
  saveProject(project)

  # The entry is unchanged; the staged copy is gone, the file is written.
  expect_identical(
    unclass(project$definitions$observedDataSources[["roundtripset"]]),
    list(id = "roundtripset", type = "pkml", file = "roundtripset.pkml")
  )
  expect_length(state$.pendingObservedData, 0L)
  expect_true(file.exists(file.path(
    project$paths$dataFolder,
    "roundtripset.pkml"
  )))

  # The data survives a reload (fresh session, empty runtime store).
  project <- loadProject(project$info$projectFilePath)
  loaded <- loadObservedData(project)
  expect_true("RoundTripSet" %in% names(loaded))
  # A PKML round-trip converts through base units, so values return within
  # floating-point tolerance rather than bit-identical.
  expect_equal(loaded[["RoundTripSet"]]$yValues, c(5, 6, 7), tolerance = 1e-6)
})

# A pending DataSet is saved to <id>.pkml, so a config entry added later that
# reads that file aborts the add, and the file is left intact.
test_that("a config entry that reads the file of a pending DataSet aborts the add", {
  project <- testProject()
  # The DataSet "Collide" is saved to "collide.pkml", the file of a pkml source
  # providing another DataSet ("Other").
  ds <- ospsuite::DataSet$new(name = "Collide")
  ds$setValues(xValues = c(1, 2), yValues = c(333, 444))
  addObservedDataSource(project, entry = ds)
  existing <- ospsuite::DataSet$new(name = "Other")
  existing$setValues(xValues = c(0, 1), yValues = c(111, 222))
  collidePath <- file.path(project$paths$dataFolder, "collide.pkml")
  ospsuite::saveDataSetToPKML(existing, collidePath)
  expect_snapshot(error = TRUE, {
    addObservedDataSource(
      project,
      list(type = "pkml", file = "collide.pkml"),
      id = "other"
    )
  })
  expect_false("other" %in% names(project$definitions$observedDataSources))
})

test_that("saveProject compares data files by where they lie", {
  # Each source reads `<id>.pkml` from the data folder under another spelling.
  # It is put in the section directly, as a change after the add would, so only
  # the save can catch it.
  spellings <- c(
    "./cohort_b.pkml",
    "sub/../cohort_b.pkml",
    "<dataFolder>/cohort_b.pkml",
    "COHORT_B.PKML"
  )
  for (spelling in spellings) {
    project <- testProject()
    dataFolder <- project$paths$dataFolder
    file <- sub("<dataFolder>", dataFolder, spelling, fixed = TRUE)
    replacement <- ospsuite::DataSet$new(name = "Cohort B")
    replacement$setValues(xValues = c(0, 1), yValues = c(999, 999))
    addObservedDataSource(project, entry = replacement)
    original <- ospsuite::DataSet$new(name = "Cohort B lab")
    original$setValues(xValues = c(0, 1), yValues = c(111, 222))
    existingPath <- file.path(dataFolder, basename(file))
    ospsuite::saveDataSetToPKML(original, existingPath)
    checksum <- tools::md5sum(existingPath)
    .setSection(
      project,
      "observedDataSources",
      c(
        .getSection(project, "observedDataSources"),
        list(list(id = "cohort_b_lab", type = "pkml", file = file))
      )
    )

    expect_error(
      saveProject(project),
      "overwrite the data file of another source",
      info = spelling
    )
    expect_identical(tools::md5sum(existingPath), checksum, info = spelling)
  }
})

# A DataSet is saved to a PKML file in the data folder, so a project with no
# dataFolder refuses the add.
test_that("addObservedDataSource refuses a DataSet when there is no dataFolder", {
  tmp <- withr::local_tempdir()
  jsonPath <- file.path(tmp, "Project.json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = structure(list(), names = character(0)),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list()
    ),
    jsonPath,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(jsonPath)
  ds <- ospsuite::DataSet$new(name = "NoFolderSet")
  ds$setValues(xValues = c(1, 2), yValues = c(3, 4))

  expect_snapshot(error = TRUE, addObservedDataSource(project, entry = ds))
  expect_length(project$definitions$observedDataSources, 0L)
})

# The id of a DataSet is made a safe file name like every other id, so a unit in
# its name does not stop the save; the DataSet keeps its name in the PKML file.
test_that("a DataSet whose name is not a safe file name is saved under a safe id", {
  project <- testProject()
  ds <- ospsuite::DataSet$new(name = "Plasma 2.5 mg/kg")
  ds$setValues(xValues = c(1, 2), yValues = c(3, 4))
  expect_no_warning(addObservedDataSource(project, entry = ds))
  saveProject(project)

  pkmlPath <- file.path(project$paths$dataFolder, "plasma_2.5_mg_kg.pkml")
  expect_identical(
    unclass(project$definitions$observedDataSources[["plasma_2.5_mg_kg"]]),
    list(
      id = "plasma_2.5_mg_kg",
      type = "pkml",
      file = "plasma_2.5_mg_kg.pkml"
    )
  )
  expect_identical(
    ospsuite::loadDataSetFromPKML(pkmlPath)$name,
    "Plasma 2.5 mg/kg"
  )
})

# Make one loaded scenario serializer-hostile and save: the save aborts in the
# tree write, after it has copied each pending DataSet next to its data file.
# Returns the scenario id and its valid record, so a test can repair it.
.saveAbortingAfterPersist <- function(project, id) {
  scenarios <- .getSection(project, "scenarios")
  hostileId <- names(scenarios)[[1]]
  hostile <- scenarios[[hostileId]]
  original <- hostile
  hostile$steadyState <- TRUE
  hostile$steadyStateTimeUnit <- NULL
  scenarios[[hostileId]] <- hostile
  .setSection(project, "scenarios", scenarios)

  before <- list.files(project$paths$dataFolder, all.files = TRUE)
  expect_error(saveProject(project), "steadyStateTimeUnit")
  # The abort leaves the data folder as it was.
  expect_identical(
    list.files(project$paths$dataFolder, all.files = TRUE),
    before
  )
  list(id = hostileId, valid = original)
}

# A save that aborts partway through the tree write leaves the DataSet pending:
# the project still loads it once, and a second save succeeds.
test_that("a save that aborts mid-tree-write keeps the DataSet pending", {
  project <- testProject()
  saveProject(project)
  state <- .projectSeam(project)

  ds <- ospsuite::DataSet$new(name = "RecoverableSet")
  ds$setValues(xValues = c(1, 2), yValues = c(3, 4))
  addObservedDataSource(project, entry = ds)

  aborted <- .saveAbortingAfterPersist(project, "recoverableset")
  expect_named(state$.pendingObservedData, "recoverableset")
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "RecoverableSet")
  )

  scenarios <- .getSection(project, "scenarios")
  scenarios[[aborted$id]] <- aborted$valid
  .setSection(project, "scenarios", scenarios)
  saveProject(project)
  expect_length(state$.pendingObservedData, 0L)
})

test_that("saveProject refuses a folder in place of a DataSet's data file", {
  project <- testProject()
  state <- .projectSeam(project)
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")
  dir.create(file.path(project$paths$dataFolder, "trial.pkml"))

  expect_snapshot(
    error = TRUE,
    saveProject(project),
    transform = \(x) sub("'.*trial.pkml'", "'<dataFolder>/trial.pkml'", x)
  )
  expect_named(state$.pendingObservedData, "trial")
  expect_length(
    list.files(file.path(project$paths$dataFolder, "trial.pkml")),
    0L
  )
})

test_that("a pending DataSet whose temporary copy is gone says so", {
  project <- testProject()
  state <- .projectSeam(project)
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")
  unlink(state$.pendingObservedData[["trial"]])

  expect_snapshot(error = TRUE, {
    loadObservedData(project, "trial")
    saveProject(project)
  })
})

test_that("print(project) counts the unsaved observed-data sources", {
  project <- testProject()
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")

  expect_snapshot(print(project$definitions))
})

test_that("a failed save leaves the data file of a saved DataSet unchanged", {
  project <- testProject()
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")
  saveProject(project)
  trial$setValues(xValues = c(0, 1), yValues = c(5, 6))
  addObservedDataSource(project, trial, id = "trial", overwrite = TRUE)

  .saveAbortingAfterPersist(project, "trial")

  expect_equal(
    ospsuite::loadDataSetFromPKML(
      file.path(project$paths$dataFolder, "trial.pkml")
    )$yValues,
    c(1, 2),
    tolerance = 1e-6
  )
  expect_equal(
    loadObservedData(project, "trial")[["Trial A"]]$yValues,
    c(5, 6),
    tolerance = 1e-6
  )
})

test_that("removeObservedDataSource drops a DataSet still pending after a failed save", {
  # The save wrote the PKML, then aborted, so the DataSet is still pending.
  project <- testProject()
  state <- .projectSeam(project)
  ds <- ospsuite::DataSet$new(name = "RecoverableSet")
  ds$setValues(xValues = c(1, 2), yValues = c(3, 4))
  addObservedDataSource(project, entry = ds)
  .saveAbortingAfterPersist(project, "recoverableset")

  removeObservedDataSource(project, "recoverableset")

  expect_length(state$.pendingObservedData, 0L)
  expect_false(
    "RecoverableSet" %in%
      suppressWarnings(suppressMessages(getObservedDataNames(project)))
  )
})

# Loading the data sets a figure or a task names ----

test_that("loadObservedDataSets reads no source when no data set is named", {
  project <- .projectWithBrokenSources()
  reads <- .localObservedDataReads()

  expect_identical(project$loadObservedDataSets(character(0)), list())
  expect_identical(project$loadObservedDataSets(c(NA, "")), list())
  expect_identical(reads(), character(0))
})

test_that("loadObservedDataSets reads a source with known names only when it provides a named data set", {
  project <- testProject()
  .addDigitizedPkmlSource(project)
  .addPkmlSource(project, "cohort_b", cohortBPlasmaDataSet())
  getObservedDataNames(project)
  reads <- .localObservedDataReads()

  result <- project$loadObservedDataSets(
    c("Cohort B plasma", testObservedDataId)
  )

  expect_identical(
    reads(),
    c("Aciclovir_TimeValuesData.xlsx", "cohort_b.pkml")
  )
  # File sources in the order the project declares them.
  expect_named(result, c(testObservedDataId, "Cohort B plasma"))
  expect_equal(
    ospsuite::dataSetToDataFrame(result[["Cohort B plasma"]]),
    ospsuite::dataSetToDataFrame(cohortBPlasmaDataSet())
  )
})

test_that("loadObservedDataSets is not stopped by a source whose data is not named", {
  # The PKML source and the session DataSet both provide "Digitized plasma",
  # the file of `cohort_b_export` is missing, and `cohort_c` names no file, as
  # in a definition file edited by hand.
  project <- .projectWithBrokenSources()
  observedData <- .getSection(project, "observedDataSources")
  observedData$cohort_c <- list(id = "cohort_c", type = "pkml")
  .setSection(project, "observedDataSources", observedData)

  expect_no_warning(
    result <- project$loadObservedDataSets(testObservedDataId)
  )

  expect_named(result, testObservedDataId)
})

test_that("loadObservedDataSets leaves out a named data set no source provides, and reads no unchanged source again for it", {
  project <- testProject()
  .addDigitizedPkmlSource(project)

  expect_no_warning(
    result <- project$loadObservedDataSets(
      c("Digitized plasma", "Cohort B plasma")
    )
  )
  expect_named(result, "Digitized plasma")

  # The names of both sources are known now, and neither provides
  # "Cohort B plasma".
  reads <- .localObservedDataReads()
  expect_identical(project$loadObservedDataSets("Cohort B plasma"), list())
  expect_identical(reads(), character(0))
})

test_that("loadObservedDataSets aborts on a named data set two sources provide", {
  # A PKML source and a DataSet added in the session both provide
  # "Digitized plasma".
  project <- .projectWithBrokenSources()

  expect_snapshot(
    error = TRUE,
    project$loadObservedDataSets("Digitized plasma")
  )
})

test_that("loadObservedDataSets aborts on a name repeated inside one source only when it is named", {
  # The workbook holds two sheets whose data sets carry one name.
  project <- testProject()
  laskin <- digitizedPlasmaDataSet()
  laskin$name <- testObservedDataId
  repeated <- cohortBPlasmaDataSet()
  local_mocked_bindings(
    loadDataSetsFromExcel = function(...) {
      stats::setNames(
        list(laskin, repeated, repeated),
        c(testObservedDataId, "Cohort B plasma", "Cohort B plasma")
      )
    },
    .package = "ospsuite"
  )

  expect_named(
    project$loadObservedDataSets(testObservedDataId),
    testObservedDataId
  )
  expect_error(
    project$loadObservedDataSets("Cohort B plasma"),
    "Duplicate observed-data set name"
  )
})

test_that("loadObservedDataSets aborts on a data set not found while a source cannot be read", {
  project <- .projectWithBrokenSources()

  # The read error names the file under the temporary project folder.
  redactDataFolder <- \(x) gsub("'[^']*[/\\\\]Data[/\\\\]", "'<data>/", x)
  expect_snapshot(
    error = TRUE,
    project$loadObservedDataSets(c(testObservedDataId, "Cohort B plasma")),
    transform = redactDataFolder
  )
  # With a second source that cannot be read, the message says which source
  # the attached error is from.
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_c_export.pkml")
  )
  expect_snapshot(
    error = TRUE,
    project$loadObservedDataSets(c("Cohort B plasma", "Cohort C plasma")),
    transform = redactDataFolder
  )
})

test_that("loadObservedDataSets reads a source again when its file changed since its names were read", {
  project <- testProject()
  pkmlPath <- .addDigitizedPkmlSource(project)
  getObservedDataNames(project)
  # The PKML file is replaced outside R by the export of another cohort. The
  # Excel file is unchanged and its known names miss "Cohort B plasma", so it
  # is not read.
  ospsuite::saveDataSetToPKML(cohortBPlasmaDataSet(), pkmlPath)
  reads <- .localObservedDataReads()

  result <- project$loadObservedDataSets("Cohort B plasma")

  expect_identical(reads(), "digitized_plasma.pkml")
  expect_named(result, "Cohort B plasma")
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Cohort B plasma")
  )
})

test_that("loadObservedDataSets passes on the read warnings and messages of a source only when its data is used", {
  project <- testProject()
  .addDigitizedPkmlSource(project)
  .addPkmlSource(project, "cohort_b", cohortBPlasmaDataSet())
  loadPkml <- ospsuite::loadDataSetFromPKML
  local_mocked_bindings(
    loadDataSetFromPKML = function(filePath, ...) {
      message("Reading ", basename(filePath), ".")
      warning("Molecular weight of ", basename(filePath), " is not set.")
      loadPkml(filePath, ...)
    },
    .package = "ospsuite"
  )

  messages <- capture_messages(
    warnings <- capture_warnings(
      result <- project$loadObservedDataSets("Cohort B plasma")
    )
  )

  expect_identical(messages, "Reading cohort_b.pkml.\n")
  expect_identical(warnings, "Molecular weight of cohort_b.pkml is not set.")
  expect_named(result, "Cohort B plasma")
})

# Removing a source ----

test_that("removeObservedDataSource deletes the definition file on save", {
  project <- testProject()
  dir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "observed-data-sources"
  )
  # The fixture declares one Excel source.
  id <- "aciclovir_timevaluesdata"
  expect_true(file.exists(file.path(dir, paste0(id, ".json"))))

  suppressWarnings(removeObservedDataSource(project, id))

  # In memory the source is gone; the definition file is deleted on save
  # and a fresh load no longer sees it.
  expect_length(project$definitions$observedDataSources, 0L)
  saveProject(project)
  expect_false(file.exists(file.path(dir, paste0(id, ".json"))))
  # Dropping the only observed-data set leaves the PI mapping that referenced
  # it dangling, which the reload reports.
  expect_warning(
    reloaded <- loadProject(project$info$projectFilePath),
    "unresolved cross-reference"
  )
  expect_length(reloaded$definitions$observedDataSources, 0L)
})

test_that("removeObservedDataSource removes a vector of ids in one pass", {
  project <- testProject()
  addObservedDataSource(project, entry = list(type = "pkml", file = "one.pkml"))
  addObservedDataSource(project, entry = list(type = "pkml", file = "two.pkml"))

  removeObservedDataSource(project, c("one", "two"))
  expect_identical(
    names(project$definitions$observedDataSources),
    "aciclovir_timevaluesdata"
  )
})

test_that("an observed-data source is filed and matched by its declared id", {
  project <- testProject()
  dir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "observed-data-sources"
  )

  addObservedDataSource(
    project,
    entry = list(id = "obs_demo", type = "pkml", file = "sub/demo.pkml")
  )
  saveProject(project)

  # The definition file is named from the id, like every other section, and the
  # id round-trips so a reload keeps filing it the same way.
  expect_true(file.exists(file.path(dir, "obs_demo.json")))
  expect_false(file.exists(file.path(dir, "demo.json")))
  reloaded <- loadProject(project$info$projectFilePath)
  expect_true("obs_demo" %in% names(reloaded$definitions$observedDataSources))

  # The declared id is also the key the entry is removed by.
  removeObservedDataSource(reloaded, "obs_demo")
  saveProject(reloaded)
  expect_false(file.exists(file.path(dir, "obs_demo.json")))
})

test_that("addObservedDataSource rejects a duplicate declared id", {
  project <- testProject()
  addObservedDataSource(
    project,
    entry = list(id = "obs", type = "pkml", file = "a.pkml")
  )
  expect_snapshot(
    error = TRUE,
    addObservedDataSource(
      project,
      entry = list(id = "obs", type = "pkml", file = "b.pkml")
    )
  )
})

test_that("the id argument wins over the entry's id, which wins over the source", {
  project <- testProject()
  groupB <- list(
    type = "excel",
    file = "Laskin 1982.xlsx",
    importerConfiguration = "esqlabs_dataImporter_configuration.xml",
    sheets = list("Laskin 1982.Group B")
  )
  expect_snapshot({
    addObservedDataSource(
      project,
      list(id = "laskin_entry", type = "pkml", file = "Laskin IV.pkml"),
      id = "laskin_argument"
    )
    addObservedDataSource(
      project,
      entry = list(id = "laskin_entry", type = "pkml", file = "Laskin IV.pkml")
    )
    addObservedDataSource(
      project,
      entry = list(type = "pkml", file = "sub/Cohort B.pkml")
    )
    addObservedDataSource(
      project,
      c(list(id = "group_b_entry"), groupB),
      id = "group_b_argument"
    )
    addObservedDataSource(
      project,
      entry = c(list(id = "group_b_entry"), groupB)
    )
    addObservedDataSource(project, entry = groupB)
    addObservedDataSource(
      project,
      entry = ospsuite::DataSet$new(name = "Scratch measurement")
    )
    addObservedDataSource(
      project,
      ospsuite::DataSet$new(name = "Pilot measurement"),
      id = "pilot"
    )
  })

  expect_identical(
    lapply(
      .unwrapDefinitionList(project$definitions$observedDataSources),
      unclass
    )[-1],
    list(
      laskin_argument = list(
        id = "laskin_argument",
        type = "pkml",
        file = "Laskin IV.pkml"
      ),
      laskin_entry = list(
        id = "laskin_entry",
        type = "pkml",
        file = "Laskin IV.pkml"
      ),
      cohort_b = list(
        id = "cohort_b",
        type = "pkml",
        file = "sub/Cohort B.pkml"
      ),
      group_b_argument = c(list(id = "group_b_argument"), groupB),
      group_b_entry = c(list(id = "group_b_entry"), groupB),
      laskin_1982 = c(list(id = "laskin_1982"), groupB),
      scratch_measurement = list(
        id = "scratch_measurement",
        type = "pkml",
        file = "scratch_measurement.pkml"
      ),
      pilot = list(id = "pilot", type = "pkml", file = "pilot.pkml")
    )
  )
})

# An id taken from a file or DataSet name is canonicalized without a warning;
# the snapshot of the id-precedence test above records that.
test_that("an id you give warns once when it is canonicalized", {
  project <- testProject()
  expect_snapshot({
    addObservedDataSource(
      project,
      list(type = "pkml", file = "laskin_iv.pkml"),
      id = "Laskin IV"
    )
    addObservedDataSource(
      project,
      entry = list(id = "Laskin PO", type = "pkml", file = "laskin_po.pkml")
    )
  })
  expect_identical(
    names(project$definitions$observedDataSources),
    c("aciclovir_timevaluesdata", "laskin_iv", "laskin_po")
  )
})

test_that("a source read from the project and passed back replaces itself", {
  project <- testProject()
  scratch <- ospsuite::DataSet$new(name = "Scratch measurement")
  scratch$setValues(xValues = c(0, 1, 3), yValues = c(0, 6, 2))
  addObservedDataSource(project, entry = scratch)
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "Laskin IV.pkml")
  )

  laskin <- project$definitions$observedDataSources[["laskin_iv"]]
  laskin$file <- "sub/Laskin IV.pkml"
  aciclovir <- project$definitions$observedDataSources[[
    "aciclovir_timevaluesdata"
  ]]
  aciclovir$sheets <- list("Laskin 1982.Group A", "Laskin 1982.Group B")
  expect_no_warning({
    addObservedDataSource(project, entry = laskin, overwrite = TRUE)
    addObservedDataSource(project, entry = aciclovir, overwrite = TRUE)
  })

  expect_identical(
    lapply(
      .unwrapDefinitionList(project$definitions$observedDataSources),
      unclass
    ),
    list(
      aciclovir_timevaluesdata = list(
        id = "aciclovir_timevaluesdata",
        type = "excel",
        file = "Aciclovir_TimeValuesData.xlsx",
        importerConfiguration = "esqlabs_dataImporter_configuration.xml",
        sheets = list("Laskin 1982.Group A", "Laskin 1982.Group B")
      ),
      scratch_measurement = list(
        id = "scratch_measurement",
        type = "pkml",
        file = "scratch_measurement.pkml"
      ),
      laskin_iv = list(
        id = "laskin_iv",
        type = "pkml",
        file = "sub/Laskin IV.pkml"
      )
    )
  )
})

test_that("addObservedDataSource rejects an id that is not a single non-empty string", {
  project <- testProject()
  # An id names the source's definition file and is its remove handle, so a
  # blank, NA, or non-string one is a mistake to report, not a value to quietly
  # ignore in favor of the file name.
  laskin <- list(type = "pkml", file = "laskin_iv.pkml")
  scratch <- ospsuite::DataSet$new(name = "Scratch measurement")
  expect_snapshot(error = TRUE, {
    addObservedDataSource(project, laskin, id = "")
    addObservedDataSource(project, laskin, id = NA_character_)
    addObservedDataSource(project, laskin, id = 2024)
    addObservedDataSource(project, laskin, id = c("laskin_iv", "laskin_po"))
    addObservedDataSource(project, scratch, id = "")
    addObservedDataSource(project, scratch, id = NA_character_)
    addObservedDataSource(project, scratch, id = 2024)
    addObservedDataSource(project, scratch, id = c("laskin_iv", "laskin_po"))
    addObservedDataSource(
      project,
      entry = list(id = 2024, type = "pkml", file = "a.pkml")
    )
  })
  expect_length(project$definitions$observedDataSources, 1L)
})

test_that("addObservedDataSource aborts when a source has nothing to take an id from", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, entry = list(type = "pkml", file = 2024))
  )
  expect_length(project$definitions$observedDataSources, 1L)
})

test_that("a config entry with overwrite replaces a pending DataSet", {
  project <- testProject()
  state <- .projectSeam(project)
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")

  addObservedDataSource(
    project,
    list(type = "pkml", file = "trial_rerun.pkml"),
    id = "trial",
    overwrite = TRUE
  )

  expect_identical(
    unclass(project$definitions$observedDataSources[["trial"]]),
    list(id = "trial", type = "pkml", file = "trial_rerun.pkml")
  )
  expect_length(state$.pendingObservedData, 0L)
})


# Neither PKML file exists: the clash is found without reading.
test_that("a DataSet clashes with the id of another source", {
  project <- testProject()
  addObservedDataSource(
    project,
    entry = list(id = "cohort_b", type = "pkml", file = "cohort_b_export.pkml")
  )

  expect_snapshot(error = TRUE, {
    addObservedDataSource(
      project,
      entry = ospsuite::DataSet$new(name = "Cohort B")
    )
    addObservedDataSource(
      project,
      entry = ospsuite::DataSet$new(name = "cohort b")
    )
  })
})

test_that("removeObservedDataSource warns and skips a not-found id in the batch", {
  project <- testProject()
  addObservedDataSource(project, entry = list(type = "pkml", file = "one.pkml"))
  before <- length(project$definitions$observedDataSources)
  expect_snapshot(removeObservedDataSource(project, c("one", "ghost")))
  expect_length(project$definitions$observedDataSources, before - 1L)
})

# Removing a source used by a PI task ----

# A dataCombined or a PI output mapping names a DataSet, not the source that
# provides it. To find who still uses a removed source, the removal learns the
# source's DataSet names (see also the dataCombined tests below).

# A small measured plasma profile, named as a DataCombined or PI mapping would
# reference it.
plasmaDataSet <- function(name) {
  dataSet <- ospsuite::DataSet$new(name = name)
  dataSet$setValues(xValues = c(0.5, 1, 2), yValues = c(8.1, 5.4, 2.3))
  dataSet
}

# Write the DataSet `name` to `<name>.pkml` in the data folder and declare it as
# a pkml source, whose id comes from that file name (`"Aciclovir plasma"` gives
# `aciclovir_plasma`).
addPkmlSource <- function(project, name) {
  ospsuite::saveDataSetToPKML(
    plasmaDataSet(name),
    file.path(project$paths$dataFolder, paste0(name, ".pkml"))
  )
  addObservedDataSource(
    project,
    list(type = "pkml", file = paste0(name, ".pkml"))
  )
  invisible(project)
}

# Whether a PI output mapping of `project` uses observed data. Without one the
# reference check returns before reading the removed source, so a test that
# relies on that read would pass without exercising it.
usesObservedDataInPI <- function(project) {
  refs <- .dataSetReferences(
    project$definitions$parameterIdentification,
    "outputMappings",
    "observedDataId"
  )
  length(refs) > 0L
}

test_that("removeObservedDataSource warns about the DataCombined and PI task using a removed Excel source", {
  # The example project plots and fits the only DataSet of its Excel source.
  project <- exampleProject()
  expect_snapshot(removeObservedDataSource(project, "aciclovir_timevaluesdata"))
  expect_length(project$definitions$observedDataSources, 0L)
})

test_that("removeObservedDataSource names only the DataSets of a removed source that are still used", {
  # Listing the workbook's second sheet gives the Excel source a second DataSet,
  # which nothing uses: the test project's PI task fits only the first.
  project <- testProject()
  addObservedDataSource(
    project,
    list(
      type = "excel",
      file = "Aciclovir_TimeValuesData.xlsx",
      importerConfiguration = "esqlabs_dataImporter_configuration.xml",
      sheets = list("Laskin 1982.Group A", "<Study Id 1>")
    ),
    overwrite = TRUE
  )
  expect_length(getObservedDataNames(project), 2L)
  expect_snapshot(removeObservedDataSource(project, "aciclovir_timevaluesdata"))
})

test_that("removeObservedDataSource warns about a PI task fitting an unsaved DataSet", {
  project <- testProject()
  plasma <- plasmaDataSet("Aciclovir plasma")
  suppressMessages(addObservedDataSource(project, plasma))
  addPIOutputMapping(
    project,
    task = "aciclovirsimple",
    outputPath = "aciclovir_pvb",
    observedData = "Aciclovir plasma",
    scenarios = "testscenario"
  )
  expect_snapshot(removeObservedDataSource(project, "aciclovir_plasma"))
  expect_false("Aciclovir plasma" %in% getObservedDataNames(project))
})

test_that("removeObservedDataSource does not warn when nothing uses the removed source", {
  # The test project's PI task fits another DataSet, so the removal reads the
  # PKML file and finds its DataSet unused.
  project <- testProject()
  expect_true(usesObservedDataInPI(project))
  addPkmlSource(project, "Aciclovir plasma")
  expect_no_warning(removeObservedDataSource(project, "aciclovir_plasma"))
  expect_false(
    "aciclovir_plasma" %in% names(project$definitions$observedDataSources)
  )
})

test_that("removeObservedDataSource says it could not check a source whose file is missing", {
  # The test project's PI task fits observed data, so the removal tries to read
  # the file it can no longer find, removes the source anyway and says its uses
  # were not checked.
  project <- testProject()
  expect_true(usesObservedDataInPI(project))
  addPkmlSource(project, "Aciclovir plasma")
  expect_true(
    file.remove(file.path(project$paths$dataFolder, "Aciclovir plasma.pkml"))
  )
  expect_snapshot(removeObservedDataSource(project, "aciclovir_plasma"))
  expect_false(
    "aciclovir_plasma" %in% names(project$definitions$observedDataSources)
  )
})

test_that("removeObservedDataSource reports each removed source of a batch in the order given", {
  # The first PKML source feeds a DataCombined, the Excel source the test
  # project's PI task, and the second PKML source has lost its file, so it is
  # removed without a check and a message says so.
  project <- testProject()
  addPkmlSource(project, "Aciclovir plasma")
  addDataCombined(
    project,
    id = "aciclovir_plasma",
    observed = list(list(label = "Plasma", dataSet = "Aciclovir plasma"))
  )
  addPkmlSource(project, "Aciclovir urine")
  expect_true(
    file.remove(file.path(project$paths$dataFolder, "Aciclovir urine.pkml"))
  )
  ids <- c("aciclovir_plasma", "aciclovir_timevaluesdata", "aciclovir_urine")
  expect_snapshot(removeObservedDataSource(project, ids))
  expect_length(project$definitions$observedDataSources, 0L)
})

test_that("the removeObservedDataSource warnings agree in number with the DataSets they name", {
  # Every fixture source provides a single DataSet, so the plural wording is
  # checked on the catalog entries directly.
  expect_snapshot({
    cli::cli_warn(messages$observedDataRemovedUsedByDataCombined(
      "cohorts.xlsx",
      c("Cohort A", "Cohort B"),
      c("dc_a", "dc_b")
    ))
    cli::cli_warn(messages$observedDataRemovedUsedByPITasks(
      "cohorts.xlsx",
      c("Cohort A", "Cohort B"),
      c("fit_a", "fit_b")
    ))
  })
})

test_that("removeObservedDataSource canonicalizes the id it is given", {
  project <- testProject()
  state <- .projectSeam(project)
  addObservedDataSource(
    project,
    entry = ospsuite::DataSet$new(name = "Scratch measurement")
  )

  expect_snapshot(removeObservedDataSource(project, "Scratch measurement"))
  expect_identical(
    names(project$definitions$observedDataSources),
    "aciclovir_timevaluesdata"
  )
  expect_length(state$.pendingObservedData, 0L)
})

# Removing a source referenced by a dataCombined ----

# A dataCombined refers to a data set by its name, so the removal learns the
# names of the removed source's data sets: from the DataSet held in the session,
# or by reading the source's file.

# Add a DataSet named "MyObs" under the id "pilot", and a dataCombined "dc1"
# that refers to the data set `dataSet`.
.addPilotWithReference <- function(project, dataSet = "MyObs") {
  ds <- ospsuite::DataSet$new(name = "MyObs")
  ds$setValues(xValues = c(0, 1, 2), yValues = c(10, 20, 30))
  addObservedDataSource(project, ds, id = "pilot")
  addDataCombined(
    project,
    id = "dc1",
    observed = list(list(label = "Pilot", dataSet = dataSet))
  )
  ds
}

test_that("removing a saved DataSet source warns about a dataCombined that names it", {
  project <- testProject()
  .addPilotWithReference(project)
  suppressMessages(saveProject(project))
  reloaded <- suppressWarnings(loadProject(project$info$projectFilePath))

  expect_snapshot(removeObservedDataSource(reloaded, "pilot"))
})

test_that("a dataCombined naming the source id instead of a data set gives no warning", {
  project <- testProject()
  .addPilotWithReference(project, dataSet = "pilot")

  expect_no_warning(removeObservedDataSource(project, "pilot"))
  expect_identical(
    names(project$definitions$observedDataSources),
    "aciclovir_timevaluesdata"
  )
})

test_that("only the source holding the named data set warns on removal", {
  project <- testProject()
  # A PKML file source filed as `cohort_b` whose data set has another name.
  lab <- ospsuite::DataSet$new(name = "Cohort B lab")
  lab$setValues(xValues = c(0, 1), yValues = c(1, 2))
  ospsuite::saveDataSetToPKML(
    lab,
    file.path(project$paths$dataFolder, "cohort_b.pkml")
  )
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b.pkml")
  )
  session <- ospsuite::DataSet$new(name = "Cohort B")
  session$setValues(xValues = c(0, 1), yValues = c(3, 4))
  addObservedDataSource(project, session, id = "lab")
  addDataCombined(
    project,
    id = "cohort_b_plot",
    observed = list(list(label = "Cohort B", dataSet = "Cohort B"))
  )

  expect_no_warning(removeObservedDataSource(project, "cohort_b"))
  expect_snapshot(removeObservedDataSource(project, "lab"))
})

test_that("removing an Excel source warns once about every dataCombined naming its data sets", {
  project <- testProject()
  for (dc in c("laskin_iv", "laskin_iv_log")) {
    addDataCombined(
      project,
      id = dc,
      observed = list(list(label = "Laskin", dataSet = testObservedDataId))
    )
  }
  addDataCombined(
    project,
    id = "pilot_only",
    observed = list(list(label = "Pilot", dataSet = "MyObs"))
  )

  expect_snapshot(removeObservedDataSource(project, "aciclovir_timevaluesdata"))
})

test_that("a source that cannot be read is removed with a message that its uses were not checked", {
  project <- testProject()
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b.pkml")
  )
  addDataCombined(
    project,
    id = "cohort_b_plot",
    observed = list(list(label = "Cohort B", dataSet = "Cohort B"))
  )

  expect_snapshot(removeObservedDataSource(project, "cohort_b"))
  expect_identical(
    names(project$definitions$observedDataSources),
    "aciclovir_timevaluesdata"
  )
})

test_that("a removal reads no source when no dataCombined or PI task names a data set", {
  # A new project has no dataCombined and no PI task.
  project <- localEmptyProject()
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b.pkml")
  )
  reads <- 0L
  local_mocked_bindings(
    .loadObservedPkml = function(entry, dataFolder, ...) {
      reads <<- reads + 1L
      list()
    }
  )

  expect_no_warning(removeObservedDataSource(project, "cohort_b"))
  expect_identical(reads, 0L)
})

test_that("a DataSet renamed after the add is matched by the name it was added with", {
  project <- testProject()
  ds <- .addPilotWithReference(project)
  ds$name <- "Renamed"

  expect_snapshot(removeObservedDataSource(project, "pilot"))
})

test_that("removing two referenced sources in one call warns once per source", {
  project <- testProject()
  .addPilotWithReference(project)
  main <- ospsuite::DataSet$new(name = "Main study")
  main$setValues(xValues = c(0, 1), yValues = c(5, 6))
  addObservedDataSource(project, main, id = "main")
  addDataCombined(
    project,
    id = "dc2",
    observed = list(list(label = "Main", dataSet = "Main study"))
  )

  expect_snapshot(removeObservedDataSource(project, c("pilot", "main")))
})

# Stored ids ----

# The records added in a session are checked in the id-precedence test above.
test_that("a loaded observed-data source stores its id first and the section is keyed by it", {
  project <- testProject()

  expect_identical(
    lapply(
      .unwrapDefinitionList(project$definitions$observedDataSources),
      unclass
    ),
    list(
      "aciclovir_timevaluesdata" = list(
        id = "aciclovir_timevaluesdata",
        type = "excel",
        file = "Aciclovir_TimeValuesData.xlsx",
        importerConfiguration = "esqlabs_dataImporter_configuration.xml",
        sheets = list("Laskin 1982.Group A")
      )
    )
  )
})

test_that("saveProject writes the id first into every observed-data definition file", {
  project <- testProject()
  dir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "observed-data-sources"
  )
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "sub/Cohort B.pkml")
  )

  saveProject(project)

  files <- sort(list.files(dir))
  expect_identical(files, c("aciclovir_timevaluesdata.json", "cohort_b.json"))
  expect_identical(
    lapply(file.path(dir, files), jsonlite::read_json),
    list(
      list(
        id = "aciclovir_timevaluesdata",
        type = "excel",
        file = "Aciclovir_TimeValuesData.xlsx",
        importerConfiguration = "esqlabs_dataImporter_configuration.xml",
        sheets = list("Laskin 1982.Group A")
      ),
      list(id = "cohort_b", type = "pkml", file = "sub/Cohort B.pkml")
    )
  )
})

test_that("an observed-data record without an id in a project file aborts the load", {
  for (record in list(
    list(type = "pkml", file = "cohort_b.pkml"),
    list(
      type = "excel",
      file = "Aciclovir_TimeValuesData.xlsx",
      importerConfiguration = "esqlabs_dataImporter_configuration.xml"
    )
  )) {
    tmp <- withr::local_tempfile(fileext = ".json")
    jsonlite::write_json(
      list(
        schemaVersion = "2.0",
        filePaths = list(dataFolder = "."),
        outputPaths = structure(list(), names = character(0)),
        scenarios = list(),
        observedDataSources = list(record)
      ),
      tmp,
      auto_unbox = TRUE,
      null = "null"
    )

    expect_snapshot(loadProject(tmp), error = TRUE)
  }
})

test_that("two observed-data records with one id in a project file abort the load", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "."),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(
        list(id = "laskin_iv", type = "pkml", file = "laskin_iv.pkml"),
        list(id = "laskin_iv", type = "pkml", file = "laskin_iv_rerun.pkml"),
        list(id = "laskin_po", type = "pkml", file = "laskin_po.pkml")
      )
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )

  expect_snapshot(loadProject(tmp), error = TRUE)
})

test_that("an inline project file stores observed data as an array of records with ids", {
  project <- testProject()
  addObservedDataSource(
    project,
    entry = ospsuite::DataSet$new(name = "Scratch measurement")
  )

  path <- file.path(withr::local_tempdir(), "Project.json")
  .saveProjectJson(project, path)
  written <- jsonlite::read_json(path)

  # An array: no names, each record carrying its own `id`.
  expect_identical(
    written$observedDataSources,
    list(
      list(
        id = "aciclovir_timevaluesdata",
        type = "excel",
        file = "Aciclovir_TimeValuesData.xlsx",
        importerConfiguration = "esqlabs_dataImporter_configuration.xml",
        sheets = list("Laskin 1982.Group A")
      ),
      list(
        id = "scratch_measurement",
        type = "pkml",
        file = "scratch_measurement.pkml"
      )
    )
  )
})

test_that("a DataSet saved again under its id rewrites its own PKML file", {
  project <- testProject()
  pkmlPath <- file.path(project$paths$dataFolder, "scratch_measurement.pkml")
  first <- ospsuite::DataSet$new(name = "Scratch measurement")
  first$setValues(xValues = c(0, 1, 3), yValues = c(0, 6, 2))
  addObservedDataSource(project, entry = first)
  saveProject(project)

  # Replaced in the same session, twice before the save, and again after a
  # reload.
  second <- ospsuite::DataSet$new(name = "Scratch measurement")
  second$setValues(xValues = c(0, 1, 3), yValues = c(0, 9, 9))
  addObservedDataSource(project, second, overwrite = TRUE)
  second$setValues(xValues = c(0, 1, 3), yValues = c(0, 7, 3))
  addObservedDataSource(project, second, overwrite = TRUE)
  expect_no_error(saveProject(project))
  expect_equal(
    ospsuite::loadDataSetFromPKML(pkmlPath)$yValues,
    c(0, 7, 3),
    tolerance = 1e-6
  )

  reloaded <- loadProject(project$info$projectFilePath)
  third <- ospsuite::DataSet$new(name = "Scratch measurement")
  third$setValues(xValues = c(0, 1, 3), yValues = c(0, 8, 4))
  addObservedDataSource(reloaded, third, overwrite = TRUE)
  expect_no_error(saveProject(reloaded))
  expect_equal(
    ospsuite::loadDataSetFromPKML(pkmlPath)$yValues,
    c(0, 8, 4),
    tolerance = 1e-6
  )
})

test_that("a DataSet replacing an unsaved DataSet is saved with the new data", {
  project <- testProject()
  first <- ospsuite::DataSet$new(name = "Trial A")
  first$setValues(xValues = c(0, 1, 2), yValues = c(0, 4, 2))
  addObservedDataSource(project, first, id = "trial")
  corrected <- ospsuite::DataSet$new(name = "Trial A")
  corrected$setValues(xValues = c(0, 1, 2), yValues = c(0, 4.5, 2.5))
  addObservedDataSource(project, corrected, id = "trial", overwrite = TRUE)

  expect_no_error(saveProject(project))
  expect_equal(
    ospsuite::loadDataSetFromPKML(
      file.path(project$paths$dataFolder, "trial.pkml")
    )$yValues,
    c(0, 4.5, 2.5),
    tolerance = 1e-6
  )
})

# A DataSet never overwrites a file the project does not read ----

# Saving a DataSet writes `<id>.pkml` into the data folder, so a file of that
# name that no source of the project reads refuses the add: one exported by
# hand, and one whose name differs only in case, which Windows and macOS would
# overwrite.
test_that("a DataSet is refused when the data folder holds its file unread", {
  project <- testProject()
  state <- .projectSeam(project)
  dataFolder <- project$paths$dataFolder
  exported <- ospsuite::DataSet$new(name = "Cohort B")
  exported$setValues(xValues = c(0, 1, 2), yValues = c(0, 5, 3))
  ospsuite::saveDataSetToPKML(exported, file.path(dataFolder, "cohort_b.pkml"))
  leftover <- ospsuite::DataSet$new(name = "Old export")
  leftover$setValues(xValues = c(0, 1), yValues = c(1, 2))
  ospsuite::saveDataSetToPKML(leftover, file.path(dataFolder, "Cohort_C.pkml"))
  sourcesBefore <- project$definitions$observedDataSources

  scratch <- ospsuite::DataSet$new(name = "Cohort B")
  scratch$setValues(xValues = c(0, 1), yValues = c(0, 99))
  cohortC <- ospsuite::DataSet$new(name = "Cohort C")
  cohortC$setValues(xValues = c(0, 1), yValues = c(0, 7))
  expect_snapshot(error = TRUE, {
    addObservedDataSource(project, scratch)
    addObservedDataSource(project, cohortC)
  })

  expect_identical(project$definitions$observedDataSources, sourcesBefore)
  expect_length(state$.pendingObservedData, 0L)
})

# Another project reading the shared data folder declares its sources in its
# own files, which this project cannot see.
test_that("a DataSet is refused when another project's file is in a shared data folder", {
  otherProject <- testProject()
  trial <- ospsuite::DataSet$new(name = "Phase 1 trial")
  trial$setValues(xValues = c(0, 1, 2), yValues = c(0, 8.4, 4.2))
  addObservedDataSource(otherProject, trial)
  saveProject(otherProject)
  withr::local_envvar(SHARED_DATA = otherProject$paths$dataFolder)
  project <- testProject()
  project$paths$dataFolder <- "${SHARED_DATA}"
  rerun <- ospsuite::DataSet$new(name = "Phase 1 trial")
  rerun$setValues(xValues = c(0, 1, 2), yValues = c(0, 9.9, 5))

  expect_snapshot(error = TRUE, addObservedDataSource(project, rerun))
  expect_equal(
    ospsuite::loadDataSetFromPKML(
      file.path(otherProject$paths$dataFolder, "phase_1_trial.pkml")
    )$yValues,
    c(0, 8.4, 4.2),
    tolerance = 1e-6
  )
})

test_that("a removed DataSet source cannot be added again while its file is there", {
  project <- testProject()
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")
  saveProject(project)
  removeObservedDataSource(project, "trial")
  replacement <- ospsuite::DataSet$new(name = "Trial A")
  replacement$setValues(xValues = c(0, 1), yValues = c(3, 4))

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, replacement, id = "trial")
  )

  # Also once the removal is saved and the project loaded again.
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_error(
    addObservedDataSource(reloaded, replacement, id = "trial"),
    "no observed-data source of the project reads"
  )
  expect_false("trial" %in% names(reloaded$definitions$observedDataSources))
})

test_that("a refused DataSet overwrite leaves the unsaved DataSet in place", {
  project <- testProject()
  state <- .projectSeam(project)
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")
  # A file of that name is put in the data folder after the add.
  exported <- ospsuite::DataSet$new(name = "Trial A export")
  exported$setValues(xValues = c(0, 1), yValues = c(7, 8))
  ospsuite::saveDataSetToPKML(
    exported,
    file.path(project$paths$dataFolder, "trial.pkml")
  )
  sourcesBefore <- project$definitions$observedDataSources
  pendingBefore <- state$.pendingObservedData
  corrected <- ospsuite::DataSet$new(name = "Trial A")
  corrected$setValues(xValues = c(0, 1), yValues = c(5, 6))

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, corrected, id = "trial", overwrite = TRUE)
  )
  expect_identical(project$definitions$observedDataSources, sourcesBefore)
  expect_identical(state$.pendingObservedData, pendingBefore)
  expect_equal(
    loadObservedData(project, "trial")[["Trial A"]]$yValues,
    c(1, 2),
    tolerance = 1e-6
  )
})

# On Windows and macOS `Trial.pkml` is the file the source reads, so the
# message says to rename it rather than that no source reads it.
test_that("a DataSet is refused when the file of the source it replaces differs in case", {
  project <- testProject()
  exported <- ospsuite::DataSet$new(name = "Trial A")
  exported$setValues(xValues = c(0, 1), yValues = c(1, 2))
  ospsuite::saveDataSetToPKML(
    exported,
    file.path(project$paths$dataFolder, "Trial.pkml")
  )
  addObservedDataSource(
    project,
    list(type = "pkml", file = "trial.pkml"),
    id = "trial"
  )
  corrected <- ospsuite::DataSet$new(name = "Trial A")
  corrected$setValues(xValues = c(0, 1), yValues = c(5, 6))

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, corrected, id = "trial", overwrite = TRUE)
  )
})

# A DataSet replacing a saved source may overwrite that source's file, not a
# file of the same name in another data folder.
test_that("saveProject refuses a DataSet whose data folder changed to one holding its file", {
  project <- testProject()
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")
  saveProject(project)
  trial$setValues(xValues = c(0, 1), yValues = c(5, 6))
  addObservedDataSource(project, trial, id = "trial", overwrite = TRUE)
  sharedFolder <- withr::local_tempdir()
  other <- ospsuite::DataSet$new(name = "Trial A, other project")
  other$setValues(xValues = c(0, 1), yValues = c(7, 8))
  ospsuite::saveDataSetToPKML(other, file.path(sharedFolder, "trial.pkml"))
  withr::local_envvar(SHARED_DATA = sharedFolder)
  project$paths$dataFolder <- "${SHARED_DATA}"

  expect_snapshot(error = TRUE, saveProject(project))
  expect_equal(
    ospsuite::loadDataSetFromPKML(file.path(
      sharedFolder,
      "trial.pkml"
    ))$yValues,
    c(7, 8),
    tolerance = 1e-6
  )
})

# The data folder can change between the add and the save, so the save checks
# again before it writes anything.
test_that("saveProject writes nothing when a DataSet's file appears after the add", {
  project <- testProject()
  state <- .projectSeam(project)
  dataFolder <- project$paths$dataFolder
  definitionsFolder <- file.path(project$info$projectDirPath, "definitions")
  definitionsBefore <- tools::md5sum(
    list.files(definitionsFolder, recursive = TRUE, full.names = TRUE)
  )
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")
  exported <- ospsuite::DataSet$new(name = "Trial A export")
  exported$setValues(xValues = c(0, 1), yValues = c(7, 8))
  exportedPath <- file.path(dataFolder, "Trial.pkml")
  ospsuite::saveDataSetToPKML(exported, exportedPath)
  exportedChecksum <- tools::md5sum(exportedPath)
  dataFilesBefore <- list.files(dataFolder, all.files = TRUE, recursive = TRUE)

  expect_snapshot(error = TRUE, saveProject(project))

  expect_identical(tools::md5sum(exportedPath), exportedChecksum)
  expect_identical(
    list.files(dataFolder, all.files = TRUE, recursive = TRUE),
    dataFilesBefore
  )
  expect_identical(
    tools::md5sum(
      list.files(definitionsFolder, recursive = TRUE, full.names = TRUE)
    ),
    definitionsBefore
  )
  expect_named(state$.pendingObservedData, "trial")
})

# Replacing a DataSet source must not leave two sources providing the new name,
# or another source's PKML file overwritten.
test_that("a DataSet overwrite is refused when another source provides its name", {
  project <- testProject()
  state <- .projectSeam(project)
  upper <- ospsuite::DataSet$new(name = "Cohort B")
  upper$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, entry = upper)
  # A PKML source holding a data set named "cohort b", known once loaded.
  exported <- ospsuite::DataSet$new(name = "cohort b")
  exported$setValues(xValues = c(0, 1), yValues = c(5, 6))
  ospsuite::saveDataSetToPKML(
    exported,
    file.path(project$paths$dataFolder, "cohort_b_export.pkml")
  )
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b_export.pkml")
  )
  getObservedDataNames(project)
  lower <- ospsuite::DataSet$new(name = "cohort b")
  lower$setValues(xValues = c(0, 1), yValues = c(3, 4))

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, entry = lower, overwrite = TRUE)
  )
  expect_identical(
    names(project$definitions$observedDataSources),
    c("aciclovir_timevaluesdata", "cohort_b", "cohort_b_export")
  )
  expect_named(state$.pendingObservedData, "cohort_b")
})

test_that("a DataSet overwrite replaces the session DataSet and its name", {
  project <- testProject()
  state <- .projectSeam(project)
  upper <- ospsuite::DataSet$new(name = "Cohort B")
  upper$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, entry = upper)
  getObservedDataNames(project)
  corrected <- ospsuite::DataSet$new(name = "Cohort B, corrected")
  corrected$setValues(xValues = c(0, 1), yValues = c(3, 4))

  addObservedDataSource(project, corrected, id = "cohort_b", overwrite = TRUE)

  expect_named(state$.pendingObservedData, "cohort_b")
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Cohort B, corrected")
  )
})

test_that("a DataSet renamed after the add keeps the name it was added with", {
  project <- testProject()
  plasma <- ospsuite::DataSet$new(name = "Plasma cohort A")
  plasma$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, plasma, id = "plasma")
  plasma$name <- "Plasma cohort A, corrected"

  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Plasma cohort A")
  )
  expect_error(
    addObservedDataSource(
      project,
      ospsuite::DataSet$new(name = "Plasma cohort A"),
      id = "plasma_rerun"
    ),
    "already provides a data set named"
  )
  expect_no_error(addObservedDataSource(
    project,
    plasma,
    id = "plasma_corrected"
  ))
})

test_that("a DataSet overwrite is refused when another pending DataSet has its name", {
  project <- testProject()
  state <- .projectSeam(project)
  cohortA <- ospsuite::DataSet$new(name = "Cohort A")
  cohortA$setValues(xValues = c(0, 1), yValues = c(1, 2))
  cohortB <- ospsuite::DataSet$new(name = "Cohort B")
  cohortB$setValues(xValues = c(0, 1), yValues = c(3, 4))
  addObservedDataSource(project, cohortA, id = "cohort_a")
  addObservedDataSource(project, cohortB, id = "cohort_b")
  getObservedDataNames(project)
  rerun <- ospsuite::DataSet$new(name = "Cohort B")
  rerun$setValues(xValues = c(0, 1), yValues = c(5, 6))

  expect_error(
    addObservedDataSource(project, rerun, id = "cohort_a", overwrite = TRUE),
    "already provides a data set named"
  )
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Cohort A", "Cohort B")
  )
})

test_that("a DataSet overwrite is refused when another source reads its PKML file", {
  project <- testProject()
  state <- .projectSeam(project)
  upper <- ospsuite::DataSet$new(name = "Cohort B")
  upper$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, entry = upper)
  # Once saved, the DataSet's file can be declared by another source too.
  suppressMessages(saveProject(project))
  addObservedDataSource(
    project,
    entry = list(id = "cohort_b_lab", type = "pkml", file = "Cohort_B.pkml")
  )
  lower <- ospsuite::DataSet$new(name = "cohort b")
  lower$setValues(xValues = c(0, 1), yValues = c(3, 4))

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, entry = lower, overwrite = TRUE)
  )
  expect_identical(
    names(project$definitions$observedDataSources),
    c("aciclovir_timevaluesdata", "cohort_b", "cohort_b_lab")
  )
  expect_length(state$.pendingObservedData, 0L)
})

# A DataSet replaces a source of any kind ----

# With `overwrite = TRUE`, a DataSet replaces the source with its id whatever
# that source reads. The replaced source's file stays in the data folder, as
# after `removeObservedDataSource()`.

test_that("a DataSet with overwrite replaces an Excel source and keeps its workbook", {
  # The example project plots and fits the only data set of its Excel source.
  # The replacement drops that data set without a message, and
  # `validateProject()` reports the PI task that still fits it.
  project <- exampleProject()
  sourceId <- "aciclovir_timevaluesdata"
  workbook <- file.path(
    project$paths$dataFolder,
    "Aciclovir_TimeValuesData.xlsx"
  )
  workbookChecksum <- tools::md5sum(workbook)
  pkmlPath <- file.path(project$paths$dataFolder, paste0(sourceId, ".pkml"))
  remeasured <- ospsuite::DataSet$new(name = "Aciclovir plasma remeasured")
  remeasured$setValues(
    xValues = c(0.5, 1, 2, 4),
    yValues = c(9.2, 6.1, 3.4, 1.2)
  )

  expect_silent(
    addObservedDataSource(project, remeasured, id = sourceId, overwrite = TRUE)
  )

  expect_identical(
    lapply(project$definitions$observedDataSources, unclass),
    list(
      aciclovir_timevaluesdata = list(
        id = "aciclovir_timevaluesdata",
        type = "pkml",
        file = "aciclovir_timevaluesdata.pkml"
      )
    )
  )
  expect_identical(getObservedDataNames(project), "Aciclovir plasma remeasured")
  loaded <- loadObservedData(project, sources = sourceId)
  expect_equal(
    lapply(loaded, \(dataSet) list(x = dataSet$xValues, y = dataSet$yValues)),
    list(
      "Aciclovir plasma remeasured" = list(
        x = c(0.5, 1, 2, 4),
        y = c(9.2, 6.1, 3.4, 1.2)
      )
    ),
    tolerance = 1e-6
  )
  expect_identical(
    vapply(
      validateProject(project)$crossReferences$critical_errors,
      \(e) e$message,
      character(1)
    ),
    paste0(
      "PI task 'aciclovirsimple', outputMapping 'pvb' references undefined ",
      "observed data '",
      testObservedDataId,
      "'"
    )
  )

  saveProject(project)
  expect_identical(tools::md5sum(workbook), workbookChecksum)
  saved <- ospsuite::loadDataSetFromPKML(pkmlPath)
  expect_equal(
    list(name = saved$name, x = saved$xValues, y = saved$yValues),
    list(
      name = "Aciclovir plasma remeasured",
      x = c(0.5, 1, 2, 4),
      y = c(9.2, 6.1, 3.4, 1.2)
    ),
    tolerance = 1e-6
  )
})

# The replaced source goes as a whole, so the names of its data sets are free.
test_that("a DataSet may take the name of a data set of the source it replaces", {
  project <- testProject()
  remeasured <- ospsuite::DataSet$new(name = testObservedDataId)
  remeasured$setValues(xValues = c(0.5, 1, 2), yValues = c(9.2, 6.1, 3.4))

  addObservedDataSource(
    project,
    remeasured,
    id = "aciclovir_timevaluesdata",
    overwrite = TRUE
  )

  expect_equal(
    lapply(loadObservedData(project), \(dataSet) dataSet$yValues),
    stats::setNames(list(c(9.2, 6.1, 3.4)), testObservedDataId),
    tolerance = 1e-6
  )
})

test_that("a DataSet with overwrite replaces a pkml source reading another file", {
  project <- testProject()
  exportPath <- file.path(project$paths$dataFolder, "cohort_b_export.pkml")
  exported <- ospsuite::DataSet$new(name = "Cohort B export")
  exported$setValues(xValues = c(0, 1, 2), yValues = c(0, 5.2, 3.1))
  ospsuite::saveDataSetToPKML(exported, exportPath)
  addObservedDataSource(
    project,
    list(type = "pkml", file = "cohort_b_export.pkml"),
    id = "cohort_b"
  )
  corrected <- ospsuite::DataSet$new(name = "Cohort B")
  corrected$setValues(xValues = c(0, 1, 2), yValues = c(0, 5.6, 3.3))

  addObservedDataSource(project, corrected, id = "cohort_b", overwrite = TRUE)

  expect_identical(
    unclass(project$definitions$observedDataSources[["cohort_b"]]),
    list(id = "cohort_b", type = "pkml", file = "cohort_b.pkml")
  )
  expect_equal(
    lapply(loadObservedData(project, sources = "cohort_b"), \(d) d$yValues),
    list("Cohort B" = c(0, 5.6, 3.3)),
    tolerance = 1e-6
  )

  saveProject(project)
  # The file the replaced source read is left as it was.
  expect_equal(
    ospsuite::loadDataSetFromPKML(exportPath)$yValues,
    c(0, 5.2, 3.1),
    tolerance = 1e-6
  )
  expect_equal(
    ospsuite::loadDataSetFromPKML(
      file.path(project$paths$dataFolder, "cohort_b.pkml")
    )$yValues,
    c(0, 5.6, 3.3),
    tolerance = 1e-6
  )
})

test_that("a DataSet replacing an Excel source is refused while the data folder holds its file", {
  # The Excel source reads its workbook, not `<id>.pkml`, so that file is one
  # no source of the project reads.
  project <- testProject()
  sourceId <- "aciclovir_timevaluesdata"
  handExport <- ospsuite::DataSet$new(name = "Aciclovir hand export")
  handExport$setValues(xValues = c(0, 1), yValues = c(4, 2))
  ospsuite::saveDataSetToPKML(
    handExport,
    file.path(project$paths$dataFolder, paste0(sourceId, ".pkml"))
  )
  sourcesBefore <- project$definitions$observedDataSources
  remeasured <- ospsuite::DataSet$new(name = "Aciclovir plasma remeasured")
  remeasured$setValues(xValues = c(0, 1), yValues = c(5, 3))

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, remeasured, id = sourceId, overwrite = TRUE)
  )
  expect_identical(project$definitions$observedDataSources, sourcesBefore)
})

test_that("a DataSet replaces a pkml source whose file differs only in case", {
  # The source reads `Trial.pkml`, which is not in the data folder, so saving
  # `trial.pkml` overwrites nothing.
  project <- testProject()
  addObservedDataSource(
    project,
    list(type = "pkml", file = "Trial.pkml"),
    id = "trial"
  )
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))

  addObservedDataSource(project, trial, id = "trial", overwrite = TRUE)

  expect_identical(
    unclass(project$definitions$observedDataSources[["trial"]]),
    list(id = "trial", type = "pkml", file = "trial.pkml")
  )
})

# On Windows and macOS saving `trial.pkml` would overwrite `Trial.pkml`, the
# file the replaced source reads, and keep its spelling, so the project would
# name a file that a case-sensitive system cannot find.
test_that("a DataSet is refused when the replaced source reads its file under another case", {
  project <- testProject()
  exported <- ospsuite::DataSet$new(name = "Trial A")
  exported$setValues(xValues = c(0, 1), yValues = c(1, 2))
  ospsuite::saveDataSetToPKML(
    exported,
    file.path(project$paths$dataFolder, "Trial.pkml")
  )
  addObservedDataSource(
    project,
    list(type = "pkml", file = "Trial.pkml"),
    id = "trial"
  )
  sourcesBefore <- project$definitions$observedDataSources
  corrected <- ospsuite::DataSet$new(name = "Trial A")
  corrected$setValues(xValues = c(0, 1), yValues = c(5, 6))

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, corrected, id = "trial", overwrite = TRUE)
  )
  expect_identical(project$definitions$observedDataSources, sourcesBefore)
})

# Where names differing in case are two files, the data folder can hold both
# the file the replaced source reads and `<id>.pkml`; the latter is read by no
# source, so the message is the one for a file no source reads, and it names
# only that file.
test_that("a DataSet is refused with the general message when its file is also there under its own name", {
  skip_on_os(c("windows", "mac"))
  project <- testProject()
  exported <- ospsuite::DataSet$new(name = "Trial A")
  exported$setValues(xValues = c(0, 1), yValues = c(1, 2))
  for (fileName in c("Trial.pkml", "trial.pkml")) {
    ospsuite::saveDataSetToPKML(
      exported,
      file.path(project$paths$dataFolder, fileName)
    )
  }
  addObservedDataSource(
    project,
    list(type = "pkml", file = "Trial.pkml"),
    id = "trial"
  )
  corrected <- ospsuite::DataSet$new(name = "Trial A")
  corrected$setValues(xValues = c(0, 1), yValues = c(5, 6))

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(project, corrected, id = "trial", overwrite = TRUE)
  )
})

# Print method ----

test_that("print.ObservedDataSource renders the source", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$observedDataSources[[1]]))
})

test_that("print.ObservedDataSource says an excel source without sheets loads all sheets", {
  project <- testProject()
  addObservedDataSource(
    project,
    list(
      type = "excel",
      file = "Aciclovir_TimeValuesData.xlsx",
      importerConfiguration = "esqlabs_dataImporter_configuration.xml"
    ),
    overwrite = TRUE
  )
  local_reproducible_output()
  expect_snapshot(print(project$definitions$observedDataSources[[1]]))
})

# Printing the section lists the ids the authoring functions take (#1281).

test_that("printing the observedDataSources section lists the source ids", {
  project <- testProject()
  addObservedDataSource(
    project,
    entry = ospsuite::DataSet$new(name = "simulated_plasma")
  )
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$observedDataSources))
})
