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

test_that("loadObservedData errors when an entry has invalid type", {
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
  expect_snapshot(error = TRUE, loadObservedData(project))
})

test_that("loadObservedData warns on orphan programmatic sentinels (no in-memory DataSet)", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "."),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(list(id = "x", type = "programmatic"))
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)
  # A reloaded project sees the sentinel entry but has no in-memory DataSet to
  # back it (DataSets do not survive a JSON round-trip). loadObservedData warns
  # that the source has no data and returns an empty result;
  # addObservedDataSource is the supported path for re-attaching the runtime DataSet.
  # The warning fires once per session, so it is caught once here and its text
  # is recorded below; the checks before the snapshot also run on CRAN, where
  # snapshots are skipped.
  warning <- expect_warning(
    result <- loadObservedData(project),
    "No data found for observed-data source"
  )
  expect_length(result, 0L)
  expect_snapshot(writeLines(conditionMessage(warning)))
})

test_that("loadObservedData gives one plural warning for several sources with no data", {
  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "."),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = list(
        list(id = "pilot", type = "programmatic"),
        list(id = "trial", type = "programmatic")
      )
    ),
    tmp,
    auto_unbox = TRUE,
    null = "null"
  )
  project <- loadProject(tmp)

  # The checks before the snapshot also run on CRAN, where snapshots are skipped.
  warnings <- capture_warnings(result <- loadObservedData(project))
  expect_length(warnings, 1L)
  expect_length(result, 0L)
  expect_snapshot(writeLines(warnings))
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

test_that("loadObservedData errors when source file is missing", {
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
  expect_error(loadObservedData(project), "Observed-data source file not found")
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
  expect_error(loadObservedData(project), "resolves outside the project folder")
})

test_that("loadObservedData loads pkml observed data", {
  tmpDir <- withr::local_tempdir()
  file.copy(
    testthat::test_path(
      "data",
      "TestProject",
      "Models",
      "Simulations",
      "Aciclovir.pkml"
    ),
    file.path(tmpDir, "Aciclovir.pkml")
  )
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

test_that("loadObservedData aborts on two session DataSets renamed to one name", {
  project <- testProject()
  plasma <- ospsuite::DataSet$new(name = "Plasma cohort A")
  plasma$setValues(xValues = c(0, 1), yValues = c(1, 2))
  urine <- ospsuite::DataSet$new(name = "Urine cohort A")
  urine$setValues(xValues = c(0, 1), yValues = c(3, 4))
  addObservedDataSource(project, entry = plasma)
  addObservedDataSource(project, entry = urine)
  urine$name <- "Plasma cohort A"

  expect_error(
    suppressWarnings(loadObservedData(project)),
    "Duplicate observed-data set name"
  )
})

test_that("loadObservedData returns a session DataSet under its current name", {
  project <- testProject()
  plasma <- ospsuite::DataSet$new(name = "Plasma cohort A")
  plasma$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, entry = plasma)
  plasma$name <- "Plasma cohort A, corrected"

  expect_no_warning(loaded <- loadObservedData(project))
  expect_identical(
    names(loaded),
    c(testObservedDataId, "Plasma cohort A, corrected")
  )
  expect_identical(loaded[["Plasma cohort A, corrected"]], plasma)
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
  addObservedDataSource(project, entry = ds2, overwrite = TRUE)
  expect_identical(loadObservedData(project)[["prog_ds"]], ds2)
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
  # Without a data folder, the Excel source cannot be found either.
  project$paths$dataFolder <- NULL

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
  pkmlPath <- .addDigitizedPkmlSource(project)
  suppressWarnings(suppressMessages(getObservedDataNames(project)))
  # Reading the source again would now fail.
  unlink(pkmlPath)

  addObservedDataSource(
    project,
    entry = ospsuite::DataSet$new(name = "Scratch measurement")
  )
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Digitized plasma", "Scratch measurement")
  )
  expect_snapshot(
    error = TRUE,
    addObservedDataSource(
      project,
      ospsuite::DataSet$new(name = "Digitized plasma"),
      id = "digitized_plasma_rerun"
    )
  )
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

test_that("addObservedDataSource refuses a DataSet saved earlier under its id", {
  # Saving turns the DataSet into the `pkml` source `scratch_measurement`.
  # Adding a source clears the data-set names, and this one's file does not
  # exist, so no read can fill them again: only that id shows the clash.
  project <- testProject()
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b_export.pkml")
  )
  scratch <- ospsuite::DataSet$new(name = "Scratch measurement")
  scratch$setValues(xValues = c(0, 1, 3), yValues = c(0, 6, 2))
  addObservedDataSource(project, entry = scratch)
  suppressMessages(saveProject(project))

  expect_snapshot(error = TRUE, {
    addObservedDataSource(project, entry = scratch)
    addObservedDataSource(project, entry = scratch, overwrite = TRUE)
  })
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
  # The add keeps the names of every source it read.
  addObservedDataSource(
    project,
    entry = ospsuite::DataSet$new(name = "Scratch measurement")
  )
  expect_identical(
    state$.observedDataNamesCache,
    list(
      aciclovir_timevaluesdata = testObservedDataId,
      digitized_plasma = "Digitized plasma"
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
    state$.observedDataNamesCache,
    list(aciclovir_timevaluesdata = testObservedDataId)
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

  # The file-based sources in the order the project declares them, then the
  # DataSets added in this session. The Excel sheet is read here with ospsuite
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

test_that("loadObservedData and getObservedDataNames reject sources that are not source ids", {
  project <- testProject()
  expect_snapshot(error = TRUE, {
    loadObservedData(project, sources = NA_character_)
    loadObservedData(project, sources = 1L)
    loadObservedData(project, sources = "")
    getObservedDataNames(project, sources = NA_character_)
    getObservedDataNames(project, sources = 1L)
    getObservedDataNames(project, sources = "")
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

test_that("loadObservedData of selected sources leaves the data-set names alone", {
  # Adding a source clears the data-set names found so far. This source's file
  # was never exported: had the selected load filled the names with those of
  # its subset, getObservedDataNames() would return them instead of aborting on
  # the missing file.
  project <- testProject()
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b_export.pkml")
  )
  loadObservedData(project, sources = "aciclovir_timevaluesdata")
  expect_error(
    getObservedDataNames(project),
    "source file not found: .*cohort_b_export\\.pkml"
  )

  # After a full load has found the names, the PKML file is removed: had the
  # selected load cleared the names, getObservedDataNames() would abort on the
  # missing file, and had it replaced them, "Digitized plasma" would be gone.
  project <- testProject()
  pkmlPath <- .addDigitizedPkmlSource(project)
  allNames <- getObservedDataNames(project)
  expect_identical(allNames, c(testObservedDataId, "Digitized plasma"))
  unlink(pkmlPath)
  loadObservedData(project, sources = "aciclovir_timevaluesdata")
  expect_identical(getObservedDataNames(project), allNames)
})

# A project read from a project file that declares a `programmatic` source for
# each of `ids`. The file holds no data for them, so this R session has no
# DataSet for any of them, as after opening a project whose definition file was
# written by hand.
.projectWithLostSources <- function(ids, envir = parent.frame()) {
  projectFile <- withr::local_tempfile(fileext = ".json", .local_envir = envir)
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      filePaths = list(dataFolder = "."),
      outputPaths = structure(list(), names = character(0)),
      scenarios = list(),
      observedDataSources = lapply(ids, \(id) {
        list(id = id, type = "programmatic")
      })
    ),
    projectFile,
    auto_unbox = TRUE,
    null = "null"
  )
  loadProject(projectFile)
}

test_that("loadObservedData warns only about a selected programmatic source with no data", {
  project <- .projectWithLostSources("lost_cohort")
  addObservedDataSource(project, entry = digitizedPlasmaDataSet())

  expect_no_warning(
    result <- loadObservedData(project, sources = "digitized_plasma")
  )
  expect_equal(
    ospsuite::dataSetToDataFrame(result),
    ospsuite::dataSetToDataFrame(digitizedPlasmaDataSet())
  )

  expect_snapshot(result <- loadObservedData(project, sources = "lost_cohort"))
  expect_identical(result, list())
})

test_that("a warning about selected sources leaves the warning of a full load", {
  project <- .projectWithLostSources(c("lost_cohort_a", "lost_cohort_b"))

  # The selected load names only the source it selects. The full load, as
  # createDataCombined() runs it, still names every source with no data.
  expect_snapshot({
    selected <- loadObservedData(project, sources = "lost_cohort_a")
    full <- loadObservedData(project)
  })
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
  # File sources in the order the project declares them, then the session's
  # DataSets, whatever order `sources` names them in.
  expect_identical(
    getObservedDataNames(
      project,
      sources = c("digitized_plasma_session", "aciclovir_timevaluesdata")
    ),
    c(testObservedDataId, "Digitized plasma")
  )
})

test_that("getObservedDataNames lists file sources in the order the project declares them", {
  project <- testProject()
  .addDigitizedPkmlSource(project)
  selected <- c("digitized_plasma", "aciclovir_timevaluesdata")

  dataSetNames <- getObservedDataNames(project, sources = selected)

  expect_identical(dataSetNames, c(testObservedDataId, "Digitized plasma"))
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

test_that("getObservedDataNames with no sources selected returns no names", {
  project <- .projectWithBrokenSources()

  expect_identical(
    getObservedDataNames(project, sources = character(0)),
    character(0)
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

test_that("getObservedDataNames aborts on a name two named sources provide", {
  project <- .projectWithBrokenSources()
  .addLaskinIvSource(project)

  expect_snapshot(error = TRUE, {
    getObservedDataNames(
      project,
      sources = c("digitized_plasma", "digitized_plasma_session")
    )
    getObservedDataNames(project, sources = c("laskin_iv", "digitized_plasma"))
  })
})

test_that("getObservedDataNames aborts on a session DataSet renamed to a name a file source provides", {
  project <- testProject()
  plasma <- ospsuite::DataSet$new(name = "Plasma cohort A")
  plasma$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, entry = plasma)
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Plasma cohort A")
  )
  plasma$name <- testObservedDataId

  expect_snapshot(error = TRUE, getObservedDataNames(project))
})

test_that("getObservedDataNames aborts on an unknown source id, listing the ids", {
  project <- .projectWithBrokenSources()

  expect_snapshot(
    error = TRUE,
    getObservedDataNames(
      project,
      sources = c("aciclovir_timevaluesdata", "laskin_po")
    )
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

test_that("getObservedDataNames warns only about a selected programmatic source with no data", {
  project <- .projectWithLostSources("lost_cohort")
  addObservedDataSource(project, entry = digitizedPlasmaDataSet())

  expect_no_warning(
    dataSetNames <- getObservedDataNames(project, sources = "digitized_plasma")
  )
  expect_identical(dataSetNames, "Digitized plasma")
  expect_snapshot(
    dataSetNames <- getObservedDataNames(project, sources = "lost_cohort")
  )
  expect_identical(dataSetNames, character(0))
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
  # A load caches the names of the sources it reads, too.
  loadObservedData(project, sources = "digitized_plasma")
  getObservedDataNames(project, sources = "digitized_plasma")

  expect_identical(readFiles, c("laskin_1982_iv.pkml", "digitized_plasma.pkml"))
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

# Under explicit-save, addObservedDataSource() only mutates memory (the runtime store
# and the section together); nothing touches disk until saveProject().
test_that("addObservedDataSource mutates memory only", {
  project <- testProject()
  state <- .projectSeam(project)
  ds <- ospsuite::DataSet$new(name = "InMemorySet")
  ds$setValues(xValues = c(1, 2), yValues = c(3, 4))

  # The add succeeds in memory: the DataSet is registered in the runtime store
  # under its source id.
  addObservedDataSource(project, entry = ds)
  expect_identical(state$.programmaticDataSets, list(inmemoryset = ds))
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

# saveProject() persists a session-added programmatic DataSet to a PKML file
# named <id>.pkml under the data folder and rewrites its section entry to a pkml
# source, so the data survives a reload under the DataSet's own name.
test_that("saveProject persists a programmatic DataSet to PKML and it round-trips", {
  project <- testProject()
  state <- .projectSeam(project)
  ds <- ospsuite::DataSet$new(name = "RoundTripSet")
  ds$setValues(xValues = c(0, 1, 2), yValues = c(5, 6, 7))
  ds$xDimension <- ospsuite::ospDimensions$Time

  addObservedDataSource(project, entry = ds)
  saveProject(project)

  # The entry is now a pkml source pointing at the written file; the runtime
  # store no longer holds it (it is file-backed).
  expect_identical(
    unclass(project$definitions$observedDataSources[["roundtripset"]]),
    list(id = "roundtripset", type = "pkml", file = "roundtripset.pkml")
  )
  expect_length(state$.programmaticDataSets, 0L)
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

# The PKML written for a programmatic DataSet is named <id>.pkml, so a DataSet
# whose PKML file is the data file of a pkml source added later aborts at save,
# before any file is written. The abort must come before the write, so the
# existing file is left intact (no data loss).
test_that("saveProject aborts on a programmatic-to-PKML file collision", {
  project <- testProject()
  # The DataSet "Collide" would persist to "collide.pkml", the file of a pkml
  # source producing a differently-named DataSet ("Other"). The pkml source is
  # added after the DataSet, so the add of the DataSet cannot see its file; the
  # save is the last place to catch the collision.
  ds <- ospsuite::DataSet$new(name = "Collide")
  ds$setValues(xValues = c(1, 2), yValues = c(333, 444))
  addObservedDataSource(project, entry = ds)
  existing <- ospsuite::DataSet$new(name = "Other")
  existing$setValues(xValues = c(0, 1), yValues = c(111, 222))
  collidePath <- file.path(project$paths$dataFolder, "collide.pkml")
  ospsuite::saveDataSetToPKML(existing, collidePath)
  addObservedDataSource(
    project,
    list(type = "pkml", file = "collide.pkml"),
    id = "other"
  )

  expect_snapshot(saveProject(project), error = TRUE)

  # The abort left the existing "collide.pkml" untouched: its data is still
  # "Other"'s, not the programmatic DataSet's.
  expect_equal(
    ospsuite::loadDataSetFromPKML(collidePath)$yValues,
    c(111, 222),
    tolerance = 1e-6
  )
})

test_that("saveProject compares data files by where they lie", {
  # Each source reads `<id>.pkml` from the data folder under another spelling.
  # The DataSet is added first, so only the save can catch it.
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
    original <- ospsuite::DataSet$new(name = "Cohort B lab")
    original$setValues(xValues = c(0, 1), yValues = c(111, 222))
    existingPath <- file.path(dataFolder, basename(file))
    ospsuite::saveDataSetToPKML(original, existingPath)
    checksum <- tools::md5sum(existingPath)
    replacement <- ospsuite::DataSet$new(name = "Cohort B")
    replacement$setValues(xValues = c(0, 1), yValues = c(999, 999))
    addObservedDataSource(project, entry = replacement)
    addObservedDataSource(
      project,
      entry = list(id = "cohort_b_lab", type = "pkml", file = file)
    )

    expect_error(
      saveProject(project),
      "overwrite the data file of another source",
      info = spelling
    )
    expect_identical(tools::md5sum(existingPath), checksum, info = spelling)
  }
})

# Persisting a programmatic DataSet needs a data folder to write the PKML into;
# a project with no dataFolder aborts at save with a clear message.
test_that("saveProject aborts persisting a programmatic DataSet with no dataFolder", {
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
  addObservedDataSource(project, entry = ds)

  expect_snapshot(saveProject(project), error = TRUE)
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

# Make one loaded scenario serializer-hostile and save: the save writes the PKML
# file of each DataSet added in this session and rewrites its source as `pkml`,
# then aborts in the tree write. Checks both for the source `id`.
.saveAbortingAfterPersist <- function(project, id) {
  scenarios <- .getSection(project, "scenarios")
  hostileId <- names(scenarios)[[1]]
  hostile <- scenarios[[hostileId]]
  hostile$steadyState <- TRUE
  hostile$steadyStateTimeUnit <- NULL
  scenarios[[hostileId]] <- hostile
  .setSection(project, "scenarios", scenarios)

  expect_error(saveProject(project), "steadyStateTimeUnit")
  expect_true(
    file.exists(file.path(project$paths$dataFolder, paste0(id, ".pkml")))
  )
  expect_identical(project$definitions$observedDataSources[[id]]$type, "pkml")
}

# A save that aborts partway through the tree write must not lose a session-added
# DataSet: the persist step writes the PKML but keeps the DataSet in the runtime
# store until the whole save commits, so the data is recoverable after the abort.
test_that("a save that aborts mid-tree-write keeps the programmatic DataSet recoverable", {
  project <- testProject()
  saveProject(project)
  state <- .projectSeam(project)

  ds <- ospsuite::DataSet$new(name = "RecoverableSet")
  ds$setValues(xValues = c(1, 2), yValues = c(3, 4))
  addObservedDataSource(project, entry = ds)

  .saveAbortingAfterPersist(project, "recoverableset")
  # The DataSet is still in the runtime store, so it is not lost.
  expect_identical(state$.programmaticDataSets, list(recoverableset = ds))
})

test_that("removeObservedDataSource drops the DataSet of a source a failed save already rewrote", {
  # The save wrote the PKML and rewrote the entry as a `pkml` source, then
  # aborted, so the DataSet is still held in the session.
  project <- testProject()
  state <- .projectSeam(project)
  ds <- ospsuite::DataSet$new(name = "RecoverableSet")
  ds$setValues(xValues = c(1, 2), yValues = c(3, 4))
  addObservedDataSource(project, entry = ds)
  .saveAbortingAfterPersist(project, "recoverableset")

  removeObservedDataSource(project, "recoverableset")

  expect_length(state$.programmaticDataSets, 0L)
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

test_that("loadObservedDataSets leaves out a named data set no source provides", {
  project <- testProject()
  .addDigitizedPkmlSource(project)

  expect_no_warning(
    result <- project$loadObservedDataSets(
      c("Digitized plasma", "Cohort B plasma")
    )
  )

  expect_named(result, "Digitized plasma")
})

test_that("loadObservedDataSets aborts on a named data set two sources provide", {
  # A PKML source and a session DataSet, then two PKML sources.
  project <- .projectWithBrokenSources()
  twoFiles <- testProject()
  .addDigitizedPkmlSource(twoFiles)
  .addLaskinIvSource(twoFiles)

  expect_snapshot(error = TRUE, {
    project$loadObservedDataSets("Digitized plasma")
    twoFiles$loadObservedDataSets("Digitized plasma")
  })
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

test_that("loadObservedDataSets reads a source again when its known names miss a named data set", {
  project <- testProject()
  pkmlPath <- .addDigitizedPkmlSource(project)
  getObservedDataNames(project)
  # The PKML file is replaced outside R by the export of another cohort.
  ospsuite::saveDataSetToPKML(cohortBPlasmaDataSet(), pkmlPath)
  reads <- .localObservedDataReads()

  result <- project$loadObservedDataSets("Cohort B plasma")

  expect_identical(
    reads(),
    c("Aciclovir_TimeValuesData.xlsx", "digitized_plasma.pkml")
  )
  expect_named(result, "Cohort B plasma")
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Cohort B plasma")
  )
})

test_that("loadObservedDataSets finds a session DataSet by its current name and reads no file", {
  project <- testProject()
  plasma <- ospsuite::DataSet$new(name = "Plasma cohort A")
  plasma$setValues(xValues = c(0, 1, 3), yValues = c(0, 5.2, 2.6))
  addObservedDataSource(project, entry = plasma)
  plasma$name <- "Plasma cohort A, corrected"
  reads <- .localObservedDataReads()

  result <- project$loadObservedDataSets("Plasma cohort A, corrected")

  expect_identical(reads(), character(0))
  expect_identical(result, list("Plasma cohort A, corrected" = plasma))
})

test_that("loadObservedDataSets warns about a programmatic source with no data only for a data set not found", {
  project <- .projectWithLostSources("lost_cohort")
  addObservedDataSource(project, entry = digitizedPlasmaDataSet())

  expect_no_warning(
    result <- project$loadObservedDataSets("Digitized plasma")
  )
  expect_named(result, "Digitized plasma")
  expect_snapshot(result <- project$loadObservedDataSets("Cohort B plasma"))
  expect_identical(result, list())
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
        type = "programmatic"
      ),
      pilot = list(id = "pilot", type = "programmatic")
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
        type = "programmatic"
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

test_that("a config entry cannot overwrite a live programmatic source", {
  # Replacing the sentinel in place would strand its DataSet in the runtime
  # store: nothing writes it at save, and the usual unresolved-sentinel warning
  # cannot fire because the sentinel is gone.
  project <- testProject()
  ds <- ospsuite::DataSet$new(name = "prog_src")
  ds$setValues(xValues = c(1, 2), yValues = c(3, 4))
  addObservedDataSource(project, entry = ds)

  expect_snapshot(
    error = TRUE,
    addObservedDataSource(
      project,
      entry = list(id = "prog_src", type = "pkml", file = "x.pkml"),
      overwrite = TRUE
    )
  )
  # The DataSet is untouched, so it still resolves and still saves.
  expect_true("prog_src" %in% getObservedDataNames(project))
})

test_that("a config entry cannot overwrite a source a failed save left holding its DataSet", {
  # The save wrote the PKML and rewrote the entry as a `pkml` source, then
  # aborted, so the DataSet is still held under the source id.
  project <- testProject()
  state <- .projectSeam(project)
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")
  .saveAbortingAfterPersist(project, "trial")

  expect_error(
    addObservedDataSource(
      project,
      list(type = "pkml", file = "trial_rerun.pkml"),
      id = "trial",
      overwrite = TRUE
    ),
    "cannot be overwritten with a configuration entry"
  )
  expect_identical(
    project$definitions$observedDataSources[["trial"]]$file,
    "trial.pkml"
  )
  expect_identical(state$.programmaticDataSets, list(trial = trial))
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
    # A file source with the id is not replaced by a DataSet.
    addObservedDataSource(
      project,
      entry = ospsuite::DataSet$new(name = "Cohort B"),
      overwrite = TRUE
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

test_that("removeObservedDataSource warns about a PI task fitting an unsaved programmatic DataSet", {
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
  expect_length(state$.programmaticDataSets, 0L)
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
  project <- Project$new()
  addObservedDataSource(
    project,
    entry = list(type = "pkml", file = "cohort_b.pkml")
  )
  reads <- 0L
  local_mocked_bindings(
    .loadObservedPkml = function(entry, dataFolder) {
      reads <<- reads + 1L
      list()
    }
  )

  expect_no_warning(removeObservedDataSource(project, "cohort_b"))
  expect_identical(reads, 0L)
})

test_that("a DataSet renamed after the add is matched by its current name", {
  project <- testProject()
  ds <- .addPilotWithReference(project, dataSet = "Renamed")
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

test_that("a programmatic source without its DataSet is removed with a message that its uses were not checked", {
  project <- testProject()
  dir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "observed-data-sources"
  )
  jsonlite::write_json(
    list(id = "scratch_measurement", type = "programmatic"),
    file.path(dir, "scratch_measurement.json"),
    auto_unbox = TRUE
  )
  project <- loadProject(project$info$projectFilePath)
  addDataCombined(
    project,
    id = "scratch_plot",
    observed = list(
      list(label = "Scratch", dataSet = "Scratch measurement"),
      list(label = "Scratch id", dataSet = "scratch_measurement")
    )
  )

  expect_snapshot(removeObservedDataSource(project, "scratch_measurement"))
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

# A DataSet saved under its id is checked in the test of a DataSet replacing a
# programmatic source with no data, below.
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
    list(type = "programmatic", name = "Scratch measurement")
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
      list(id = "scratch_measurement", type = "programmatic")
    )
  )
})

test_that("a DataSet replaces a programmatic source with no data only with overwrite", {
  # A source with no data, as a project file written before saving leaves it.
  project <- testProject()
  dir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "observed-data-sources"
  )
  jsonlite::write_json(
    list(id = "scratch_measurement", type = "programmatic"),
    file.path(dir, "scratch_measurement.json"),
    auto_unbox = TRUE
  )
  project <- loadProject(project$info$projectFilePath)
  scratch <- ospsuite::DataSet$new(name = "Scratch measurement")
  scratch$setValues(xValues = c(0, 1, 3), yValues = c(0, 6, 2))

  expect_snapshot(error = TRUE, addObservedDataSource(project, entry = scratch))

  addObservedDataSource(project, entry = scratch, overwrite = TRUE)
  expect_identical(
    names(project$definitions$observedDataSources),
    c("aciclovir_timevaluesdata", "scratch_measurement")
  )
  saveProject(project)
  expect_identical(
    sort(list.files(dir)),
    c("aciclovir_timevaluesdata.json", "scratch_measurement.json")
  )
  expect_identical(
    jsonlite::read_json(file.path(dir, "scratch_measurement.json")),
    list(
      id = "scratch_measurement",
      type = "pkml",
      file = "scratch_measurement.pkml"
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

  # Replaced in the same session, and again after a reload.
  second <- ospsuite::DataSet$new(name = "Scratch measurement")
  second$setValues(xValues = c(0, 1, 3), yValues = c(0, 7, 3))
  removeObservedDataSource(project, "scratch_measurement")
  addObservedDataSource(project, entry = second)
  expect_no_error(saveProject(project))
  expect_equal(
    ospsuite::loadDataSetFromPKML(pkmlPath)$yValues,
    c(0, 7, 3),
    tolerance = 1e-6
  )

  reloaded <- loadProject(project$info$projectFilePath)
  third <- ospsuite::DataSet$new(name = "Scratch measurement")
  third$setValues(xValues = c(0, 1, 3), yValues = c(0, 8, 4))
  removeObservedDataSource(reloaded, "scratch_measurement")
  addObservedDataSource(reloaded, entry = third)
  expect_no_error(saveProject(reloaded))
  expect_equal(
    ospsuite::loadDataSetFromPKML(pkmlPath)$yValues,
    c(0, 8, 4),
    tolerance = 1e-6
  )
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
  expect_identical(state$.programmaticDataSets, list(cohort_b = upper))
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

  expect_identical(state$.programmaticDataSets, list(cohort_b = corrected))
  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Cohort B, corrected")
  )
})

test_that("the data-set names follow a session DataSet renamed after the add", {
  project <- testProject()
  plasma <- ospsuite::DataSet$new(name = "Plasma cohort A")
  plasma$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, plasma, id = "plasma")
  getObservedDataNames(project)
  plasma$name <- "Plasma cohort A, corrected"

  expect_identical(
    getObservedDataNames(project),
    c(testObservedDataId, "Plasma cohort A, corrected")
  )
  # The name the DataSet gave up is free again, and its new name is taken.
  rerun <- ospsuite::DataSet$new(name = "Plasma cohort A")
  rerun$setValues(xValues = c(0, 1), yValues = c(3, 4))
  expect_no_error(addObservedDataSource(project, rerun, id = "plasma_rerun"))
  expect_error(
    addObservedDataSource(
      project,
      ospsuite::DataSet$new(name = "Plasma cohort A, corrected"),
      id = "plasma_corrected"
    ),
    "already provides a data set named"
  )
})

test_that("a DataSet overwrite is refused when another session DataSet has its name", {
  project <- testProject()
  state <- .projectSeam(project)
  cohortA <- ospsuite::DataSet$new(name = "Cohort A")
  cohortA$setValues(xValues = c(0, 1), yValues = c(1, 2))
  cohortB <- ospsuite::DataSet$new(name = "Cohort B")
  cohortB$setValues(xValues = c(0, 1), yValues = c(3, 4))
  addObservedDataSource(project, cohortA, id = "cohort_a")
  addObservedDataSource(project, cohortB, id = "cohort_b")
  getObservedDataNames(project)
  cohortB$name <- "Cohort A"
  rerun <- ospsuite::DataSet$new(name = "Cohort A")
  rerun$setValues(xValues = c(0, 1), yValues = c(5, 6))

  expect_error(
    addObservedDataSource(project, rerun, id = "cohort_a", overwrite = TRUE),
    "already provides a data set named"
  )
  expect_identical(
    state$.programmaticDataSets,
    list(cohort_a = cohortA, cohort_b = cohortB)
  )
})

test_that("a DataSet overwrite is refused when another source reads its PKML file", {
  project <- testProject()
  state <- .projectSeam(project)
  upper <- ospsuite::DataSet$new(name = "Cohort B")
  upper$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, entry = upper)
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
  expect_identical(state$.programmaticDataSets, list(cohort_b = upper))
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
