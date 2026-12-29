# convertProjectToV6() runs only on throwaway copies of the fixtures: it moves
# the workbooks of the folder it is given.

# Every file and folder under `dir`, with the content hash of each file, so a
# test can say the folder is exactly as it was.
.folderState <- function(dir) {
  paths <- sort(list.files(
    dir,
    recursive = TRUE,
    all.files = TRUE,
    include.dirs = TRUE
  ))
  full <- file.path(dir, paths)
  isDir <- dir.exists(full)
  hashes <- rep("<dir>", length(paths))
  hashes[!isDir] <- unname(tools::md5sum(full[!isDir]))
  stats::setNames(hashes, paths)
}

# Set one property of a copied project's esqlabsR 5 property sheet.
.setProperty <- function(projectDir, property, value) {
  configPath <- legacyExcelProjectPath(projectDir)
  properties <- readExcel(configPath)
  properties$Value[properties$Property == property] <- value
  .writeExcel(properties, configPath)
  invisible(configPath)
}

# The `filePaths` block of a converted project's `Project.json`.
.convertedFilePaths <- function(projectDir) {
  jsonlite::read_json(file.path(projectDir, "Project.json"))$filePaths
}

# A throwaway copy of the esqlabsR 5 `TestProjectExcel/` fixture, with the test
# model, returning its directory. The copy is removed when the calling test
# finishes.
.esqlabsR5ProjectDir <- function(envir = parent.frame()) {
  workDir <- withr::local_tempdir(.local_envir = envir)
  projectDir <- file.path(workDir, "TestProjectExcel")
  dir.create(projectDir)
  .copyExcelFixture("TestProjectExcel", projectDir)
}

# A throwaway copy of the esqlabsR 5 `TestProjectExcelLegacy/` fixture, a pre-5.6
# project (see `data-raw/TestProjectExcelLegacy.R`), returning its directory.
# `.copyExcelFixture()` adds the model file the fixture does not commit. The copy
# is removed when the calling test finishes.
.esqlabsR5LegacyProject <- function(envir = parent.frame()) {
  dest <- withr::local_tempdir("LegacyExcel_", .local_envir = envir)
  .copyExcelFixture("TestProjectExcelLegacy", dest)
}

# Refusals ----

test_that("convertProjectToV6() takes one path and one TRUE or FALSE", {
  # Not a snapshot: the message of `validateIsOfLength()` names the frame the
  # test runs in, which differs between `devtools::test()` and `R CMD check`.
  expect_error(convertProjectToV6(c("A.xlsx", "B.xlsx")), "length 1")
  expect_snapshot(
    {
      convertProjectToV6(NA_character_)
      convertProjectToV6("A.xlsx", silent = NA)
      convertProjectToV6("A.xlsx", silent = c(TRUE, FALSE))
    },
    error = TRUE
  )
})

test_that("convertProjectToV6() refuses a path that is not an esqlabsR 5 workbook", {
  projectDir <- .esqlabsR5ProjectDir()
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(file.path(projectDir, "Missing.xlsx")),
    error = TRUE,
    transform = .redactTmpDir
  )
  # Not snapshots: the chained `readxl` error spells the path differently on
  # each platform.
  expect_error(
    convertProjectToV6(file.path(projectDir, "Data")),
    "cannot be read as an Excel workbook"
  )
  expect_error(
    convertProjectToV6(
      file.path(projectDir, "Data", "esqlabs_dataImporter_configuration.xml")
    ),
    "cannot be read as an Excel workbook"
  )

  # A file named like a workbook that is none.
  writeLines("not a workbook", file.path(projectDir, "Broken.xlsx"))
  expect_error(
    convertProjectToV6(file.path(projectDir, "Broken.xlsx")),
    "cannot be read as an Excel workbook"
  )
  file.remove(file.path(projectDir, "Broken.xlsx"))

  # A data workbook has sheets but no property table.
  expect_snapshot(
    convertProjectToV6(
      file.path(projectDir, "Data", "TestProject_TimeValuesData.xlsx")
    ),
    error = TRUE,
    transform = .redactTmpDir
  )

  expect_identical(.folderState(projectDir), before)
})

test_that("convertProjectToV6() names a damaged workbook of the project and changes nothing", {
  projectDir <- .esqlabsR5ProjectDir()
  writeLines(
    "not a workbook",
    file.path(projectDir, "Configurations", "Plots.xlsx")
  )
  before <- .folderState(projectDir)

  # Not a snapshot: the chained `readxl` error spells the path differently on
  # each platform.
  expect_error(
    convertProjectToV6(legacyExcelProjectPath(projectDir)),
    "Plots\\.xlsx' cannot be read as an Excel workbook"
  )
  expect_identical(.folderState(projectDir), before)
})

# The parameter-identification workbook is converted against the sheets of the
# data workbook, so a damaged data workbook stops the conversion.
test_that("convertProjectToV6() names a damaged data workbook and changes nothing", {
  projectDir <- .esqlabsR5ProjectDir()
  properties <- readExcel(legacyExcelProjectPath(projectDir))
  property <- function(name) properties$Value[properties$Property == name]
  dataWorkbook <- file.path(
    projectDir,
    property("dataFolder"),
    property("dataFile")
  )
  writeLines("not a workbook", dataWorkbook)
  before <- .folderState(projectDir)

  # Not a snapshot: the chained `readxl` error spells the path differently on
  # each platform.
  expect_error(
    convertProjectToV6(legacyExcelProjectPath(projectDir)),
    paste0(
      .escapeRegex(basename(dataWorkbook)),
      "' cannot be read as an Excel workbook"
    )
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("convertProjectToV6() refuses a workbook that is already in the v6 layout", {
  project <- testProject()
  workbook <- exportProjectToExcel(project, silent = TRUE)
  file.remove(project$info$projectFilePath)
  unlink(
    file.path(project$info$projectDirPath, "definitions"),
    recursive = TRUE
  )
  before <- .folderState(project$info$projectDirPath)

  expect_snapshot(
    convertProjectToV6(workbook),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(project$info$projectDirPath), before)
})

test_that("convertProjectToV6() refuses a folder that holds a v6 project or an earlier conversion", {
  configPath <- function(projectDir) {
    legacyExcelProjectPath(projectDir)
  }

  projectDir <- .esqlabsR5ProjectDir()
  writeLines("{}", file.path(projectDir, "Project.json"))
  dir.create(
    file.path(projectDir, "definitions", "scenarios"),
    recursive = TRUE
  )
  writeLines("{}", file.path(projectDir, "definitions", "scenarios", "a.json"))
  before <- .folderState(projectDir)
  expect_snapshot(
    convertProjectToV6(configPath(projectDir)),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(projectDir), before)

  projectDir <- .esqlabsR5ProjectDir()
  dir.create(file.path(projectDir, "esqlabsR5"))
  file.copy(configPath(projectDir), file.path(projectDir, "Project.xlsx"))
  before <- .folderState(projectDir)
  expect_snapshot(
    convertProjectToV6(configPath(projectDir)),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(projectDir), before)
})

# Moving, writing, importing, restoring ----

# Convert a copied esqlabsR 5 project in place and load the result.
#
# Returns `project`, the `projectDir` it was converted in, and the messages of
# every warning the conversion and the load raised, collected rather than
# suppressed, as `importLegacyExcelProject()` does, so a test can say which
# warnings are about its subject.
convertExcelProject <- function(projectDir, silent = TRUE) {
  warnings <- character()
  collect <- function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }
  jsonPath <- withCallingHandlers(
    convertProjectToV6(
      legacyExcelProjectPath(projectDir),
      silent = silent
    ),
    warning = collect
  )
  project <- withCallingHandlers(loadProject(jsonPath), warning = collect)
  list(project = project, projectDir = projectDir, warnings = warnings)
}

# The part of a folder state under one subfolder.
.subfolderState <- function(state, subfolder) {
  state[startsWith(names(state), paste0(subfolder, "/"))]
}

test_that("convertProjectToV6() moves the esqlabsR 5 workbooks and writes a project beside them", {
  projectDir <- .esqlabsR5ProjectDir()
  before <- .folderState(projectDir)

  expect_invisible(
    jsonPath <- suppressWarnings(convertProjectToV6(
      legacyExcelProjectPath(projectDir),
      silent = TRUE
    ))
  )
  expect_identical(
    normalizePath(jsonPath),
    normalizePath(file.path(projectDir, "Project.json"))
  )
  after <- .folderState(projectDir)

  # The property workbook, the esqlabsR 5 snapshot JSON beside it, and every
  # workbook the project names moved, unchanged.
  moved <- c(
    "ProjectConfiguration.xlsx",
    "ProjectConfiguration.json",
    file.path(
      "Configurations",
      c(
        "Applications.xlsx",
        "Individuals.xlsx",
        "ModelParameters.xlsx",
        "ParameterIdentification.xlsx",
        "Plots.xlsx",
        "Populations.xlsx",
        "Scenarios.xlsx"
      )
    )
  )
  expect_setequal(
    names(.subfolderState(after, "esqlabsR5")),
    c("esqlabsR5/Configurations", file.path("esqlabsR5", moved))
  )
  expect_identical(
    unname(after[file.path("esqlabsR5", moved)]),
    unname(before[moved])
  )

  # Models, data and population files stay where they were.
  for (subfolder in c("Models", "Data", "Configurations/PopulationsCSV")) {
    expect_identical(
      .subfolderState(after, subfolder),
      .subfolderState(before, subfolder)
    )
  }
  expect_true(file.exists(file.path(projectDir, "Project.xlsx")))
  expect_true(dir.exists(file.path(projectDir, "definitions", "scenarios")))
})

test_that("convertProjectToV6() puts the folder back when the import fails", {
  projectDir <- .esqlabsR5LegacyProject()
  # A space and a comma both canonicalize to `_`, so the import refuses these
  # two scenario names.
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Scenarios.xlsx"),
    function(sheets) {
      sheets$Scenarios$Scenario_name[1:2] <- c(
        "Adult Scenario",
        "Adult,Scenario"
      )
      sheets
    }
  )
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("a sheet the import cannot read stops the conversion, and the folder is put back", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Scenarios.xlsx"),
    function(sheets) {
      sheets$Scenarios$Scenario_name <- NULL
      sheets
    }
  )
  before <- .folderState(projectDir)

  expect_error(
    suppressWarnings(convertProjectToV6(
      legacyExcelProjectPath(projectDir),
      silent = TRUE
    )),
    "Scenario_name"
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("the restore keeps what a definitions folder held before the conversion", {
  projectDir <- .esqlabsR5LegacyProject()
  dir.create(file.path(projectDir, "definitions"))
  writeLines("notes", file.path(projectDir, "definitions", "README.md"))
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Scenarios.xlsx"),
    function(sheets) {
      sheets$Scenarios$Scenario_name[1:2] <- c(
        "Adult Scenario",
        "Adult,Scenario"
      )
      sheets
    }
  )
  before <- .folderState(projectDir)

  expect_error(
    suppressWarnings(convertProjectToV6(
      legacyExcelProjectPath(projectDir),
      silent = TRUE
    )),
    "collide after canonicalization"
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("a file the restore cannot move back is named, and kept in esqlabsR5/", {
  projectDir <- .esqlabsR5LegacyProject()
  local_mocked_bindings(
    file_move = function(path, new_path) {
      if (grepl("esqlabsR5", path, fixed = TRUE)) {
        stop("The file is locked.")
      }
      file.rename(path, new_path)
      invisible(new_path)
    },
    .package = "fs"
  )
  local_mocked_bindings(importProjectFromExcel = function(...) {
    stop("The import failed.")
  })

  warnings <- character()
  expect_error(
    withCallingHandlers(
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
      esqlabsR_convertRestoreIncomplete = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    "The import failed."
  )
  expect_snapshot(cat(warnings, sep = "\n"))
  expect_true(file.exists(file.path(
    projectDir,
    "esqlabsR5",
    "ProjectConfiguration.xlsx"
  )))
  expect_false(file.exists(file.path(projectDir, "Project.xlsx")))
})

test_that("convertProjectToV6() puts the folder back when a workbook cannot be written", {
  projectDir <- .esqlabsR5LegacyProject()
  before <- .folderState(projectDir)

  # The disk fills up while the third v6 workbook is written, after every
  # esqlabsR 5 workbook has moved and two v6 workbooks were written, and leaves
  # a partial file behind.
  writes <- 0L
  local_mocked_bindings(.writeExcel = function(data, path, ...) {
    writes <<- writes + 1L
    if (writes == 3L) {
      writeLines("partial", path)
      stop("The disk is full.")
    }
    writexl::write_xlsx(data, path)
  })

  expect_error(
    suppressWarnings(convertProjectToV6(
      legacyExcelProjectPath(projectDir),
      silent = TRUE
    )),
    "The disk is full."
  )
  expect_identical(writes, 3L)
  expect_identical(.folderState(projectDir), before)
})

test_that("convertProjectToV6() puts the folder back when it is interrupted", {
  projectDir <- .esqlabsR5LegacyProject()
  before <- .folderState(projectDir)

  local_mocked_bindings(importProjectFromExcel = function(...) {
    rlang::interrupt()
  })

  result <- tryCatch(
    convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
    interrupt = function(cnd) "interrupted"
  )
  expect_identical(result, "interrupted")
  expect_identical(.folderState(projectDir), before)
})

# The v6 workbooks ----

# One line per sheet of each workbook the conversion wrote: the workbook, the
# sheet, its row count and its columns.
.writtenWorkbookLayout <- function(projectDir) {
  files <- c(
    "Project.xlsx",
    file.path(
      "Configurations",
      list.files(file.path(projectDir, "Configurations"), pattern = "\\.xlsx$")
    )
  )
  unlist(lapply(files, function(file) {
    path <- file.path(projectDir, file)
    vapply(
      readxl::excel_sheets(path),
      function(sheet) {
        df <- readExcel(path, sheet = sheet)
        sprintf(
          "%s [%s] %d rows: %s",
          file,
          sheet,
          nrow(df),
          paste(names(df), collapse = " | ")
        )
      },
      character(1),
      USE.NAMES = FALSE
    )
  }))
}

# The property table of a converted project's `Project.xlsx`, with the
# esqlabsR version a snapshot cannot pin.
.convertedProperties <- function(projectDir) {
  table <- as.data.frame(readExcel(file.path(projectDir, "Project.xlsx")))
  table$Value[table$Property == "esqlabsRVersion"] <- "<version>"
  table[, c("Property", "Value")]
}

test_that("convertProjectToV6() writes the v6 workbooks", {
  projectDir <- .esqlabsR5ProjectDir()
  suppressWarnings(convertProjectToV6(
    legacyExcelProjectPath(projectDir),
    silent = TRUE
  ))

  expect_snapshot(cat(.writtenWorkbookLayout(projectDir), sep = "\n"))
})

test_that("convertProjectToV6() writes the v6 property sheet", {
  projectDir <- .esqlabsR5LegacyProject()
  # A workbook the esqlabsR 5 property sheet does not name is read under its
  # usual name, and the v6 property sheet names it.
  .writeExcel(
    list(
      Global = data.frame(
        `Container Path` = "Organism|Liver",
        `Molecule Name` = "Aciclovir",
        `Is Present` = TRUE,
        Value = 1,
        Units = "\u00b5mol/l",
        `Scale Divisor` = 1,
        `Neg. Values Allowed` = FALSE,
        check.names = FALSE
      )
    ),
    file.path(projectDir, "Configurations", "InitialConditions.xlsx")
  )
  converted <- convertExcelProject(projectDir)

  expect_snapshot(print(.convertedProperties(projectDir)))
  expect_true(dir.exists(converted$project$paths$simulationsFolder))
  # The workbook is in the v6 layout already, so it is carried over unchanged.
  expect_length(converted$project$definitions$initialConditions, 1L)
  expect_identical(
    unname(tools::md5sum(file.path(
      projectDir,
      "Configurations",
      "InitialConditions.xlsx"
    ))),
    unname(tools::md5sum(file.path(
      projectDir,
      "esqlabsR5",
      "Configurations",
      "InitialConditions.xlsx"
    )))
  )
})

test_that("convertProjectToV6() carries a DefaultSolverSettings sheet over", {
  projectDir <- .esqlabsR5LegacyProject()
  configPath <- legacyExcelProjectPath(projectDir)
  .writeExcel(
    list(
      Sheet1 = readExcel(configPath),
      DefaultSolverSettings = data.frame(
        Setting = "relTol",
        Value = "1e-6",
        Description = NA_character_
      )
    ),
    configPath
  )

  converted <- convertExcelProject(projectDir)

  expect_identical(
    converted$project$defaultSolverSettings,
    list(relTol = 1e-6)
  )
})

test_that("a converted project is in sync with the v6 workbooks", {
  converted <- convertExcelProject(.esqlabsR5ProjectDir())

  status <- suppressMessages(projectStatus(converted$project))

  expect_true(status$excel_in_sync)
})

test_that("convertProjectToV6() names the workbooks it writes, and only those", {
  projectDir <- .esqlabsR5LegacyProject()
  configDir <- file.path(projectDir, "Configurations")
  # No populations workbook, but a scenario that reads its population from a CSV
  # file: the v6 workbook that lists the file is new. An applications workbook
  # without a parameter sheet leaves nothing to write.
  file.remove(file.path(configDir, "Populations.xlsx"))
  .writeExcel(
    list(Notes = data.frame(Note = "not a parameter sheet")),
    file.path(configDir, "Applications.xlsx")
  )
  configPath <- legacyExcelProjectPath(projectDir)
  properties <- readExcel(configPath)
  .writeExcel(
    properties[properties$Property != "populationsFile", ],
    configPath
  )

  suppressWarnings(convertProjectToV6(configPath, silent = TRUE))

  written <- .convertedProperties(projectDir)
  expect_identical(
    written$Value[written$Property == "populationsFile"],
    "Populations.xlsx"
  )
  expect_equal(
    as.data.frame(readExcel(
      file.path(configDir, "Populations.xlsx"),
      sheet = "CSVPopulations"
    )),
    data.frame(PopulationName = "CsvPop", file = "CsvPop.csv"),
    ignore_attr = "sheetRow"
  )
  expect_false("applicationsFile" %in% written$Property)
  expect_false(file.exists(file.path(configDir, "Applications.xlsx")))
})

test_that("convertProjectToV6() refuses a workbook file name outside the configurations folder", {
  projectDir <- .esqlabsR5ProjectDir()
  configPath <- legacyExcelProjectPath(projectDir)
  properties <- readExcel(configPath)
  properties$Value[properties$Property == "plotsFile"] <- "../Plots.xlsx"
  .writeExcel(properties, configPath)
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(configPath),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("convertProjectToV6() refuses a project whose workbooks it cannot find", {
  withr::local_envvar(MYCONF = "Configurations")
  for (configurationsFolder in c("Missing", "MYCONF", NA)) {
    projectDir <- .esqlabsR5ProjectDir()
    .setProperty(projectDir, "configurationsFolder", configurationsFolder)
    before <- .folderState(projectDir)

    expect_snapshot(
      convertProjectToV6(legacyExcelProjectPath(projectDir)),
      error = TRUE,
      transform = .redactTmpDir
    )
    expect_identical(.folderState(projectDir), before)
  }
})

test_that("convertProjectToV6() refuses a folder outside the project folder", {
  shared <- withr::local_tempdir()
  cases <- list(
    dataFolder = shared,
    dataFolder = "../elsewhere",
    modelFolder = "../Models/Simulations",
    outputFolder = "Results/../../Results",
    configurationsFolder = "../Configurations",
    configurationsFolder = "${ESQLABSR_TEST_CONFIGURATIONS}"
  )
  for (i in seq_along(cases)) {
    projectDir <- .esqlabsR5ProjectDir()
    configPath <- legacyExcelProjectPath(projectDir)
    properties <- readExcel(configPath)
    properties$Value[properties$Property == names(cases)[[i]]] <- cases[[i]]
    .writeExcel(properties, configPath)
    before <- .folderState(projectDir)

    expect_snapshot(
      convertProjectToV6(configPath),
      error = TRUE,
      transform = .redactTmpDir
    )
    expect_identical(.folderState(projectDir), before)
  }
})

# Environment variables in folder values (#1411) ----

test_that("convertProjectToV6() writes a folder on a drive named by a variable as ${NAME}", {
  # The data sits on a shared drive that esqlabsR 5 reached through SHARED.
  shared <- withr::local_tempdir()
  projectDir <- .esqlabsR5ProjectDir()
  file.rename(file.path(projectDir, "Data"), file.path(shared, "Data"))
  withr::local_envvar(SHARED = normalizePath(shared, "/"))
  .setProperty(projectDir, "dataFolder", "SHARED/Data")

  converted <- convertExcelProject(projectDir)

  expect_identical(.convertedFilePaths(projectDir)$dataFolder, "${SHARED}/Data")
  expect_identical(
    list.files(file.path(projectDir, "definitions", "observed-data-sources")),
    "testproject_timevaluesdata.json"
  )
  expect_false(any(grepl("not found", converted$warnings, fixed = TRUE)))
})

test_that("convertProjectToV6() writes a variable naming a folder of the project as ${NAME}", {
  projectDir <- .esqlabsR5ProjectDir()
  # Not `MODELS`: on Windows a variable name ignores case, so it would match the
  # fixture's own `Models` folder.
  withr::local_envvar(
    OBSDATA = "Data",
    MDL = "Models",
    # esqlabsR 5 reads the populations folder inside the configurations
    # folder.
    POPCSV = "PopulationsCSV",
    OUT = "Results"
  )
  .setProperty(projectDir, "dataFolder", "OBSDATA")
  .setProperty(projectDir, "modelFolder", "MDL/Simulations/")
  .setProperty(projectDir, "populationsFolder", "POPCSV")
  .setProperty(projectDir, "outputFolder", "OUT/")

  converted <- convertExcelProject(projectDir)

  expect_identical(
    .convertedFilePaths(projectDir)[c(
      "dataFolder",
      "simulationsFolder",
      "populationsFolder",
      "outputFolder"
    )],
    list(
      dataFolder = "${OBSDATA}",
      simulationsFolder = "${MDL}/Simulations/",
      populationsFolder = "Configurations/${POPCSV}",
      outputFolder = "${OUT}/"
    )
  )
  paths <- converted$project$paths
  expect_true(dir.exists(paths$simulationsFolder))
  expect_true(file.exists(file.path(
    paths$populationsFolder,
    "TestPopulation.csv"
  )))
  expect_length(converted$project$definitions$observedDataSources, 1L)
})

test_that("convertProjectToV6() keeps a part of a folder value that holds 'path'", {
  projectDir <- .esqlabsR5ProjectDir()
  dir.create(file.path(projectDir, "DataPath"))
  file.copy(
    list.files(file.path(projectDir, "Data"), full.names = TRUE),
    file.path(projectDir, "DataPath")
  )
  withr::local_envvar(DataPath = "Elsewhere")
  .setProperty(projectDir, "dataFolder", "DataPath")

  converted <- convertExcelProject(projectDir)

  expect_identical(.convertedFilePaths(projectDir)$dataFolder, "DataPath")
  expect_length(converted$project$definitions$observedDataSources, 1L)
})

test_that("the conversion summary names each folder value it rewrote", {
  projectDir <- .esqlabsR5ProjectDir()
  withr::local_envvar(OBSDATA = "Data", MDL = "Models")
  .setProperty(projectDir, "dataFolder", "OBSDATA")
  .setProperty(projectDir, "modelFolder", "MDL/Simulations/")

  summary <- character()
  suppressWarnings(withCallingHandlers(
    convertProjectToV6(legacyExcelProjectPath(projectDir)),
    message = function(m) {
      if (inherits(m, "esqlabsR_conversionSummary")) {
        summary <<- c(summary, conditionMessage(m))
      }
      invokeRestart("muffleMessage")
    }
  ))

  expect_snapshot(cat(summary, sep = "\n"), transform = .redactTmpDir)
})

# Parameter sets ----

# A one-row parameter sheet, for a test to add to a workbook.
.parameterSheet <- function(parameterName = "Volume", value = 1) {
  data.frame(
    `Container Path` = "Organism|Liver",
    `Parameter Name` = parameterName,
    Value = value,
    Units = "l",
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# esqlabsR 5 opens only the sheets a scenario names, so a workbook can hold a
# notes sheet beside its parameter sheets. The conversion leaves it out and says
# so, while the import stops at such a sheet (#1181).
test_that(".v5ParseParameterSheets skips a sheet without the parameter columns", {
  path <- file.path(withr::local_tempdir(), "ModelParameters.xlsx")
  .writeExcel(
    list(
      Global = data.frame(
        `Container Path` = "Organism",
        `Parameter Name` = "Age",
        Value = 30,
        Units = "year(s)",
        check.names = FALSE,
        stringsAsFactors = FALSE
      ),
      `Organ notes` = data.frame(
        Organ = c("Liver", "Kidney"),
        Comment = c("see ref", "TBD"),
        stringsAsFactors = FALSE
      )
    ),
    path
  )

  expect_warning(
    result <- .v5ParseParameterSheets(path),
    "Organ notes"
  )
  expect_named(result, "Global")
  expect_length(result$Global, 1L)
})

# A sheet name is free text, so it can hold braces. The warning must quote it and
# not evaluate it.
test_that("the skipped-sheet warning quotes a sheet name containing braces", {
  path <- file.path(withr::local_tempdir(), "ModelParameters.xlsx")
  .writeExcel(
    list(`Notes {draft}` = data.frame(Organ = "Liver", Comment = "x")),
    path
  )

  expect_warning(
    result <- .v5ParseParameterSheets(path),
    "Notes \\{draft\\}"
  )
  expect_length(result, 0L)
})

# A `Value` cell with text in it, as in a fit-bounds sheet copied from a parameter
# sheet, skips its row, and the warning names the sheet, the row and the cell
# (#1189).
test_that(".v5ParseParameterSheets skips a non-numeric Value cell", {
  paramFile <- withr::local_tempfile(fileext = ".xlsx")
  df <- data.frame(
    `Container Path` = "Organism|A",
    `Parameter Name` = c("P", "Q", "R"),
    Value = c("not_a_number", "1,5", "2"),
    Units = "mg",
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  .writeExcel(list(Global = df), paramFile)

  # Not a snapshot: the warning names the workbook, whose path is a temp file
  # here, so a snapshot would record a machine-specific string.
  expect_warning(
    parsed <- .v5ParseParameterSheets(paramFile),
    class = "esqlabsR_convertSkippedNonNumericRows"
  )
  # Each skipped row is named with its sheet, row and cell. The rows are the
  # workbook's, so the first data row is row 2, below the header.
  expect_warning(
    .v5ParseParameterSheets(paramFile),
    'row 2: "not_a_number"'
  )
  expect_warning(.v5ParseParameterSheets(paramFile), 'row 3: "1,5"')
  # Only the numeric row survives; a comma-decimal is text, so it is skipped
  # rather than silently read as 1.
  expect_length(parsed$Global, 1L)
  expect_identical(parsed$Global[[1]]$value, 2)
})

# Blank rows are dropped on read, so the parsed-frame index is not the row Excel
# shows. Findability is the whole purpose of the reported number, so it is the
# workbook row: blank rows above the offender counted, header included.
test_that("a skipped row is reported at its workbook row", {
  paramFile <- withr::local_tempfile(fileext = ".xlsx")
  df <- data.frame(
    `Container Path` = c("Organism|A", NA, NA, "Organism|A"),
    `Parameter Name` = c("P", NA, NA, "Q"),
    Value = c("1", NA, NA, "lower"),
    Units = c("mg", NA, NA, "mg"),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  .writeExcel(list(Global = df), paramFile)

  # The offending cell is on sheet row 5: header, one data row, two blank rows.
  expect_warning(.v5ParseParameterSheets(paramFile), "row 5")
})

# A sheet that had rows but kept none describes no parameter, so it becomes no
# definition.
test_that("a sheet whose every row is skipped becomes no parameter set", {
  paramFile <- withr::local_tempfile(fileext = ".xlsx")
  .writeExcel(
    list(
      Global = data.frame(
        `Container Path` = "Organism|A",
        `Parameter Name` = "P",
        Value = "1",
        Units = "mg",
        check.names = FALSE
      ),
      RefConc_fit = data.frame(
        `Container Path` = "Target",
        `Parameter Name` = c("Reference concentration", "Kd"),
        Value = c("lower", "upper"),
        Units = "nmol/l",
        check.names = FALSE
      )
    ),
    paramFile
  )

  expect_warning(
    parsed <- .v5ParseParameterSheets(paramFile),
    class = "esqlabsR_convertSkippedNonNumericRows"
  )
  expect_named(parsed, "Global")
})

# The v6 workbooks are written without the skipped sheets and rows, because the
# import stops at them.
test_that("a project with a notes sheet and a fit-bounds sheet converts", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ModelParameters.xlsx"),
    function(sheets) {
      sheets[["Organ notes"]] <- data.frame(Organ = "Liver", Comment = "TBD")
      sheets[["RefConc_fit"]] <- data.frame(
        `Container Path` = "Target",
        `Parameter Name` = c("Reference concentration", "Kd", "koff"),
        Value = c("lower", "2.5", "upper"),
        Units = c("nmol/l", "nmol/l", "1/min"),
        check.names = FALSE
      )
      sheets
    }
  )

  converted <- convertExcelProject(projectDir)

  expect_length(converted$warnings, 2L)
  expect_match(converted$warnings[[1]], "Organ notes")
  expect_match(converted$warnings[[2]], "RefConc_fit")
  sets <- .unwrapDefinitionList(converted$project$definitions$parameterSets)
  expect_false("organ_notes" %in% names(sets))
  expect_length(sets$refconc_fit, 1L)
  expect_identical(
    unclass(sets$refconc_fit[[1]])[c("parameterName", "value")],
    list(parameterName = "Kd", value = 2.5)
  )
})

test_that("convertProjectToV6() keeps each parameter set in its workbook and links it", {
  projectDir <- .esqlabsR5LegacyProject()
  converted <- convertExcelProject(projectDir)
  configDir <- file.path(projectDir, "Configurations")

  expect_identical(
    readxl::excel_sheets(file.path(configDir, "ModelParameters.xlsx")),
    c("Global", "Aciclovir", "Sheet, with comma")
  )
  expect_identical(
    readxl::excel_sheets(file.path(configDir, "Applications.xlsx")),
    c("ApplicationProtocols", "IV_250mg")
  )
  protocols <- readExcel(
    file.path(configDir, "Applications.xlsx"),
    sheet = "ApplicationProtocols"
  )
  expect_identical(protocols$ApplicationId, "IV_250mg")
  expect_identical(protocols$ParameterSets, "IV_250mg")
  biometrics <- readExcel(
    file.path(configDir, "Individuals.xlsx"),
    sheet = "IndividualBiometrics"
  )
  expect_identical(
    readxl::excel_sheets(file.path(configDir, "Individuals.xlsx")),
    c("IndividualBiometrics", "Adult", "Child")
  )
  expect_identical(biometrics$ParameterSets, c("Adult", "Child"))
  expect_false("Individual Parameter Sets" %in% names(biometrics))

  expect_identical(
    unlist(converted$project$definitions$individuals[["child"]]$parameterSets),
    "child"
  )
  expect_identical(
    unname(parameterSetSectionIds(converted$project)),
    list(
      c("aciclovir", "global", "sheet__with_comma"),
      c("adult", "child"),
      "iv_250mg"
    )
  )
  expect_identical(converted$warnings, character())
})

# esqlabsR 5 reads a sheet by its exact name, so `Dose A` and `Dose_A` are two
# sheets, while both names give the id `dose_a`. Each reference has to follow its
# own sheet, or a simulation runs with the parameters of the other one.
test_that("references to two sheets whose names give one id keep their own sheet", {
  projectDir <- .esqlabsR5ProjectDir()
  configDir <- file.path(projectDir, "Configurations")
  editWorkbookSheets(
    file.path(configDir, "ModelParameters.xlsx"),
    function(sheets) {
      sheets[["Dose A"]] <- .parameterSheet("Volume", 1)
      sheets[["Dose_A"]] <- .parameterSheet("Volume", 2)
      sheets
    }
  )
  editWorkbookSheets(
    file.path(configDir, "Scenarios.xlsx"),
    function(sheets) {
      # The first two rows are `TestScenario` and `TestScenario2`.
      sheets$Scenarios$ModelParameterSheets[1:2] <- c(
        "Dose A",
        "Global, Dose_A"
      )
      sheets$Scenarios$ApplicationProtocol[1:2] <- c("IV 5mg", "IV_5mg")
      sheets
    }
  )
  editWorkbookSheets(
    file.path(configDir, "Individuals.xlsx"),
    function(sheets) {
      sheets$IndividualBiometrics$IndividualId[[1]] <- "Child 1"
      sheets[["Child_1"]] <- .parameterSheet("Volume", 3)
      sheets[["Child 1"]] <- .parameterSheet("Volume", 4)
      sheets
    }
  )
  editWorkbookSheets(
    file.path(configDir, "Applications.xlsx"),
    function(sheets) {
      sheets[["IV 5mg"]] <- .parameterSheet("Dose", 5)
      sheets[["IV_5mg"]] <- .parameterSheet("Dose", 6)
      sheets
    }
  )

  converted <- convertExcelProject(projectDir)

  definitions <- converted$project$definitions
  valuesOf <- function(ids) {
    sets <- .allParameterSets(converted$project)[unlist(ids)]
    unname(vapply(sets, \(set) set[[1]]$value, double(1)))
  }
  doseOf <- function(scenario) {
    application <- definitions$scenarios[[scenario]]$application
    valuesOf(definitions$applications[[application]]$parameterSets)
  }
  expect_identical(
    valuesOf(definitions$scenarios[["testscenario"]]$parameterSets),
    1
  )
  expect_identical(
    valuesOf(definitions$scenarios[["testscenario2"]]$parameterSets)[[2]],
    2
  )
  expect_identical(
    valuesOf(definitions$individuals[["child_1"]]$parameterSets),
    4
  )
  expect_identical(c(doseOf("testscenario"), doseOf("testscenario2")), c(5, 6))
  expect_snapshot(cat(
    .redactTmpDir(grep("renamed:", converted$warnings, value = TRUE)),
    sep = "\n"
  ))
})

# esqlabsR 5 applies the sheet with exactly the individual's name, and no sheet
# when the spelling differs.
test_that("a sheet spelled differently from the individual is not linked to it", {
  projectDir <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Individuals.xlsx"),
    function(sheets) {
      names(sheets)[names(sheets) == "Indiv1"] <- "indiv1"
      sheets
    }
  )

  project <- convertExcelProject(projectDir)$project

  expect_length(project$definitions$individuals[["indiv1"]]$parameterSets, 0L)
  expect_named(project$definitions$individualParameterSets, "indiv1")
})

# `as.character(100000)` is `1e+05`, which names neither the sheet nor the CSV
# file of the id.
test_that("an id typed as a number keeps its digits", {
  projectDir <- .esqlabsR5ProjectDir()
  configDir <- file.path(projectDir, "Configurations")
  editWorkbookSheets(
    file.path(configDir, "Individuals.xlsx"),
    function(sheets) {
      sheets$IndividualBiometrics <- sheets$IndividualBiometrics[1, ]
      sheets$IndividualBiometrics$IndividualId <- 100000
      names(sheets)[names(sheets) == "Indiv1"] <- "100000"
      sheets
    }
  )

  project <- convertExcelProject(projectDir)$project

  expect_identical(
    unlist(project$definitions$individuals[["100000"]]$parameterSets),
    "100000"
  )
  expect_identical(
    .v5TextIds(data.frame(PopulationId = c(200000, NA, 12)), "PopulationId"),
    data.frame(PopulationId = c("200000", NA, "12"))
  )
})

test_that("a renamed parameter set keeps a name Excel can hold", {
  projectDir <- .esqlabsR5LegacyProject()
  # As long as an Excel sheet name can be.
  longName <- "Adult_with_a_long_name_31_chars"
  expect_identical(nchar(longName), 31L)
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ModelParameters.xlsx"),
    function(sheets) {
      c(sheets, stats::setNames(list(.parameterSheet()), longName))
    }
  )
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Individuals.xlsx"),
    function(sheets) {
      sheets[[longName]] <- .parameterSheet("Weight", 2)
      sheets$IndividualBiometrics$IndividualId[[1]] <- longName
      sheets
    }
  )

  converted <- suppressWarnings(convertExcelProject(projectDir))

  renamed <- "Adult_with_a_long_name_31_cha_2"
  expect_identical(nchar(renamed), 31L)
  expect_contains(
    readxl::excel_sheets(
      file.path(projectDir, "Configurations", "Individuals.xlsx")
    ),
    renamed
  )
  individual <- converted$project$definitions$individuals[[tolower(longName)]]
  expect_identical(unlist(individual$parameterSets), tolower(renamed))
})

test_that("an Individual Parameter Sets cell naming another set is reported", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Individuals.xlsx"),
    function(sheets) {
      sheets$IndividualBiometrics$`Individual Parameter Sets` <- c(
        "Adult, Global",
        "Child"
      )
      sheets
    }
  )

  warning <- expect_warning(
    convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
    class = "esqlabsR_convertIndividualParameterSets"
  )
  expect_snapshot(cat(conditionMessage(warning)), transform = .redactTmpDir)

  project <- suppressWarnings(loadProject(file.path(
    projectDir,
    "Project.json"
  )))
  expect_identical(
    unlist(project$definitions$individuals[["adult"]]$parameterSets),
    "adult"
  )
})

# Individuals and populations ----

# The esqlabsR 5 `Protein` + `Ontogeny` column pair holds two comma lists,
# zipped positionally, and becomes the single `Protein Ontogenies` column.
test_that("convertProjectToV6() writes a Protein + Ontogeny pair as one Protein Ontogenies column", {
  projectDir <- .esqlabsR5LegacyProject()
  converted <- convertExcelProject(projectDir)
  configDir <- file.path(projectDir, "Configurations")

  biometrics <- readExcel(
    file.path(configDir, "Individuals.xlsx"),
    sheet = "IndividualBiometrics"
  )
  expect_identical(
    biometrics$`Protein Ontogenies`,
    c("CYP3A4:CYP3A4", "CYP3A4:CYP3A4,CYP2D6:CYP2C8")
  )
  expect_false(any(c("Protein", "Ontogeny") %in% names(biometrics)))
  populations <- readExcel(
    file.path(configDir, "Populations.xlsx"),
    sheet = "Demographics"
  )
  expect_identical(
    populations$`Protein Ontogenies`,
    c("CYP3A4:CYP3A4,CYP2D6:CYP2C8", NA)
  )
  expect_false(any(c("Protein", "Ontogeny") %in% names(populations)))

  # `adult` declares one ontogeny in the workbook, `child` two, `adultpop` two.
  definitions <- converted$project$definitions
  expect_identical(
    definitions$individuals[["adult"]]$proteinOntogenies,
    "CYP3A4:CYP3A4"
  )
  expect_identical(
    definitions$individuals[["child"]]$proteinOntogenies,
    c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  )
  expect_identical(
    definitions$populations[["adultpop"]]$proteinOntogenies,
    c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  )
})

test_that("a filled UserDefinedVariability sheet is reported", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Populations.xlsx"),
    function(sheets) {
      sheets$UserDefinedVariability <- data.frame(
        `Container Path` = "Organism|Liver",
        `Parameter Name` = "Volume",
        Mean = 1.5,
        SD = 0.2,
        Distribution = "Normal",
        check.names = FALSE
      )
      sheets
    }
  )
  warning <- expect_warning(
    convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
    class = "esqlabsR_convertUserDefinedVariability"
  )
  expect_snapshot(cat(conditionMessage(warning)), transform = .redactTmpDir)
})

# esqlabsR 5 looks an individual and a population up by its id, so it never read
# a remark below the table. The import stops at such a row.
test_that("rows without an id are not converted", {
  projectDir <- .esqlabsR5ProjectDir()
  configDir <- file.path(projectDir, "Configurations")
  addRemark <- function(sheet) {
    function(sheets) {
      sheets[[sheet]][nrow(sheets[[sheet]]) + 1L, "species"] <- "to be checked"
      sheets
    }
  }
  reference <- convertExcelProject(.esqlabsR5ProjectDir())$project
  editWorkbookSheets(
    file.path(configDir, "Individuals.xlsx"),
    addRemark("IndividualBiometrics")
  )
  editWorkbookSheets(
    file.path(configDir, "Populations.xlsx"),
    addRemark("Demographics")
  )

  project <- convertExcelProject(projectDir)$project

  expect_equal(
    names(project$definitions$individuals),
    names(reference$definitions$individuals)
  )
  expect_equal(
    names(project$definitions$populations),
    names(reference$definitions$populations)
  )
})

# esqlabsR 5 passes every filled column to `createPopulationCharacteristics()`.
test_that("a filled Demographics column the import does not read is reported", {
  convertWith <- function(columns) {
    projectDir <- .esqlabsR5ProjectDir()
    editWorkbookSheets(
      file.path(projectDir, "Configurations", "Populations.xlsx"),
      function(sheets) {
        sheets$Demographics[names(columns)] <- columns
        sheets
      }
    )
    warnings <- character()
    withCallingHandlers(
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
      esqlabsR_convertDemographicsColumns = function(cnd) {
        warnings <<- c(warnings, conditionMessage(cnd))
        invokeRestart("muffleWarning")
      }
    )
    .redactTmpDir(warnings)
  }

  expect_snapshot(cat(convertWith(list(
    ageUnit = "month(s)",
    gestationalAgeMin = 30
  ))))
  expect_identical(
    convertWith(list(ageUnit = "year(s)", gestationalAgeMin = NA)),
    character()
  )
})

# In esqlabsR 5 a scenario with `ReadPopulationFromCSV` loads
# `<PopulationId>.csv`, and another scenario can sample the `Demographics` row of
# the same id. The fixture has both, so the file becomes a population of its own.
test_that("convertProjectToV6() makes a population of each CSV file the scenarios read", {
  projectDir <- .esqlabsR5ProjectDir()
  converted <- convertExcelProject(projectDir)
  configDir <- file.path(projectDir, "Configurations")

  scenarios <- readExcel(
    file.path(configDir, "Scenarios.xlsx"),
    sheet = "Scenarios"
  )
  expect_false("ReadPopulationFromCSV" %in% names(scenarios))
  populationsFile <- file.path(configDir, "Populations.xlsx")
  expect_identical(
    readxl::excel_sheets(populationsFile),
    c("Demographics", "CSVPopulations")
  )
  expect_equal(
    as.data.frame(readExcel(populationsFile, sheet = "CSVPopulations")),
    data.frame(
      PopulationName = "TestPopulation_CSV",
      file = "TestPopulation.csv"
    ),
    ignore_attr = "sheetRow"
  )

  definitions <- converted$project$definitions
  expect_identical(
    c(
      sampled = definitions$scenarios[["populationscenario"]]$population,
      fromFile = definitions$scenarios[["populationscenariofromcsv"]]$population
    ),
    c(sampled = "testpopulation", fromFile = "testpopulation_csv")
  )
  expect_identical(
    definitions$populations[["testpopulation_csv"]]$file,
    "TestPopulation.csv"
  )
  expect_identical(
    definitions$populations[["testpopulation"]]$numberOfIndividuals,
    2
  )
})

test_that(".v5ConvertCsvPopulations keeps an id that only stands for the file", {
  scenarios <- data.frame(
    Scenario_name = c("file", "sameFile", "sampled", "noPopulation", "clash"),
    PopulationId = c("Adults", "Adults", "Children", NA, "Children"),
    ReadPopulationFromCSV = c(TRUE, TRUE, NA, TRUE, TRUE)
  )

  # `Children` is not on a Demographics sheet, so esqlabsR 5 could not run the
  # `sampled` scenario. It must not silently run on the file instead.
  converted <- .v5ConvertCsvPopulations(scenarios, NULL)

  expect_identical(
    converted$scenarios$PopulationId,
    c("Adults", "Adults", "Children", NA, "Children_CSV")
  )
  expect_identical(
    converted$populations,
    data.frame(
      PopulationName = c("Adults", "Children_CSV"),
      file = c("Adults.csv", "Children.csv")
    )
  )
  expect_identical(
    converted$renamed,
    list(from = "Children", to = "Children_CSV")
  )
})

# Scenarios ----

# esqlabsR 5 gives a scenario every path listed under the id it names.
test_that("an OutputPathId listed for several paths keeps all of them", {
  sheets <- list(
    Scenarios = data.frame(
      Scenario_name = c("both", "other", "none"),
      OutputPathsIds = c("Plasma, Fat", "Fat", NA)
    ),
    OutputPaths = data.frame(
      OutputPathId = c("Plasma", "Plasma", "Fat", "Plasma", "Plasma_2"),
      OutputPath = c("Blood|Plasma", "Liver|Plasma", "Fat", "Blood|Plasma", "X")
    )
  )

  split <- .v5SplitOutputPathIds(sheets)

  expect_identical(
    as.list(split$OutputPaths),
    list(
      OutputPathId = c("Plasma", "Plasma_3", "Fat", "Plasma_2"),
      OutputPath = c("Blood|Plasma", "Liver|Plasma", "Fat", "X")
    )
  )
  expect_identical(
    split$Scenarios$OutputPathsIds,
    c("Plasma, Plasma_3, Fat", "Fat", NA)
  )
})

test_that("convertProjectToV6() writes scenario booleans as TRUE / FALSE and keeps a changed name as the label", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Scenarios.xlsx"),
    function(sheets) {
      scenarios <- sheets$Scenarios
      scenarios$Scenario_name[scenarios$Scenario_name == "PIScenario2"] <-
        "PI Scenario 2"
      scenarios$SteadyState <- c("Yes", "no", "1", "0", NA, "TRUE")
      sheets$Scenarios <- scenarios
      sheets
    }
  )
  converted <- convertExcelProject(projectDir)

  scenarios <- readExcel(
    file.path(projectDir, "Configurations", "Scenarios.xlsx"),
    sheet = "Scenarios"
  )
  expect_identical(names(scenarios)[1:2], c("Scenario_name", "Label"))
  expect_identical(
    scenarios$Label,
    ifelse(scenarios$Scenario_name == "PI Scenario 2", "PI Scenario 2", NA)
  )
  expect_identical(scenarios$SteadyState, c(TRUE, FALSE, TRUE, FALSE, NA, TRUE))

  # `PI Scenario 2` loses its spaces in the id and keeps them in the label;
  # `AdultScenario` only loses its capitals, so it gets no label.
  definitions <- converted$project$definitions$scenarios
  expect_identical(definitions[["pi_scenario_2"]]$label, "PI Scenario 2")
  expect_null(definitions[["adultscenario"]]$label)
})

test_that("convertProjectToV6() stops on a scenario boolean it cannot read, before changing the folder", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Scenarios.xlsx"),
    function(sheets) {
      sheets$Scenarios$SteadyState[[1]] <- "maybe"
      sheets
    }
  )
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(legacyExcelProjectPath(projectDir)),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(projectDir), before)
})

# Plots ----

test_that("convertProjectToV6() writes the plot sheets with the v6 columns", {
  plots <- data.frame(
    plotID = c("P1", "P2", "P3"),
    DataCombinedName = c("AciclovirPVB", NA, "AciclovirPVB"),
    dataCombined = c(NA, "AciclovirPop", "Ignored"),
    plotType = "individual",
    stringsAsFactors = FALSE
  )
  expect_identical(
    .v5ConvertPlotSheet(plots),
    data.frame(
      plotId = c("P1", "P2", "P3"),
      dataCombined = c("AciclovirPVB", "AciclovirPop", "AciclovirPVB"),
      plotType = "individual",
      stringsAsFactors = FALSE
    )
  )

  grids <- data.frame(
    name = c("Aciclovir", "Aciclovir2"),
    plotIDs = c("\"P1\", \"P2\"", "P2"),
    title = c("Aciclovir", NA),
    stringsAsFactors = FALSE
  )
  expect_identical(
    .v5ConvertPlotGridSheet(grids),
    data.frame(
      plotGridId = c("Aciclovir", "Aciclovir2"),
      plots = c("\"P1\", \"P2\"", "P2"),
      title = c("Aciclovir", NA),
      stringsAsFactors = FALSE
    )
  )
})

test_that("a true-or-false plot setting that is no boolean spelling is kept for validation", {
  expect_identical(
    .v5PlotLogicalColumn(c("no", "sometimes", NA), "displayLLOQ"),
    c("FALSE", "sometimes", NA)
  )
})

# Parameter identification ----

test_that("convertProjectToV6() writes the parameter-identification sheets an export writes", {
  .localSnapshotOptions()
  projectDir <- .esqlabsR5LegacyProject()
  converted <- convertExcelProject(projectDir)
  piFile <- file.path(
    projectDir,
    "Configurations",
    "ParameterIdentification.xlsx"
  )

  expect_snapshot(
    for (sheet in readxl::excel_sheets(piFile)) {
      cat(sheet, "\n")
      print(as.data.frame(readExcel(piFile, sheet = sheet)))
    }
  )

  # The export of the converted project writes the same task back.
  exported <- .parameterIdentificationToExcelSheets(.unwrapDefinitionList(
    converted$project$definitions$parameterIdentification
  ))
  expect_identical(
    exported$PIParameters$id,
    readExcel(piFile, sheet = "PIParameters")$id
  )
})

test_that("an ObservedDataSheet the data workbook lacks is reported", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIOutputMappings$ObservedDataSheet <- "Laskin 1982.Group B"
      sheets
    }
  )

  warning <- expect_warning(
    convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
    class = "esqlabsR_convertMissingPIObservedDataSheets"
  )
  expect_snapshot(cat(conditionMessage(warning)))
})

test_that("a missing data workbook leaves the ObservedDataSheet check to the import", {
  projectDir <- .esqlabsR5LegacyProject()
  unlink(file.path(projectDir, "Data"), recursive = TRUE)

  converted <- convertExcelProject(projectDir)

  expect_false(any(grepl("ObservedDataSheet", converted$warnings)))
  expect_true(any(grepl("was not found", converted$warnings)))
})

# esqlabsR 5 readers, unit by unit ----
#
# Each block pins one of the converter's readers of an esqlabsR 5 sheet.

test_that(".v5UniqueImportedId falls back instead of aborting on an empty cell", {
  expect_identical(.v5UniqueImportedId(character(0), character()), "item")
  expect_identical(.v5UniqueImportedId(NULL, character()), "item")
  expect_identical(.v5UniqueImportedId(NA, character()), "item")
  expect_identical(.v5UniqueImportedId("   ", character()), "item")
  # A usable cell is unaffected, and a clash still gets a suffix.
  expect_identical(.v5UniqueImportedId("Conc", character()), "conc")
  expect_identical(.v5UniqueImportedId("Conc", "conc"), "conc_2")
})

# The 5.x parameter-identification layout has no `PITasks` sheet; each sheet is
# keyed by a `PITaskName` column, with the configuration split across
# `PIConfiguration` / `AlgorithmOptions` / `CIOptions`. The converter reassembles
# each task's parameters, output mappings, and nested configuration into the
# shape a v6 task has (#1158).
test_that(".v5ParsePI parses the 5.x PITaskName layout", {
  piFile <- testthat::test_path(
    "data",
    "TestProjectExcel",
    "Configurations",
    "ParameterIdentification.xlsx"
  )
  tasks <- .v5ParsePI(
    .v5ReadSheets(piFile, readxl::excel_sheets(piFile)),
    list()
  )
  expect_setequal(
    vapply(tasks, function(t) t$id, character(1)),
    c("AciclovirSimple", "AciclovirSimplePathId", "AciclovirMultiScenario")
  )

  simple <- tasks[[which(
    vapply(tasks, function(t) t$id == "AciclovirSimple", logical(1))
  )]]

  # A parameter joins `Container Path` and `Parameter Name` into the flat path
  # and coins a canonical id from the parameter name.
  expect_length(simple$parameters, 1L)
  param <- simple$parameters[[1]]
  expect_identical(param$id, "lipophilicity")
  expect_identical(param$path, "Aciclovir|Lipophilicity")
  expect_identical(param$units, "Log Units")
  expect_identical(param$minValue, -10)

  # The configuration gathers the scalar fields, the algorithm options, and the
  # CI options from their separate sheets.
  expect_identical(simple$configuration$algorithm, "BOBYQA")
  expect_identical(simple$configuration$ciMethod, "hessian")
  expect_identical(simple$configuration$algorithmOptions$maxeval, 100)
  expect_identical(simple$configuration$ciOptions$confLevel, 0.95)

  # The observed-data DataSet name is kept verbatim.
  mapping <- simple$outputMappings[[1]]
  expect_true(startsWith(mapping$observedData, "Laskin 1982.Group A"))
})

# An output mapping that names its output path by full OSPS path (not by id) is
# rewritten to the id of the matching `outputPaths` definition, so the reference
# resolves rather than dangling (#1158).
test_that(".v5ResolvePIOutputPathRefs rewrites a full-path mapping to the output-path id", {
  outputPaths <- c(Aciclovir_PVB = "Organism|PVB|Aciclovir|Plasma")
  tasks <- list(list(
    id = "t1",
    outputMappings = list(
      list(id = "m1", outputPath = "Organism|PVB|Aciclovir|Plasma"),
      list(id = "m2", outputPath = "already_an_id")
    )
  ))
  resolved <- .v5ResolvePIOutputPathRefs(tasks, outputPaths)
  expect_identical(
    resolved[[1]]$outputMappings[[1]]$outputPath,
    "Aciclovir_PVB"
  )
  # A value with no matching definition is left as-is.
  expect_identical(
    resolved[[1]]$outputMappings[[2]]$outputPath,
    "already_an_id"
  )
})

# A real esqlabsR 5 workbook can carry a trailing blank row or an empty cell;
# these are skipped or dropped, not turned into an injected `NA`, a `"...|NA"`
# path, or a stringified boolean.

test_that(".v5PIPath drops a blank parameter name instead of building a `|NA` path", {
  expect_null(.v5PIPath("Aciclovir", NA))
  expect_null(.v5PIPath("Aciclovir", ""))
  expect_identical(
    .v5PIPath("Aciclovir", "Lipophilicity"),
    "Aciclovir|Lipophilicity"
  )
  # A blank container with a real parameter still yields the parameter alone.
  expect_identical(.v5PIPath(NA, "Lipophilicity"), "Lipophilicity")
})

test_that(".v5PIPath tolerates an absent container or parameter cell", {
  expect_null(.v5PIPath(NULL, NULL))
  expect_null(.v5PIPath(character(0), character(0)))
  expect_null(.v5PIPath("Organism", NA))
  # A blank container yields the bare parameter name.
  expect_identical(.v5PIPath(NA, "Param"), "Param")
  expect_identical(.v5PIPath("   ", "Param"), "Param")
  expect_identical(.v5PIPath("Organism", "Param"), "Organism|Param")
})

test_that(".v5PIOptionRows coerces a boolean-string option but keeps numbers numeric", {
  df <- data.frame(
    PITaskName = c("t", "t", "t", "t"),
    OptionName = c("flag_true", "flag_false", "count", "method"),
    OptionValue = c("TRUE", "false", "5", "hessian"),
    stringsAsFactors = FALSE
  )
  o <- .v5PIOptionRows(df, "t")
  expect_identical(o$flag_true, TRUE)
  expect_identical(o$flag_false, FALSE)
  # A numeric value stays numeric (not misread as a boolean).
  expect_identical(o$count, 5)
  expect_identical(o$method, "hessian")
})

test_that(".v5PIOptionRows tolerates a sheet without the option columns", {
  noColumns <- data.frame(PITaskName = "t1", stringsAsFactors = FALSE)
  expect_identical(.v5PIOptionRows(noColumns, "t1"), list())

  blankName <- data.frame(
    PITaskName = c("t1", "t1"),
    OptionName = c("MaxIterations", NA),
    OptionValue = c("50", "ignored"),
    stringsAsFactors = FALSE
  )
  expect_identical(.v5PIOptionRows(blankName, "t1"), list(MaxIterations = 50))
})

# A mapping sheet whose `OutputPath` cell is blank parses: the mapping keeps no
# `outputPath`, so validation reports the incomplete mapping (#1190).
test_that(".v5ParsePIMappings parses a row with no output path", {
  blankCell <- data.frame(
    PITaskName = c("t1", "t1"),
    OutputPath = c("Organism|A|Conc", NA),
    Scenarios = c("s1", "s1"),
    DataSet = c("d1", "d2"),
    stringsAsFactors = FALSE
  )
  mappings <- .v5ParsePIMappings(blankCell, "t1", list())
  expect_length(mappings, 2L)
  expect_identical(mappings[[1]]$outputPath, "Organism|A|Conc")
  expect_null(mappings[[2]]$outputPath)
  # Still gets a usable, unique id.
  expect_identical(mappings[[2]]$id, "item")
})

# The sheet's oldest revision has no `OutputPath` column at all: it identified a
# mapping's output through the scenario, one mapping per output path the
# scenario declares (#1192).
test_that(".v5ParsePIMappings derives a missing OutputPath column", {
  noColumn <- data.frame(
    PITaskName = "t1",
    Scenarios = "s1, s2",
    DataSet = "d1",
    Scaling = "log",
    stringsAsFactors = FALSE
  )
  scenarios <- list(
    list(id = "s1", outputPaths = list("pvb", "urine")),
    list(id = "s2", outputPaths = list("pvb"))
  )

  mappings <- .v5ParsePIMappings(noColumn, "t1", scenarios)

  # One mapping per output path, not per scenario.
  expect_length(mappings, 2L)
  expect_identical(mappings[[1]]$outputPath, "pvb")
  expect_identical(unlist(mappings[[1]]$scenarios), c("s1", "s2"))
  expect_identical(mappings[[2]]$outputPath, "urine")
  expect_identical(unlist(mappings[[2]]$scenarios), "s1")
  expect_identical(mappings[[1]]$observedData, "d1")
  expect_identical(mappings[[1]]$scaling, "log")
})

test_that(".v5ParsePIMappings keeps and reports an underivable path", {
  noColumn <- data.frame(
    PITaskName = "t1",
    Scenarios = "s1",
    DataSet = "d1",
    stringsAsFactors = FALSE
  )

  expect_warning(
    mappings <- .v5ParsePIMappings(noColumn, "t1", list(list(id = "s1"))),
    class = "esqlabsR_convertIncompletePIOutputMappings"
  )
  expect_length(mappings, 1L)
  expect_null(mappings[[1]]$outputPath)
  expect_identical(mappings[[1]]$observedData, "d1")

  warning <- expect_warning(
    expect_length(.v5ParsePIMappings(noColumn, "t1", NULL), 1L),
    class = "esqlabsR_convertIncompletePIOutputMappings"
  )
  expect_snapshot(cat(conditionMessage(warning)))
})

test_that(".v5ParsePIMappings matches a scenario on its canonical id", {
  noColumn <- data.frame(
    PITaskName = "t1",
    Scenarios = "aciclovir iv",
    DataSet = "d1",
    stringsAsFactors = FALSE
  )
  scenarios <- list(list(id = "Aciclovir_IV", outputPaths = list("pvb")))

  mappings <- .v5ParsePIMappings(noColumn, "t1", scenarios)

  expect_length(mappings, 1L)
  expect_identical(mappings[[1]]$outputPath, "pvb")
})

test_that(".v5ParsePIMappings keeps a derived row with no DataSet", {
  noColumn <- data.frame(
    PITaskName = "t1",
    Scenarios = c("s1", "s1"),
    DataSet = c(NA, "d1"),
    stringsAsFactors = FALSE
  )
  scenarios <- list(list(id = "s1", outputPaths = list("pvb")))

  mappings <- .v5ParsePIMappings(noColumn, "t1", scenarios)

  expect_length(mappings, 2L)
  expect_null(mappings[[1]]$observedData)
  expect_identical(mappings[[1]]$outputPath, "pvb")
  expect_identical(mappings[[2]]$observedData, "d1")
})

# A `ParameterSets` cell names sheets of its own workbook. When one of those
# sheets is skipped it defines no set, so the reference has to go too, or the
# conversion writes a reference to a set that was never created (#1181).
test_that(".v5DropSkippedSheetRefs removes only references to skipped sheets", {
  expect_identical(
    .v5DropSkippedSheetRefs(c("Kept", "Skipped"), "Skipped"),
    "Kept"
  )
  # Nothing left: no reference remains.
  expect_length(.v5DropSkippedSheetRefs("Skipped", "Skipped"), 0L)
  expect_identical(.v5DropSkippedSheetRefs("Kept", "Skipped"), "Kept")
  expect_null(.v5DropSkippedSheetRefs(NULL, "Skipped"))
  # A reference matching on canonical id alone is still dropped.
  expect_length(.v5DropSkippedSheetRefs("skipped", "Skipped"), 0L)
})

test_that(".v5ScenarioLabels strips wrapping quotes before it compares and keeps", {
  expect_identical(
    .v5ScenarioLabels(
      c(
        "\"aciclovir_iv\"",
        "\"Aciclovir_IV\"",
        "\"Aciclovir IV\"",
        "Aciclovir IV"
      ),
      c(NA, NA, NA, "Aciclovir IV 250 mg")
    ),
    c(NA, NA, "Aciclovir IV", "Aciclovir IV 250 mg")
  )
})

# A legacy Scenarios sheet may spell booleans as `1`/`0` or `Yes`/`No`; the
# converter writes them as true/false, which the import reads.
test_that("the converted Scenarios sheet keeps the meaning of legacy boolean spellings", {
  scenarioDf <- data.frame(
    Scenario_name = c("s_yes", "s_no", "s_num"),
    IndividualId = NA_character_,
    PopulationId = NA_character_,
    ReadPopulationFromCSV = c("Yes", "no", "1"),
    ModelParameterSheets = NA_character_,
    ApplicationProtocol = NA_character_,
    SimulationTime = NA_character_,
    SimulationTimeUnit = NA_character_,
    SteadyState = c("true", "FALSE", "0"),
    SteadyStateTime = NA_real_,
    SteadyStateTimeUnit = NA_character_,
    OverwriteFormulasInSS = c("y", "n", "1"),
    ModelFile = "m.pkml",
    OutputPathsIds = "op1",
    stringsAsFactors = FALSE
  )
  sheet <- .v5ConvertScenariosSheet(scenarioDf)
  expect_identical(sheet$ReadPopulationFromCSV, c(TRUE, FALSE, TRUE))
  scenarios <- .parseExcelScenarios(sheet)

  expect_identical(scenarios[[1]]$steadyState, TRUE)
  expect_identical(scenarios[[1]]$overwriteFormulasInSS, TRUE)

  expect_identical(scenarios[[2]]$steadyState, FALSE)
  expect_identical(scenarios[[2]]$overwriteFormulasInSS, FALSE)

  expect_identical(scenarios[[3]]$steadyState, FALSE)
  expect_identical(scenarios[[3]]$overwriteFormulasInSS, TRUE)
})

# An esqlabsR 5 workbook spells the ontogenies as a `Protein` + `Ontogeny`
# column pair; the converted sheet must read back to the same ontogenies.

# One legacy-spelling row: the comma-separated `Protein` and `Ontogeny` cells
# pair up positionally.
.legacyOntogenyIndividual <- function(id, proteins, ontogenies) {
  dplyr::tibble(
    IndividualId = id,
    Species = "Human",
    Population = "European_ICRP_2002",
    Gender = "MALE",
    `Weight [kg]` = 73,
    `Height [cm]` = 176,
    `Age [year(s)]` = 30,
    Protein = proteins,
    Ontogeny = ontogenies
  )
}

.legacyOntogenyPopulation <- function(id, proteins, ontogenies) {
  dplyr::tibble(
    PopulationName = id,
    species = "Human",
    population = "European_ICRP_2002",
    numberOfIndividuals = 10,
    Protein = proteins,
    Ontogeny = ontogenies
  )
}

# The individuals and populations the import reads from a converted sheet.
.convertedIndividuals <- function(df) {
  .parseExcelIndividuals(.v5MergeOntogenyColumns(
    as.data.frame(df, check.names = FALSE),
    "individual",
    "IndividualId"
  ))
}

.convertedPopulations <- function(df) {
  .parseExcelPopulations(.v5MergeOntogenyColumns(
    as.data.frame(df, check.names = FALSE),
    "population",
    "PopulationName"
  ))
}

test_that("a legacy two-column Protein + Ontogeny sheet converts its ontogenies", {
  indiv <- .convertedIndividuals(.legacyOntogenyIndividual(
    "Indiv1",
    "CYP3A4,CYP2D6",
    "CYP3A4,CYP2C8"
  ))
  expect_identical(
    indiv[[1]]$proteinOntogenies,
    c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  )

  pop <- .convertedPopulations(.legacyOntogenyPopulation(
    "Pop1",
    "CYP3A4",
    "CYP3A4"
  ))
  expect_identical(pop[[1]]$proteinOntogenies, "CYP3A4:CYP3A4")

  # Whitespace around a value is workbook noise, not part of the protein name.
  spaced <- .convertedIndividuals(.legacyOntogenyIndividual(
    "Indiv2",
    "CYP3A4, CYP2D6",
    "CYP3A4 ,CYP2C8"
  ))
  expect_identical(
    spaced[[1]]$proteinOntogenies,
    c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  )
})

test_that("the current single-column spelling wins over the pair columns", {
  both <- .legacyOntogenyIndividual("Indiv1", "CYP2D6", "CYP2C8")
  both[["Protein Ontogenies"]] <- "CYP3A4:CYP3A4"
  expect_identical(
    .convertedIndividuals(both)[[1]]$proteinOntogenies,
    "CYP3A4:CYP3A4"
  )
})

test_that("an unpairable ontogeny declaration warns instead of dropping it in silence", {
  # Each protein needs its own ontogeny: with an unmatched count the positional
  # pairing has no answer, and the value would otherwise leave the project with
  # no message at all.
  expect_snapshot(
    indiv <- .convertedIndividuals(.legacyOntogenyIndividual(
      "Indiv1",
      "CYP3A4,CYP2D6",
      "CYP3A4"
    ))
  )
  expect_null(indiv[[1]]$proteinOntogenies)

  # A protein named with no ontogeny at all is the same failure.
  expect_snapshot(
    pop <- .convertedPopulations(.legacyOntogenyPopulation(
      "Pop1",
      "CYP3A4",
      NA
    ))
  )
  expect_null(pop[[1]]$proteinOntogenies)

  # Neither column filled is not a declaration, so it stays quiet.
  expect_no_warning(
    quiet <- .convertedPopulations(.legacyOntogenyPopulation("Pop2", NA, NA))
  )
  expect_null(quiet[[1]]$proteinOntogenies)
})

test_that("a plot sheet with two id columns takes the v6 one and warns when they disagree", {
  plotsFile <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(
    list(
      plotConfiguration = data.frame(
        plotID = c("p_old", "same"),
        plotId = c("p_new", "same"),
        DataCombinedName = c("dc", "dc"),
        plotType = c("individual", "individual")
      ),
      plotGrids = data.frame(
        name = "g_old",
        plotGridId = "g_new",
        plotIDs = "p_new"
      )
    ),
    plotsFile
  )

  expect_warning(
    expect_warning(
      converted <- .v5ConvertPlotsWorkbook(plotsFile),
      class = "esqlabsR_convertConflictingPlotIdColumns"
    ),
    class = "esqlabsR_convertConflictingPlotIdColumns"
  )
  convertedFile <- withr::local_tempfile(fileext = ".xlsx")
  .writeExcel(converted$sheets, convertedFile)
  parsed <- .parseExcelPlots(convertedFile)
  expect_identical(
    vapply(parsed$plotConfiguration, function(p) p$id, character(1)),
    c("p_new", "same")
  )
  expect_identical(parsed$plotGrids[[1]]$id, "g_new")
})

# The converted project ----
#
# Each block converts a throwaway copy of a fixture, often with one workbook
# changed, and checks the project the conversion produced.

# A grid's `plotIDs` cell is a multi-value cell, and the esqlabsR 5 convention
# wraps each value in `""` so it may itself contain a comma. The quotes are
# cell syntax, so the grid's members must not keep them (`"P1"` -> `_p1_`).
test_that("a quoted 5.x plotIDs cell converts with the grid's members intact", {
  projectDir <- .esqlabsR5ProjectDir()
  plotsFile <- file.path(projectDir, "Configurations", "Plots.xlsx")

  sheetNames <- readxl::excel_sheets(plotsFile)
  sheets <- stats::setNames(
    lapply(sheetNames, function(s) readExcel(plotsFile, sheet = s)),
    sheetNames
  )
  # Rewrite `P1, P2, P3` as `"P1", "P2", "P3"`, the quoted form v5 accepted.
  sheets$plotGrids$plotIDs <- vapply(
    strsplit(sheets$plotGrids$plotIDs, ",[[:space:]]*"),
    function(ids) paste0("\"", ids, "\"", collapse = ", "),
    character(1)
  )
  .writeExcel(sheets, plotsFile)

  project <- convertExcelProject(projectDir)$project

  grids <- .unwrapDefinitionList(project$definitions$plotGrids)
  expect_identical(grids[["aciclovir"]]$plots, c("p1", "p2", "p3"))
  expect_identical(grids[["aciclovir2"]]$plots, "p2")

  # The converted project does not report the grid members as unknown plot ids.
  plotErrors <- vapply(
    suppressWarnings(validateProject(project))$plots$critical_errors,
    function(e) e$message,
    character(1)
  )
  expect_false(any(grepl(
    "^Plot grid .* the project does not define",
    plotErrors
  )))
})

# A sheet named after an individual (the `Indiv1` sheet in the fixture) is that
# individual's own parameter override. The import does not link a sheet to an
# individual by its name, so the converter enters it in the individual's
# `ParameterSets` cell; otherwise the individual would run without it (#1158).
test_that("the conversion links an individual to its own override parameter set", {
  project <- convertExcelProject(.esqlabsR5ProjectDir())$project

  expect_named(project$definitions$individualParameterSets, "indiv1")
  indiv <- .unwrapDefinitionList(project$definitions$individuals)[["indiv1"]]
  expect_identical(unlist(indiv$parameterSets), "indiv1")
})

# The TestProjectExcel fixture uses the 5.x one-sheet-per-protocol layout (no
# `ApplicationProtocols` sheet). The converter writes one protocol per sheet,
# each naming the same-named parameter set, so a scenario that names a protocol
# by id resolves on load rather than dangling (#1158).
test_that("the per-protocol-sheet conversion populates applications and resolves the scenario refs", {
  converted <- convertExcelProject(.esqlabsR5ProjectDir())
  project <- converted$project

  expect_setequal(
    names(project$definitions$applications),
    c("aciclovir_iv_250mg", "protocol_250mg", "protocol_500mg")
  )
  # The protocol sheets are the application parameter sets, and each application
  # wraps the same-named one.
  expect_setequal(
    names(project$definitions$applicationParameterSets),
    c("aciclovir_iv_250mg", "protocol_250mg", "protocol_500mg")
  )
  expect_identical(
    .unwrapDefinitionList(project$definitions$applications)[[
      "aciclovir_iv_250mg"
    ]]$parameterSets,
    "aciclovir_iv_250mg"
  )

  # The scenarios' `application` references resolve: loading emits no
  # "undefined application" warning.
  expect_false(any(grepl("undefined application", converted$warnings)))
})

# In the 5.x applications layout every sheet is a protocol, so a skipped sheet
# must not become an `Application` either: it would wrap a parameter set that
# was never created and dangle on load (#1181).
test_that("a non-parameter sheet in the applications workbook becomes neither a set nor an application", {
  projectDir <- .esqlabsR5ProjectDir()
  appsFile <- file.path(projectDir, "Configurations", "Applications.xlsx")

  sheetNames <- readxl::excel_sheets(appsFile)
  sheets <- stats::setNames(
    lapply(sheetNames, function(s) readExcel(appsFile, sheet = s)),
    sheetNames
  )
  sheets[["Fit bounds"]] <- data.frame(
    Bound = c("lower", "upper"),
    Value = c(0.1, 10),
    stringsAsFactors = FALSE
  )
  .writeExcel(sheets, appsFile)

  project <- convertExcelProject(projectDir)$project

  expect_false("fit_bounds" %in% names(project$definitions$applications))
  expect_false("fit_bounds" %in% .parameterSetIds(project))
  expect_setequal(
    names(project$definitions$applications),
    c("aciclovir_iv_250mg", "protocol_250mg", "protocol_500mg")
  )
})

# A sheet named after an individual is normally that individual's own override.
# When such a sheet is not a parameter sheet it is skipped, so the individual
# must not gain a `parameterSets` reference to a set that does not exist (#1181).
test_that("a skipped sheet named after an individual is not linked to that individual", {
  projectDir <- .esqlabsR5ProjectDir()
  indivFile <- file.path(projectDir, "Configurations", "Individuals.xlsx")

  .writeExcel(
    list(
      IndividualBiometrics = readExcel(
        indivFile,
        sheet = "IndividualBiometrics"
      ),
      Indiv1 = data.frame(
        Note = "scratch, not a parameter sheet",
        stringsAsFactors = FALSE
      )
    ),
    indivFile
  )

  project <- convertExcelProject(projectDir)$project

  expect_false("indiv1" %in% names(project$definitions$parameterSets))
  indiv <- .unwrapDefinitionList(project$definitions$individuals)[["indiv1"]]
  expect_false("indiv1" %in% unlist(indiv$parameterSets))
})

test_that("a populations folder only at the project root keeps its value", {
  projectDir <- .esqlabsR5ProjectDir()
  file.rename(
    file.path(projectDir, "Configurations", "PopulationsCSV"),
    file.path(projectDir, "PopulationsCSV")
  )

  convertExcelProject(projectDir)

  expect_identical(
    .convertedFilePaths(projectDir)$populationsFolder,
    "PopulationsCSV"
  )
  expect_true(file.exists(file.path(
    projectDir,
    "PopulationsCSV",
    "TestPopulation.csv"
  )))
})

# esqlabsR 5 reads `populationsFolder` under the configurations folder, so a
# folder of the same name in the project folder holds other files.
test_that("the populations folder under the configurations folder wins over one in the project folder", {
  projectDir <- .esqlabsR5ProjectDir()
  dir.create(file.path(projectDir, "PopulationsCSV"))

  convertExcelProject(projectDir)

  expect_identical(
    .convertedFilePaths(projectDir)$populationsFolder,
    "Configurations/PopulationsCSV"
  )
})

# The clash is detected on the canonical id, so the rename map has to be looked
# up canonically too: a cell spelling the sheet in a different case must follow
# the rename, not keep resolving to the earlier workbook's set.
test_that("the conversion re-points a case-differing parameter-set reference", {
  projectDir <- .esqlabsR5ProjectDir()
  configDir <- file.path(projectDir, "Configurations")

  # The individuals workbook's sheet is `Indiv1`; its own `ParameterSets` cell
  # names it in lower case. Give the model-parameters workbook a clashing sheet
  # so the individuals one is the one that gets renamed.
  editWorkbookSheets(
    file.path(configDir, "ModelParameters.xlsx"),
    function(sheets) c(sheets, list(Indiv1 = .parameterSheet()))
  )
  editWorkbookSheets(
    file.path(configDir, "Individuals.xlsx"),
    function(sheets) {
      sheets$IndividualBiometrics$ParameterSets <- "indiv1"
      sheets
    }
  )

  project <- convertExcelProject(projectDir)$project

  # The lower-case cell followed the rename instead of resolving to the
  # model-parameters sheet that took the plain id.
  expect_identical(
    unlist(project$definitions$individuals[["indiv1"]]$parameterSets),
    "indiv1_2"
  )
})

# In esqlabsR 5 the model-parameters, individuals, and applications workbooks
# were three parameter-set namespaces, so a project may use one sheet name in two
# of them. A v6 project has one: the workbook read first keeps the plain id, the
# later sheet is renamed, and the references that later workbook makes follow
# the rename, so they do not resolve to the *other* workbook's set.
test_that("the conversion renames a duplicate parameter-set id and re-points its own workbook's references", {
  projectDir <- .esqlabsR5ProjectDir()

  # Add model-parameter sheets clashing with the individuals workbook's `Indiv1`
  # sheet and the applications workbook's `Protocol_250mg` sheet. Model
  # parameters are read first, so both of those get renamed.
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ModelParameters.xlsx"),
    function(sheets) {
      c(
        sheets,
        list(Indiv1 = .parameterSheet(), Protocol_250mg = .parameterSheet())
      )
    }
  )

  project <- convertExcelProject(projectDir)$project

  # Both sets survive: the model-parameters sheet keeps the plain id, the later
  # workbook's sheet gets the suffixed one, in the section of its workbook.
  expect_contains(
    names(project$definitions$parameterSets),
    c("indiv1", "protocol_250mg")
  )
  expect_named(project$definitions$individualParameterSets, "indiv1_2")
  expect_contains(
    names(project$definitions$applicationParameterSets),
    "protocol_250mg_2"
  )

  # The individual still carries its OWN parameter set, not the model-parameters
  # sheet that took the id.
  expect_identical(
    unlist(project$definitions$individuals[["indiv1"]]$parameterSets),
    "indiv1_2"
  )
  # Same for the application protocol built around its protocol sheet.
  expect_identical(
    unlist(project$definitions$applications[["protocol_250mg"]]$parameterSets),
    "protocol_250mg_2"
  )
})

test_that("the conversion warns naming each renamed duplicate parameter set", {
  projectDir <- .esqlabsR5ProjectDir()

  # Rename the individuals workbook's parameter sheet onto a model-parameters
  # sheet name (`Global`), so the individuals workbook is the one that loses the
  # id and the warning names it.
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Individuals.xlsx"),
    function(sheets) {
      names(sheets)[names(sheets) == "Indiv1"] <- "Global"
      sheets
    }
  )

  # Snapshot the rename warning alone, caught by its own condition class.
  renameWarning <- NULL
  suppressWarnings(withCallingHandlers(
    convertProjectToV6(
      legacyExcelProjectPath(projectDir),
      silent = TRUE
    ),
    esqlabsR_convertRenamedParameterSets = function(cnd) {
      renameWarning <<- conditionMessage(cnd)
      invokeRestart("muffleWarning")
    }
  ))

  expect_snapshot(cat(renameWarning))
})

# The `ApplicationProtocols` layout takes its references from a column rather
# than from the sheet list, so it needs the same treatment as the 5.x layout
# (#1181).
test_that("an application referencing a skipped sheet loses the reference", {
  projectDir <- .esqlabsR5ProjectDir()
  appsFile <- file.path(projectDir, "Configurations", "Applications.xlsx")

  # Rebuild the workbook in the newer layout: a protocol naming two sheets, one
  # a real parameter sheet and one a notes sheet.
  .writeExcel(
    list(
      ApplicationProtocols = data.frame(
        ApplicationId = "Protocol_250mg",
        ParameterSets = "RealSheet, Scratch notes",
        stringsAsFactors = FALSE
      ),
      RealSheet = readExcel(appsFile, sheet = "Protocol_250mg"),
      `Scratch notes` = data.frame(Note = "not a parameter sheet")
    ),
    appsFile
  )

  project <- convertExcelProject(projectDir)$project

  application <- .unwrapDefinitionList(project$definitions$applications)[[
    "protocol_250mg"
  ]]
  expect_identical(unlist(application$parameterSets), "realsheet")
  expect_false("scratch_notes" %in% .parameterSetIds(project))
})

# A `PIOutputMappings` sheet from the layout that predates the `OutputPath`
# column identifies a mapping's outputs through the scenarios it names (#1192).
test_that("a PIOutputMappings sheet with no OutputPath column converts", {
  projectDir <- .esqlabsR5ProjectDir()
  configDir <- file.path(projectDir, "Configurations")

  rewriteSheet <- function(file, sheet, edit) {
    sheetNames <- readxl::excel_sheets(file)
    sheets <- stats::setNames(
      lapply(sheetNames, function(s) readExcel(file, sheet = s)),
      sheetNames
    )
    sheets[[sheet]] <- edit(sheets[[sheet]])
    .writeExcel(sheets, file)
  }

  # The fixture's PI scenarios declare no output path, so give the one this task
  # uses two of them: the derivation has to fan a single row out over both.
  rewriteSheet(
    file.path(configDir, "Scenarios.xlsx"),
    "Scenarios",
    function(df) {
      df$OutputPathsIds[df$Scenario_name == "PITestScenario"] <-
        "Aciclovir_PVB, Aciclovir_fat_cell"
      df
    }
  )
  # Reproduce the older layout: no `OutputPath` column at all.
  rewriteSheet(
    file.path(configDir, "ParameterIdentification.xlsx"),
    "PIOutputMappings",
    function(df) df[, setdiff(names(df), "OutputPath"), drop = FALSE]
  )

  project <- convertExcelProject(projectDir)$project

  task <- .unwrapDefinitionList(project$definitions$parameterIdentification)[[
    "aciclovirsimple"
  ]]
  # One mapping per output path the scenario declares, each carrying the row's
  # observed data set.
  expect_setequal(
    vapply(task$outputMappings, function(m) m$outputPath, character(1)),
    c("aciclovir_pvb", "aciclovir_fat_cell")
  )
  expect_true(all(vapply(
    task$outputMappings,
    function(m) grepl("^Laskin 1982", m$observedData),
    logical(1)
  )))

  # The task whose scenario declares output paths has no complaint against it.
  results <- suppressWarnings(validateProject(project))
  errors <- unlist(lapply(results, function(section) {
    vapply(section$critical_errors %||% list(), \(e) e$message, character(1))
  })) %||%
    character()
  expect_false(any(grepl("aciclovirsimple'.*outputPath", errors)))

  # The fixture's other task runs against scenarios that declare no output path,
  # so its mappings cannot be derived. They load anyway and validation names them,
  # rather than vanishing from the task.
  other <- .unwrapDefinitionList(project$definitions$parameterIdentification)[[
    "aciclovirmultiscenario"
  ]]
  expect_length(other$outputMappings, 2L)
  expect_true(any(grepl(
    "aciclovirmultiscenario'.*does not define an outputPath",
    errors
  )))
})

test_that("the conversion writes the output-path id of a 5.x DataCombined curve", {
  dataCombined <- convertExcelProject(
    .esqlabsR5LegacyProject()
  )$project$definitions$dataCombined

  expect_identical(
    vapply(
      c("aciclovirpvb", "aciclovirpop"),
      function(id) dataCombined[[id]]$simulated[[1]]$path,
      character(1),
      USE.NAMES = FALSE
    ),
    c("aciclovir_pvb", "aciclovir_pvb")
  )
})

# The legacy fixture ----
#
# These tests pin what the conversion does with the workbook shapes of projects
# made before esqlabsR 5.6, using the `TestProjectExcelLegacy/` fixture.

# Two populations that differ in nothing but their ontogenies convert to two
# different definitions.
test_that("two populations differing only in their ontogenies convert differently", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Populations.xlsx"),
    function(sheets) {
      demographics <- sheets$Demographics
      # A copy of `AdultPop` whose only difference is that it declares no
      # ontogenies.
      twin <- demographics[demographics$PopulationName == "AdultPop", ]
      twin$PopulationName <- "AdultPopNoOnto"
      twin$Protein <- NA
      twin$Ontogeny <- NA
      sheets$Demographics <- rbind(demographics, twin)
      sheets
    }
  )
  converted <- convertExcelProject(projectDir)

  definitionsDir <- file.path(
    converted$projectDir,
    "definitions",
    "populations"
  )
  withOntogenies <- readLines(file.path(definitionsDir, "adultpop.json"))
  withoutOntogenies <- readLines(file.path(
    definitionsDir,
    "adultpopnoonto.json"
  ))

  # The ontogenies are the whole of the difference, once the id line is set aside.
  dropId <- function(lines) {
    grep("\"id\"", lines, fixed = TRUE, invert = TRUE, value = TRUE)
  }
  expect_false(identical(dropId(withOntogenies), dropId(withoutOntogenies)))
  expect_match(
    grep("proteinOntogenies", withOntogenies, value = TRUE),
    '["CYP3A4:CYP3A4", "CYP2D6:CYP2C8"]',
    fixed = TRUE
  )
  expect_false(any(grepl("proteinOntogenies", withoutOntogenies, fixed = TRUE)))
})

# The rows of a `PIParameters` sheet sharing a `Group` (with the
# same container path and parameter name) are ONE free parameter estimated across
# the scenarios they name between them, so the two rows sharing group 2 here
# convert to one parameter naming both scenarios rather than two independent ones.
test_that("a repeated parameter-identification Group converts to one parameter", {
  converted <- convertExcelProject(.esqlabsR5LegacyProject())
  task <- converted$project$definitions$parameterIdentification[[
    "aciclovirfit"
  ]]

  # The workbook's three rows are group 1 (Lipophilicity) and group 2 twice
  # (TSspec, once per scenario), so two free parameters are estimated.
  expect_length(task$parameters, 2L)
  expect_identical(
    vapply(task$parameters, function(p) p$id, character(1)),
    c("lipophilicity", "tsspec")
  )

  # The merged parameter is estimated across both of its rows' scenarios.
  expect_identical(
    unlist(task$parameters[[2]]$scenarios),
    c("piscenario", "piscenario2")
  )
  expect_identical(unlist(task$parameters[[1]]$scenarios), "piscenario")

  # Nothing to report: the group's bounds agree, so it merged.
  expect_false(any(grepl("Group", converted$warnings, fixed = TRUE)))
})

# One parameter has one set of bounds, so rows of a group that disagree about
# them cannot be one parameter: the conversion keeps them unmerged (nothing
# invented, nothing lost) and says so.
test_that("a parameter-identification Group whose bounds disagree is reported and left unmerged", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIParameters$MaxValue[[3]] <- 20
      sheets
    }
  )
  converted <- convertExcelProject(projectDir)
  task <- converted$project$definitions$parameterIdentification[[
    "aciclovirfit"
  ]]

  expect_identical(
    vapply(task$parameters, function(p) p$id, character(1)),
    c("lipophilicity", "tsspec", "tsspec_2")
  )
  # Matched on single words: the rendered warning wraps, so a longer phrase can
  # straddle a line break.
  expect_true(any(grepl("bounds", converted$warnings, fixed = TRUE)))
  expect_true(any(grepl("Group", converted$warnings, fixed = TRUE)))
})

# The `Units` cell is carried through as the parameter's declared display unit.
test_that("a legacy parameter-identification Units cell is carried through", {
  converted <- convertExcelProject(.esqlabsR5LegacyProject())
  task <- converted$project$definitions$parameterIdentification[[
    "aciclovirfit"
  ]]

  expect_identical(
    vapply(
      task$parameters,
      function(p) p$units %||% NA_character_,
      character(1)
    ),
    c("Log Units", "mg")
  )
})

# The 5.x parameter-identification layout builds one task per distinct
# `PITaskName`, gathering that task's rows from five sheets. A sheet quoting the
# task name names the same task, so its rows belong to it rather than to a second
# task that overwrites the first.
test_that("a PI task name spelled quoted and unquoted is one task", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIParameters$PITaskName <- paste0(
        '"',
        sheets$PIParameters$PITaskName,
        '"'
      )
      sheets
    }
  )
  tasks <- convertExcelProject(
    projectDir
  )$project$definitions$parameterIdentification

  expect_named(tasks, "aciclovirfit")

  # The quoted sheet's parameters and the unquoted sheets' output mappings are
  # both on the one task.
  expect_length(tasks[["aciclovirfit"]]$parameters, 2L)
  expect_length(tasks[["aciclovirfit"]]$outputMappings, 2L)
})

# An esqlabsR 5 project spells `populationsFolder` as a folder name under the
# configurations folder, while a v6 project resolves its working folders against
# its own root. The conversion writes the value as the path of that folder from
# the project folder.
test_that("the populations CSV folder resolves in a converted project", {
  projectDir <- .esqlabsR5LegacyProject()
  converted <- convertExcelProject(projectDir)

  # It stays where it is, under the configurations folder.
  expect_true(dir.exists(
    file.path(projectDir, "Configurations", "PopulationsCSV")
  ))
  expect_false(dir.exists(file.path(projectDir, "PopulationsCSV")))

  # And the folder the project resolves is the one holding the csv file.
  expect_true(file.exists(file.path(
    converted$project$paths$populationsFolder,
    "CsvPop.csv"
  )))

  summary <- validationSummary(suppressWarnings(validateProject(
    converted$project
  )))
  expect_equal(summary$total_critical_errors, 0)
})

# A parameter sheet whose column headers are duplicated is not a parameter sheet.
# One warning names the sheet, and a second names the consequence: the individual
# that sheet parametrized is converted without it, while its siblings keep theirs
# and the project still validates clean.
test_that("a parameter sheet with duplicated headers names the individual it costs the parametrization", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Individuals.xlsx"),
    function(sheets) {
      names(sheets$Child) <- c(
        "Container Path",
        "Parameter Name",
        "Value",
        "Value"
      )
      sheets
    }
  )
  converted <- convertExcelProject(projectDir)

  # `adult` links to its own sheet; `child` has nothing left to link to.
  expect_identical(
    unlist(converted$project$definitions$individuals[["adult"]]$parameterSets),
    "adult"
  )
  expect_null(
    converted$project$definitions$individuals[["child"]]$parameterSets
  )
  expect_false("child" %in% .parameterSetIds(converted$project))

  # Two warnings: the sheet that was skipped, and the individual it left
  # unparametrized.
  expect_length(converted$warnings, 2L)
  expect_match(converted$warnings[[1]], "Skipped sheet")
  expect_match(converted$warnings[[2]], "Child")
  expect_match(converted$warnings[[2]], "without the parameter set")
})

# Individuals are keyed off the biometrics rows, so an individual that has a
# parameter sheet but no biometrics row is not converted. Its sheet becomes a
# parameter set owned by nobody, and the scenario naming the individual is left
# dangling. Validation reports the dangling reference; the conversion names the
# cause, the sheet whose individual has no biometrics row.
test_that("an individual with a parameter sheet but no biometrics row is dropped, and the sheet is named", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Individuals.xlsx"),
    function(sheets) {
      biometrics <- sheets$IndividualBiometrics
      sheets$IndividualBiometrics <-
        biometrics[biometrics$IndividualId != "Child", , drop = FALSE]
      sheets
    }
  )
  converted <- convertExcelProject(projectDir)

  expect_named(converted$project$definitions$individuals, "adult")

  # The orphaned sheet survives as a parameter set with no individual.
  expect_true(
    "child" %in%
      names(converted$project$definitions$individualParameterSets)
  )

  # The scenario keeps pointing at the individual that no longer exists.
  expect_identical(
    converted$project$definitions$scenarios[["childscenario"]]$individual,
    "child"
  )

  # The conversion names the sheet whose individual is not defined, and
  # validation still reports the reference the scenario is left with.
  expect_identical(
    sum(grepl("IndividualBiometrics does not define", converted$warnings)),
    1L
  )
  expect_true(any(grepl("Child", converted$warnings, fixed = TRUE)))
  expect_true(any(grepl("undefined individual", converted$warnings)))
})

# The esqlabsR 5 `exportConfiguration` sheet says where each grid's figure is
# written and at what size, and a project has no field for any of it, so filled
# rows are reported. A header-only sheet, which every workbook carries, is not;
# the base fixture's conversion raises no warning at all.
test_that("a filled legacy plots exportConfiguration sheet is reported", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Plots.xlsx"),
    function(sheets) {
      sheets$exportConfiguration <- data.frame(
        plotGridName = "Aciclovir",
        outputName = "aciclovir-pvb",
        width = 20,
        stringsAsFactors = FALSE
      )
      sheets
    }
  )
  converted <- convertExcelProject(projectDir)

  expect_true(any(grepl(
    "exportConfiguration",
    converted$warnings,
    fixed = TRUE
  )))
  expect_true(any(grepl("Aciclovir", converted$warnings, fixed = TRUE)))
  expect_true(any(grepl("exportPlot", converted$warnings, fixed = TRUE)))
})

# #969: a 5.x `plotConfiguration` sheet styles each plot with columns such as
# `linesColor` or `legendPosition`. They are plot fields, so they are kept and
# converted by the field table (a single number to a number, a yes/no cell to a
# logical), and `"lin"`, the 5.x spelling of the linear scale, becomes
# `"linear"`. The export writes them back, so the workbook stays in sync.
test_that("the conversion keeps the 5.x plot settings and converts lin", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Plots.xlsx"),
    function(sheets) {
      plots <- sheets$plotConfiguration
      plots$linesColor <- c("red, blue", NA, NA)
      plots$legendPosition <- c("insideTopRight", NA, NA)
      plots$titleSize <- c("14", NA, NA)
      plots$displayLLOQ <- c("no", NA, NA)
      plots$xAxisScale <- c("lin", NA, "log")
      plots$lloqOnBothAxes <- c(NA, "no", NA)
      sheets$plotConfiguration <- plots
      sheets
    }
  )

  converted <- convertExcelProject(projectDir)
  plots <- converted$project$definitions$plots

  checkedFields <- c(
    "linesColor",
    "legendPosition",
    "titleSize",
    "displayLLOQ",
    "xAxisScale",
    "lloqOnBothAxes"
  )
  expect_equal(
    lapply(plots, function(p) unclass(p)[intersect(checkedFields, names(p))]),
    list(
      p1 = list(
        linesColor = "red, blue",
        legendPosition = "insideTopRight",
        titleSize = 14,
        displayLLOQ = FALSE,
        xAxisScale = "linear"
      ),
      p2 = list(lloqOnBothAxes = FALSE),
      p3 = list(xAxisScale = "log")
    )
  )

  suppressMessages(exportProjectToExcel(
    converted$project,
    outputDir = converted$projectDir,
    overwrite = TRUE,
    silent = TRUE
  ))
  status <- suppressWarnings(suppressMessages(projectStatus(
    converted$project
  )))
  expect_true(status$excel_in_sync)
})

test_that("a Label cell wins over the Scenario_name kept as the label", {
  projectDir <- .esqlabsR5LegacyProject()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Scenarios.xlsx"),
    function(sheets) {
      scenarios <- sheets$Scenarios
      scenarios$Label <- NA_character_
      scenarios$Label[scenarios$Scenario_name == "AdultScenario"] <-
        "Adult, 2.5 mg/kg IV"
      sheets$Scenarios <- scenarios
      sheets
    }
  )

  scenarios <- convertExcelProject(projectDir)$project$definitions$scenarios

  expect_identical(scenarios[["adultscenario"]]$label, "Adult, 2.5 mg/kg IV")
  expect_null(scenarios[["childscenario"]]$label)
})

test_that(".v5ToLogical reads logical, numeric and blank cells", {
  expect_identical(
    vapply(
      list(TRUE, 1, 0, "  ", NA, NULL),
      function(x) .v5ToLogical(x, "SteadyState"),
      logical(1)
    ),
    c(TRUE, TRUE, FALSE, NA, NA, NA)
  )
  expect_error(.v5ToLogical(2, "SteadyState"), "SteadyState")
})

test_that(".v5ParsePIConfig nests the objective function and run options", {
  configDf <- data.frame(
    PITaskName = "t1",
    Algorithm = "BOBYQA",
    AutoEstimateCI = "Yes",
    ObjectiveFunctionType = "lsq",
    ResidualWeightingMethod = "std",
    LinScaleCV = 0.2,
    numberOfCores = 2,
    checkForNegativeValues = 0,
    stringsAsFactors = FALSE
  )

  expect_identical(
    .v5ParsePIConfig(configDf, NULL, NULL, "t1"),
    list(
      algorithm = "BOBYQA",
      autoEstimateCI = TRUE,
      objectiveFunction = list(
        type = "lsq",
        residualWeightingMethod = "std",
        linScaleCV = 0.2
      ),
      simulationRunOptions = list(
        numberOfCores = 2,
        checkForNegativeValues = FALSE
      )
    )
  )
})
