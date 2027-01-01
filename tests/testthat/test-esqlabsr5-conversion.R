# convertProjectToV6() runs only on throwaway copies of the fixtures: it moves
# the workbooks of the folder it is given.

# A throwaway copy of the `TestProjectV5/` fixture with the test model, returning
# its directory. The copy is removed when the calling test finishes.
# `.copyExcelFixture()` is not used here, because it adjusts the copy for the
# import.
#
# The fixture is the example project of esqlabsR 5.7.0 with a second individual,
# `Child`, and its scenario, names in quotes, more settings of a plot and of a
# parameter identification, a number stored as text, and an observed data set that
# exists for every output mapping.
.esqlabsR5ProjectDir <- function(envir = parent.frame()) {
  projectDir <- file.path(
    withr::local_tempdir(.local_envir = envir),
    "TestProjectV5"
  )
  dir.create(projectDir)
  file.copy(
    list.files(testthat::test_path("data", "TestProjectV5"), full.names = TRUE),
    projectDir,
    recursive = TRUE
  )
  .addTestModel(projectDir)
}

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

# Set one property in the project configuration of a copied esqlabsR 5 project.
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
  # Not a snapshot: the chained `readxl` error spells the path differently on
  # each platform.
  expect_error(
    convertProjectToV6(file.path(projectDir, "Data")),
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

test_that("convertProjectToV6() names a damaged workbook and changes nothing", {
  workbooks <- c(
    file.path("Configurations", "Plots.xlsx"),
    file.path("Data", "TestProject_TimeValuesData.xlsx")
  )
  for (workbook in workbooks) {
    projectDir <- .esqlabsR5ProjectDir()
    writeLines("not a workbook", file.path(projectDir, workbook))
    before <- .folderState(projectDir)

    # Not a snapshot: the chained `readxl` error spells the path differently on
    # each platform.
    expect_error(
      convertProjectToV6(legacyExcelProjectPath(projectDir)),
      paste0(basename(workbook), "' cannot be read as an Excel workbook"),
      fixed = TRUE
    )
    expect_identical(.folderState(projectDir), before)
  }
})

test_that("convertProjectToV6() refuses a workbook that is already in the v6 layout", {
  project <- testProject()
  workbook <- exportProjectToExcel(project, silent = TRUE)
  before <- .folderState(project$info$projectDirPath)

  expect_snapshot(
    convertProjectToV6(workbook),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(project$info$projectDirPath), before)
})

test_that("convertProjectToV6() does not overwrite a v6 project or an earlier conversion beside the workbook", {
  projectDir <- .esqlabsR5ProjectDir()
  writeLines("{}", file.path(projectDir, "Project.json"))
  dir.create(file.path(projectDir, "definitions"))
  writeLines("notes", file.path(projectDir, "definitions", "README.md"))
  before <- .folderState(projectDir)
  expect_snapshot(
    convertProjectToV6(legacyExcelProjectPath(projectDir)),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(projectDir), before)

  projectDir <- .esqlabsR5ProjectDir()
  dir.create(file.path(projectDir, "esqlabsR5"))
  file.copy(
    legacyExcelProjectPath(projectDir),
    file.path(projectDir, "Project.xlsx")
  )
  before <- .folderState(projectDir)
  expect_snapshot(
    convertProjectToV6(legacyExcelProjectPath(projectDir)),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(projectDir), before)
})

# Moving, writing, restoring ----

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

# The definition files a conversion of `projectDir` writes, by path, each with its
# content hash.
.convertedDefinitions <- function(projectDir) {
  convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
  .subfolderState(.folderState(projectDir), "definitions")
}

# The part of a folder state under one subfolder.
.subfolderState <- function(state, subfolder) {
  state[startsWith(names(state), paste0(subfolder, "/"))]
}

test_that("convertProjectToV6() moves the esqlabsR 5 workbooks and writes a project beside them", {
  projectDir <- .esqlabsR5ProjectDir()
  before <- .folderState(projectDir)

  expect_invisible(
    jsonPath <- convertProjectToV6(
      legacyExcelProjectPath(projectDir),
      silent = TRUE
    )
  )
  expect_identical(
    normalizePath(jsonPath),
    normalizePath(file.path(projectDir, "Project.json"))
  )
  after <- .folderState(projectDir)

  # The project configuration, the esqlabsR 5 snapshot JSON beside it, and every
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

  # The folder gained the v6 project, and no workbook.
  added <- setdiff(names(after), names(before))
  expect_setequal(
    unique(sub("/.*", "", added)),
    c("Project.json", "definitions", "esqlabsR5")
  )
})

test_that("convertProjectToV6() stops on two scenario names that give one id, and changes nothing", {
  projectDir <- .esqlabsR5ProjectDir()
  # A space and a comma both become `_` in an id.
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Scenarios.xlsx"),
    function(sheets) {
      sheets$Scenarios$Scenario_name[1:2] <- c(
        "Test Scenario",
        "Test,Scenario"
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

# esqlabsR 5.7.0 needs each of these sheets as well.
test_that("all sheets and columns missing from the esqlabsR 5.7 layout are named at once", {
  projectDir <- .esqlabsR5ProjectDir()
  # Take sheets out of a workbook, and columns out of its other sheets.
  strip <- function(workbook, sheets = character(), columns = list()) {
    editWorkbookSheets(
      file.path(projectDir, "Configurations", workbook),
      function(content) {
        for (sheet in names(columns)) {
          content[[sheet]][columns[[sheet]]] <- NULL
        }
        content[setdiff(names(content), sheets)]
      }
    )
  }
  strip(
    "Scenarios.xlsx",
    "OutputPaths",
    list(Scenarios = c("ReadPopulationFromCSV", "ModelFile"))
  )
  strip(
    "Individuals.xlsx",
    columns = list(IndividualBiometrics = "Protein Ontogenies")
  )
  strip("Populations.xlsx", "Demographics")
  strip(
    "Plots.xlsx",
    c("DataCombined", "plotGrids"),
    list(plotConfiguration = "plotID")
  )
  strip(
    "ParameterIdentification.xlsx",
    "PIParameters",
    list(PIOutputMappings = "OutputPath", PIConfiguration = "CIMethod")
  )
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
    error = TRUE
  )
  expect_identical(.folderState(projectDir), before)
})

# Make the conversion fail after the project was written, for the calling test:
# every esqlabsR 5 file has moved by then, and the v6 files are there.
.localFailingProjectWrite <- function(
  fail = function() stop("The disk is full."),
  envir = parent.frame()
) {
  writeProjectTree <- .writeProjectTree
  local_mocked_bindings(
    .writeProjectTree = function(...) {
      writeProjectTree(...)
      fail()
    },
    .env = envir
  )
}

test_that("convertProjectToV6() puts the folder back when the project cannot be written", {
  projectDir <- .esqlabsR5ProjectDir()
  before <- .folderState(projectDir)
  .localFailingProjectWrite()

  expect_snapshot(
    convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
    error = TRUE
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("a failed conversion leaves a project in a folder with a similar name alone", {
  projectDir <- .esqlabsR5ProjectDir()
  # As a search pattern, `Trial[1]` finds `Trial1`.
  bracketDir <- file.path(dirname(projectDir), "Trial[1]")
  file.rename(projectDir, bracketDir)
  otherDir <- file.path(dirname(projectDir), "Trial1")
  dir.create(file.path(otherDir, "definitions", "scenarios"), recursive = TRUE)
  writeLines("{}", file.path(otherDir, "Project.json"))
  writeLines(
    "{}",
    file.path(otherDir, "definitions", "scenarios", "adult.json")
  )
  before <- .folderState(bracketDir)
  otherBefore <- .folderState(otherDir)
  .localFailingProjectWrite()

  expect_error(
    convertProjectToV6(legacyExcelProjectPath(bracketDir), silent = TRUE),
    "The disk is full."
  )
  expect_identical(.folderState(bracketDir), before)
  expect_identical(.folderState(otherDir), otherBefore)
})

test_that("a file the restore cannot move back is named, and kept in esqlabsR5/", {
  projectDir <- .esqlabsR5ProjectDir()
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
  .localFailingProjectWrite()
  before <- .folderState(projectDir)
  workbooks <- c(
    "ProjectConfiguration.xlsx",
    "ProjectConfiguration.json",
    file.path(
      "Configurations",
      list.files(
        file.path(projectDir, "Configurations"),
        pattern = "\\.xlsx$"
      )
    )
  )
  expect_length(workbooks, 9L)

  warnings <- character()
  expect_error(
    withCallingHandlers(
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
      esqlabsR_convertRestoreIncomplete = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    "The disk is full."
  )
  expect_snapshot(cat(warnings, sep = "\n"))
  after <- .folderState(projectDir)
  expect_identical(
    unname(after[file.path("esqlabsR5", workbooks)]),
    unname(before[workbooks])
  )
  expect_false("Project.json" %in% names(after))
})

test_that("convertProjectToV6() puts the folder back when it is interrupted", {
  projectDir <- .esqlabsR5ProjectDir()
  before <- .folderState(projectDir)

  .localFailingProjectWrite(rlang::interrupt)

  result <- tryCatch(
    convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
    interrupt = function(cnd) "interrupted"
  )
  expect_identical(result, "interrupted")
  expect_identical(.folderState(projectDir), before)
})

# The written project ----

# Print `Project.json` and every definition file of a converted project, without
# the esqlabsR version a snapshot cannot pin.
.printConvertedProject <- function(projectDir) {
  files <- c(
    "Project.json",
    file.path(
      "definitions",
      sort(
        list.files(file.path(projectDir, "definitions"), recursive = TRUE),
        method = "radix"
      )
    )
  )
  for (file in files) {
    lines <- readLines(file.path(projectDir, file), encoding = "UTF-8")
    lines <- sub(
      '("esqlabsRVersion": )"[^"]*"',
      '\\1"<version>"',
      lines
    )
    cat("##", file, "\n")
    cat(lines, sep = "\n")
  }
}

test_that("convertProjectToV6() converts every part of an esqlabsR 5.7 project", {
  .localSnapshotOptions()
  projectDir <- .esqlabsR5ProjectDir()
  jsonPath <- convertProjectToV6(
    legacyExcelProjectPath(projectDir),
    silent = TRUE
  )

  expect_snapshot(.printConvertedProject(projectDir))
  summary <- validationSummary(
    suppressWarnings(validateProject(loadProject(jsonPath)))
  )
  expect_equal(summary$total_critical_errors, 0)
})

test_that("convertProjectToV6() keeps the names of the workbooks", {
  projectDir <- .esqlabsR5ProjectDir()
  configDir <- file.path(projectDir, "Configurations")
  file.rename(
    file.path(configDir, "Plots.xlsx"),
    file.path(configDir, "Figures.xlsx")
  )
  configPath <- .setProperty(projectDir, "plotsFile", "Figures.xlsx")

  jsonPath <- convertProjectToV6(configPath, silent = TRUE)

  expect_identical(
    jsonlite::read_json(jsonPath)$excel$plotsFile,
    "Figures.xlsx"
  )
})

test_that("convertProjectToV6() stops when a folder or a file the project configuration names is not found", {
  projectDir <- .esqlabsR5ProjectDir()
  file.remove(file.path(projectDir, "Configurations", "Plots.xlsx"))
  unlink(file.path(projectDir, "Data"), recursive = TRUE)
  # The output folder is not reported: it is created when results are saved.
  unlink(file.path(projectDir, "Results"), recursive = TRUE)
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(legacyExcelProjectPath(projectDir)),
    error = TRUE
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("convertProjectToV6() refuses a data file and a workbook outside their folders", {
  files <- list(
    dataFile = "../Elsewhere/Data.xlsx",
    plotsFile = "../Plots.xlsx"
  )
  for (property in names(files)) {
    projectDir <- .esqlabsR5ProjectDir()
    configPath <- .setProperty(projectDir, property, files[[property]])
    before <- .folderState(projectDir)

    expect_snapshot(
      convertProjectToV6(configPath),
      error = TRUE,
      transform = .redactTmpDir
    )
    expect_identical(.folderState(projectDir), before)
  }
})

test_that("convertProjectToV6() refuses a folder outside the project folder", {
  # The configurations folder is checked first, on its own.
  cases <- list(
    list(
      dataFolder = withr::local_tempdir(),
      modelFolder = "../Models/Simulations",
      outputFolder = "Results/../../Results"
    ),
    list(configurationsFolder = "../Configurations"),
    list(configurationsFolder = "${ESQLABSR_TEST_CONFIGURATIONS}")
  )
  for (folders in cases) {
    projectDir <- .esqlabsR5ProjectDir()
    for (property in names(folders)) {
      .setProperty(projectDir, property, folders[[property]])
    }
    before <- .folderState(projectDir)

    expect_snapshot(
      convertProjectToV6(legacyExcelProjectPath(projectDir)),
      error = TRUE,
      transform = .redactTmpDir
    )
    expect_identical(.folderState(projectDir), before)
  }
})

# `simulationsFolder` is the v6 name of `modelFolder`.
test_that("convertProjectToV6() refuses a property esqlabsR 5.7.0 does not know", {
  projectDir <- .esqlabsR5ProjectDir()
  configPath <- legacyExcelProjectPath(projectDir)
  editWorkbookSheets(configPath, function(sheets) {
    properties <- sheets[[1]]
    properties$Property[properties$Property == "modelFolder"] <-
      "simulationsFolder"
    sheets[[1]] <- rbind(properties, NA)
    sheets[[1]]$Property[[nrow(sheets[[1]])]] <- "reviewedBy"
    sheets
  })
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(configPath),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("convertProjectToV6() names all values the project configuration lacks", {
  projectDir <- .esqlabsR5ProjectDir()
  .setProperty(projectDir, "dataFolder", NA)
  .setProperty(projectDir, "outputFolder", NA)
  configPath <- legacyExcelProjectPath(projectDir)
  properties <- readExcel(configPath)
  .writeExcel(properties[properties$Property != "plotsFile", ], configPath)
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(configPath),
    error = TRUE,
    transform = .redactTmpDir
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("convertProjectToV6() refuses an output mapping without an output path", {
  projectDir <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIOutputMappings$OutputPath[[2]] <- NA
      sheets
    }
  )
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(legacyExcelProjectPath(projectDir)),
    error = TRUE
  )
  expect_identical(.folderState(projectDir), before)
})

# Environment variables in folder values (#1411) ----

test_that("convertProjectToV6() writes a variable in a folder value as ${NAME}", {
  projectDir <- .esqlabsR5ProjectDir()
  # The data is on a shared drive, outside the project folder.
  shared <- withr::local_tempdir()
  file.rename(file.path(projectDir, "Data"), file.path(shared, "Data"))
  # Not `MODELS`: on Windows a variable name ignores case, so it would match the
  # fixture's own `Models` folder.
  withr::local_envvar(
    SHARED = normalizePath(shared, "/"),
    MDL = "Models",
    # esqlabsR 5 reads the populations folder inside the configurations
    # folder.
    POPCSV = "PopulationsCSV",
    OUT = "Results"
  )
  .setProperty(projectDir, "dataFolder", "SHARED/Data")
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
      dataFolder = "${SHARED}/Data",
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

# The messages of the conversion summary, one per message.
.conversionSummary <- function(projectDir) {
  summary <- character()
  withCallingHandlers(
    convertProjectToV6(legacyExcelProjectPath(projectDir)),
    esqlabsR_conversionSummary = function(m) {
      summary <<- c(summary, conditionMessage(m))
    },
    message = function(m) invokeRestart("muffleMessage")
  )
  summary
}

test_that("the conversion summary names the rewritten folders, the renamed populations and the next steps", {
  projectDir <- .esqlabsR5ProjectDir()
  withr::local_envvar(OBSDATA = "Data", MDL = "Models")
  .setProperty(projectDir, "dataFolder", "OBSDATA")
  .setProperty(projectDir, "modelFolder", "MDL/Simulations/")

  summary <- .conversionSummary(projectDir)

  expect_snapshot(cat(summary, sep = "\n"), transform = .redactTmpDir)
})

test_that("the conversion summary lists the columns a v6 project has no place for", {
  projectDir <- .esqlabsR5ProjectDir()
  addColumns <- function(file, sheet, columns) {
    editWorkbookSheets(
      file.path(projectDir, "Configurations", file),
      function(sheets) {
        sheets[[sheet]][names(columns)] <- columns
        sheets
      }
    )
  }
  # `Reviewed {by}` has braces, and `Empty` holds nothing to lose.
  addColumns(
    "Scenarios.xlsx",
    "Scenarios",
    list(Comment = "to be checked", `Reviewed {by}` = "PB", Empty = NA)
  )
  addColumns("ModelParameters.xlsx", "Global", list(Source = "Smith 2010"))
  addColumns("Plots.xlsx", "DataCombined", list(Comment = "to be checked"))
  # `linesColor` and `titleColor` are settings of a plot and of a plot grid.
  addColumns(
    "Plots.xlsx",
    "plotConfiguration",
    list(linesColor = "red", Comment = "to be checked")
  )
  addColumns(
    "Plots.xlsx",
    "plotGrids",
    list(titleColor = "blue", Comment = "to be checked")
  )

  summary <- .conversionSummary(projectDir)

  expect_snapshot(cat(grep("column", summary, value = TRUE)))
  project <- loadProject(file.path(projectDir, "Project.json"))
  expect_identical(project$definitions$plots[["p1"]]$linesColor, "red")
  expect_null(project$definitions$plots[["p1"]]$Comment)
  grid <- project$definitions$plotGrids[["aciclovir"]]
  expect_identical(grid$titleColor, "blue")
  expect_null(grid$Comment)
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

# esqlabsR 5 opens only the sheets a scenario, an individual or a protocol names,
# so a workbook can hold other sheets beside its parameter sheets (#1181).
test_that("sheets and rows that are no parameters are left out", {
  projectDir <- .esqlabsR5ProjectDir()
  editWorkbook <- function(file, edit) {
    editWorkbookSheets(file.path(projectDir, "Configurations", file), edit)
  }
  notes <- data.frame(Organ = "Liver", Comment = "to be checked")
  editWorkbook("ModelParameters.xlsx", function(sheets) {
    sheets[["Notes {draft}"]] <- notes
    # A remark in a comment column below the table.
    sheet <- .parameterSheet()
    sheet$Comment <- "Smith 2010"
    sheet[2, "Comment"] <- "All values from the clinical study report"
    sheets$Liver <- sheet
    sheets
  })
  editWorkbook("Individuals.xlsx", function(sheets) {
    sheets$Child <- notes
    sheets
  })
  editWorkbook("Applications.xlsx", function(sheets) {
    sheets$Notes <- notes
    sheets
  })

  converted <- convertExcelProject(projectDir)

  expect_snapshot(cat(.redactTmpDir(converted$warnings), sep = "\n"))
  definitions <- converted$project$definitions
  expect_identical(
    unname(parameterSetSectionIds(converted$project)),
    list(
      c("aciclovir", "global", "liver", "missingparam", "sheet__with_comma"),
      "indiv1",
      c("aciclovir_iv_250mg", "protocol_250mg", "protocol_500mg")
    )
  )
  expect_length(definitions$parameterSets$liver, 1L)
  expect_named(
    definitions$applications,
    c("aciclovir_iv_250mg", "protocol_250mg", "protocol_500mg")
  )
  expect_named(definitions$individuals, c("child", "indiv1"))
  expect_null(definitions$individuals$child$parameterSets)
})

# In esqlabsR 5 the model-parameters, individuals, and applications workbooks
# were three parameter-set namespaces, so a project may use one sheet name in two
# of them. A v6 project has one: the workbook read first keeps the plain id, the
# later sheet is renamed, and the references that later workbook makes follow
# the rename, so they do not resolve to the *other* workbook's set.
test_that("a parameter sheet with the same name in two workbooks is renamed, and its individual or application still uses it", {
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

  converted <- convertExcelProject(projectDir)
  project <- converted$project

  # One warning for each of the two workbooks with a renamed sheet.
  renamed <- grep("renamed:", converted$warnings, value = TRUE)
  expect_length(renamed, 2L)
  expect_match(renamed[[1]], '"Indiv1" -> "Indiv1_2"', fixed = TRUE)
  expect_match(
    renamed[[2]],
    '"Protocol_250mg" -> "Protocol_250mg_2"',
    fixed = TRUE
  )

  # Both sets survive: the model-parameters sheet keeps the plain id, the later
  # workbook's sheet gets the suffixed one, in the section of its workbook.
  expect_contains(
    names(project$definitions$parameterSets),
    c("indiv1", "protocol_250mg")
  )
  expect_named(
    project$definitions$individualParameterSets,
    c("child", "indiv1_2")
  )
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

# Individuals and populations ----

# esqlabsR 5 looks an individual, a population and a plot up by its id, so it
# never read a remark below the table.
test_that("rows without an id are not converted", {
  projectDir <- .esqlabsR5ProjectDir()
  addRemark <- function(file, sheet, column) {
    editWorkbookSheets(
      file.path(projectDir, "Configurations", file),
      function(sheets) {
        sheets[[sheet]][nrow(sheets[[sheet]]) + 1L, column] <- "to be checked"
        sheets
      }
    )
  }
  addRemark("Individuals.xlsx", "IndividualBiometrics", "Species")
  addRemark("Populations.xlsx", "Demographics", "species")
  addRemark("Plots.xlsx", "plotConfiguration", "title")

  definitions <- convertExcelProject(projectDir)$project$definitions

  expect_named(definitions$individuals, c("child", "indiv1"))
  expect_named(
    definitions$populations,
    c("testpopulation", "testpopulation_csv", "testpopulation_noonto")
  )
  expect_named(definitions$plots, c("p1", "p2", "p3", "p4"))
})

# Convert the project with `columns` set on its `Demographics` sheet.
.convertWithDemographics <- function(columns) {
  projectDir <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Populations.xlsx"),
    function(sheets) {
      sheets$Demographics[names(columns)] <- columns
      sheets
    }
  )
  convertExcelProject(projectDir)
}

test_that("a population keeps the age unit of the Demographics sheet", {
  # The second population has no unit.
  converted <- .convertWithDemographics(list(ageUnit = c("month(s)", NA)))

  populations <- converted$project$definitions$populations
  expect_identical(populations$testpopulation$ageUnit, "month(s)")
  expect_null(populations$testpopulation_noonto$ageUnit)
})

test_that("the conversion warns that the gestational age of a population is not converted", {
  converted <- .convertWithDemographics(
    list(gestationalAgeMin = 30, gestationalAgeMax = 40)
  )

  expect_snapshot(cat(.redactTmpDir(converted$warnings), sep = "\n"))
})

# `TestPopulation` of the main test is in the `Demographics` sheet as well, so its
# file gets another id there.
test_that("a population read from a CSV file keeps its id", {
  scenario <- function(id, readsCsv) {
    list(id = id, population = "Adults", readsCsv = readsCsv)
  }

  converted <- .v5CsvPopulations(
    list(scenario("first", TRUE), scenario("second", TRUE)),
    demographicsIds = "Children"
  )

  expect_identical(
    converted[c("scenarios", "populations")],
    list(
      scenarios = list(
        list(id = "first", population = "Adults"),
        list(id = "second", population = "Adults")
      ),
      populations = list(list(id = "Adults", type = "csv", file = "Adults.csv"))
    )
  )
})

# Scenarios ----

test_that("convertProjectToV6() stops when SteadyState is neither TRUE nor FALSE", {
  projectDir <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Scenarios.xlsx"),
    function(sheets) {
      sheets$Scenarios$SteadyState[[1]] <- "yes"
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

# As `readxl` reads a logical column in esqlabsR 5, except that text it reads as
# blank stops here.
test_that(".v5ToLogical reads what esqlabsR 5 reads as true, false or blank", {
  read <- function(x) .v5ToLogical(x, "SteadyState", "Scenarios.xlsx")
  expect_identical(
    vapply(
      list(TRUE, 1, 0, "TRUE", "true", " F ", "  ", NA, NULL),
      read,
      logical(1)
    ),
    c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, NA, NA, NA)
  )
})

# esqlabsR 5.7.0 stops at such a scenario, too, and does not assume a unit.
test_that("convertProjectToV6() stops when a scenario has a time without a unit", {
  for (column in c("SimulationTimeUnit", "SteadyStateTimeUnit")) {
    projectDir <- .esqlabsR5ProjectDir()
    editWorkbookSheets(
      file.path(projectDir, "Configurations", "Scenarios.xlsx"),
      function(sheets) {
        sheets$Scenarios$SteadyStateTime <- 1000
        sheets$Scenarios$SteadyStateTimeUnit <- "min"
        sheets$Scenarios[[column]][1:2] <- NA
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
  }
})

# esqlabsR 5 stops at a repeated name as well, and which row is meant cannot be
# told.
test_that("convertProjectToV6() stops when two rows have the same id", {
  for (sheet in list(
    c("Scenarios.xlsx", "Scenarios"),
    c("Scenarios.xlsx", "OutputPaths"),
    c("Individuals.xlsx", "IndividualBiometrics"),
    c("Populations.xlsx", "Demographics"),
    c("ParameterIdentification.xlsx", "PIConfiguration"),
    c("Plots.xlsx", "plotConfiguration"),
    c("Plots.xlsx", "plotGrids")
  )) {
    projectDir <- .esqlabsR5ProjectDir()
    editWorkbookSheets(
      file.path(projectDir, "Configurations", sheet[[1]]),
      function(sheets) {
        rows <- sheets[[sheet[[2]]]]
        # Another value in the second column, so the rows differ in more than
        # their place.
        again <- rows[1, ]
        again[[2]] <- "changed"
        sheets[[sheet[[2]]]] <- rbind(rows, again)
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
  }
})

test_that("convertProjectToV6() stops when a name is written with and without quotes", {
  for (cell in list(
    c("Scenarios.xlsx", "Scenarios", "Scenario_name"),
    c("Plots.xlsx", "DataCombined", "DataCombinedName"),
    c("ParameterIdentification.xlsx", "PIOutputMappings", "PITaskName")
  )) {
    projectDir <- .esqlabsR5ProjectDir()
    editWorkbookSheets(
      file.path(projectDir, "Configurations", cell[[1]]),
      function(sheets) {
        column <- sheets[[cell[[2]]]][[cell[[3]]]]
        name <- gsub("\"", "", column[[1]])
        column[1:2] <- c(name, paste0("\"", name, "\""))
        sheets[[cell[[2]]]][[cell[[3]]]] <- column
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
  }
})

# esqlabsR 5 stops at such a cell as well, when it creates the individual or the
# population.
test_that("convertProjectToV6() stops at text in a cell that holds a number, and names the cell", {
  edits <- list(
    list("Populations.xlsx", "Demographics", function(rows) {
      # A row without a name is not used, so its cells are not reported. The
      # blank row above the others moves them down in Excel.
      note <- blank <- rows[1, ]
      note[] <- NA
      blank[] <- NA
      note$weightMin <- "in {kg}"
      rows$weightMin <- "60 kg"
      rows$weightMax[[1]] <- "about {95}"
      rbind(blank, rows, note)
    }),
    list("ModelParameters.xlsx", "Global", function(rows) {
      rows$Value[[1]] <- "1,5"
      rows
    }),
    list("Plots.xlsx", "plotConfiguration", function(rows) {
      rows$titleSize[[1]] <- "large"
      rows
    }),
    list("ParameterIdentification.xlsx", "PIOutputMappings", function(rows) {
      rows$Weight[[1]] <- "1, x"
      rows
    })
  )
  for (edit in edits) {
    projectDir <- .esqlabsR5ProjectDir()
    editWorkbookSheets(
      file.path(projectDir, "Configurations", edit[[1]]),
      function(sheets) {
        sheets[[edit[[2]]]] <- edit[[3]](sheets[[edit[[2]]]])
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
  }
})

test_that("a number stored as text, and several numbers in a cell, are converted", {
  projectDir <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Populations.xlsx"),
    function(sheets) {
      sheets$Demographics$weightMax <- "95.5"
      sheets
    }
  )
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIOutputMappings$Weight[[1]] <- "1, 2.5"
      sheets
    }
  )

  definitions <- convertExcelProject(projectDir)$project$definitions

  expect_identical(definitions$populations$testpopulation$weightMax, 95.5)
  task <- definitions$parameterIdentification$aciclovirsimple
  expect_identical(task$outputMappings[[1]]$weight, c(1, 2.5))
})

# esqlabsR 5 removes the line breaks of the cells of these two workbooks, so a
# path can be wrapped over two lines of its cell.
test_that("a line break inside a cell of the scenarios and PI workbooks is removed", {
  wrapPaths <- function(rows, column) {
    rows[[column]] <- sub(
      "|",
      "|\n",
      paste0(rows[[column]], "\n"),
      fixed = TRUE
    )
    rows
  }
  projectDir <- .esqlabsR5ProjectDir()
  configFile <- function(file) file.path(projectDir, "Configurations", file)
  editWorkbookSheets(configFile("Scenarios.xlsx"), function(sheets) {
    sheets$OutputPaths <- wrapPaths(sheets$OutputPaths, "OutputPath")
    sheets$Scenarios$ModelFile <- "Aciclovir.pkml\n"
    sheets
  })
  editWorkbookSheets(
    configFile("ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIParameters <- wrapPaths(sheets$PIParameters, "Container Path")
      sheets$PIOutputMappings <- wrapPaths(sheets$PIOutputMappings, "DataSet")
      sheets
    }
  )

  expect_identical(
    .convertedDefinitions(projectDir),
    .convertedDefinitions(.esqlabsR5ProjectDir())
  )
})

# R writes the number 100000 as "1e+05".
test_that("ids typed as numbers keep their digits", {
  projectDir <- .esqlabsR5ProjectDir()
  configFile <- function(file) file.path(projectDir, "Configurations", file)
  editWorkbookSheets(configFile("Scenarios.xlsx"), function(sheets) {
    sheets$Scenarios$Scenario_name <- seq_len(nrow(sheets$Scenarios)) * 100000
    sheets$Scenarios$IndividualId <- 100000
    sheets
  })
  editWorkbookSheets(configFile("Individuals.xlsx"), function(sheets) {
    ids <- sheets$IndividualBiometrics$IndividualId
    sheets$IndividualBiometrics$IndividualId <- c(100000, 200000)
    names(sheets)[match(ids, names(sheets))] <- c("100000", "200000")
    sheets
  })
  # The cells of the second and the seventh scenario of the sheet.
  editWorkbookSheets(configFile("Plots.xlsx"), function(sheets) {
    simulated <- sheets$DataCombined$dataType == "simulated"
    sheets$DataCombined$scenario <- ifelse(simulated, 200000, NA)
    sheets
  })
  editWorkbookSheets(
    configFile("ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIParameters$Scenarios <- 700000
      sheets$PIOutputMappings$Scenarios <- 700000
      sheets
    }
  )

  converted <- convertExcelProject(projectDir)

  expect_identical(converted$warnings, character())
  definitions <- converted$project$definitions
  expect_named(definitions$scenarios, paste0(1:9, "00000"))
  expect_identical(
    unlist(definitions$individuals[["100000"]]$parameterSets),
    "100000"
  )
  expect_identical(
    unlist(definitions$parameterIdentification[["aciclovirsimple"]]$scenarios),
    "700000"
  )
})

# Plots ----

test_that("convertProjectToV6() stops when cells a plot needs are empty", {
  projectDir <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "Plots.xlsx"),
    function(sheets) {
      # One row per rule. The last row has no name, so it is not converted.
      sheets$DataCombined <- data.frame(
        DataCombinedName = c("DC", "DC", "DC", "DC", "DC", "DC", NA),
        dataType = c(
          "simulated",
          "observed",
          NA,
          "simulated",
          "simulated",
          "observed",
          "observed"
        ),
        label = c("Sim", "Obs", "No type", NA, "Empty", "Empty", NA),
        scenario = c("TestScenario", NA, NA, "TestScenario", NA, NA, NA),
        path = c("Aciclovir_PVB", NA, NA, "Aciclovir_PVB", NA, NA, NA),
        dataSet = c(NA, "Laskin", NA, NA, NA, NA, NA)
      )
      for (column in setdiff(
        .v5Layout$plotsFile$DataCombined,
        names(sheets$DataCombined)
      )) {
        sheets$DataCombined[[column]] <- NA
      }
      sheets$plotConfiguration$DataCombinedName[[1]] <- NA
      sheets$plotConfiguration$plotType[[2]] <- NA
      sheets$plotGrids$plotIDs[[1]] <- NA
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

# Parameter identification ----

test_that("convertProjectToV6() stops when an ObservedDataSheet is not in the data workbook", {
  projectDir <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIOutputMappings$ObservedDataSheet <- "Laskin 1982.Group B"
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

# esqlabsR 5 removes repeated rows, too. Counted twice, a mapping would give its
# data twice the weight in the fit.
test_that("a repeated row of a parameter-identification sheet counts once", {
  repeated <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(repeated, "Configurations", "ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIParameters$Group <- NA
      sheets
    }
  )
  once <- .convertedDefinitions(repeated)

  repeated <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(repeated, "Configurations", "ParameterIdentification.xlsx"),
    function(sheets) {
      sheets$PIParameters$Group <- NA
      lapply(sheets, \(rows) rows[rep(seq_len(nrow(rows)), 2), ])
    }
  )

  expect_identical(.convertedDefinitions(repeated), once)
})

# esqlabsR 5 refuses such a task, too: the rows of a group are one parameter,
# which has one start value and one set of bounds.
test_that("convertProjectToV6() stops when the rows of a parameter-identification Group differ", {
  projectDir <- .esqlabsR5ProjectDir()
  editWorkbookSheets(
    file.path(projectDir, "Configurations", "ParameterIdentification.xlsx"),
    function(sheets) {
      # The second of the two rows of group 1.
      sheets$PIParameters$MaxValue[[4]] <- 20
      sheets
    }
  )
  before <- .folderState(projectDir)

  expect_snapshot(
    convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE),
    error = TRUE
  )
  expect_identical(.folderState(projectDir), before)
})

test_that("the options of a task keep their type, and incomplete rows are left out", {
  options <- data.frame(
    PITaskName = "t",
    OptionName = c("flag_true", "flag_false", "count", "method", "maxeval", NA),
    OptionValue = c("TRUE", "false", "5", "hessian", NA, "50")
  )
  expect_identical(
    .v5PIOptionRows(options, "t"),
    list(flag_true = TRUE, flag_false = FALSE, count = 5, method = "hessian")
  )
})
