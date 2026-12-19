test_that("It can read an empty sheet", {
  paramsXLSpath <- getTestDataFilePath("Parameters.xlsx")
  sheets <- c("EmptySheet")
  params <- readParametersFromXLS(
    paramsXLSpath = paramsXLSpath,
    sheets = sheets
  )

  expect_equal(names(params), c("paths", "values", "units"))
  expect_type(params$values, "double")
  expect_type(params$units, "character")
})

test_that("It can read a properly defined file", {
  paramsXLSpath <- getTestDataFilePath("Parameters.xlsx")
  sheets <- c("ValidSheet")
  params <- readParametersFromXLS(
    paramsXLSpath = paramsXLSpath,
    sheets = sheets
  )

  expect_named(params, c("paths", "values", "units"))
})

test_that("It can read a properly defined file with extra columns", {
  paramsXLSpath <- getTestDataFilePath("Parameters.xlsx")
  sheets <- c("ValidSheed_extraColumns")
  params <- readParametersFromXLS(
    paramsXLSpath = paramsXLSpath,
    sheets = sheets
  )

  expect_named(params, c("paths", "values", "units"))
})

test_that("It throws an error when a sheet has wrong structure", {
  paramsXLSpath <- getTestDataFilePath("Parameters.xlsx")
  sheets <- "InvalidSheet"
  columnNames <- c("Container Path", "Parameter Name", "Value", "Units")
  expect_error(
    readParametersFromXLS(paramsXLSpath = paramsXLSpath, sheets = sheets),
    "Loading from XLS failed"
  )
})

test_that("It overwrites the value if the path is present in multiple sheets", {
  paramsXLSpath <- getTestDataFilePath("Parameters.xlsx")
  sheets <- c("ValidSheet", "SecondSheet")
  expect_snapshot(
    params <- readParametersFromXLS(
      paramsXLSpath = paramsXLSpath,
      sheets = sheets
    )
  )

  paramsPaths <- c(
    "Path1|Param1",
    "Path2|DistincParam",
    "Applications|Glucose_iv_infusion|Active"
  )
  expectedVals <- c(5, 1, 0)
  expectedUnits <- c("mg", "µmol", "")
  idx <- match(paramsPaths, params$paths)
  expect_equal(expectedVals, params$values[idx])
  expect_equal(expectedUnits, params$units[idx])
})

test_that("`readParametersFromXLS()` errors on a non-numeric Value cell", {
  paramsXLSpath <- file.path(withr::local_tempdir(), "Parameters.xlsx")
  writexl::write_xlsx(
    data.frame(
      "Container Path" = c("Path1", "Path2"),
      "Parameter Name" = c("Param1", "Param2"),
      "Value" = c("not a number", "2"),
      "Units" = c("mg", "mg"),
      check.names = FALSE,
      stringsAsFactors = FALSE
    ),
    path = paramsXLSpath
  )

  # The temp directory is non-deterministic, so scrub everything up to the
  # stable file name from the captured message.
  expect_snapshot(
    error = TRUE,
    readParametersFromXLS(paramsXLSpath = paramsXLSpath),
    transform = \(lines) gsub("'.*Parameters.xlsx'", "'Parameters.xlsx'", lines)
  )
})

test_that("`readParametersFromXLS()` allows a genuinely blank Value cell", {
  paramsXLSpath <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(
    data.frame(
      "Container Path" = c("Path1", "Path2"),
      "Parameter Name" = c("Param1", "Param2"),
      "Value" = c(NA_real_, 2),
      "Units" = c("mg", "mg"),
      check.names = FALSE,
      stringsAsFactors = FALSE
    ),
    path = paramsXLSpath
  )

  params <- readParametersFromXLS(paramsXLSpath = paramsXLSpath)
  idx <- match("Path1|Param1", params$paths)
  expect_true(is.na(params$values[idx]))
})

test_that("`readParametersFromXLS()` warns and keeps the last value for a duplicate path", {
  paramsXLSpath <- file.path(withr::local_tempdir(), "Parameters.xlsx")
  writexl::write_xlsx(
    data.frame(
      "Container Path" = c("Path1", "Path1"),
      "Parameter Name" = c("Param1", "Param1"),
      "Value" = c(1, 2),
      "Units" = c("mg", "mg"),
      check.names = FALSE,
      stringsAsFactors = FALSE
    ),
    path = paramsXLSpath
  )

  # The temp directory is non-deterministic, so scrub everything up to the
  # stable file name from the captured message.
  expect_snapshot(
    params <- readParametersFromXLS(paramsXLSpath = paramsXLSpath),
    transform = \(lines) gsub("'.*Parameters.xlsx'", "'Parameters.xlsx'", lines)
  )

  idx <- match("Path1|Param1", params$paths)
  expect_equal(params$values[idx], 2)
})


test_that("It trows an error if wrong structure is provideed", {
  expect_error(
    extendParameterStructure(
      parameters = list(
        paths = "one",
        values = 2
      ),
      newParameters = list(
        paths = "one",
        values = 2,
        units = ""
      )
    ),
    "wrong structure"
  )
})

test_that("It accepts NULL for parameters and returns newParameters", {
  newParams <- list(
    paths = c("Path1", "Path2"),
    values = c(1, 2),
    units = c("", "µmol")
  )

  extended <- extendParameterStructure(
    parameters = NULL,
    newParameters = newParams
  )

  expect_equal(extended$paths, newParams$paths)
  expect_equal(extended$values, newParams$values)
  expect_equal(extended$units, newParams$units)
})

test_that("It accepts NULL for newParameters and returns parameters", {
  params <- list(
    paths = c("Path1", "Path2"),
    values = c(1, 2),
    units = c("", "µmol")
  )

  extended <- extendParameterStructure(
    parameters = params,
    newParameters = NULL
  )

  expect_equal(extended$paths, params$paths)
  expect_equal(extended$values, params$values)
  expect_equal(extended$units, params$units)
})

test_that("It returns an empty valid structure when both parameters and newParameters are NULL", {
  extended <- extendParameterStructure(
    parameters = NULL,
    newParameters = NULL
  )

  expect_equal(extended, list(paths = NULL, values = NULL, units = NULL))
})

test_that("It extends an empty structure by new values", {
  params <- list(paths = NULL, values = NULL, units = NULL)
  newParams <- list(
    paths = c("Path1", "Path2"),
    values = c(1, 2),
    units = c("", "µmol")
  )

  extended <- extendParameterStructure(
    parameters = params,
    newParameters = newParams
  )

  expect_equal(extended$paths, newParams$paths)
  expect_equal(extended$values, newParams$values)
  expect_equal(extended$units, newParams$units)
})

test_that("It extends a structure by empty structure", {
  newParams <- list(paths = NULL, values = NULL, units = NULL)
  params <- list(
    paths = c("Path1", "Path2"),
    values = c(1, 2),
    units = c("", "µmol")
  )

  extended <- extendParameterStructure(
    parameters = params,
    newParameters = newParams
  )

  expect_equal(extended$paths, params$paths)
  expect_equal(extended$values, params$values)
  expect_equal(extended$units, params$units)
})

test_that("It extends a structure by a new structure", {
  params <- list(
    paths = c("Path1", "Path2"),
    values = c(1, 2),
    units = c("", "µmol")
  )
  newParams <- list(
    paths = c("Path2", "Path3"),
    values = c(1, 3),
    units = c("", "µmol")
  )

  extended <- extendParameterStructure(
    parameters = params,
    newParameters = newParams
  )

  expect_equal(extended$paths, c("Path1", "Path2", "Path3"))
  expect_equal(extended$values, c(1, 1, 3))
  expect_equal(extended$units, c("", "", "µmol"))
})

test_that("extendParameterStructure accepts the three names in any order", {
  newParams <- list(
    values = c(1, 2),
    units = c("", "l"),
    paths = c("Path1", "Path2")
  )

  extended <- extendParameterStructure(
    parameters = NULL,
    newParameters = newParams
  )

  expect_identical(
    extended,
    list(paths = c("Path1", "Path2"), values = c(1, 2), units = c("", "l"))
  )
})

test_that("extendParameterStructure uses a single value or unit for every path", {
  extended <- extendParameterStructure(
    parameters = list(paths = "Path1", values = 1, units = ""),
    newParameters = list(paths = c("Path2", "Path3"), values = 0.5, units = "l")
  )

  expect_equal(extended$values, c(1, 0.5, 0.5))
  expect_equal(extended$units, c("", "l", "l"))
})

test_that("extendParameterStructure stops on values or units of another length", {
  # Two values for three paths would otherwise give the third path the first
  # value without a warning.
  expect_snapshot(
    extendParameterStructure(
      parameters = list(paths = "Path1", values = 1, units = ""),
      newParameters = list(
        paths = c("Path1", "Path2", "Path3"),
        values = c(1, 2),
        units = "l"
      )
    ),
    error = TRUE
  )
  expect_snapshot(
    extendParameterStructure(
      parameters = list(paths = c("Path1", "Path2"), values = 1, units = c()),
      newParameters = NULL
    ),
    error = TRUE
  )
  # With one path, length 1 is the only accepted length.
  expect_snapshot(
    extendParameterStructure(
      parameters = NULL,
      newParameters = list(paths = "Path1", values = c(1, 2), units = "")
    ),
    error = TRUE
  )
})

test_that("extendParameterStructure rejects a structure with other names", {
  expect_error(
    extendParameterStructure(
      parameters = NULL,
      newParameters = list(paths = "one", values = 2, units = "", extra = 1)
    ),
    "wrong structure"
  )
  expect_error(
    extendParameterStructure(
      parameters = NULL,
      newParameters = c(paths = "one", values = "2", units = "")
    ),
    "wrong structure"
  )
})

# Unified parameterSets section ----

test_that("addParameterSet creates a set; removeParameterSet drops it", {
  project <- testProject()
  addParameterSet(project, "newset")
  expect_true("newset" %in% names(project$definitions$parameterSets))

  removeParameterSet(project, "newset")
  expect_false("newset" %in% names(project$definitions$parameterSets))
})

test_that("addParameterSet canonicalizes its id", {
  project <- testProject()
  expect_snapshot(addParameterSet(project, "New Set"))
  expect_true("new_set" %in% names(project$definitions$parameterSets))
})

test_that("addParameterSet aborts on a duplicate id", {
  project <- testProject()
  expect_snapshot(error = TRUE, addParameterSet(project, "global"))
})

test_that("addParameterSet aborts on a duplicate id in the batch", {
  project <- testProject()
  expect_snapshot(error = TRUE, addParameterSet(project, c("a", "a")))
})

test_that("addParameterSet overwrite = TRUE replaces the set with an empty one", {
  project <- testProject()
  suppressMessages(
    addParameterEntry(project, "global", "Organism|A", "K", 1, "1/h")
  )
  before <- length(project$definitions$parameterSets)
  # "global" is referenced by scenarios in the fixture, so wiping it warns.
  suppressWarnings(addParameterSet(project, "global", overwrite = TRUE))
  expect_length(project$definitions$parameterSets, before)
  expect_length(project$definitions$parameterSets$global, 0L)
})

test_that("addParameterSet overwrite warns when the replaced set is referenced", {
  project <- testProject()
  # A fresh, unreferenced set overwritten in place must NOT warn.
  addParameterSet(project, "loose")
  expect_no_warning(addParameterSet(project, "loose", overwrite = TRUE))
  # "global" is referenced by a scenario in the fixture; overwriting it (which
  # discards its entries) warns, matching removeParameterSet().
  expect_warning(
    addParameterSet(project, "global", overwrite = TRUE),
    "referenced"
  )
})

test_that("addParameterEntry creates the set on demand and appends entries", {
  project <- testProject()
  # Creating a set on demand is divergent from the other add* functions, so it
  # informs the user the first time (and only then).
  expect_snapshot(
    addParameterEntry(project, "tempset", "Organism|A", "K", 1.5, "1/h")
  )
  expect_true("tempset" %in% names(project$definitions$parameterSets))
  expect_length(project$definitions$parameterSets$tempset, 1L)

  # Appending to the existing set does not re-inform.
  expect_no_message(
    addParameterEntry(project, "tempset", "Organism|B", "L", 2.5, "1/h")
  )
  expect_length(project$definitions$parameterSets$tempset, 2L)
})

test_that("addParameterEntry accepts parallel vectors and writes once", {
  project <- testProject()
  dir <- file.path(project$info$projectDirPath, "definitions", "parameter-sets")

  n <- 5L
  suppressMessages(
    addParameterEntry(
      project,
      "vecset",
      containerPath = paste0("Organism|A", seq_len(n)),
      parameterName = paste0("P", seq_len(n)),
      value = as.double(seq_len(n)),
      units = rep("1/h", n)
    )
  )

  # All N entries land in memory; a save persists them to disk.
  expect_length(project$definitions$parameterSets$vecset, n)
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_length(reloaded$definitions$parameterSets$vecset, n)
  expect_identical(
    vapply(
      reloaded$definitions$parameterSets$vecset,
      \(e) e$parameterName,
      character(1)
    ),
    paste0("P", seq_len(n))
  )
})

test_that("a vectorized addParameterEntry equals three scalar adds", {
  vectorized <- testProject()
  suppressMessages(
    addParameterEntry(
      vectorized,
      "set",
      containerPath = c("Organism|A", "Organism|B", "Organism|C"),
      parameterName = c("Ka", "Kb", "Kc"),
      value = c(1, 2, 3),
      units = c("1/h", "", "mg")
    )
  )

  scalar <- testProject()
  suppressMessages(
    addParameterEntry(scalar, "set", "Organism|A", "Ka", 1, "1/h")
  )
  addParameterEntry(scalar, "set", "Organism|B", "Kb", 2, "")
  addParameterEntry(scalar, "set", "Organism|C", "Kc", 3, "mg")

  expect_identical(
    vectorized$definitions$parameterSets$set,
    scalar$definitions$parameterSets$set
  )
})

test_that("addParameterEntry aborts on an in-batch duplicate by default", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    suppressMessages(
      addParameterEntry(
        project,
        "dupset",
        containerPath = c("Organism|A", "Organism|A"),
        parameterName = c("K", "K"),
        value = c(1, 9),
        units = c("1/h", "1/min")
      )
    )
  )
})

test_that("addParameterEntry overwrite = TRUE last-write-wins on a duplicate", {
  project <- testProject()
  # A duplicate against an entry already in the set overwrites it.
  suppressMessages(
    addParameterEntry(project, "dupset", "Organism|A", "K", 1, "1/h")
  )
  suppressMessages(
    addParameterEntry(
      project,
      "dupset",
      "Organism|A",
      "K",
      9,
      "1/min",
      overwrite = TRUE
    )
  )
  expect_length(project$definitions$parameterSets$dupset, 1L)
  expect_identical(project$definitions$parameterSets$dupset[[1]]$value, 9)
  expect_identical(project$definitions$parameterSets$dupset[[1]]$units, "1/min")

  # An in-batch duplicate likewise collapses to the last value.
  project2 <- testProject()
  suppressMessages(
    addParameterEntry(
      project2,
      "dupset",
      containerPath = c("Organism|A", "Organism|A"),
      parameterName = c("K", "K"),
      value = c(1, 9),
      units = c("1/h", "1/min"),
      overwrite = TRUE
    )
  )
  expect_length(project2$definitions$parameterSets$dupset, 1L)
  expect_identical(project2$definitions$parameterSets$dupset[[1]]$value, 9)
})

test_that("addParameterEntry aborts on mismatched vector lengths", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addParameterEntry(
      project,
      "set",
      containerPath = c("Organism|A", "Organism|B"),
      parameterName = "K",
      value = c(1, 2),
      units = "1/h"
    )
  )
})

test_that("a single scalar addParameterEntry still works (regression)", {
  project <- testProject()
  suppressMessages(
    addParameterEntry(project, "scalarset", "Organism|A", "K", 1.5, "1/h")
  )
  expect_length(project$definitions$parameterSets$scalarset, 1L)
  expect_identical(
    project$definitions$parameterSets$scalarset[[1]]$containerPath,
    "Organism|A"
  )
})

test_that("addParameterEntry reads NA and NULL units as no unit", {
  project <- testProject()
  # An empty Units cell read from Excel arrives as NA; both it and "" mean the
  # entry is in a base unit, which the stored record spells as no `units` key.
  suppressMessages(
    addParameterEntry(
      project,
      "unitless",
      containerPath = c("Organism|A", "Organism|B", "Organism|C"),
      parameterName = c("Ka", "Kb", "Kc"),
      value = c(1, 2, 3),
      units = c("1/h", NA, "")
    )
  )
  entries <- project$definitions$parameterSets$unitless
  expect_identical(entries[[1]]$units, "1/h")
  expect_null(entries[[2]]$units)
  expect_null(entries[[3]]$units)

  # Omitting `units` altogether is "no unit" on every entry of the batch.
  omitted <- testProject()
  suppressMessages(
    addParameterEntry(
      omitted,
      "unitless",
      containerPath = c("Organism|A", "Organism|B"),
      parameterName = c("Ka", "Kb"),
      value = c(1, 2)
    )
  )
  expect_length(omitted$definitions$parameterSets$unitless, 2L)
  expect_null(omitted$definitions$parameterSets$unitless[[1]]$units)
  expect_null(omitted$definitions$parameterSets$unitless[[2]]$units)
})

# A parameter set with many entries built in ONE vectorized call writes the set
# file exactly once. The per-call write-through re-encodes the whole growing
# set file, so an N-call buildup loop is O(N^2); the vectorized call collapses
# it to a single write. The prior linear-scaling regression test only exercised
# adding many DISTINCT sets (one entry each), so it never guarded this growing-
# set buildup case.
test_that("a vectorized bulk add of many entries is fast (one write)", {
  skip_on_cran()
  project <- testProject()

  n <- 1000L
  elapsed <- system.time(
    suppressMessages(
      addParameterEntry(
        project,
        "bulk",
        containerPath = paste0("Organism|A", seq_len(n)),
        parameterName = paste0("P", seq_len(n)),
        value = as.double(seq_len(n)),
        units = rep("1/h", n)
      )
    )
  )[["elapsed"]]

  expect_length(project$definitions$parameterSets$bulk, n)
  # One write of the whole set is well under a second on any machine; the old
  # per-call loop took ~26s for the same 1000 entries. A generous ceiling keeps
  # the test robust to machine noise while still failing on a regression back
  # to per-entry writes.
  expect_lt(elapsed, 5)
})

test_that("removeParameterEntry accepts parallel vectors", {
  project <- testProject()
  suppressMessages(
    addParameterEntry(
      project,
      "rset",
      containerPath = c("Organism|A", "Organism|B", "Organism|C"),
      parameterName = c("Ka", "Kb", "Kc"),
      value = c(1, 2, 3),
      units = c("1/h", "1/h", "1/h")
    )
  )

  removeParameterEntry(
    project,
    "rset",
    containerPath = c("Organism|A", "Organism|C"),
    parameterName = c("Ka", "Kc")
  )

  expect_length(project$definitions$parameterSets$rset, 1L)
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_length(reloaded$definitions$parameterSets$rset, 1L)
  expect_identical(
    reloaded$definitions$parameterSets$rset[[1]]$parameterName,
    "Kb"
  )
})

test_that("removeParameterEntry rejects an empty or NA id", {
  project <- testProject()

  expect_snapshot(
    removeParameterEntry(project, "", "Organism|A", "K"),
    error = TRUE
  )
  expect_snapshot(
    removeParameterEntry(project, NA_character_, "Organism|A", "K"),
    error = TRUE
  )
})

test_that("removeInitialConditionEntry rejects an empty or NA id", {
  project <- testProject()

  expect_snapshot(
    removeInitialConditionEntry(project, "", "Organism|A"),
    error = TRUE
  )
  expect_snapshot(
    removeInitialConditionEntry(project, NA_character_, "Organism|A"),
    error = TRUE
  )
})

test_that("removeParameterEntry auto-removes an emptied parameter set", {
  project <- testProject()
  suppressMessages(
    addParameterEntry(project, "tempset", "Organism|A", "K", 1.5, "1/h")
  )
  expect_true("tempset" %in% names(project$definitions$parameterSets))

  removeParameterEntry(project, "tempset", "Organism|A", "K")
  expect_false("tempset" %in% names(project$definitions$parameterSets))
})

# On-disk delete / nested-record-update write-through ----

test_that("removeParameterSet deletes the definition file on save", {
  project <- testProject()
  dir <- file.path(project$info$projectDirPath, "definitions", "parameter-sets")
  suppressMessages(
    addParameterEntry(project, "tempset", "Organism|A", "K", 1.5, "1/h")
  )
  saveProject(project)
  expect_true(file.exists(file.path(dir, "tempset.json")))

  removeParameterSet(project, "tempset")

  # In memory gone; on save the definition file is deleted and it is absent
  # from a fresh load.
  expect_false("tempset" %in% names(project$definitions$parameterSets))
  saveProject(project)
  expect_false(file.exists(file.path(dir, "tempset.json")))
  reloaded <- loadProject(project$info$projectFilePath)
  expect_false("tempset" %in% names(reloaded$definitions$parameterSets))
})

test_that("removeParameterEntry updates the on-disk set on save when entries remain", {
  project <- testProject()
  dir <- file.path(project$info$projectDirPath, "definitions", "parameter-sets")
  suppressMessages(
    addParameterEntry(project, "tempset", "Organism|A", "K", 1.5, "1/h")
  )
  addParameterEntry(project, "tempset", "Organism|B", "L", 2.5, "1/h")

  removeParameterEntry(project, "tempset", "Organism|A", "K")

  # The set survives with one entry; after a save, the on-disk file and a fresh
  # load both reflect the removal of the single entry.
  expect_length(project$definitions$parameterSets$tempset, 1L)
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_length(reloaded$definitions$parameterSets$tempset, 1L)
  expect_identical(
    reloaded$definitions$parameterSets$tempset[[1]]$containerPath,
    "Organism|B"
  )
})

test_that("removeParameterEntry no-op on a missing entry does not mark modified", {
  project <- testProject()
  suppressMessages(
    addParameterEntry(project, "mset", "Organism|A", "K", 1.5, "1/h")
  )
  .markValidated(project)
  expect_true(.isValidated(project))

  expect_warning(
    removeParameterEntry(project, "mset", "Organism|A", "Ghost"),
    "not found"
  )

  expect_true(.isValidated(project))
})

test_that("the TestProject keeps its individual and application sets in their own sections", {
  project <- testProject()
  # The TestProject fixture has model sets (global, aciclovir) in
  # `parameter-sets/`, its one individual set (indiv1_default) in
  # `individual-parameter-sets/`, and its one application set
  # (aciclovir_iv_250mg_default) in `application-parameter-sets/`.
  expect_identical(
    parameterSetSectionIds(project),
    list(
      parameterSets = c("aciclovir", "global"),
      individualParameterSets = "indiv1_default",
      applicationParameterSets = "aciclovir_iv_250mg_default"
    )
  )
})

# Application parameter sets ----

test_that("addApplicationParameterSet adds an empty set to the application section", {
  project <- testProject()
  generalBefore <- names(project$definitions$parameterSets)

  addApplicationParameterSet(project, "oral_500mg_fed")

  expect_identical(
    project$definitions$applicationParameterSets[["oral_500mg_fed"]],
    .asParameterSet(list())
  )
  expect_identical(names(project$definitions$parameterSets), generalBefore)
})

test_that("addApplicationParameterSet writes the set to application-parameter-sets/ on save", {
  project <- testProject()
  addApplicationParameterSet(project, "oral_500mg_fed")
  addParameterEntry(
    project,
    "oral_500mg_fed",
    "Events|Oral 500mg|Application_1|ProtocolSchemaItem",
    "Dose",
    500,
    "mg"
  )
  saveProject(project)

  setFile <- file.path(
    project$info$projectDirPath,
    "definitions",
    "application-parameter-sets",
    "oral_500mg_fed.json"
  )
  expect_identical(
    jsonlite::read_json(setFile),
    list(
      id = "oral_500mg_fed",
      parameters = list(list(
        containerPath = "Events|Oral 500mg|Application_1|ProtocolSchemaItem",
        parameterName = "Dose",
        value = 500L,
        units = "mg"
      ))
    )
  )
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(
    reloaded$definitions$applicationParameterSets[["oral_500mg_fed"]],
    project$definitions$applicationParameterSets[["oral_500mg_fed"]]
  )
})

test_that("addApplicationParameterSet canonicalizes its id", {
  project <- testProject()
  expect_snapshot(addApplicationParameterSet(project, "Oral 500mg Fed"))
  expect_true(
    "oral_500mg_fed" %in% names(project$definitions$applicationParameterSets)
  )
})

test_that("addApplicationParameterSet aborts on an id of its own section", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addApplicationParameterSet(project, "aciclovir_iv_250mg_default")
  )
})

test_that("addApplicationParameterSet overwrite = TRUE empties a set of its own section", {
  project <- testProject()
  # The application `aciclovir_iv_250mg` references the set, so wiping it warns.
  expect_snapshot(
    addApplicationParameterSet(
      project,
      "aciclovir_iv_250mg_default",
      overwrite = TRUE
    )
  )
  expect_identical(
    project$definitions$applicationParameterSets[[
      "aciclovir_iv_250mg_default"
    ]],
    .asParameterSet(list())
  )
})

test_that("addApplicationParameterSet stops on an id held by the general section, also with overwrite", {
  project <- testProject()
  expect_snapshot(error = TRUE, addApplicationParameterSet(project, "global"))
  expect_snapshot(
    error = TRUE,
    addApplicationParameterSet(project, "global", overwrite = TRUE)
  )
  expect_false(
    "global" %in% names(project$definitions$applicationParameterSets)
  )
})

test_that("addParameterSet stops on an id held by the application section, also with overwrite", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addParameterSet(project, "aciclovir_iv_250mg_default", overwrite = TRUE)
  )
  expect_false(
    "aciclovir_iv_250mg_default" %in% names(project$definitions$parameterSets)
  )
})

test_that("an id with braces from another section is named as typed", {
  project <- testProject()
  addParameterSet(project, "fit_{old}")
  expect_snapshot(
    error = TRUE,
    addApplicationParameterSet(project, "fit_{old}")
  )
})

test_that("every parameterSets argument accepts an application parameter set", {
  project <- testProject()
  addApplicationParameterSet(project, c("iv_500mg_default", "iv_fast_infusion"))

  # Mixed case: the reference is canonicalized onto the set's id.
  suppressWarnings(addScenario(
    project,
    "iv_500mg",
    modelFile = "Aciclovir.pkml",
    parameterSets = "IV_500mg_Default"
  ))
  setScenario(project, "testscenario", parameterSets = "iv_fast_infusion")
  addIndividual(
    project,
    "adult_female",
    species = "Human",
    gender = "FEMALE",
    parameterSets = "iv_500mg_default"
  )
  setIndividual(project, "indiv1", parameterSets = "iv_fast_infusion")
  addApplication(project, "iv_500mg", parameterSets = "iv_500mg_default")
  setApplicationParameterSets(
    project,
    "aciclovir_iv_250mg",
    c("aciclovir_iv_250mg_default", "iv_fast_infusion")
  )

  defs <- project$definitions
  expect_identical(
    list(
      addScenario = defs$scenarios[["iv_500mg"]]$parameterSets,
      setScenario = defs$scenarios[["testscenario"]]$parameterSets,
      addIndividual = defs$individuals[["adult_female"]]$parameterSets,
      setIndividual = defs$individuals[["indiv1"]]$parameterSets,
      addApplication = defs$applications[["iv_500mg"]]$parameterSets,
      setApplicationParameterSets = defs$applications[[
        "aciclovir_iv_250mg"
      ]]$parameterSets
    ),
    list(
      addScenario = "iv_500mg_default",
      setScenario = "iv_fast_infusion",
      addIndividual = "iv_500mg_default",
      setIndividual = "iv_fast_infusion",
      addApplication = "iv_500mg_default",
      setApplicationParameterSets = c(
        "aciclovir_iv_250mg_default",
        "iv_fast_infusion"
      )
    )
  )
})

test_that("addParameterEntry adds to an application set in its own section", {
  project <- testProject()
  generalBefore <- project$definitions$parameterSets

  addParameterEntry(
    project,
    "aciclovir_iv_250mg_default",
    "Events|IV 250mg 10min|No formulation|Application_1|ProtocolSchemaItem",
    "Infusion time",
    10,
    "min"
  )

  expect_identical(
    project$definitions$applicationParameterSets[[
      "aciclovir_iv_250mg_default"
    ]],
    .asParameterSet(list(
      list(
        containerPath = "Events|IV 250mg 10min|No formulation|Application_1|ProtocolSchemaItem",
        parameterName = "Dose",
        value = 250L,
        units = "mg"
      ),
      list(
        containerPath = "Events|IV 250mg 10min|No formulation|Application_1|ProtocolSchemaItem",
        parameterName = "Infusion time",
        value = 10,
        units = "min"
      )
    ))
  )
  expect_identical(project$definitions$parameterSets, generalBefore)
})

test_that("removeParameterEntry removes an emptied application set from its section", {
  project <- testProject()
  generalBefore <- project$definitions$parameterSets

  # The application `aciclovir_iv_250mg` still references the emptied set.
  expect_snapshot(
    removeParameterEntry(
      project,
      "aciclovir_iv_250mg_default",
      "Events|IV 250mg 10min|No formulation|Application_1|ProtocolSchemaItem",
      "Dose"
    )
  )

  expect_identical(
    .unwrapDefinitionList(project$definitions$applicationParameterSets),
    structure(list(), names = character(0))
  )
  expect_identical(project$definitions$parameterSets, generalBefore)
})

test_that("removeParameterSet removes sets from every section in one call", {
  project <- testProject()
  addParameterSet(project, "fed_state")
  addIndividualParameterSet(project, "adult_female_default")
  addApplicationParameterSet(project, "oral_500mg_fed")

  removeParameterSet(
    project,
    c("fed_state", "adult_female_default", "oral_500mg_fed")
  )

  expect_identical(
    parameterSetSectionIds(project),
    list(
      parameterSets = c("aciclovir", "global"),
      individualParameterSets = "indiv1_default",
      applicationParameterSets = "aciclovir_iv_250mg_default"
    )
  )
})

test_that("addParameterEntry creates an unknown set in the general section", {
  project <- testProject()
  suppressMessages(
    addParameterEntry(project, "fed_state", "Organism|Stomach", "pH", 5, "")
  )
  expect_identical(
    list(
      inGeneral = "fed_state" %in% names(project$definitions$parameterSets),
      inIndividual = "fed_state" %in%
        names(project$definitions$individualParameterSets),
      inApplication = "fed_state" %in%
        names(project$definitions$applicationParameterSets)
    ),
    list(inGeneral = TRUE, inIndividual = FALSE, inApplication = FALSE)
  )
})

# Individual parameter sets ----

test_that("addIndividualParameterSet adds an empty set to the individual section", {
  project <- testProject()
  before <- parameterSetSectionIds(project)

  addIndividualParameterSet(project, "adult_female_default")

  expect_identical(
    list(
      set = project$definitions$individualParameterSets[[
        "adult_female_default"
      ]],
      ids = parameterSetSectionIds(project)
    ),
    list(
      set = .asParameterSet(list()),
      ids = list(
        parameterSets = before$parameterSets,
        individualParameterSets = c("adult_female_default", "indiv1_default"),
        applicationParameterSets = before$applicationParameterSets
      )
    )
  )
})

test_that("addIndividualParameterSet writes the set to individual-parameter-sets/ on save", {
  project <- testProject()
  addIndividualParameterSet(project, "adult_female_default")
  addParameterEntry(
    project,
    "adult_female_default",
    "Organism|Kidney",
    "GFR",
    100,
    "ml/min"
  )
  saveProject(project)

  setFile <- file.path(
    project$info$projectDirPath,
    "definitions",
    "individual-parameter-sets",
    "adult_female_default.json"
  )
  expect_identical(
    jsonlite::read_json(setFile),
    list(
      id = "adult_female_default",
      parameters = list(list(
        containerPath = "Organism|Kidney",
        parameterName = "GFR",
        value = 100L,
        units = "ml/min"
      ))
    )
  )
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(
    reloaded$definitions$individualParameterSets[["adult_female_default"]],
    project$definitions$individualParameterSets[["adult_female_default"]]
  )
})

test_that("addIndividualParameterSet canonicalizes its id", {
  project <- testProject()
  expect_snapshot(addIndividualParameterSet(project, "Adult Female Default"))
  expect_true(
    "adult_female_default" %in%
      names(project$definitions$individualParameterSets)
  )
})

test_that("addIndividualParameterSet aborts on an id of its own section", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addIndividualParameterSet(project, "indiv1_default")
  )
})

test_that("addIndividualParameterSet overwrite = TRUE empties a set of its own section", {
  project <- testProject()
  # The individual `indiv1` references the set, so wiping it warns.
  expect_snapshot(
    addIndividualParameterSet(project, "indiv1_default", overwrite = TRUE)
  )
  expect_identical(
    project$definitions$individualParameterSets[["indiv1_default"]],
    .asParameterSet(list())
  )
})

test_that("addIndividualParameterSet stops on an id held by another section, also with overwrite", {
  project <- testProject()
  expect_snapshot(error = TRUE, {
    addIndividualParameterSet(project, "global")
    addIndividualParameterSet(project, "global", overwrite = TRUE)
  })
  expect_snapshot(error = TRUE, {
    addIndividualParameterSet(project, "aciclovir_iv_250mg_default")
    addIndividualParameterSet(
      project,
      "aciclovir_iv_250mg_default",
      overwrite = TRUE
    )
  })
  expect_identical(
    names(project$definitions$individualParameterSets),
    "indiv1_default"
  )
})

test_that("addParameterSet and addApplicationParameterSet stop on an id held by the individual section, also with overwrite", {
  project <- testProject()
  expect_snapshot(error = TRUE, {
    addParameterSet(project, "indiv1_default", overwrite = TRUE)
  })
  expect_snapshot(error = TRUE, {
    addApplicationParameterSet(project, "indiv1_default", overwrite = TRUE)
  })
  expect_identical(
    .parameterSetSectionOf(project, "indiv1_default"),
    "individualParameterSets"
  )
})

test_that("an individual set id with braces is named as typed", {
  project <- testProject()
  addIndividualParameterSet(project, "fit_{old}")
  expect_snapshot(error = TRUE, addParameterSet(project, "fit_{old}"))
})

test_that("every parameterSets argument accepts an individual parameter set", {
  project <- testProject()
  addIndividualParameterSet(
    project,
    c("adult_female_default", "renal_impaired")
  )

  # Mixed case: the reference is canonicalized onto the set's id.
  suppressWarnings(addScenario(
    project,
    "adult_female_iv",
    modelFile = "Aciclovir.pkml",
    parameterSets = "Adult_Female_Default"
  ))
  setScenario(project, "testscenario", parameterSets = "renal_impaired")
  addIndividual(
    project,
    "adult_female",
    species = "Human",
    gender = "FEMALE",
    parameterSets = "adult_female_default"
  )
  setIndividual(project, "indiv1", parameterSets = "renal_impaired")
  addApplication(project, "iv_500mg", parameterSets = "adult_female_default")
  setApplicationParameterSets(
    project,
    "aciclovir_iv_250mg",
    c("aciclovir_iv_250mg_default", "renal_impaired")
  )

  defs <- project$definitions
  expect_identical(
    list(
      addScenario = defs$scenarios[["adult_female_iv"]]$parameterSets,
      setScenario = defs$scenarios[["testscenario"]]$parameterSets,
      addIndividual = defs$individuals[["adult_female"]]$parameterSets,
      setIndividual = defs$individuals[["indiv1"]]$parameterSets,
      addApplication = defs$applications[["iv_500mg"]]$parameterSets,
      setApplicationParameterSets = defs$applications[[
        "aciclovir_iv_250mg"
      ]]$parameterSets
    ),
    list(
      addScenario = "adult_female_default",
      setScenario = "renal_impaired",
      addIndividual = "adult_female_default",
      setIndividual = "renal_impaired",
      addApplication = "adult_female_default",
      setApplicationParameterSets = c(
        "aciclovir_iv_250mg_default",
        "renal_impaired"
      )
    )
  )
})

test_that("addParameterEntry adds to an individual set in its own section", {
  project <- testProject()
  generalBefore <- project$definitions$parameterSets

  addParameterEntry(
    project,
    "indiv1_default",
    "Organism|Liver",
    "Volume",
    1.8,
    "l"
  )

  expect_identical(
    list(
      individual = project$definitions$individualParameterSets[[
        "indiv1_default"
      ]],
      general = project$definitions$parameterSets
    ),
    list(
      individual = .asParameterSet(list(
        list(
          containerPath = "Organism|Kidney",
          parameterName = "GFR",
          value = 90L,
          units = "ml/min"
        ),
        list(
          containerPath = "Organism|Liver",
          parameterName = "Volume",
          value = 1.8,
          units = "l"
        )
      )),
      general = generalBefore
    )
  )
})

test_that("removeParameterEntry removes an emptied individual set from its section", {
  project <- testProject()
  generalBefore <- project$definitions$parameterSets

  # The individual `indiv1` still references the emptied set.
  expect_snapshot(
    removeParameterEntry(project, "indiv1_default", "Organism|Kidney", "GFR")
  )

  expect_identical(
    list(
      individual = .unwrapDefinitionList(
        project$definitions$individualParameterSets
      ),
      general = project$definitions$parameterSets
    ),
    list(
      individual = structure(list(), names = character(0)),
      general = generalBefore
    )
  )
})

# Vectorized addParameterSet / removeParameterSet ----

test_that("addParameterSet adds N sets in one saveProject()", {
  project <- testProject()
  # The mixed-case ids are deliberate: they must land canonicalized,
  # and say so.
  expect_warning(
    addParameterSet(project, c("setA", "setB")),
    "Canonicalized 2 ids"
  )
  expect_true(all(
    c("seta", "setb") %in% names(project$definitions$parameterSets)
  ))
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_true(all(
    c("seta", "setb") %in% names(reloaded$definitions$parameterSets)
  ))
})

test_that("addParameterSet aborts the whole batch on a clash and writes nothing", {
  project <- testProject()
  before <- names(project$definitions$parameterSets)
  expect_error(addParameterSet(project, c("newone", "global")))
  expect_identical(names(project$definitions$parameterSets), before)
})

test_that("removeParameterSet removes a vector of ids in one saveProject()", {
  project <- testProject()
  addParameterSet(project, c("a", "b"))
  removeParameterSet(project, c("a", "b"))
  expect_false(any(c("a", "b") %in% names(project$definitions$parameterSets)))
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_false(any(c("a", "b") %in% names(reloaded$definitions$parameterSets)))
})

test_that("removeParameterSet warns when still referenced by a scenario, removes anyway", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  # `global` is a `parameterSets` entry of every scenario in the fixture.
  expect_snapshot(removeParameterSet(project, "global"))
  expect_false("global" %in% names(project$definitions$parameterSets))
})

test_that("removeParameterSet warns when still referenced by an individual, removes anyway", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  # `indiv1_default` is a `parameterSets` entry of individual `indiv1`, so this
  # exercises the individual-holder branch of the still-referenced scan.
  expect_snapshot(removeParameterSet(project, "indiv1_default"))
  expect_false("indiv1_default" %in% .parameterSetIds(project))
})

# Print method ----

test_that("print.ParameterSet renders the entry count and a compact table", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$parameterSets[["global"]]))
})

test_that("print.ParameterSet renders an empty set", {
  project <- testProject()
  addParameterSet(project, "emptyset")
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$parameterSets[["emptyset"]]))
})

test_that("a classed ParameterSet still behaves as a list", {
  project <- testProject()
  set <- project$definitions$parameterSets[["global"]]
  expect_type(set, "list")
  expect_gt(length(set), 0L)
  expect_true(is.list(set[[1]]))
})

# initialConditions CRUD ----

test_that("addInitialConditions creates a set; removeInitialConditions drops it", {
  project <- testProject()
  addInitialConditions(project, "newset")
  expect_true("newset" %in% names(project$definitions$initialConditions))

  removeInitialConditions(project, "newset")
  expect_false("newset" %in% names(project$definitions$initialConditions))
})

test_that("addInitialConditions canonicalizes its id", {
  project <- testProject()
  expect_snapshot(addInitialConditions(project, "New Set"))
  expect_true("new_set" %in% names(project$definitions$initialConditions))
})

test_that("addInitialConditions aborts on a duplicate id", {
  project <- testProject()
  addInitialConditions(project, "dupset")
  expect_snapshot(error = TRUE, addInitialConditions(project, "dupset"))
})

test_that("addInitialConditions aborts on a duplicate id in the batch", {
  project <- testProject()
  expect_snapshot(error = TRUE, addInitialConditions(project, c("a", "a")))
})

test_that("addInitialConditions overwrite = TRUE replaces the set with an empty one", {
  project <- testProject()
  suppressMessages(
    addInitialConditionEntry(project, "dupset", "Organism|A", 1, "mg/l")
  )
  before <- length(project$definitions$initialConditions)
  addInitialConditions(project, "dupset", overwrite = TRUE)
  expect_length(project$definitions$initialConditions, before)
  expect_length(project$definitions$initialConditions$dupset, 0L)
})

test_that("addInitialConditionEntry creates the set on demand and appends", {
  project <- testProject()
  expect_snapshot(
    addInitialConditionEntry(project, "tempset", "Organism|A", 1.5, "mg/l")
  )
  expect_true("tempset" %in% names(project$definitions$initialConditions))
  expect_length(project$definitions$initialConditions$tempset, 1L)

  expect_no_message(
    addInitialConditionEntry(project, "tempset", "Organism|B", 2.5, "mg/l")
  )
  expect_length(project$definitions$initialConditions$tempset, 2L)
})

test_that("a vectorized addInitialConditionEntry equals three scalar adds", {
  project <- testProject()
  suppressMessages(
    addInitialConditionEntry(
      project,
      "vecset",
      path = c("Organism|A", "Organism|B", "Organism|C"),
      value = c(1, 2, 3),
      unit = c("mg/l", "mg/l", "µmol/l")
    )
  )

  scalar <- testProject()
  suppressMessages(
    addInitialConditionEntry(scalar, "vecset", "Organism|A", 1, "mg/l")
  )
  addInitialConditionEntry(scalar, "vecset", "Organism|B", 2, "mg/l")
  addInitialConditionEntry(scalar, "vecset", "Organism|C", 3, "µmol/l")

  expect_identical(
    unclass(project$definitions$initialConditions$vecset),
    unclass(scalar$definitions$initialConditions$vecset)
  )
})

test_that("addInitialConditionEntry aborts on an in-batch duplicate by default", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    suppressMessages(
      addInitialConditionEntry(
        project,
        "dset",
        path = c("Organism|A", "Organism|A"),
        value = c(1, 9),
        unit = c("mg/l", "mg/l")
      )
    )
  )
})

test_that("addInitialConditionEntry overwrite = TRUE last-write-wins", {
  project <- testProject()
  suppressMessages(
    addInitialConditionEntry(project, "dset", "Organism|A", 1, "mg/l")
  )
  suppressMessages(
    addInitialConditionEntry(
      project,
      "dset",
      "Organism|A",
      9,
      "mg/l",
      overwrite = TRUE
    )
  )
  expect_length(project$definitions$initialConditions$dset, 1L)
  expect_identical(project$definitions$initialConditions$dset[[1]]$value, 9)
})

test_that("addInitialConditionEntry aborts on mismatched vector lengths", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addInitialConditionEntry(
      project,
      "set",
      path = c("Organism|A", "Organism|B"),
      value = 1,
      unit = "mg/l"
    )
  )
})

test_that("addInitialConditionEntry aborts on a blank unit (units are mandatory)", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addInitialConditionEntry(project, "set", "Organism|A", 1.5, "")
  )
})

test_that("addInitialConditionEntry writes the set to disk once on save", {
  project <- testProject()
  dir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "initial-conditions"
  )
  suppressMessages(
    addInitialConditionEntry(project, "diskset", "Organism|A", 1.5, "mg/l")
  )
  saveProject(project)
  expect_true(file.exists(file.path(dir, "diskset.json")))
  reloaded <- loadProject(project$info$projectFilePath)
  expect_length(reloaded$definitions$initialConditions$diskset, 1L)
  expect_identical(
    reloaded$definitions$initialConditions$diskset[[1]]$path,
    "Organism|A"
  )
})

test_that("removeInitialConditionEntry auto-removes an emptied set", {
  project <- testProject()
  suppressMessages(
    addInitialConditionEntry(project, "tempset", "Organism|A", 1.5, "mg/l")
  )
  removeInitialConditionEntry(project, "tempset", "Organism|A")
  expect_false("tempset" %in% names(project$definitions$initialConditions))
})

test_that("removeInitialConditionEntry updates the on-disk set when entries remain", {
  project <- testProject()
  suppressMessages(
    addInitialConditionEntry(project, "tempset", "Organism|A", 1.5, "mg/l")
  )
  addInitialConditionEntry(project, "tempset", "Organism|B", 2.5, "mg/l")

  removeInitialConditionEntry(project, "tempset", "Organism|A")

  expect_length(project$definitions$initialConditions$tempset, 1L)
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_length(reloaded$definitions$initialConditions$tempset, 1L)
  expect_identical(
    reloaded$definitions$initialConditions$tempset[[1]]$path,
    "Organism|B"
  )
})

test_that("addInitialConditions adds N sets in one saveProject()", {
  project <- testProject()
  # The mixed-case ids are deliberate: they must land canonicalized,
  # and say so.
  expect_warning(
    addInitialConditions(project, c("setA", "setB")),
    "Canonicalized 2 ids"
  )
  expect_true(all(
    c("seta", "setb") %in% names(project$definitions$initialConditions)
  ))
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_true(all(
    c("seta", "setb") %in% names(reloaded$definitions$initialConditions)
  ))
})

test_that("removeInitialConditionEntry no-op on a missing entry warns", {
  project <- testProject()
  suppressMessages(
    addInitialConditionEntry(project, "mset", "Organism|A", 1.5, "mg/l")
  )
  .markValidated(project)
  expect_true(.isValidated(project))

  expect_warning(
    removeInitialConditionEntry(project, "mset", "Organism|Ghost"),
    "not found"
  )

  expect_length(project$definitions$initialConditions$mset, 1L)

  expect_true(.isValidated(project))
})

test_that("removeInitialConditions warns when still referenced by a scenario, removes anyway", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  addInitialConditions(project, "refset")
  setScenario(project, "testscenario", initialConditions = "refset")
  expect_snapshot(removeInitialConditions(project, "refset"))
  expect_false("refset" %in% names(project$definitions$initialConditions))
})

# Print method ----

test_that("print.InitialConditionSet renders the entry count and a compact table", {
  project <- testProject()
  suppressMessages(
    addInitialConditionEntry(
      project,
      "printset",
      path = c("Organism|A", "Organism|B"),
      value = c(1.5, 0.5),
      unit = c("mg/l", "µmol/l")
    )
  )
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$initialConditions[["printset"]]))
})

test_that("print.InitialConditionSet renders a unit-less entry", {
  # A hand-edited definition file can carry a record with no unit; the print method
  # must still render it (blank-unit branch). Build the set directly since the
  # authoring API requires a unit.
  set <- .asInitialConditionSet(list(
    list(path = "Organism|A", value = 1.5, unit = NULL)
  ))
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(set))
})

test_that("print.InitialConditionSet renders an empty set", {
  project <- testProject()
  addInitialConditions(project, "emptyset")
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$initialConditions[["emptyset"]]))
})

# readInitialConditionsFromXLS ----

test_that("`readInitialConditionsFromXLS()` reads a valid sheet and builds molecule paths", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  initialValues <- readInitialConditionsFromXLS(
    filePath = initialConditionsXLSpath,
    sheets = "ValidSheet"
  )

  expect_identical(.validateParametersStructure(initialValues), initialValues)
  expect_setequal(
    initialValues$paths,
    c("Organism|Liver|A", "Organism|Liver|B")
  )
})

test_that("`readInitialConditionsFromXLS()` returns the values and units of present molecules", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  initialValues <- readInitialConditionsFromXLS(
    filePath = initialConditionsXLSpath,
    sheets = "ValidSheet"
  )

  idxA <- which(initialValues$paths == "Organism|Liver|A")
  idxB <- which(initialValues$paths == "Organism|Liver|B")
  expect_equal(initialValues$values[[idxA]], 0.5)
  expect_equal(initialValues$values[[idxB]], 1.0)
  expect_equal(initialValues$units[[idxA]], "µmol")
  expect_equal(initialValues$units[[idxB]], "µmol")
})

test_that("`readInitialConditionsFromXLS()` ignores rows where 'Is Present' is FALSE but keeps NA", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  initialValues <- readInitialConditionsFromXLS(
    filePath = initialConditionsXLSpath,
    sheets = "ValidSheet"
  )

  expect_false("Organism|Kidney|A" %in% initialValues$paths)
  expect_true("Organism|Liver|B" %in% initialValues$paths)
})

test_that("`readInitialConditionsFromXLS()` uses the first sheet when no sheet is provided", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  initialValues <- readInitialConditionsFromXLS(
    filePath = initialConditionsXLSpath
  )

  expect_setequal(
    initialValues$paths,
    c("Organism|Liver|A", "Organism|Liver|B")
  )
})

test_that("`readInitialConditionsFromXLS()` warns and overwrites a path repeated across sheets", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  expect_snapshot(
    initialValues <- readInitialConditionsFromXLS(
      filePath = initialConditionsXLSpath,
      sheets = c("ValidSheet", "SecondSheet")
    )
  )

  idxA <- which(initialValues$paths == "Organism|Liver|A")
  expect_equal(initialValues$values[[idxA]], 2.5)
  expect_length(idxA, 1)
})

test_that("`readInitialConditionsFromXLS()` returns empty structure when all molecules are absent", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  initialValues <- readInitialConditionsFromXLS(
    filePath = initialConditionsXLSpath,
    sheets = "AllAbsent"
  )

  expect_identical(.validateParametersStructure(initialValues), initialValues)
  expect_length(initialValues$paths, 0)
  expect_length(initialValues$values, 0)
  expect_length(initialValues$units, 0)
})

test_that("`readInitialConditionsFromXLS()` errors when units are missing for a present molecule", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  expect_snapshot(
    error = TRUE,
    readInitialConditionsFromXLS(
      filePath = initialConditionsXLSpath,
      sheets = "MissingUnits"
    )
  )
})

test_that("`readInitialConditionsFromXLS()` errors when a value is missing for a present molecule", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  expect_snapshot(
    error = TRUE,
    readInitialConditionsFromXLS(
      filePath = initialConditionsXLSpath,
      sheets = "MissingValue"
    )
  )
})

test_that("`readInitialConditionsFromXLS()` errors on a non-logical 'Is Present' value", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  expect_snapshot(
    error = TRUE,
    readInitialConditionsFromXLS(
      filePath = initialConditionsXLSpath,
      sheets = "BadIsPresent"
    )
  )
})

test_that("`readInitialConditionsFromXLS()` accepts numeric 0/1 for 'Is Present'", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  initialValues <- readInitialConditionsFromXLS(
    filePath = initialConditionsXLSpath,
    sheets = "NumericIsPresent"
  )

  expect_setequal(initialValues$paths, "Organism|Liver|A")
  expect_equal(initialValues$values[[1]], 0.5)
})

test_that("`readInitialConditionsFromXLS()` warns and keeps the last value for a duplicate path", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  expect_snapshot(
    initialValues <- readInitialConditionsFromXLS(
      filePath = initialConditionsXLSpath,
      sheets = "DuplicatePath"
    )
  )

  expect_setequal(initialValues$paths, "Organism|Liver|A")
  expect_equal(initialValues$values[[1]], 2.5)
})

test_that("`readInitialConditionsFromXLS()` errors when a present row has a blank container path", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  expect_snapshot(
    error = TRUE,
    readInitialConditionsFromXLS(
      filePath = initialConditionsXLSpath,
      sheets = "BlankPath"
    )
  )
})

test_that("`readInitialConditionsFromXLS()` errors when a sheet has the wrong structure", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  expect_snapshot(
    error = TRUE,
    readInitialConditionsFromXLS(
      filePath = initialConditionsXLSpath,
      sheets = "InvalidSheet"
    )
  )
})

test_that("`readInitialConditionsFromXLS()` validates its arguments", {
  initialConditionsXLSpath <- getTestDataFilePath("InitialConditions.xlsx")
  expect_error(
    readInitialConditionsFromXLS(filePath = 123),
    regexp = 'argument "filePath" is of type <numeric>, but expected <character>!',
    fixed = TRUE
  )
  expect_error(
    readInitialConditionsFromXLS(
      filePath = initialConditionsXLSpath,
      sheets = 123
    ),
    regexp = 'argument "sheets" is of type <numeric>, but expected <character>!',
    fixed = TRUE
  )
})

# isTableFormulasEqual ----

# `isTableFormulasEqual()` only reads `$allPoints` and each point's `$x`/`$y`.
# A real `TableFormula` requires a live PK-Sim/.NET object (no exported
# constructor), so we exercise the comparison with lightweight stubs that mirror
# that interface, keeping the test self-contained.
test_that("isTableFormulasEqual compares every point, not just the first", {
  tableFormula <- function(...) {
    list(allPoints = lapply(list(...), \(p) list(x = p[[1]], y = p[[2]])))
  }

  f1 <- tableFormula(c(0, 1), c(10, 2), c(30, 3))
  # Differs from f1 only in the last point; the old loop returned after point 1
  # and wrongly reported these as equal.
  fLateDiff <- tableFormula(c(0, 1), c(10, 2), c(30, 99))

  expect_false(isTableFormulasEqual(f1, fLateDiff))
  expect_true(isTableFormulasEqual(f1, f1))

  # Two empty table formulas are equal (old code fell through and returned NULL).
  expect_true(isTableFormulasEqual(tableFormula(), tableFormula()))

  # Differing lengths are never equal.
  expect_false(isTableFormulasEqual(f1, tableFormula(c(0, 1))))
})

# setParameterValuesByPathWithCondition ----

# The length guard fires before any ospsuite/simulation call, so it can be
# exercised without a live Simulation (passing `simulation = NULL` is safe: the
# abort happens first).
test_that("setParameterValuesByPathWithCondition aborts on a values length mismatch", {
  expect_snapshot(
    error = TRUE,
    setParameterValuesByPathWithCondition(
      parameterPaths = c("Organism|Liver|Volume", "Organism|Volume"),
      values = c(1, 2, 3),
      simulation = NULL
    )
  )
})

test_that("setParameterValuesByPathWithCondition aborts on a units length mismatch", {
  expect_snapshot(
    error = TRUE,
    setParameterValuesByPathWithCondition(
      parameterPaths = c("Organism|Liver|Volume", "Organism|Volume"),
      values = c(1, 2),
      simulation = NULL,
      units = c("l", "l", "l")
    )
  )
})

# .splitParameterPathIntoContainerAndName ----

test_that(".splitParameterPathIntoContainerAndName splits a multi-segment path", {
  split <- .splitParameterPathIntoContainerAndName(
    "Organism|Liver|Volume"
  )
  expect_identical(split$containerPath, "Organism|Liver")
  expect_identical(split$parameterName, "Volume")
})

test_that(".splitParameterPathIntoContainerAndName aborts on a separator-less path", {
  expect_snapshot(
    error = TRUE,
    .splitParameterPathIntoContainerAndName("Volume")
  )
})

test_that("a parameter-set entry uses the addParameterEntry() argument names", {
  project <- testProject()
  addParameterEntry(
    project,
    "renal",
    containerPath = "Organism|Kidney",
    parameterName = "GFR",
    value = 90,
    units = "ml/min"
  )

  expect_named(
    project$definitions$parameterSets[["renal"]][[1]],
    setdiff(names(formals(addParameterEntry)), c("project", "id", "overwrite"))
  )
})

test_that("an initial-condition entry uses the addInitialConditionEntry() argument names", {
  project <- testProject()
  addInitialConditionEntry(
    project,
    "plasma_start",
    path = "Organism|PeripheralVenousBlood|Aciclovir|Plasma",
    value = 0,
    unit = "µmol/l"
  )

  expect_named(
    project$definitions$initialConditions[["plasma_start"]][[1]],
    setdiff(
      names(formals(addInitialConditionEntry)),
      c("project", "id", "overwrite")
    )
  )
})
