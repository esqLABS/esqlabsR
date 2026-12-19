test_that("validationResult class works correctly", {
  result <- validationResult$new()

  expect_true(result$isValid())
  expect_false(result$hasCriticalErrors())

  result$addCriticalError("Test", "Test error")
  expect_false(result$isValid())
  expect_true(result$hasCriticalErrors())

  result$addWarning("Test", "Test warning")
  expect_equal(length(result$warnings), 1)

  summary <- result$getSummary()
  expect_named(
    summary,
    c("has_critical_errors", "critical_error_count", "warning_count")
  )
  expect_equal(summary$critical_error_count, 1)
  expect_equal(summary$warning_count, 1)
})

test_that("validationResult exposes no dead `data` surface", {
  result <- validationResult$new()

  # `data`/`set_data()`/`has_data` were removed (#1066): in the JSON-primary
  # model the parsed Project is the validated payload, nothing populates a
  # separate one.
  expect_null(result$data)
  expect_null(result$set_data)
  expect_false("has_data" %in% names(result$getSummary()))
})

test_that("isAnyCriticalErrors detects errors in validation results", {
  result_with_error <- validationResult$new()
  result_with_error$addCriticalError("Test", "Error message")

  result_no_error <- validationResult$new()

  validationResults <- list(
    file1 = result_no_error,
    file2 = result_with_error
  )

  expect_true(isAnyCriticalErrors(validationResults))
})

test_that("isAnyCriticalErrors returns FALSE when no errors", {
  result1 <- validationResult$new()
  result2 <- validationResult$new()

  validationResults <- list(
    file1 = result1,
    file2 = result2
  )

  expect_false(isAnyCriticalErrors(validationResults))
})

test_that("isAnyCriticalErrors handles non-validationResult objects", {
  result_with_error <- validationResult$new()
  result_with_error$addCriticalError("Test", "Error message")

  validationResults <- list(
    file1 = result_with_error,
    file2 = "not a validation result",
    file3 = NULL
  )

  expect_true(isAnyCriticalErrors(validationResults))
})

test_that("validationSummary correctly counts errors and warnings", {
  result1 <- validationResult$new()
  result1$addCriticalError("Test", "Error 1")
  result1$addCriticalError("Test", "Error 2")
  result1$addWarning("Test", "Warning 1")

  result2 <- validationResult$new()
  result2$addWarning("Test", "Warning 2")

  validationResults <- list(
    scenarios = result1,
    plots = result2
  )
  class(validationResults) <- c("ValidationResults", class(validationResults))

  summary <- validationSummary(validationResults)

  expect_named(
    summary,
    c(
      "total_critical_errors",
      "total_warnings",
      "sections_with_errors",
      "sections_with_warnings"
    )
  )
  expect_equal(summary$total_critical_errors, 2)
  expect_equal(summary$total_warnings, 2)
  expect_setequal(summary$sections_with_errors, "scenarios")
  expect_setequal(summary$sections_with_warnings, c("scenarios", "plots"))
})

test_that("validationSummary handles empty validation results", {
  validationResults <- list()
  class(validationResults) <- c("ValidationResults", class(validationResults))

  summary <- validationSummary(validationResults)

  expect_equal(summary$total_critical_errors, 0)
  expect_equal(summary$total_warnings, 0)
  expect_equal(summary$sections_with_errors, character())
  expect_equal(summary$sections_with_warnings, character())
})

test_that("validationResult getFormattedMessages works correctly", {
  result <- validationResult$new()
  result$addCriticalError("Structure", "Missing required field")
  result$addWarning("Data", "Value out of range")

  formatted <- result$getFormattedMessages()

  expect_true(is.list(formatted))
  expect_true("critical" %in% names(formatted))
  expect_true("warnings" %in% names(formatted))
  expect_equal(length(formatted$critical), 1)
  expect_equal(length(formatted$warnings), 1)
  expect_true(grepl("Structure", formatted$critical[[1]]))
  expect_true(grepl("Data", formatted$warnings[[1]]))
})

test_that("validationResult addCriticalError with details works", {
  result <- validationResult$new()
  result$addCriticalError(
    "Structure",
    "Missing field",
    details = list(sheet = "Sheet1", row = 5)
  )

  expect_equal(length(result$critical_errors), 1)
  expect_equal(result$critical_errors[[1]]$details$sheet, "Sheet1")
  expect_equal(result$critical_errors[[1]]$details$row, 5)
})

test_that("validationResult addWarning with details works", {
  result <- validationResult$new()
  result$addWarning(
    "Data",
    "Value warning",
    details = list(column = "Age", value = -5)
  )

  expect_equal(length(result$warnings), 1)
  expect_equal(result$warnings[[1]]$details$column, "Age")
  expect_equal(result$warnings[[1]]$details$value, -5)
})

# Project (JSON) validator: validateProject() ----

# Lightweight Project factory for adapter unit tests. Creates an empty
# in-memory Project and overrides specific fields so each test can target
# one adapter without dragging the whole fixture in. `.fakeProject()` lives
# in tests/testthat/helpers.R so several test files can share it.

test_that("validateProject() rejects non-Project inputs", {
  expect_snapshot(error = TRUE, validateProject("not a project"))
})

test_that("validateProject() returns sections in canonical order", {
  project <- .fakeProject()
  results <- validateProject(project)

  expect_s3_class(results, "ValidationResults")
  expect_named(
    results,
    c(names(.validationAdapters), "crossReferences")
  )
})

test_that("validateProject() flips the validation flag when clean", {
  project <- testProject()
  expect_false(.isValidated(project))

  results <- validateProject(project)

  expect_false(isAnyCriticalErrors(results))
  expect_true(.isValidated(project))
})

test_that("validateProject() leaves the validation flag FALSE on errors", {
  project <- .fakeProject(
    scenarios = list(Bad = Scenario(id = "Bad"))
  )

  results <- validateProject(project)

  expect_true(isAnyCriticalErrors(results))
  expect_false(.isValidated(project))
})

test_that(".markValidated and .markModified flip the flag", {
  project <- .fakeProject()
  expect_false(.isValidated(project))

  .markValidated(project)
  expect_true(.isValidated(project))

  .markModified(project)
  expect_false(.isValidated(project))
})

# Section adapter: outputPaths ----

test_that(".validateOutputPaths warns on empty section", {
  result <- .validateOutputPaths(list())
  expect_length(result$warnings, 1)
  expect_length(result$critical_errors, 0)
})

test_that(".validateOutputPaths flags duplicate ids and empty values", {
  paths <- c(a = "X|y", a = "X|y", b = "")
  result <- .validateOutputPaths(paths)
  expect_gte(length(result$critical_errors), 2)
})

test_that(".validateOutputPaths warns when ids collide on a path", {
  paths <- c(a = "X|y", b = "X|y")
  result <- .validateOutputPaths(paths)
  expect_length(result$critical_errors, 0)
  expect_length(result$warnings, 1)
})

# Section adapter: scenarios ----

test_that(".validateScenarios flags missing modelFile and bad simulationType", {
  sc <- Scenario(id = "s1")
  sc$modelFile <- ""
  result <- .validateScenarios(list(s1 = sc))
  expect_gte(length(result$critical_errors), 1)
})

test_that(".validateScenarios flags Population scenario without population", {
  sc <- Scenario(id = "s1")
  sc$modelFile <- "model.pkml"
  sc$simulationType <- "Population"
  sc$population <- ""
  result <- .validateScenarios(list(s1 = sc))
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "has no population", all = FALSE)
})

test_that(".validateScenarios flags an unsound solverSettings block", {
  # Both authoring doors reject one, so this catches a hand-edited definition
  # file: the solver would otherwise take a truncated value in silence.
  sc <- Scenario(id = "s1", modelFile = "model.pkml")
  sc$solverSettings <- list(reltol = 1e-6, mxStep = 1.5)
  result <- .validateScenarios(list(s1 = sc))
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  # Pinned so an unrelated extra error cannot pass the matches below.
  expect_length(msgs, 2L)
  expect_match(msgs, "unknown setting 'reltol'", all = FALSE)
  expect_match(msgs, "mxStep must be a single whole number", all = FALSE)
  expect_match(msgs, "Scenario 's1'", all = TRUE)
})

test_that(".validateScenarios passes a sound solverSettings block", {
  sc <- Scenario(id = "s1", modelFile = "model.pkml")
  sc$solverSettings <- list(relTol = 1e-6, checkForNegativeValues = FALSE)
  expect_length(.validateScenarios(list(s1 = sc))$critical_errors, 0L)
})

test_that(".validateScenarios warns when modelFile does not exist on disk", {
  sc <- Scenario(
    id = "s1",
    modelFile = "missing.pkml",
    simulationType = "Individual"
  )
  result <- .validateScenarios(
    list(s1 = sc),
    simulationsFolder = withr::local_tempdir()
  )
  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_match(msgs, "missing\\.pkml", all = FALSE)
})

test_that(".validateScenarios passes when modelFile exists on disk", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "model.pkml"))
  sc <- Scenario(
    id = "s1",
    modelFile = "model.pkml",
    simulationType = "Individual"
  )
  result <- .validateScenarios(
    list(s1 = sc),
    simulationsFolder = dir
  )
  file_not_found_warns <- Filter(
    \(w) w$category == "File Not Found",
    result$warnings
  )
  expect_length(file_not_found_warns, 0)
})

test_that(".validateScenarios flags a modelFile that escapes the simulations folder", {
  # `validateProject()` must agree with the run-time containment check rather
  # than give false assurance: an escaping relative `modelFile` is a critical
  # error here, not a silent pass.
  sc <- Scenario(
    id = "s1",
    modelFile = "../../../../etc/passwd",
    simulationType = "Individual"
  )
  result <- .validateScenarios(
    list(s1 = sc),
    simulationsFolder = withr::local_tempdir()
  )
  containment <- Filter(
    \(e) e$category == "Path Containment",
    result$critical_errors
  )
  expect_length(containment, 1)
})

# A population read from a csv file used to be the one scenario input nothing
# validated: the report showed 0 critical errors and the scenario then died at
# run time on a backend exception (#1213).
test_that(".validateScenarios warns when a scenario's population csv is absent", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "model.pkml"))
  sc <- Scenario(
    id = "s1",
    modelFile = "model.pkml",
    simulationType = "Population",
    population = "testpopulation"
  )
  sc$readPopulationFromCSV <- TRUE

  result <- .validateScenarios(
    list(s1 = sc),
    simulationsFolder = dir,
    populationsFolder = withr::local_tempdir(),
    # A demographics-spec entry: the scenario's own flag is what makes it a csv
    # read, which is the shape every imported legacy project has.
    populations = list(testpopulation = list(species = "Human"))
  )

  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_match(msgs, "testpopulation\\.csv", all = FALSE)
})

test_that(".validateScenarios passes when the population csv is on disk", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "model.pkml"))
  populations <- withr::local_tempdir()
  # Mixed case, as an author spells it, against the canonical lowercase id.
  file.create(file.path(populations, "TestPopulation.csv"))
  sc <- Scenario(
    id = "s1",
    modelFile = "model.pkml",
    simulationType = "Population",
    population = "testpopulation"
  )
  sc$readPopulationFromCSV <- TRUE

  result <- .validateScenarios(
    list(s1 = sc),
    simulationsFolder = dir,
    populationsFolder = populations,
    populations = list(testpopulation = list(species = "Human"))
  )

  expect_length(
    Filter(\(w) w$category == "File Not Found", result$warnings),
    0
  )
})

test_that(".validateScenarios checks the file a csv population entry names", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "model.pkml"))
  sc <- Scenario(
    id = "s1",
    modelFile = "model.pkml",
    simulationType = "Population",
    population = "frozen"
  )

  # No scenario flag: the entry's own `type` is what makes this a csv read, and
  # the file it names is the one checked (not a derived `<id>.csv`).
  result <- .validateScenarios(
    list(s1 = sc),
    simulationsFolder = dir,
    populationsFolder = withr::local_tempdir(),
    populations = list(frozen = list(type = "csv", file = "frozen.csv"))
  )

  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_match(msgs, "frozen\\.csv", all = FALSE)
})

test_that(".validateIndividuals warns on empty section", {
  result <- .validateIndividuals(list())
  expect_length(result$warnings, 1)
  expect_length(result$critical_errors, 0)
})

test_that(".validateIndividuals catches a missing required field", {
  individuals <- list(
    Bad = list()
  )
  result <- .validateIndividuals(individuals)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "species", all = FALSE)
})

test_that(".validateIndividuals does not flag an absent gender", {
  # An animal individual whose only valid PK-Sim gender is UNKNOWN carries no
  # gender field; that is not a critical error.
  individuals <- list(
    Dog = list(species = "Dog", weight = 10)
  )
  result <- .validateIndividuals(individuals)
  expect_length(result$critical_errors, 0)
})

test_that(".validateIndividuals flags a present but invalid gender", {
  # A hand-authored JSON file can carry any string; an invalid token must be
  # caught here rather than deferring to an opaque PK-Sim error at run time.
  individuals <- list(
    Bad = list(species = "Human", gender = "banana"),
    Blank = list(species = "Human", gender = "")
  )
  result <- .validateIndividuals(individuals)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_length(result$critical_errors, 2)
  expect_match(msgs, "gender", all = TRUE)
})

# Section adapter: populations ----

test_that(".validatePopulations warns on inverted ranges", {
  populations <- list(
    P1 = list(
      species = "Human",
      ageMin = 60,
      ageMax = 30
    )
  )
  result <- .validatePopulations(populations)
  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_match(msgs, "ageMin > ageMax", all = FALSE)
})

# Section adapter: parameter sets ----

# Fixtures here are built through the public mutators so the validator is
# exercised against the array-of-records shape the parser and mutators
# actually produce, never a hand-rolled legacy `paths`/`values` shape.

test_that(".validateParameterSets flags empty paths in a real set", {
  # Real parsed shape: list of {containerPath, parameterName, value, units}.
  # The validator takes the section list directly, so feed it a bad section
  # without putting it on a project (the section accessor is read-only).
  parameterSets <- list(
    global = list(
      list(containerPath = "", parameterName = "", value = 1, units = NULL)
    )
  )
  result <- .validateParameterSets(parameterSets, "parameterSets")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty parameter paths", all = FALSE)
})

test_that(".validateParameterSets flags empty containerPath with valid parameterName", {
  parameterSets <- list(
    global = list(
      list(containerPath = "", parameterName = "BMI", value = 1, units = NULL)
    )
  )
  result <- .validateParameterSets(parameterSets, "parameterSets")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty parameter paths", all = FALSE)
})

test_that(".validateParameterSets flags non-numeric values in a real set", {
  parameterSets <- list(
    global = list(
      list(
        containerPath = "A",
        parameterName = "p",
        value = "abc",
        units = NULL
      )
    )
  )
  result <- .validateParameterSets(parameterSets, "parameterSets")
  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_match(msgs, "non-numeric value", all = FALSE)
})

test_that(".validateParameterSets flags a bad set in the unified section", {
  # The three former parameter-set kinds (model / individual / application)
  # now live in one `parameterSets` map; one bad set anywhere is flagged.
  badEntry <- list(
    list(
      containerPath = "Organism",
      parameterName = "",
      value = 1,
      units = NULL
    )
  )
  parameterSets <- list(
    global = badEntry,
    indiv1_default = badEntry,
    aciclovir_iv_250mg_default = badEntry
  )
  result <- .validateParameterSets(parameterSets, "parameterSets")
  expect_gte(length(result$critical_errors), 1)
})

test_that(".validateParameterSets reports a non-scalar path field rather than aborting", {
  # A hand-edited `"containerPath": []` or `"parameterName": ["p", "q"]` is
  # exactly the input this section polices, so it has to be reported, not abort
  # the run.
  parameterSets <- list(
    global = list(
      list(containerPath = list(), parameterName = "p", value = 1),
      list(containerPath = "Organism", parameterName = c("p", "q"), value = 2)
    )
  )
  result <- .validateParameterSets(parameterSets, "parameterSets")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty parameter paths", all = FALSE)
})

test_that(".validateParameterSets reports a bare-string entry rather than aborting", {
  # `"parameterSets": {"global": ["Organism|Liver|Volume"]}` parses to entries
  # that are strings, not records, so they carry no field to read.
  parameterSets <- list(global = list("Organism|Liver|Volume"))
  result <- .validateParameterSets(parameterSets, "parameterSets")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty parameter paths", all = FALSE)
})

test_that(".validateParameterSets does not read path-less entries as duplicates", {
  parameterSets <- list(
    global = list(list(value = 1), list(value = 2))
  )
  result <- .validateParameterSets(parameterSets, "parameterSets")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty parameter paths", all = FALSE)
  # The missing paths are already reported above; calling them duplicates of
  # each other adds a second finding pointing at a path that does not exist.
  expect_length(result$warnings, 0)
})

test_that(".validateParameterSets reports a JSON null path, not the text \"NULL\"", {
  # `[null]` is a one-element array holding nothing, so it survives a length
  # check; `as.character()` then renders it as the string "NULL", which is
  # neither `NA` nor blank and would sail past the missing-path check, leaving
  # the bogus path "NULL|Dose" to flow onward. Parsed the way the definitions
  # tree is read rather than hand-built, so the shape under test is the real one.
  set <- jsonlite::fromJSON(
    '[{"containerPath": [null], "parameterName": "Dose", "value": 1}]',
    simplifyVector = FALSE
  )
  result <- .validateParameterSets(list(global = set), "parameterSets")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty parameter paths", all = FALSE)
})

test_that(".validateParameterSets reports every non-string path shape", {
  # Only a single string is a usable path. Each of these is one set of its own,
  # so all of them have to be reported, not just the first.
  sets <- jsonlite::fromJSON(
    '{
      "nullInArray": [{"containerPath": [null], "parameterName": "Dose"}],
      "boolean": [{"containerPath": true, "parameterName": "Dose"}],
      "number": [{"containerPath": 42, "parameterName": "Dose"}],
      "object": [{"containerPath": {"a": {"b": 1}}, "parameterName": "Dose"}],
      "stringInArray": [{"containerPath": ["Organism"], "parameterName": "Dose"}]
    }',
    simplifyVector = FALSE
  )
  result <- .validateParameterSets(sets, "parameterSets")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_length(grep("empty parameter paths", msgs), length(sets))
})

test_that("validateProject() flags an invalid parameter set in the real shape", {
  # A bad section needs to be on the project for whole-project validation; an
  # in-memory `.fakeProject()` takes the section without write validation (the
  # section accessor is read-only and a loaded project would validate on write).
  project <- .fakeProject(
    parameterSets = list(
      global = list(
        list(
          containerPath = "",
          parameterName = "",
          value = "abc",
          units = NULL
        )
      )
    )
  )
  results <- suppressWarnings(validateProject(project))
  expect_true(isAnyCriticalErrors(results))
})

# Section adapter: initial conditions ----

test_that(".validateInitialConditions warns on an empty section", {
  result <- .validateInitialConditions(list(), "initialConditions")
  expect_s3_class(result, "validationResult")
  expect_length(result$critical_errors, 0)
  expect_length(result$warnings, 1)
})

test_that(".validateInitialConditions flags an empty molecule path", {
  initialConditions <- list(
    presysset = list(list(path = "", value = 1, unit = "µmol"))
  )
  result <- .validateInitialConditions(initialConditions, "initialConditions")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty molecule paths", all = FALSE)
})

test_that(".validateInitialConditions flags a missing unit", {
  # A blank unit is critical, not cosmetic: `setQuantityValuesByPath()` rejects
  # it, so the set is unusable at run time.
  initialConditions <- list(
    presysset = list(list(path = "Organism|A|Drug", value = 1, unit = NULL))
  )
  result <- .validateInitialConditions(initialConditions, "initialConditions")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "without a unit", all = FALSE)
})

test_that(".validateInitialConditions warns on a non-numeric value", {
  initialConditions <- list(
    presysset = list(list(
      path = "Organism|A|Drug",
      value = "abc",
      unit = "µmol"
    ))
  )
  result <- .validateInitialConditions(initialConditions, "initialConditions")
  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_match(msgs, "non-numeric value", all = FALSE)
})

test_that(".validateInitialConditions warns on a duplicated molecule path", {
  initialConditions <- list(
    presysset = list(
      list(path = "Organism|A|Drug", value = 1, unit = "µmol"),
      list(path = "Organism|A|Drug", value = 2, unit = "µmol")
    )
  )
  result <- .validateInitialConditions(initialConditions, "initialConditions")
  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_match(msgs, "Duplicate molecule paths", all = FALSE)
})

test_that(".validateInitialConditions passes a well-formed set", {
  initialConditions <- list(
    presysset = list(list(path = "Organism|A|Drug", value = 1, unit = "µmol"))
  )
  result <- .validateInitialConditions(initialConditions, "initialConditions")
  expect_length(result$critical_errors, 0)
  expect_length(result$warnings, 0)
})

test_that(".validateInitialConditions reports a non-scalar unit rather than aborting", {
  # A hand-edited `"unit": []` or `"unit": ["mg", "g"]` is exactly the input
  # this section polices, so it has to be reported, not abort the run.
  initialConditions <- list(
    presysset = list(
      list(path = "Organism|A|Drug", value = 1, unit = list()),
      list(path = "Organism|B|Drug", value = 2, unit = c("mg", "g"))
    )
  )
  result <- .validateInitialConditions(initialConditions, "initialConditions")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "without a unit", all = FALSE)
})

test_that(".validateInitialConditions reports a bare-string entry rather than aborting", {
  # `"initialConditions": ["Organism|Liver|Aciclovir"]` parses to entries that
  # are strings, not records, so they carry no field to read.
  initialConditions <- list(presysset = list("Organism|Liver|Aciclovir"))
  result <- .validateInitialConditions(initialConditions, "initialConditions")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty molecule paths", all = FALSE)
})

test_that(".validateInitialConditions reports a JSON null path, not the text \"NULL\"", {
  # The same field read backs both sections, so `"path": [null]` reading as the
  # string "NULL" hides a broken initial-condition set the same way.
  set <- jsonlite::fromJSON(
    '[{"path": [null], "value": 1, "unit": "µmol"}]',
    simplifyVector = FALSE
  )
  result <- .validateInitialConditions(
    list(presysset = set),
    "initialConditions"
  )
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty molecule paths", all = FALSE)
})

test_that(".validateInitialConditions does not read path-less entries as duplicates", {
  initialConditions <- list(
    presysset = list(
      list(value = 1, unit = "µmol"),
      list(value = 2, unit = "µmol")
    )
  )
  result <- .validateInitialConditions(initialConditions, "initialConditions")
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "empty molecule paths", all = FALSE)
  # The missing paths are already reported above; calling them duplicates of
  # each other adds a second finding pointing at a path that does not exist.
  expect_length(result$warnings, 0)
})

test_that("validateProject() flags an invalid initial-condition set", {
  # The section reached `validateProject()` unchecked until it had an adapter;
  # this is the whole-project path the hand-edited and Excel-imported cases
  # arrive through.
  project <- .fakeProject(
    initialConditions = list(
      presysset = .asInitialConditionSet(
        list(list(path = "", value = 1, unit = ""))
      )
    )
  )
  results <- suppressWarnings(validateProject(project))
  expect_true(isAnyCriticalErrors(results))
  expect_true("initialConditions" %in% names(results))
})

# Section adapter: applications ----

test_that(".validateApplications warns on empty section but emits no critical errors", {
  result <- .validateApplications(list())
  expect_s3_class(result, "validationResult")
  expect_length(result$critical_errors, 0)
  expect_length(result$warnings, 1)
})

# Section adapter: observedDataSources ----

test_that(".validateObservedData flags unknown type and missing required fields", {
  observedData <- list(
    list(type = "weird", file = "x"),
    list(type = "excel"),
    list()
  )
  result <- .validateObservedData(observedData, NULL)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  # Each message starts a sentence in the validation report with the source.
  expect_snapshot(msgs)
})

test_that(".validateObservedData warns on missing files when dataFolder set", {
  tmp <- withr::local_tempdir()
  observedData <- list(
    list(type = "pkml", file = "missing.pkml")
  )
  result <- .validateObservedData(observedData, tmp)
  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_match(msgs, "non-existent file", all = FALSE)
})

# The two observed-data validators, the project-validator adapter
# (.validateObservedData) and the load/add-time guard (.validateObservedDataEntry),
# share one required-field spec. An Excel source's `sheets` is optional: left
# out or empty, every sheet of the workbook loads (#1371).

test_that("both observed-data validators accept an excel entry with missing, empty or listed sheets", {
  base <- list(type = "excel", file = "x.xlsx", importerConfiguration = "c.xml")
  entries <- list(
    missing = base,
    empty = c(base, list(sheets = list())),
    listed = c(base, list(sheets = list("Sheet1")))
  )
  for (case in names(entries)) {
    result <- .validateObservedData(list(entries[[case]]), NULL)
    expect_length(result$critical_errors, 0)
    expect_true(.validateObservedDataEntry(entries[[case]], 1L), label = case)
  }
})

# Section adapter: plots ----

test_that(".validatePlots warns when project has no plots sections", {
  result <- .validatePlots(NULL)
  expect_length(result$warnings, 1)
  expect_length(result$critical_errors, 0)
})

# dataCombined entry-shape validation moved to the `dataCombined` adapter
# (`.validateDataCombined()`); its tests live in test-data-combined.R. The
# `plots` adapter now only validates the plot list and plot grids.

test_that(".validatePlots flags duplicate plot ids and unknown dataCombined", {
  dataCombined <- list(
    DC1 = list(simulated = list(list(label = "L1", scenario = "S1")))
  )
  # Two entries deliberately sharing the same id (a hand-edit could file
  # both under one key only by colliding; here two list slots carry the same
  # inner id) to exercise the duplicate-id check.
  plotConfig <- list(
    a = list(id = "p1", dataCombined = "dc1", plotType = "individual"),
    b = list(
      id = "p1",
      dataCombined = "Unknown",
      plotType = "individual"
    )
  )
  result <- .validatePlots(dataCombined, plotConfig, list())
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "Duplicate id", all = FALSE)
  expect_match(
    msgs,
    "Plot 'b' draws from a DataCombined the project does not define: Unknown",
    fixed = TRUE,
    all = FALSE
  )
})

test_that(".validatePlots warns on plotType-irrelevant fields (non-blocking)", {
  dataCombined <- list(
    DC1 = list(
      simulated = list(list(label = "L1", scenario = "S1", path = "P"))
    )
  )
  # An individual plot carrying population-only `quantiles`, and a population
  # plot carrying observedVsSimulated-only `foldDistance`. Both misuses should
  # produce a warning, not a critical error (the plot still renders).
  plotConfig <- list(
    a = list(
      id = "p_ind",
      dataCombined = "DC1",
      plotType = "individual",
      quantiles = "0.05, 0.5, 0.95"
    ),
    b = list(
      id = "p_pop",
      dataCombined = "DC1",
      plotType = "population",
      foldDistance = "2"
    )
  )
  result <- .validatePlots(dataCombined, plotConfig, list())

  expect_length(result$critical_errors, 0)
  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_snapshot(cat(sort(msgs), sep = "\n"))
})

test_that(".validatePlots does not warn when the field matches its plotType", {
  dataCombined <- list(
    DC1 = list(
      simulated = list(list(label = "L1", scenario = "S1", path = "P"))
    )
  )
  # `quantiles`/`aggregation`/`nsd` on a population plot and `foldDistance` on
  # an observedVsSimulated plot are all legitimate: no irrelevant-field warning.
  plotConfig <- list(
    a = list(
      id = "p_pop",
      dataCombined = "DC1",
      plotType = "population",
      quantiles = "0.05, 0.5, 0.95",
      aggregation = "quantiles",
      nsd = "2"
    ),
    b = list(
      id = "p_ovs",
      dataCombined = "DC1",
      plotType = "observedVsSimulated",
      foldDistance = "2"
    )
  )
  result <- .validatePlots(dataCombined, plotConfig, list())

  expect_length(result$critical_errors, 0)
  irrelevant <- Filter(
    \(w) grepl("only applies to plotType", w$message),
    result$warnings
  )
  expect_length(irrelevant, 0)
})

# Cross-references ----

test_that(".validateCrossReferences flags scenario referencing missing individual", {
  sc <- Scenario(id = "s1")
  sc$modelFile <- "x.pkml"
  sc$individual <- "Ghost"
  project <- .fakeProject(scenarios = list(s1 = sc))
  result <- .validateCrossReferences(project)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "undefined individual 'Ghost'", all = FALSE)
})

test_that(".validateCrossReferences flags individual referencing unknown parameter set", {
  individuals <- list(
    I1 = list(
      species = "Human",
      gender = "MALE",
      parameterSets = "nope"
    )
  )
  project <- .fakeProject(
    individuals = individuals,
    parameterSets = list(
      real = list(list(
        containerPath = "A",
        parameterName = "p",
        value = 1,
        units = NULL
      ))
    )
  )
  result <- .validateCrossReferences(project)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "undefined parameterSets", all = FALSE)
})

test_that(".validateCrossReferences suggests a near match for an individual's parameterSets", {
  individuals <- list(
    I1 = list(
      species = "Human",
      gender = "MALE",
      parameterSets = "PresysSet2"
    )
  )
  project <- .fakeProject(
    individuals = individuals,
    parameterSets = list(
      PresysSet1 = list(list(
        containerPath = "A",
        parameterName = "p",
        value = 1,
        units = NULL
      ))
    )
  )
  result <- .validateCrossReferences(project)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_snapshot(cat(msgs[grepl("Individual", msgs)], sep = "\n"))
})

test_that(".validateCrossReferences suggests a near match for an application's parameterSets", {
  applications <- list(
    A1 = list(parameterSets = "PresysSet2")
  )
  project <- .fakeProject(
    applications = applications,
    parameterSets = list(
      PresysSet1 = list(list(
        containerPath = "A",
        parameterName = "p",
        value = 1,
        units = NULL
      ))
    )
  )
  result <- .validateCrossReferences(project)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_snapshot(cat(msgs[grepl("Application", msgs)], sep = "\n"))
})

test_that(".validateCrossReferences flags a scenario's dangling initialConditions", {
  sc <- Scenario(id = "s1")
  sc$modelFile <- "x.pkml"
  sc$initialConditions <- "nope"
  project <- .fakeProject(
    scenarios = list(s1 = sc),
    initialConditions = list(real = .asInitialConditionSet(list()))
  )
  result <- .validateCrossReferences(project)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "undefined initial-condition sets", all = FALSE)
})

test_that(".validateCrossReferences suggests a near match for a scenario's initialConditions", {
  sc <- Scenario(id = "s1")
  sc$modelFile <- "x.pkml"
  sc$initialConditions <- "presysset2"
  project <- .fakeProject(
    scenarios = list(s1 = sc),
    initialConditions = list(
      presysset1 = .asInitialConditionSet(list())
    )
  )
  result <- .validateCrossReferences(project)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(
    msgs[grepl("initial-condition", msgs)],
    "presysset1"
  )
})

test_that(".validateCrossReferences passes a valid scenario initialConditions ref", {
  sc <- Scenario(id = "s1")
  sc$modelFile <- "x.pkml"
  sc$initialConditions <- "real"
  project <- .fakeProject(
    scenarios = list(s1 = sc),
    initialConditions = list(real = .asInitialConditionSet(list()))
  )
  result <- .validateCrossReferences(project)
  expect_length(result$critical_errors, 0)
})

test_that(".validateCrossReferences resolves individuals/populations as named lists", {
  individuals <- list(
    I1 = list(species = "Human", gender = "MALE")
  )
  populations <- list(P1 = list(species = "Human"))
  sc <- Scenario(id = "s1")
  sc$modelFile <- "x.pkml"
  sc$individual <- "I1"
  sc$population <- "P1"
  sc$simulationType <- "Population"
  project <- .fakeProject(
    scenarios = list(s1 = sc),
    individuals = individuals,
    populations = populations
  )
  result <- .validateCrossReferences(project)
  expect_length(result$critical_errors, 0)
})

test_that(".validateCrossReferences evaluates whatever else in the project is broken", {
  # A scenario with an empty modelFile is a critical error in the `scenarios`
  # section AND names an individual the project does not define. Both are
  # reported: the cross-reference phase does not stand down because a section
  # validator found something, since it is the phase the run gate depends on.
  sc <- Scenario(id = "s1")
  sc$modelFile <- ""
  sc$individual <- "ghost"
  project <- .fakeProject(scenarios = list(s1 = sc))

  sectionResult <- .scenariosValidatorAdapter(project)
  expect_true(sectionResult$hasCriticalErrors())

  result <- .validateCrossReferences(project)
  expect_length(result$warnings, 0)
  expect_length(result$critical_errors, 1)
  expect_match(result$critical_errors[[1]]$message, "undefined individual")
})

test_that(".validateCrossReferences resolves a case-only mismatched reference", {
  # Disk keys are canonical (lower-cased); a hand-edited Project.json can carry a
  # non-canonical reference. `individual = 'Adult'` against a disk key of
  # `adult` (and likewise for population / application / outputPath) must NOT be
  # flagged dangling: both sides are canonicalized before comparison.
  individuals <- list(adult = list(species = "Human", gender = "MALE"))
  populations <- list(elderly = list(species = "Human"))
  applications <- list(iv_bolus = list())
  sc <- Scenario(id = "s1")
  sc$modelFile <- "x.pkml"
  sc$individual <- "Adult"
  sc$population <- "Elderly"
  sc$application <- "IV_Bolus"
  sc$simulationType <- "Population"
  sc$outputPaths <- stats::setNames("Organism|A", "OutPath_1")
  project <- .fakeProject(
    scenarios = list(s1 = sc),
    individuals = individuals,
    populations = populations,
    applications = applications,
    outputPaths = c(outpath_1 = "Organism|A")
  )
  result <- .validateCrossReferences(project)
  # No dangling-reference error: every case-only mismatch canonically resolves.
  expect_length(result$critical_errors, 0)
})

test_that(".validateCrossReferences resolves only the references the requested sections hold", {
  # A scenario naming a nonexistent individual (a reference a simulation is built
  # from) plus a dataCombined naming a nonexistent scenario (a plotting-only
  # reference). A full run reports both; a run scoped to the sections a
  # simulation needs reports only the first, which is what keeps a plotting-only
  # gap out of the `runScenarios()` gate.
  sc <- Scenario(id = "s1")
  sc$modelFile <- "m.pkml"
  sc$individual <- "ghost_individual"
  project <- .fakeProject(
    scenarios = list(s1 = sc),
    dataCombined = list(
      dc1 = list(simulated = list(list(label = "sim", scenario = "ghost")))
    )
  )

  fullCross <- .runProjectValidation(project, sections = NULL)$crossReferences
  messages <- vapply(fullCross$critical_errors, function(e) e$message, "")
  expect_length(messages, 2L)
  expect_true(any(grepl("undefined individual", messages)))
  expect_true(any(grepl(
    "dataCombined references undefined scenarios",
    messages
  )))

  simCross <- .runProjectValidation(
    project,
    sections = c("scenarios", "individuals", "crossReferences")
  )$crossReferences
  simMessages <- vapply(simCross$critical_errors, function(e) e$message, "")
  expect_length(simMessages, 1L)
  expect_match(simMessages, "undefined individual")

  # And the mirror: a run scoped to the plotting sections sees the plotting
  # reference.
  plotCross <- .runProjectValidation(
    project,
    sections = c("dataCombined", "crossReferences")
  )$crossReferences
  plotMessages <- vapply(plotCross$critical_errors, function(e) e$message, "")
  expect_length(plotMessages, 1L)
  expect_match(plotMessages, "dataCombined references undefined scenarios")
})

# Dispatcher behaviour ----

test_that("every definition kind has a validator", {
  # `.definitionTreeSpecs()` is the source of truth for what a section is, and
  # `.validationAdapters` is a hand-written list beside it, so the two drift
  # apart silently: `initialConditions` sat unvalidated that way. `plotGrids`
  # is the one deliberate absence: `.plotsValidatorAdapter()` passes the
  # grids into `.validatePlots()` along with the plots they hold.
  validatedElsewhere <- "plotGrids"
  expect_setequal(
    setdiff(.definitionKindNames(), validatedElsewhere),
    names(.validationAdapters)
  )
})

test_that("every validator name refers to an adapter function", {
  # The adapters are listed by name, so a misspelled name would only fail when
  # validation reaches that section.
  for (adapterName in .validationAdapters) {
    expect_true(
      is.function(get0(adapterName, envir = asNamespace("esqlabsR"))),
      info = adapterName
    )
  }
})

test_that("every definition kind has a canonical empty JSON shape", {
  # The container-only write emits one empty value per tree-owned section; a
  # kind missing from that list would write a container the loader then reads
  # as a section that was never there.
  expect_setequal(names(.emptyTreeSectionsJson()), .definitionKindNames())
})

test_that(".runProjectValidation honors a targeted sections vector", {
  project <- .fakeProject()
  results <- .runProjectValidation(
    project,
    sections = c("scenarios", "outputPaths", "unknownSection")
  )
  expect_named(results, c("scenarios", "outputPaths"))
})

# ensureValid + runtime guards ----

test_that("ensureValid() short-circuits when the project is validated", {
  project <- .fakeProject()
  .markValidated(project)
  expect_invisible(project$ensureValid(
    sections = c("scenarios"),
    opName = "test"
  ))
})

test_that("ensureValid() aborts with a formatted summary on critical errors", {
  sc <- Scenario(id = "s1")
  sc$modelFile <- ""
  project <- .fakeProject(scenarios = list(s1 = sc))
  expect_snapshot(
    error = TRUE,
    project$ensureValid(
      sections = c("scenarios"),
      opName = "runScenarios"
    )
  )
})

test_that("ensureValid() counts only the errors of the definitions in use", {
  # `s1` has no model file; a call that uses only `s2` is told how many such
  # problems it leaves aside, and goes on.
  broken <- Scenario(id = "s1")
  broken$modelFile <- ""
  intact <- Scenario(id = "s2")
  intact$modelFile <- "Aciclovir.pkml"
  project <- .fakeProject(scenarios = list(s1 = broken, s2 = intact))
  expect_snapshot(
    problems <- project$ensureValid(
      sections = "scenarios",
      opName = "runScenarios",
      used = list(scenarios = "s2")
    )
  )
  expect_null(problems)
})

test_that("ensureValid(stopOnError = FALSE) returns the broken definitions in use", {
  broken <- Scenario(id = "s1")
  broken$modelFile <- ""
  project <- .fakeProject(scenarios = list(s1 = broken))
  problems <- project$ensureValid(
    sections = "scenarios",
    opName = "runScenarios",
    used = list(scenarios = "s1"),
    stopOnError = FALSE
  )
  expect_equal(
    problems,
    list(
      broken = list(scenarios = "s1"),
      lines = "[scenarios] Scenario 's1' has no modelFile",
      otherCount = 0L
    )
  )
})

test_that("a critical error names every definition it belongs to", {
  # One error lists two dangling references; each DataCombined that holds one
  # owns it, and the one that holds none does not.
  project <- .fakeProject(
    scenarios = list(iv = Scenario(id = "iv")),
    dataCombined = list(
      dc_iv = list(simulated = list(list(label = "IV", scenario = "iv"))),
      dc_po = list(simulated = list(list(label = "PO", scenario = "po"))),
      dc_sc = list(simulated = list(list(label = "SC", scenario = "sc")))
    )
  )
  result <- .validateCrossReferences(project, "dataCombined")
  expect_equal(
    result$critical_errors[[1]]$definitions,
    list(dataCombined = c("dc_po", "dc_sc"))
  )
})

test_that("the run gate validates the initial conditions a scenario build applies", {
  # A scenario build folds its referenced sets into the simulation
  # (`.mergeScenarioInitialConditions()`), so a set the validator grades
  # critical has to stop the build rather than fail inside `ospsuite`. Goes
  # through `buildSimulations()` so it tests the gate's real section list, not
  # a copy of it.
  sc <- Scenario(id = "s1")
  sc$modelFile <- "m.pkml"
  sc$initialConditions <- "presysset"
  project <- .fakeProject(
    scenarios = list(s1 = sc),
    initialConditions = list(
      presysset = .asInitialConditionSet(
        list(list(path = "Organism|A|Drug", value = 1, unit = ""))
      )
    )
  )
  expect_snapshot(error = TRUE, buildSimulations(project))
})

test_that("a broken plots section leaves the run gate's cross-reference check in place", {
  # The run gate's own section list, as `.scenarioBuildPreflight()` passes it.
  runSections <- c(
    "outputPaths",
    "scenarios",
    "individuals",
    "populations",
    "applications",
    "parameterSets",
    "initialConditions",
    "crossReferences"
  )
  sc <- Scenario(id = "s1")
  sc$modelFile <- "m.pkml"
  sc$individual <- "ghost_individual"
  project <- .fakeProject(
    scenarios = list(s1 = sc),
    # A critical error in a section a simulation is not built from: the plot
    # references a data combination the project does not define.
    plots = list(
      p1 = list(
        id = "p1",
        dataCombined = "ghost",
        plotType = "individual"
      )
    )
  )
  expect_true(.plotsValidatorAdapter(project)$hasCriticalErrors())

  # The plots error does not stand the gate down: the dangling individual still
  # stops the run.
  expect_error(
    project$ensureValid(sections = runSections, opName = "runScenarios"),
    "undefined individual"
  )
})

test_that("a plotting-only dangling reference does not block the run gate", {
  runSections <- c(
    "outputPaths",
    "scenarios",
    "individuals",
    "populations",
    "applications",
    "parameterSets",
    "initialConditions",
    "crossReferences"
  )
  sc <- Scenario(id = "s1")
  sc$modelFile <- "m.pkml"
  project <- .fakeProject(
    scenarios = list(s1 = sc),
    dataCombined = list(
      dc1 = list(simulated = list(list(label = "sim", scenario = "ghost")))
    )
  )
  # `validateProject()` grades the plotting reference critical, so the full
  # report shows it...
  expect_true(isAnyCriticalErrors(suppressWarnings(validateProject(project))))
  # ...but a run is built from none of the sections that hold it, so the gate
  # lets the scenario through.
  expect_no_error(
    project$ensureValid(sections = runSections, opName = "runScenarios")
  )
})

test_that("createPlots() aborts on a clearly broken project", {
  project <- .fakeProject(
    dataCombined = list(),
    plots = list(
      p1 = list(
        id = "p1",
        dataCombined = "Ghost",
        plotType = "individual"
      )
    ),
    plotGrids = list(
      g1 = list(id = "g1", plots = "p1")
    )
  )
  expect_snapshot(error = TRUE, createPlots(project))
})

test_that("buildSimulations() aborts on a critical error in the parts it uses", {
  sc <- Scenario(id = "s1")
  sc$modelFile <- "m.pkml"
  sc$individual <- "ghost_individual"
  project <- .fakeProject(scenarios = list(s1 = sc))
  expect_snapshot(error = TRUE, buildSimulations(project))
})

# .abortValidationErrors: glue metacharacters in messages ----

test_that(".abortValidationErrors escapes glue metacharacters in messages", {
  result <- validationResult$new()
  result$addCriticalError("Structure", "Scenario \"Dose {mg}\" is broken")
  result$addCriticalError("Structure", "Scenario S{1} also broken")
  results <- list(scenarios = result)
  expect_snapshot(
    error = TRUE,
    .abortValidationErrors(results, "runScenarios")
  )
})

# Cross-reference: scenario -> outputPath ----

test_that("validateProject() flags a scenario referencing a removed outputPath", {
  project <- testProject()
  # Aciclovir_fat_cell is used by TestScenario_steadystate and by no PI task,
  # isolating the scenario -> outputPath reference.
  suppressWarnings(removeOutputPath(project, "aciclovir_fat_cell"))
  results <- suppressWarnings(validateProject(project))
  msgs <- vapply(
    results$crossReferences$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_match(msgs, "aciclovir_fat_cell", all = FALSE)
})

# Section adapter: plots, plotType enum ----

test_that(".validatePlots flags an unknown plotType from JSON, once per plot", {
  project <- .fakeProject()
  addDataCombined(
    project,
    id = "dc1",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = "Organism|A"
    ))
  )
  # Inject an unknown plotType directly, bypassing the addPlot() enum guard
  # to mimic a hand-edited Project.json (an in-memory .setSection() does not
  # validate the malformed record).
  .setSection(
    project,
    "plots",
    list(
      p_spaghetti = list(
        id = "p_spaghetti",
        dataCombined = "dc1",
        plotType = "spaghetti"
      ),
      p_box = list(id = "p_box", dataCombined = "dc1", plotType = "boxWhisker")
    )
  )
  result <- .plotsValidatorAdapter(project)
  expect_snapshot(lapply(result$critical_errors, function(e) {
    list(message = e$message, definitions = e$definitions)
  }))
})

test_that(".validatePlots hard-errors on unknown plotGrid plotIDs", {
  project <- .fakeProject()
  addDataCombined(
    project,
    id = "dc1",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = "Organism|A"
    ))
  )
  addPlot(project, "p1", "dc1", "individual")
  .setSection(
    project,
    "plotGrids",
    list(g1 = list(id = "g1", plots = "ghost"))
  )
  result <- .plotsValidatorAdapter(project)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "ghost", all = FALSE)
})

test_that(".validatePlots flags unknown plotGrid ids even with empty plotConfig", {
  result <- .validatePlots(
    list(),
    list(),
    list(g1 = list(id = "g1", plots = "ghost"))
  )
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "ghost", all = FALSE)
})

# Section adapter: PI per-task scenario consistency ----

test_that(".validatePI flags a parameter scenario outside the task's scenarios", {
  project <- testProject()
  # Task scoped to TestScenario; parameter references a different (valid)
  # project scenario that is not part of the task.
  addPITask(
    project,
    id = "t2",
    scenarios = c("testscenario"),
    parameters = list(PIParameter(
      id = "P1",
      scenarios = c("testscenario_steadystate"),
      path = "Organism|Liver|EHC continuous fraction",
      minValue = 0.5,
      maxValue = 1,
      startValue = 0.8
    )),
    outputMappings = list(PIOutputMapping(
      id = "M1",
      scenarios = c("testscenario"),
      outputPath = "aciclovir_pvb",
      observedData = "obs"
    ))
  )
  result <- .validatePI(project$definitions$parameterIdentification)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "testscenario_steadystate", all = FALSE)
})

test_that(".validatePI flags a mapping scenario outside the task's scenarios", {
  project <- testProject()
  addPITask(
    project,
    id = "t2",
    scenarios = c("testscenario"),
    parameters = list(PIParameter(
      id = "P1",
      scenarios = c("testscenario"),
      path = "Organism|Liver|EHC continuous fraction",
      minValue = 0.5,
      maxValue = 1,
      startValue = 0.8
    )),
    outputMappings = list(PIOutputMapping(
      id = "M1",
      scenarios = c("populationscenario"),
      outputPath = "aciclovir_pvb",
      observedData = "obs"
    ))
  )
  result <- .validatePI(project$definitions$parameterIdentification)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "populationscenario", all = FALSE)
})

# Cross-reference branches with previously zero coverage ----

test_that("validateProject() flags a scenario referencing a removed population", {
  project <- testProject()
  suppressWarnings(removePopulation(project, "testpopulation"))
  results <- suppressWarnings(validateProject(project))
  msgs <- vapply(
    results$crossReferences$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_match(msgs, "undefined population", all = FALSE)
})

test_that("validateProject() flags a scenario referencing a removed model set", {
  project <- testProject()
  suppressWarnings(removeParameterSet(project, "global"))
  results <- suppressWarnings(validateProject(project))
  msgs <- vapply(
    results$crossReferences$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_match(msgs, "model parameter sets", all = FALSE)
})

test_that("validateProject() flags a scenario referencing a removed application", {
  project <- testProject()
  suppressWarnings(removeApplication(project, "aciclovir_iv_250mg"))
  results <- suppressWarnings(validateProject(project))
  msgs <- vapply(
    results$crossReferences$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_match(msgs, "undefined application", all = FALSE)
})

test_that("validateProject() flags an application referencing a removed set", {
  project <- testProject()
  suppressWarnings(removeParameterSet(
    project,
    "aciclovir_iv_250mg_default"
  ))
  results <- suppressWarnings(validateProject(project))
  msgs <- vapply(
    results$crossReferences$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_match(msgs, "Application.*undefined parameterSets", all = FALSE)
})

test_that("validateProject() flags a dataCombined referencing an unknown scenario", {
  project <- .fakeProject()
  addDataCombined(
    project,
    id = "dc1",
    simulated = list(list(
      label = "sim",
      scenario = "ghostscenario",
      path = "Organism|A"
    ))
  )
  results <- suppressWarnings(validateProject(project))
  msgs <- vapply(
    results$crossReferences$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_match(msgs, "ghostscenario", all = FALSE)
})

# Cross-reference: dataCombined observed dataSet -> observed data ----

# The one data set the example project's observed-data source holds.
laskinDataSet <- paste0(
  "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_",
  "Plasma_2.5 mg/kg_iv_"
)

# Add to `project` a DataCombined `profile` pairing the simulated aciclovir PVB
# profile with one observed curve per name in `dataSets`.
.addProfileDataCombined <- function(project, dataSets) {
  observed <- lapply(seq_along(dataSets), function(i) {
    list(
      label = paste("Observed", i),
      dataSet = dataSets[[i]],
      group = "Aciclovir PVB"
    )
  })
  addDataCombined(
    project,
    id = "profile",
    simulated = list(list(
      label = "Simulated",
      scenario = "aciclovir_iv",
      path = "aciclovir_pvb",
      group = "Aciclovir PVB"
    )),
    observed = observed
  )
}

test_that("validateProject() flags a dataCombined naming an undefined observed data set", {
  project <- exampleProject()
  .addProfileDataCombined(
    project,
    c(
      # The year is mistyped, in two curves: reported once.
      sub("1982", "1983", laskinDataSet),
      sub("1982", "1983", laskinDataSet),
      # Data set names match exactly, as when the figure is built.
      tolower(laskinDataSet)
    )
  )

  expect_snapshot(validateProject(project))
})

test_that("a dataCombined observed data set resolves against saved and added data", {
  project <- exampleProject()
  addObservedDataSource(
    project,
    ospsuite::DataSet$new(name = "Aciclovir plasma, study 2")
  )
  .addProfileDataCombined(
    project,
    c(laskinDataSet, "Aciclovir plasma, study 2", "Aciclovir plasma, study 3")
  )

  results <- validateProject(project)

  # Only the name no source provides is reported.
  expect_identical(
    vapply(results$crossReferences$critical_errors, \(e) e$message, ""),
    paste0(
      "DataCombined 'profile' references undefined data set ",
      "'Aciclovir plasma, study 3' (did you mean 'Aciclovir plasma, study 2'?)"
    )
  )
  expect_length(results$crossReferences$warnings, 0L)
})

test_that("a missing observed-data file leaves dataCombined data sets unchecked", {
  project <- exampleProject()
  file.remove(
    file.path(project$paths$dataFolder, "Aciclovir_TimeValuesData.xlsx")
  )
  .addProfileDataCombined(project, "Laskin 1982")

  # Only the observed-data section's own finding about the missing workbook.
  expect_snapshot(validateProject(project))
})

test_that("a run without the observed-data section still reports a missing file", {
  project <- exampleProject()
  file.remove(
    file.path(project$paths$dataFolder, "Aciclovir_TimeValuesData.xlsx")
  )
  .addProfileDataCombined(project, "Laskin 1982")

  # The observed-data section is not in this run, so its finding about the
  # missing workbook is not in the report either; the cross-reference check
  # has to say that the data sets were not checked.
  results <- .runProjectValidation(
    project,
    sections = c("dataCombined", "crossReferences")
  )
  expect_identical(
    vapply(results$crossReferences$warnings, \(w) w$message, ""),
    paste0(
      "Observed-data source 'aciclovir_timevaluesdata' could not be loaded, ",
      "so the observed data sets named by dataCombined entries were not ",
      "checked; run loadObservedData(project) to see the error"
    )
  )
})

test_that("a data set name in two sources leaves dataCombined data sets unchecked", {
  project <- exampleProject()
  dataFolder <- project$paths$dataFolder
  cohort <- ospsuite::DataSet$new(name = "Aciclovir plasma, cohort B")
  ospsuite::saveDataSetToPKML(cohort, file.path(dataFolder, "cohort_b.pkml"))
  addObservedDataSource(
    project,
    list(type = "pkml", file = "cohort_b.pkml"),
    id = "cohort_b"
  )
  # Replaced outside R by a file holding the workbook's data set name: each
  # source reads on its own, but the two together do not load.
  cohort$name <- laskinDataSet
  ospsuite::saveDataSetToPKML(cohort, file.path(dataFolder, "cohort_b.pkml"))
  .addProfileDataCombined(project, "Laskin 1982")

  expect_snapshot(validateProject(project))
})

test_that("an unchecked-data warning leaves out a source the section reports", {
  project <- exampleProject()
  dataFolder <- project$paths$dataFolder
  ospsuite::saveDataSetToPKML(
    ospsuite::DataSet$new(name = "Aciclovir plasma, cohort B"),
    file.path(dataFolder, "cohort_b.pkml")
  )
  addObservedDataSource(
    project,
    list(type = "pkml", file = "cohort_b.pkml"),
    id = "cohort_b"
  )
  # One source's file is missing, the other's cannot be read.
  file.remove(file.path(dataFolder, "cohort_b.pkml"))
  writeLines(
    "not a workbook",
    file.path(dataFolder, "Aciclovir_TimeValuesData.xlsx")
  )
  .addProfileDataCombined(project, "Laskin 1982")

  expect_snapshot(validateProject(project))
})

test_that("an added DataSet whose temporary copy is gone leaves data sets unchecked", {
  project <- exampleProject()
  trial <- ospsuite::DataSet$new(name = "Trial A")
  trial$setValues(xValues = c(0, 1), yValues = c(1, 2))
  addObservedDataSource(project, trial, id = "trial")
  unlink(.projectSeam(project)$.pendingObservedData[["trial"]])

  # The source has no file on disk until the project is saved, so the
  # observed-data section has nothing to report and the warning names it.
  expect_snapshot(validateProject(project))
})

test_that("observed data is looked up only when a reference to it is in scope", {
  # `loadProject()` already keeps the data set names of an unchanged file, so
  # the lookup itself is counted rather than the file reads.
  project <- exampleProject()
  lookups <- 0L
  loadFails <- FALSE
  local_mocked_bindings(
    .observedDataNamesForCrossReference = function(project) {
      lookups <<- lookups + 1L
      list(
        names = if (!loadFails) character(0),
        unreadable = character(0)
      )
    }
  )

  # The PI task and the observed dataCombined entry share one lookup.
  validateProject(project)
  expect_identical(lookups, 1L)

  # A PI task whose output mappings name no observed data needs no lookup.
  tasks <- .getSection(project, "parameterIdentification")
  for (i in seq_along(tasks$aciclovirsimple$outputMappings)) {
    tasks$aciclovirsimple$outputMappings[[i]]$observedDataId <- NULL
  }
  .setSection(project, "parameterIdentification", tasks)
  withObservedEntries <- .getSection(project, "dataCombined")
  simulatedOnly <- withObservedEntries
  simulatedOnly$aciclovir_individual$observed <- list()
  .setSection(project, "dataCombined", simulatedOnly)
  lookups <- 0L
  .runProjectValidation(project)
  expect_identical(lookups, 0L)

  # Beside an observed dataCombined entry, such a task is not named in the
  # warning about data that could not be loaded.
  .setSection(project, "dataCombined", withObservedEntries)
  loadFails <- TRUE
  results <- .runProjectValidation(project)
  expect_identical(lookups, 1L)
  expect_identical(
    vapply(results$crossReferences$warnings, \(w) w$message, ""),
    paste0(
      "The observed data could not be loaded, so the observed data sets ",
      "named by dataCombined entries were not checked; run ",
      "loadObservedData(project) to see the error"
    )
  )
  loadFails <- FALSE

  # The sections a simulation is built from hold no reference to observed data.
  lookups <- 0L
  .runProjectValidation(
    project,
    sections = c("scenarios", "individuals", "crossReferences")
  )
  expect_identical(lookups, 0L)
})

test_that("createPlots() stops at validation on an undefined observed data set", {
  project <- exampleProject()
  .addProfileDataCombined(project, "Laskin 1982")
  addPlot(
    project,
    id = "profile_plot",
    dataCombined = "profile",
    plotType = "individual"
  )

  expect_snapshot(error = TRUE, createPlots(project, plots = "profile_plot"))
})

test_that("validateProject() flags a PI outputMapping referencing a removed outputPath", {
  project <- testProject()
  # The bundled PI task maps Aciclovir_PVB; removing it strands the mapping.
  suppressWarnings(removeOutputPath(project, "aciclovir_pvb"))
  results <- suppressWarnings(validateProject(project))
  msgs <- vapply(
    results$crossReferences$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_match(msgs, "undefined outputPath", all = FALSE)
})

test_that("validateProject() flags a PI outputMapping with no outputPath", {
  project <- testProject()
  # Mimic a hand-edited Project.json whose PI outputMapping lost its
  # `outputPath`: the record carries a NULL `outputPathId`. This must be reported
  # as a critical error, not crash the cross-reference pass with "argument is of
  # length zero".
  private <- project$.__enclos_env__$private
  tasks <- private$.parameterIdentification
  tasks[["aciclovirsimple"]]$outputMappings[[1]]$outputPathId <- NULL
  private$.parameterIdentification <- tasks

  results <- suppressWarnings(validateProject(project))
  # Reported by the section validator, not the cross-reference phase: an absent
  # field is not a reference to resolve, and that phase skips itself once any
  # section has a critical error, so a project with two gaps would show only one.
  msgs <- vapply(
    results$parameterIdentification$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_match(msgs, "does not define an outputPath", all = FALSE)
  expect_length(results$crossReferences$critical_errors, 0L)
})

test_that("validateProject() flags a PI outputMapping naming a data set in another letter case", {
  project <- exampleProject()
  # Data set names match exactly, as when the PI task is built.
  addPIOutputMapping(
    project,
    task = "aciclovirsimple",
    id = "pvb",
    outputPath = "aciclovir_pvb",
    observedData = tolower(laskinDataSet),
    scenarios = "aciclovir_iv",
    overwrite = TRUE
  )

  expect_snapshot(validateProject(project))
})

# print.ValidationResults ----

# Builds a deterministic `ValidationResults` list with a known mix of critical
# errors and warnings across several definition types, so the print snapshot is
# stable (no fixture paths, no timestamps in the rendered output).
.fakeValidationResults <- function() {
  scenarios <- validationResult$new()
  scenarios$addCriticalError(
    "Invalid Reference",
    "Scenario 'S1' references undefined individual 'ghost'"
  )
  scenarios$addWarning("Data", "Scenario 'S1' modelFile not found on disk")

  parameterSets <- validationResult$new()
  parameterSets$addWarning("Data", "No parameter sets defined")

  crossReferences <- validationResult$new()
  crossReferences$addCriticalError(
    "Invalid Reference",
    "dataCombined references undefined scenarios: ghost"
  )

  individuals <- validationResult$new() # clean section, should be folded away

  results <- list(
    scenarios = scenarios,
    individuals = individuals,
    parameterSets = parameterSets,
    crossReferences = crossReferences
  )
  class(results) <- c("ValidationResults", class(results))
  results
}

test_that("print.ValidationResults renders a grouped summary with glyphs", {
  expect_snapshot(print(.fakeValidationResults()))
})

test_that("print.ValidationResults renders an all-OK line for a clean result", {
  clean <- list(
    scenarios = validationResult$new(),
    individuals = validationResult$new()
  )
  class(clean) <- c("ValidationResults", class(clean))
  expect_snapshot(print(clean))
})

test_that("print.ValidationResults returns its argument invisibly and unchanged", {
  results <- .fakeValidationResults()
  expect_invisible(print(results))
  returned <- withVisible(print(results))
  expect_false(returned$visible)
  expect_identical(returned$value, results)
})

test_that("print.ValidationResults leaves the structured object indexable", {
  project <- testProject()
  results <- suppressWarnings(validateProject(project))
  before <- utils::capture.output(printed <- print(results))
  expect_identical(printed, results)
  # The machine-readable surface is untouched by printing.
  expect_s3_class(results$scenarios, "validationResult")
  expect_type(results$scenarios$critical_errors, "list")
  expect_named(results, names(suppressWarnings(validateProject(project))))
})

test_that("format.ValidationResults returns the printed lines as a character vector", {
  lines <- format(.fakeValidationResults())
  expect_type(lines, "character")
  expect_match(lines, "scenarios", all = FALSE)
})

test_that("crossReferences warns on a path that looks like an undefined output path id", {
  project <- .fakeProject(
    outputPaths = list(aciclovir_pvb = "Organism|A|B"),
    scenarios = list(s = list()),
    dataCombined = list(
      DC = list(
        simulated = list(
          # A mistyped id: reported, because it names no output path.
          list(scenario = "s", path = "aciclovir_pvbb"),
          # A known id in a non-canonical spelling: resolves, not reported.
          list(scenario = "s", path = "Aciclovir_PVB"),
          # A model path: never reported, since it can only be confirmed
          # against a loaded simulation.
          list(scenario = "s", path = "Organism|C|D")
        )
      )
    )
  )

  result <- .validateCrossReferences(project, sections = "dataCombined")

  expect_false(result$hasCriticalErrors())
  # Exactly one finding: the known id and the model path are both silent.
  expect_length(result$warnings, 1)
  expect_identical(result$warnings[[1]]$category, "Invalid Reference")
  expect_identical(
    result$warnings[[1]]$message,
    paste0(
      "DataCombined 'DC' references 'aciclovir_pvbb', which looks like an ",
      "output path id but is not defined; it is used as a model path ",
      "(did you mean 'aciclovir_pvb'?)"
    )
  )
})

# Application parameter sets ----

# An IV dose set as an application parameter set holds it.
.ivDoseSet <- function(units = "mg") {
  .asParameterSet(list(list(
    containerPath = "Events|IV 250mg|Application_1|ProtocolSchemaItem",
    parameterName = "Dose",
    value = 250,
    units = units
  )))
}

test_that("an empty application parameter-set section gives no warning", {
  project <- .fakeProject()
  warningsOf <- function(result) {
    vapply(result$warnings, \(w) w$message, character(1))
  }
  expect_identical(
    list(
      general = warningsOf(.parameterSetsValidatorAdapter(project)),
      application = warningsOf(
        .applicationParameterSetsValidatorAdapter(project)
      )
    ),
    list(general = "No parameterSets defined", application = character())
  )
})

test_that("a project whose sets are all application sets gives no empty-section warning", {
  project <- .fakeProject(
    applicationParameterSets = list(iv_250mg_default = .ivDoseSet())
  )
  results <- validateProject(project)
  expect_identical(
    list(
      general = results$parameterSets$warnings,
      application = results$applicationParameterSets$warnings
    ),
    list(general = list(), application = list())
  )
})

test_that("a set in the application section resolves for a scenario, an individual and an application", {
  sc <- Scenario(id = "iv_250mg")
  sc$modelFile <- "Aciclovir.pkml"
  sc$parameterSets <- "iv_250mg_default"
  project <- .fakeProject(
    scenarios = list(iv_250mg = sc),
    individuals = list(
      adult_male = list(
        species = "Human",
        gender = "MALE",
        parameterSets = "iv_250mg_default"
      )
    ),
    applications = list(
      iv_250mg = list(parameterSets = "iv_250mg_default")
    ),
    applicationParameterSets = list(iv_250mg_default = .ivDoseSet())
  )
  result <- .validateCrossReferences(project)
  expect_identical(result$critical_errors, list())
})

test_that("a scenario uses each parameter set under the section that holds it", {
  sc <- Scenario(id = "iv_250mg")
  sc$modelFile <- "Aciclovir.pkml"
  # A hand-edited file may spell a reference in another case; it still belongs
  # to the section of the set it resolves to.
  sc$parameterSets <- c("global", "IV_250mg_Default", "missing_set")
  sc$application <- "iv_250mg"
  project <- .fakeProject(
    scenarios = list(iv_250mg = sc),
    applications = list(
      iv_250mg = list(parameterSets = "iv_250mg_default")
    ),
    parameterSets = list(global = .asParameterSet(list())),
    applicationParameterSets = list(iv_250mg_default = .ivDoseSet())
  )
  expect_identical(
    .scenarioUses(project, "iv_250mg"),
    list(
      scenarios = "iv_250mg",
      individuals = character(),
      populations = character(),
      applications = "iv_250mg",
      parameterSets = c("global", "missing_set"),
      individualParameterSets = character(),
      applicationParameterSets = c("IV_250mg_Default", "iv_250mg_default"),
      initialConditions = character(),
      outputPaths = character()
    )
  )
})

test_that("the run gate validates the application parameter sets a scenario applies", {
  sc <- Scenario(id = "iv_250mg")
  sc$modelFile <- "Aciclovir.pkml"
  sc$application <- "iv_250mg"
  brokenSet <- .ivDoseSet()
  brokenSet[[1]]$containerPath <- ""
  project <- .fakeProject(
    scenarios = list(iv_250mg = sc),
    applications = list(
      iv_250mg = list(parameterSets = "iv_250mg_default")
    ),
    applicationParameterSets = list(iv_250mg_default = brokenSet)
  )
  expect_snapshot(error = TRUE, buildSimulations(project))
})

# Individual parameter sets ----

# A kidney function set as an individual parameter set holds it.
.renalSet <- function() {
  .asParameterSet(list(list(
    containerPath = "Organism|Kidney",
    parameterName = "GFR",
    value = 90,
    units = "ml/min"
  )))
}

test_that("an empty individual parameter-set section gives no warning", {
  project <- .fakeProject(parameterSets = list(global = .renalSet()))
  expect_identical(
    validateProject(project)$individualParameterSets$warnings,
    list()
  )
})

test_that("a project whose sets are all individual sets gives no empty-section warning", {
  project <- .fakeProject(
    individualParameterSets = list(adult_male_default = .renalSet())
  )
  results <- validateProject(project)
  expect_identical(
    list(
      general = results$parameterSets$warnings,
      individual = results$individualParameterSets$warnings,
      application = results$applicationParameterSets$warnings
    ),
    list(general = list(), individual = list(), application = list())
  )
})

test_that("a set in the individual section resolves for a scenario, an individual and an application", {
  sc <- Scenario(id = "adult_male_iv")
  sc$modelFile <- "Aciclovir.pkml"
  sc$parameterSets <- "adult_male_default"
  project <- .fakeProject(
    scenarios = list(adult_male_iv = sc),
    individuals = list(
      adult_male = list(
        species = "Human",
        gender = "MALE",
        parameterSets = "adult_male_default"
      )
    ),
    applications = list(
      iv_250mg = list(parameterSets = "adult_male_default")
    ),
    individualParameterSets = list(adult_male_default = .renalSet())
  )
  result <- .validateCrossReferences(project)
  expect_identical(result$critical_errors, list())
})

test_that("a scenario uses each parameter set under the section that holds it, individual sets included", {
  sc <- Scenario(id = "adult_male_iv")
  sc$modelFile <- "Aciclovir.pkml"
  # A hand-edited file may spell a reference in another case; it still belongs
  # to the section of the set it resolves to.
  sc$parameterSets <- c("global", "Adult_Male_Default")
  sc$individual <- "adult_male"
  sc$application <- "iv_250mg"
  project <- .fakeProject(
    scenarios = list(adult_male_iv = sc),
    individuals = list(
      adult_male = list(
        species = "Human",
        gender = "MALE",
        parameterSets = "renal_impaired"
      )
    ),
    applications = list(
      iv_250mg = list(parameterSets = "iv_250mg_default")
    ),
    parameterSets = list(global = .asParameterSet(list())),
    individualParameterSets = list(
      adult_male_default = .renalSet(),
      renal_impaired = .renalSet()
    ),
    applicationParameterSets = list(iv_250mg_default = .ivDoseSet())
  )
  expect_identical(
    .scenarioUses(project, "adult_male_iv"),
    list(
      scenarios = "adult_male_iv",
      individuals = "adult_male",
      populations = character(),
      applications = "iv_250mg",
      parameterSets = "global",
      individualParameterSets = c("Adult_Male_Default", "renal_impaired"),
      applicationParameterSets = "iv_250mg_default",
      initialConditions = character(),
      outputPaths = character()
    )
  )
})

test_that("the run gate validates the individual parameter sets a scenario applies", {
  sc <- Scenario(id = "adult_male_iv")
  sc$modelFile <- "Aciclovir.pkml"
  sc$individual <- "adult_male"
  brokenSet <- .renalSet()
  brokenSet[[1]]$containerPath <- ""
  project <- .fakeProject(
    scenarios = list(adult_male_iv = sc),
    individuals = list(
      adult_male = list(
        species = "Human",
        gender = "MALE",
        parameterSets = "adult_male_default"
      )
    ),
    individualParameterSets = list(adult_male_default = brokenSet)
  )
  expect_snapshot(error = TRUE, buildSimulations(project))
})
