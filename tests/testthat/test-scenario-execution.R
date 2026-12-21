# Local test helper delegating to helpers.R::testProject(). It forwards the
# calling test's frame so the throwaway project copy (a write-through definition
# tree) lives until the test finishes, not until this wrapper returns.
.testProject <- function(envir = parent.frame()) {
  testProject(envir = envir)
}

# Repoint the fixture's individual at a non-human species, so the species
# constants of the PK-Sim individual building block actually contribute. A
# `Rat` building block carries about 400 parameters, among them
# `Organism|EndogenousIgG|...`, which the human Aciclovir fixture model has no
# container for; that is what makes it the species-defaults regression case.
# Biometrics are cleared down to a weight, all an animal individual needs.
.useRatIndividual <- function(project) {
  setIndividual(
    project,
    "indiv1",
    species = "Rat",
    population = NULL,
    gender = "UNKNOWN",
    weight = 0.25,
    height = NULL,
    age = NULL
  )
  project
}

# A `runSimulations` stand-in that returns a NULL result for every simulation
# id it is handed, forcing the "no results" collection path without native
# infra. Passed to `local_mocked_bindings(runSimulations = ...)`.
.mockNoResults <- function(simulations, ...) {
  ids <- if (inherits(simulations, "Simulation")) {
    simulations$id
  } else {
    vapply(simulations, function(s) s$id, character(1))
  }
  stats::setNames(vector("list", length(ids)), ids)
}

test_that(".checkSolverSettings passes a sound block", {
  expect_identical(.checkSolverSettings(NULL), character())
  expect_identical(.checkSolverSettings(list()), character())
  expect_identical(
    .checkSolverSettings(list(
      absTol = 1e-11,
      relTol = 1e-8,
      h0 = 1e-3,
      # Zero is `hMin`'s own default, so the rule is non-negative, not
      # positive.
      hMin = 0,
      hMax = 0.5,
      mxStep = 100000,
      useJacobian = FALSE,
      checkForNegativeValues = TRUE
    )),
    character()
  )
  # A field explicitly set to NULL is the same as an absent one.
  expect_identical(.checkSolverSettings(list(relTol = NULL)), character())
})

test_that(".checkSolverSettings names an unknown setting and the ones that exist", {
  problems <- .checkSolverSettings(list(reltol = 1e-6))
  expect_length(problems, 1L)
  expect_match(problems, "unknown setting 'reltol'")
  expect_match(problems, "relTol")

  expect_match(
    .checkSolverSettings(list(foo = 1, bar = 2)),
    "unknown settings 'foo', 'bar'"
  )
})

test_that(".checkSolverSettings enforces each setting's type", {
  expect_match(
    .checkSolverSettings(list(relTol = -1)),
    "relTol must be a single non-negative number"
  )
  expect_match(
    .checkSolverSettings(list(hMax = c(1, 2))),
    "hMax must be a single non-negative number"
  )
  # The .NET side truncates a fractional `mxStep` to 1 without a word, so a
  # slip would silently change how the model solves.
  expect_match(
    .checkSolverSettings(list(mxStep = 1.5)),
    "mxStep must be a single whole number between 1 and 2147483647"
  )
  expect_match(
    .checkSolverSettings(list(mxStep = 0)),
    "mxStep must be a single whole number between 1 and 2147483647"
  )
  # Above the integer range `as.integer()` yields NA, so the bound has to stop
  # the value here rather than letting the solver receive NA_integer_.
  expect_match(
    .checkSolverSettings(list(mxStep = 5e9)),
    "mxStep must be a single whole number between 1 and 2147483647"
  )
  expect_identical(
    .checkSolverSettings(list(mxStep = .Machine$integer.max)),
    character()
  )
  expect_match(
    .checkSolverSettings(list(useJacobian = "yes")),
    "useJacobian must be TRUE or FALSE"
  )
  expect_match(
    .checkSolverSettings(list(checkForNegativeValues = NA)),
    "checkForNegativeValues must be TRUE or FALSE"
  )
})

test_that(".checkSolverSettings rejects a block that is not a named list", {
  expect_match(.checkSolverSettings(list(1e-6)), "must be a named list")
  expect_match(.checkSolverSettings(1e-6), "must be a named list")
})

test_that(".solverSettingNames() reads the settings ospsuite declares", {
  expect_setequal(
    .solverSettingNames(),
    names(utils::getFromNamespace("SolverSettings", "ospsuite")$active)
  )
})

test_that("every tagged setting still exists upstream", {
  # The names come from `ospsuite`; only the value type is written out here.
  # This catches the other direction of drift: a tag kept for a setting the
  # class no longer has, which would then never be reached.
  expect_true(all(names(.solverSettingTypes) %in% .solverSettingNames()))
})

test_that("a supported setting with no type tag is accepted and written as given", {
  # `ospsuite` deciding what is supported is the point: a setting added
  # upstream works without a change here, rather than being rejected as
  # unknown. It is simply written as given, since this package has no rule
  # describing its value.
  local_mocked_bindings(
    .solverSettingNames = function() c("relTol", "brandNewSetting")
  )

  expect_identical(
    .checkSolverSettings(list(brandNewSetting = "anything")),
    character()
  )

  # No real solver carries the setting, so the simulation is stood in for by a
  # reference object that records what was written: the untagged setting
  # arrives exactly as given, the tagged one still through its coercion, and
  # `mxStep` shows that the names really are what decides.
  simulation <- list(solver = new.env(parent = emptyenv()))
  .applySolverSettings(
    simulation,
    list(relTol = 1e-8, mxStep = 5000, brandNewSetting = "a string")
  )

  expect_identical(simulation$solver$brandNewSetting, "a string")
  expect_identical(simulation$solver$relTol, 1e-8)
  # Not carried: `ospsuite` no longer lists it, so nothing is written for it.
  expect_false(exists("mxStep", envir = simulation$solver, inherits = FALSE))
})


test_that(".applySolverSettings writes every solver setting a record carries", {
  simulation <- ospsuite::loadSimulation(
    testthat::test_path("data", "simple.pkml"),
    loadFromCache = FALSE
  )
  # The fixture model ships with the check switched on, so a FALSE proves the
  # write landed.
  expect_true(simulation$solver$checkForNegativeValues)

  .applySolverSettings(
    simulation,
    list(
      absTol = 1e-11,
      relTol = 1e-8,
      h0 = 1e-3,
      hMin = 0,
      hMax = 0.5,
      mxStep = 1e5,
      useJacobian = FALSE,
      checkForNegativeValues = FALSE
    )
  )
  solver <- simulation$solver
  expect_identical(solver$absTol, 1e-11)
  expect_identical(solver$relTol, 1e-8)
  expect_identical(solver$h0, 1e-3)
  expect_identical(solver$hMin, 0)
  expect_identical(solver$hMax, 0.5)
  # `mxStep` is a count: the record's numeric literal reaches the solver as an
  # integer rather than silently truncating on the .NET side.
  expect_identical(solver$mxStep, 100000L)
  expect_false(solver$useJacobian)
  expect_false(solver$checkForNegativeValues)
})

test_that(".applySolverSettings leaves a setting the record does not carry", {
  simulation <- ospsuite::loadSimulation(
    testthat::test_path("data", "simple.pkml"),
    loadFromCache = FALSE
  )
  baseline <- simulation$solver$relTol
  expect_true(simulation$solver$checkForNegativeValues)

  # A run-options key is not a solver setting and must not be mistaken for one.
  .applySolverSettings(simulation, list(numberOfCores = 2, showProgress = TRUE))
  expect_identical(simulation$solver$relTol, baseline)
  expect_true(simulation$solver$checkForNegativeValues)

  # A partial record touches only the field it names.
  .applySolverSettings(simulation, list(checkForNegativeValues = FALSE))
  expect_identical(simulation$solver$relTol, baseline)
  expect_false(simulation$solver$checkForNegativeValues)

  # No record at all, and a record whose field is NULL, are both no-ops.
  .applySolverSettings(simulation, NULL)
  .applySolverSettings(simulation, list(relTol = NULL))
  expect_identical(simulation$solver$relTol, baseline)
  expect_false(simulation$solver$checkForNegativeValues)
})

test_that(".mergeRunOptionRecords lets a later record win field by field", {
  expect_identical(
    .mergeRunOptionRecords(
      list(relTol = 1e-5, hMax = 2, checkForNegativeValues = FALSE),
      list(relTol = 1e-6, hMax = 0.5),
      list(relTol = 1e-4)
    ),
    list(relTol = 1e-4, hMax = 0.5, checkForNegativeValues = FALSE)
  )

  # A NULL or empty record contributes nothing, so an absent level cannot
  # blank a field a lower level set.
  expect_identical(
    .mergeRunOptionRecords(list(relTol = 1e-5), NULL, list()),
    list(relTol = 1e-5)
  )

  # Nor can a field that is present but NULL: it means "not carried" here, as
  # it does to `.applySolverSettings()` and `.checkSolverSettings()`, so it
  # falls through to the level below rather than deleting it the way
  # `utils::modifyList()` would on its own.
  expect_identical(
    .mergeRunOptionRecords(
      list(relTol = 1e-5, hMax = 2),
      list(relTol = NULL)
    ),
    list(relTol = 1e-5, hMax = 2)
  )
  expect_identical(.mergeRunOptionRecords(), list())
  expect_identical(.mergeRunOptionRecords(NULL, NULL), list())
})

test_that(".resolveRunOptions keeps the solver chain's two ends apart", {
  project <- .testProject()
  project$defaultSolverSettings <- list(checkForNegativeValues = FALSE)

  # No arguments: the project's settings are the bottom of the chain, nothing
  # sits above them, and the run options stay at the ospsuite defaults.
  expect_identical(
    .resolveRunOptions(project, NULL, NULL),
    list(
      runOptions = NULL,
      solverDefaults = list(checkForNegativeValues = FALSE),
      solverOverrides = NULL
    )
  )

  # The two arguments land in their own slots and never mix: how the run is
  # executed is not project data, so it is passed straight through.
  callerOptions <- ospsuite::SimulationRunOptions$new(numberOfCores = 5)
  resolved <- .resolveRunOptions(
    project,
    callerOptions,
    list(relTol = 1e-4)
  )
  expect_identical(resolved$runOptions, callerOptions)
  expect_identical(
    resolved$solverDefaults,
    list(checkForNegativeValues = FALSE)
  )
  expect_identical(resolved$solverOverrides, list(relTol = 1e-4))
})

test_that("runScenarios rejects a simulationRunOptions that is not the class", {
  project <- .testProject()
  # The abort names the entrypoint, not the guard, so the reader sees the call
  # they made, and points at `solverSettings` for the likely mistake.
  expect_snapshot(
    error = TRUE,
    runScenarios(project, scenarios = "testscenario", simulationRunOptions = 4)
  )
  # A solver setting in the wrong argument: the two used to travel in one list.
  expect_snapshot(
    error = TRUE,
    buildSimulations(
      project,
      scenarios = "testscenario",
      simulationRunOptions = list(relTol = 1e-6)
    )
  )
})

test_that("buildSimulations reports an unsound solverSettings argument", {
  project <- .testProject()
  expect_snapshot(
    error = TRUE,
    buildSimulations(
      project,
      scenarios = "testscenario",
      solverSettings = list(reltol = 1e-4, mxStep = 1.5)
    )
  )
})

test_that("the solverSettings argument wins over the project and the scenario", {
  project <- .testProject()
  project$defaultSolverSettings <- list(relTol = 1e-5, hMax = 2)
  setScenario(project, "testscenario", solverSettings = list(relTol = 1e-6))

  built <- buildSimulations(
    project,
    scenarios = "testscenario",
    solverSettings = list(relTol = 1e-4)
  )
  solver <- built$testscenario$simulation$solver
  expect_identical(solver$relTol, 1e-4)
  # A setting the argument does not name still comes from the level below.
  expect_identical(solver$hMax, 2)
})

test_that("buildSimulations applies the project default solver settings", {
  # Regression for #1252: with ospsuite 13 the project's settings must reach
  # `simulation$solver`, there being no field for them on
  # `SimulationRunOptions`.
  project <- .testProject()
  project$defaultSolverSettings <- list(
    checkForNegativeValues = FALSE,
    relTol = 1e-7
  )

  built <- buildSimulations(project, scenarios = "testscenario")
  expect_false(built$testscenario$simulation$solver$checkForNegativeValues)
  expect_identical(built$testscenario$simulation$solver$relTol, 1e-7)

  # Passing run options cannot disturb them: the two are separate arguments
  # holding separate concerns (#408).
  built <- buildSimulations(
    project,
    scenarios = "testscenario",
    simulationRunOptions = ospsuite::SimulationRunOptions$new()
  )
  expect_false(built$testscenario$simulation$solver$checkForNegativeValues)
  expect_identical(built$testscenario$simulation$solver$relTol, 1e-7)
})

test_that("runScenarios passes simulationRunOptions straight through", {
  # How the run is executed is never project data, so there is nothing to fall
  # back on and nothing to merge: the caller's object reaches
  # `.prepareScenario()` as it stands, and no argument leaves the ospsuite
  # defaults in place. Capture-then-abort mock, no native simulation.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  project$defaultSolverSettings <- list(relTol = 1e-7)

  captured <- NULL
  local_mocked_bindings(
    .prepareScenario = function(scenario, project, ..., simulationRunOptions) {
      captured <<- simulationRunOptions
      stop("stop before simulating")
    }
  )

  expect_error(
    .runScenariosFromProject(project, scenarioNames = "testscenario"),
    "stop before simulating"
  )
  expect_null(captured)

  callerOptions <- ospsuite::SimulationRunOptions$new(numberOfCores = 5)
  expect_error(
    .runScenariosFromProject(
      project,
      scenarioNames = "testscenario",
      simulationRunOptions = callerOptions
    ),
    "stop before simulating"
  )
  expect_identical(captured, callerOptions)
})

test_that("runScenarios threads stopIfParameterNotFound through to .prepareScenario", {
  # The public arg must reach the per-scenario prep. Same capture-then-abort
  # mock, no native simulation. Default is TRUE; an explicit FALSE must win.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()

  captured <- NULL
  local_mocked_bindings(
    .prepareScenario = function(
      scenario,
      project,
      ...,
      stopIfParameterNotFound
    ) {
      captured <<- stopIfParameterNotFound
      stop("stop before simulating")
    }
  )

  expect_error(
    runScenarios(project, scenarios = "testscenario"),
    "stop before simulating"
  )
  expect_true(captured)

  expect_error(
    runScenarios(
      project,
      scenarios = "testscenario",
      stopIfParameterNotFound = FALSE
    ),
    "stop before simulating"
  )
  expect_false(captured)
})

test_that(".collectScenarioResult aborts on a failed scenario when stopIfFails is TRUE", {
  scenario <- list(id = "s1", outputPaths = NULL)
  expect_error(
    .collectScenarioResult(
      scenario = scenario,
      simulation = NULL,
      results = NULL,
      population = NULL,
      stopIfFails = TRUE
    ),
    regexp = "No simulation results could be computed"
  )
})

test_that(".collectScenarioResult warns and returns NULL outputValues when stopIfFails is FALSE", {
  scenario <- list(id = "s1", outputPaths = NULL)
  # A scenario that built (non-NULL simulation) but produced no results. A
  # NULL simulation instead means a build-time skip, which already warned.
  expect_warning(
    out <- .collectScenarioResult(
      scenario = scenario,
      simulation = structure(list(id = "sim1"), class = "Simulation"),
      results = NULL,
      population = NULL,
      stopIfFails = FALSE
    ),
    regexp = "No simulation results could be computed"
  )
  expect_null(out$outputValues)
  expect_null(out$results)
})

test_that(".collectScenarioResult does not warn again for a build-time skip", {
  # A NULL simulation means the scenario never built; `.buildScenarioSimulations()`
  # already warned, so collection records it silently.
  scenario <- list(id = "s1", outputPaths = NULL)
  expect_no_warning(
    out <- .collectScenarioResult(
      scenario = scenario,
      simulation = NULL,
      results = NULL,
      population = NULL,
      stopIfFails = FALSE
    )
  )
  expect_null(out$simulation)
  expect_null(out$outputValues)
})

test_that("runScenarios aborts by default when a scenario simulation produces no results", {
  # Force a failed run without native infra: mock the runner to return a NULL
  # result for every simulation id it is handed.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  local_mocked_bindings(
    runSimulations = .mockNoResults,
    .package = "ospsuite"
  )
  expect_error(
    runScenarios(project, scenarios = "testscenario"),
    regexp = "No simulation results could be computed"
  )
})

test_that(".buildScenarioSimulations aborts on a build-time failure by default", {
  project <- .testProject()
  addScenario(project, "second", modelFile = "Aciclovir.pkml")
  local_mocked_bindings(
    .prepareScenario = function(scenario, ...) {
      if (scenario$id == "second") {
        cli::cli_abort("boom: missing model parameter path")
      }
      list(simulation = NULL, population = NULL)
    }
  )
  expect_error(
    .buildScenarioSimulations(project, stopIfFails = TRUE),
    regexp = "boom: missing model parameter path"
  )
})

test_that(".buildScenarioSimulations skips a build-time failure when stopIfFails is FALSE", {
  project <- .testProject()
  addScenario(project, "second", modelFile = "Aciclovir.pkml")
  local_mocked_bindings(
    .prepareScenario = function(scenario, ...) {
      if (scenario$id == "second") {
        cli::cli_abort("boom: missing model parameter path")
      }
      list(simulation = NULL, population = NULL)
    }
  )
  expect_warning(
    built <- .buildScenarioSimulations(project, stopIfFails = FALSE),
    regexp = "Could not build .*second.*skipping"
  )
  # The good scenario built; the broken one is a NULL entry, not an abort.
  expect_false(is.null(built$prepared$testscenario))
  expect_null(built$prepared$second)
})

test_that("runScenarios(stopIfFails = FALSE) skips a build-time failure and collects it as no-results", {
  # A scenario failing at build time is surfaced-and-skipped, not fatal: the
  # run reaches result collection, where the skipped scenario records no
  # results. `testscenario` builds for real (native infra) and the mocked
  # runner returns NULL for it, so both scenarios collect as no-results. The
  # broken scenario carries `outputPaths` so collection would call
  # getAllQuantitiesMatching() on its (NULL) simulation; a skipped scenario
  # must not crash there.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  addScenario(
    project,
    "second",
    modelFile = "does-not-exist.pkml",
    outputPaths = "aciclovir_pvb"
  )
  local_mocked_bindings(
    runSimulations = .mockNoResults,
    .package = "ospsuite"
  )
  out <- suppressWarnings(
    runScenarios(project, stopIfFails = FALSE)
  )
  expect_true(all(c("testscenario", "second") %in% names(out)))
  # The unaffected scenario really built (not skipped into the same NULL shape).
  expect_s3_class(out$testscenario$simulation, "Simulation")
  expect_null(out$second$simulation)
  expect_null(out$second$outputValues)
})

# Point the fixture's population scenario at an individual the project does
# not define, a misspelling a hand edit of its definition file could leave.
.misspellPopulationScenarioIndividual <- function(project) {
  scenarios <- .getSection(project, "scenarios")
  scenarios$populationscenario$individual <- "indiv_1"
  .setSection(project, "scenarios", scenarios)
}

test_that("runScenarios stops on a requested scenario's undefined individual", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  .misspellPopulationScenarioIndividual(project)

  expect_snapshot(
    error = TRUE,
    runScenarios(project, scenarios = "populationscenario")
  )
})

test_that("buildSimulations(stopIfFails = FALSE) leaves out a scenario with an undefined individual", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  .misspellPopulationScenarioIndividual(project)

  expect_snapshot(
    built <- buildSimulations(
      project,
      scenarios = c("testscenario", "populationscenario"),
      stopIfFails = FALSE
    )
  )
  expect_null(built$populationscenario)
  expect_s3_class(built$testscenario$simulation, "Simulation")
})

test_that("runScenarios runs a scenario next to one with an undefined individual", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  .misspellPopulationScenarioIndividual(project)

  expect_message(
    out <- runScenarios(project, scenarios = "testscenario"),
    "1 more critical error in definitions this call does not use"
  )
  expect_false(is.null(out$testscenario$results))
})

test_that("runScenarios(stopIfFails = FALSE) never builds a scenario with an undefined individual", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  .misspellPopulationScenarioIndividual(project)

  warnings <- character()
  out <- withCallingHandlers(
    runScenarios(
      project,
      scenarios = c("testscenario", "populationscenario"),
      stopIfFails = FALSE
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_match(
    warnings[[1]],
    "leaves out 1 scenario that uses a definition with a critical",
    fixed = TRUE
  )
  expect_null(out$populationscenario$simulation)
  expect_null(out$populationscenario$results)
  expect_false(is.null(out$testscenario$results))
})

test_that("runScenarios() stops on a requested scenario the project does not define", {
  project <- .testProject()
  expect_snapshot(
    error = TRUE,
    runScenarios(project, scenarios = c("testscenario", "testscenari"))
  )
})

test_that("buildSimulations(stopIfFails = FALSE) skips a requested scenario the project does not define", {
  project <- .testProject()
  expect_snapshot(
    built <- buildSimulations(
      project,
      scenarios = c("testscenario", "testscenari"),
      stopIfFails = FALSE
    )
  )
  expect_named(built, "testscenario")
  expect_s3_class(built$testscenario$simulation, "Simulation")
})

test_that("runScenarios(stopIfFails = FALSE) closes by naming every scenario that produced no results", {
  # Every scenario gets an entry whatever happened to it, so the run has to say
  # which ones to leave out: the per-scenario warnings are easy to lose in a
  # large batch, and reaching into a skipped entry is what kills a downstream
  # call (#1213).
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  addScenario(project, "second", modelFile = "does-not-exist.pkml")
  local_mocked_bindings(runSimulations = .mockNoResults, .package = "ospsuite")

  warnings <- character()
  out <- withCallingHandlers(
    runScenarios(project, stopIfFails = FALSE),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  summary <- grep("produced no results", warnings, value = TRUE)
  expect_length(summary, 1)
  expect_match(summary, "second")
  # And the documented way to pick out the scenarios that ran.
  expect_named(Filter(\(x) !is.null(x$results), out), character(0))
})

test_that("runScenarios(stopIfFails = FALSE) names only the scenarios that produced no results", {
  # The closing warning once named every requested scenario, because its
  # template was glued in the raising frame, where `scenarioNames` holds them
  # all. A name with braces must also come through as written.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  addScenario(project, "broken_{1}", modelFile = "does-not-exist.pkml")

  warnings <- character()
  out <- withCallingHandlers(
    runScenarios(
      project,
      scenarios = c("testscenario", "broken_{1}"),
      stopIfFails = FALSE
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_named(Filter(\(x) !is.null(x$results), out), "testscenario")
  summary <- grep("produced no results", warnings, value = TRUE)
  expect_length(summary, 1)
  expect_match(summary, "1 of the scenarios", fixed = TRUE)
  expect_match(summary, "\"broken_{1}\"", fixed = TRUE)
  expect_no_match(summary, "testscenario", fixed = TRUE)
})

test_that("a build failure under stopIfFails = TRUE names the scenario", {
  # A build error from the backend names neither the scenario nor the file, so a
  # batch of scenarios gave nothing to act on (#1213). The abort now carries the
  # scenario's name, with the underlying error as its cause.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  addScenario(project, "second", modelFile = "Aciclovir.pkml")
  local_mocked_bindings(
    .prepareScenario = function(scenario, ...) {
      if (scenario$id == "second") {
        cli::cli_abort("a backend message naming nothing")
      }
      list(simulation = NULL, population = NULL)
    }
  )
  err <- expect_error(runScenarios(project))
  expect_match(conditionMessage(err), "second")
  expect_match(conditionMessage(err), "a backend message naming nothing")
})

test_that("a parameter-set and an initial-condition path the model lacks are named", {
  # `stopIfFails` skips the whole scenario. The argument that skips only the
  # missing paths is `stopIfParameterNotFound`, so the abort names the
  # scenario, every missing path from the project, and that argument.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  addParameterSet(project, "typoset")
  suppressMessages(
    addParameterEntry(project, "typoset", "Organism|Liverr", "Volume", 1, "l")
  )
  addInitialConditions(project, "typoic")
  suppressMessages(
    addInitialConditionEntry(
      project,
      "typoic",
      "Organism|VenousBlood|Plasma|Aciclovirr",
      7,
      "µmol"
    )
  )
  setScenario(
    project,
    "testscenario",
    parameterSets = "typoset",
    initialConditions = "typoic"
  )
  expect_snapshot(
    runScenarios(project, scenarios = "testscenario"),
    error = TRUE
  )
})

test_that("a single customParams value and unit are used for every path", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  paths <- c("Organism|Liver|Volume", "Organism|Kidney|Volume")
  built <- buildSimulations(
    project,
    scenarios = "testscenario",
    customParams = list(paths = paths, values = 0.5, units = "l")
  )
  expect_equal(
    ospsuite::getQuantityValuesByPath(
      paths,
      built$testscenario$simulation,
      units = c("l", "l")
    ),
    c(0.5, 0.5)
  )
})

test_that("customParams values of another length stop with the field named", {
  # Two values for three paths would otherwise be reused silently when the
  # scenario has parameter sets, giving the third path the first value.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  expect_snapshot(
    buildSimulations(
      project,
      scenarios = "testscenario",
      customParams = list(
        paths = c(
          "Organism|Liver|Volume",
          "Organism|Kidney|Volume",
          "Organism|Brain|Volume"
        ),
        values = c(0.5, 0.6),
        units = "l"
      )
    ),
    error = TRUE
  )
})

test_that("a modelFile that is still a Git LFS pointer is named as one", {
  # Projects that keep their models in LFS reach the backend as malformed XML
  # when the clone has no `git lfs pull`, and the .NET exception names neither
  # the file nor the reason (#1213).
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  pointer <- file.path(project$paths$simulationsFolder, "pointer.pkml")
  writeLines(
    c(
      "version https://git-lfs.github.com/spec/v1",
      "oid sha256:0000000000000000000000000000000000000000000000000000000000000000",
      "size 12345"
    ),
    pointer
  )
  setScenario(project, "testscenario", modelFile = "pointer.pkml")

  expect_snapshot(
    error = TRUE,
    runScenarios(project, scenarios = "testscenario"),
    transform = .redactTestProjectDir
  )
})

test_that("a scenario skipped at build time warns once, not twice", {
  # The build-time warning already names the scenario; the no-results
  # collection must not warn a second time for the same event.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  addScenario(project, "second", modelFile = "does-not-exist.pkml")
  local_mocked_bindings(runSimulations = .mockNoResults, .package = "ospsuite")
  warnings <- character()
  withCallingHandlers(
    runScenarios(project, scenarios = "second", stopIfFails = FALSE),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(grep("Could not build", warnings), 1)
  expect_length(grep("No simulation results could be computed", warnings), 0)
})

test_that("runScenarios builds an individual that carries no age or height", {
  # An animal individual legitimately carries only a weight. Passing an absent
  # age/height through `as.double()` would yield `numeric(0)` and crash
  # `createIndividualCharacteristics()`. Clearing age/height here and reaching
  # the "no results" path (the run is short-circuited by the mocked runner)
  # proves the individual-characteristics build succeeded.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  setIndividual(project, "indiv1", age = NULL, height = NULL)
  local_mocked_bindings(
    runSimulations = .mockNoResults,
    .package = "ospsuite"
  )
  # Two warnings: the per-scenario one, and the batch summary naming every
  # scenario that produced nothing.
  expect_warning(
    expect_warning(
      out <- runScenarios(
        project,
        scenarios = "testscenario",
        stopIfFails = FALSE
      ),
      regexp = "No simulation results could be computed"
    ),
    regexp = "produced no results"
  )
  # A built simulation (not a build-time skip) proves the age/height-less
  # individual made it through `createIndividualCharacteristics()`.
  expect_s3_class(out$testscenario$simulation, "Simulation")
})

test_that(".readOntogeniesFromList reads two ontogenies in every stored shape", {
  # The field reaches the runner in three shapes: one entry per ontogeny as a
  # character vector (the authoring shape), a single comma-joined cell (the
  # Excel spelling), and a list (what a JSON array parses to). All three must
  # yield the same two `MoleculeOntogeny` objects; testing the vector for
  # NA-ness first aborted on the vector length before reading any ontogeny.
  expected <- list(
    c(molecule = "CYP3A4", ontogeny = "CYP3A4"),
    c(molecule = "CYP2D6", ontogeny = "CYP2C8")
  )
  asPairs <- function(ontogenies) {
    lapply(ontogenies, function(o) {
      c(molecule = o$molecule, ontogeny = o$ontogeny)
    })
  }
  for (stored in list(
    c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8"),
    "CYP3A4:CYP3A4,CYP2D6:CYP2C8",
    "CYP3A4:CYP3A4, CYP2D6:CYP2C8",
    list("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  )) {
    expect_identical(asPairs(.readOntogeniesFromList(stored)), expected)
  }
})

test_that(".readOntogeniesFromList treats an unspecified field as no ontogenies", {
  expect_null(.readOntogeniesFromList(NULL))
  expect_null(.readOntogeniesFromList(NA))
  expect_null(.readOntogeniesFromList(""))
  expect_null(.readOntogeniesFromList(character(0)))
  # A trailing separator leaves a blank entry, which is nothing rather than a
  # malformed pair.
  expect_length(.readOntogeniesFromList("CYP3A4:CYP3A4,"), 1)
})

test_that("runScenarios builds an individual carrying two protein ontogenies", {
  # Two ontogenies on one individual, stored one entry per ontogeny. Reaching
  # the "no results" path (the run is short-circuited by the mocked runner)
  # proves both were read and `createIndividualCharacteristics()` accepted them.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  setIndividual(
    project,
    "indiv1",
    proteinOntogenies = c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  )
  local_mocked_bindings(runSimulations = .mockNoResults, .package = "ospsuite")
  # Two warnings: the per-scenario one, and the batch summary naming every
  # scenario that produced nothing.
  expect_warning(
    expect_warning(
      out <- runScenarios(
        project,
        scenarios = "testscenario",
        stopIfFails = FALSE
      ),
      regexp = "No simulation results could be computed"
    ),
    regexp = "produced no results"
  )
  expect_s3_class(out$testscenario$simulation, "Simulation")
})

test_that("runScenarios with stopIfFails = FALSE warns and returns NULL outputValues", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  local_mocked_bindings(
    runSimulations = .mockNoResults,
    .package = "ospsuite"
  )
  # Two warnings: the per-scenario one, and the batch summary naming every
  # scenario that produced nothing.
  expect_warning(
    expect_warning(
      out <- runScenarios(
        project,
        scenarios = "testscenario",
        stopIfFails = FALSE
      ),
      regexp = "No simulation results could be computed"
    ),
    regexp = "produced no results"
  )
  expect_null(out$testscenario$outputValues)
})

test_that(".parameterSetToStructure flattens record-shape into paths/values/units", {
  records <- list(
    list(
      containerPath = "A|B",
      parameterName = "P1",
      value = 1.5,
      units = "mg"
    ),
    list(containerPath = "A|C", parameterName = "P2", value = 2, units = NULL)
  )
  out <- .parameterSetToStructure(records)
  expect_equal(out$paths, c("A|B|P1", "A|C|P2"))
  expect_equal(out$values, c(1.5, 2))
  expect_equal(out$units, c("mg", ""))
})

test_that(".parameterSetToStructure returns NULL on empty input", {
  expect_null(.parameterSetToStructure(NULL))
  expect_null(.parameterSetToStructure(list()))
})

test_that(".mergeScenarioParameters returns NULL when no layer contributes", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario"]]
  scenario$parameterSets <- NULL
  scenario$individual <- NULL
  scenario["application"] <- list(NULL)
  expect_null(
    .mergeScenarioParameters(scenario, project, customParams = NULL)
  )
})

test_that(".mergeScenarioParameters layer 1 (scenario parameterSets) iterates listed groups in order", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario_steadystate"]]
  scenario$individual <- NULL
  scenario["application"] <- list(NULL)
  merged <- .mergeScenarioParameters(scenario, project, NULL)
  expect_true("Organism|Liver|EHC continuous fraction" %in% merged$paths)
  expect_true("Aciclovir|Lipophilicity" %in% merged$paths)
})

test_that(".mergeScenarioParameters layer 3 (application) overrides layer 1 on overlapping path", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario"]]
  parameterSets <- .getSection(project, "parameterSets")
  parameterSets$global <- list(
    list(
      containerPath = "OverlapContainer",
      parameterName = "OverlapParam",
      value = 1,
      units = NULL
    )
  )
  parameterSets$override <- list(
    list(
      containerPath = "OverlapContainer",
      parameterName = "OverlapParam",
      value = 99,
      units = NULL
    )
  )
  .setSection(project, "parameterSets", parameterSets)
  apps <- .getSection(project, "applications")
  apps$aciclovir_iv_250mg$parameterSets <- list("override")
  .setSection(project, "applications", apps)
  scenario$individual <- NULL
  merged <- .mergeScenarioParameters(scenario, project, NULL)
  idx <- match("OverlapContainer|OverlapParam", merged$paths)
  expect_equal(merged$values[idx], 99)
})

test_that(".mergeScenarioParameters layer 4 (customParams) wins over all earlier layers", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario"]]
  customParams <- list(
    paths = "Organism|Liver|EHC continuous fraction",
    values = 42,
    units = ""
  )
  merged <- .mergeScenarioParameters(scenario, project, customParams)
  idx <- match("Organism|Liver|EHC continuous fraction", merged$paths)
  expect_equal(merged$values[idx], 42)
})

test_that(".mergeScenarioParameters skips application layer when application is NULL", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario"]]
  scenario["application"] <- list(NULL)
  scenario$parameterSets <- NULL
  scenario$individual <- NULL
  expect_null(
    .mergeScenarioParameters(scenario, project, NULL)
  )
})

test_that(".mergeScenarioParameters errors when application is set but unknown", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario"]]
  scenario$application <- "DoesNotExist"
  expect_error(
    .mergeScenarioParameters(scenario, project, NULL),
    regexp = "DoesNotExist"
  )
})

test_that(".mergeScenarioParameters silently skips an unknown parameterSets group", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario"]]
  scenario$parameterSets <- c("global", "DoesNotExist")
  scenario$individual <- NULL
  scenario["application"] <- list(NULL)
  merged <- .mergeScenarioParameters(scenario, project, NULL)
  expect_true("Organism|Liver|EHC continuous fraction" %in% merged$paths)
})

test_that(".mergeScenarioParameters silently skips an unknown individual parameter-set id", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario"]]
  individuals <- .getSection(project, "individuals")
  individuals[[1L]]$parameterSets <- list(
    "indiv1_default",
    "DoesNotExist"
  )
  .setSection(project, "individuals", individuals)
  scenario$parameterSets <- NULL
  scenario["application"] <- list(NULL)
  merged <- .mergeScenarioParameters(scenario, project, NULL)
  expect_true("Organism|Kidney|GFR" %in% merged$paths)
})

test_that(".mergeScenarioParameters silently skips an unknown application parameter-set id", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario"]]
  apps <- .getSection(project, "applications")
  apps$aciclovir_iv_250mg$parameterSets <- list(
    "aciclovir_iv_250mg_default",
    "DoesNotExist"
  )
  .setSection(project, "applications", apps)
  scenario$parameterSets <- NULL
  scenario$individual <- NULL
  merged <- .mergeScenarioParameters(scenario, project, NULL)
  expect_true(
    "Events|IV 250mg 10min|No formulation|Application_1|ProtocolSchemaItem|Dose" %in%
      merged$paths
  )
})

# Species defaults vs. user parameters ----
#
# The species constants of the PK-Sim individual and the user's own parameters
# are applied separately, with opposite strictness. Both halves are asserted on
# the same Rat scenario, since the point is that one run treats the two
# differently.

test_that("a species parameter the model lacks does not stop the build", {
  # The Rat building block carries `Organism|EndogenousIgG|...`, which the
  # human Aciclovir fixture has no container for. Building under the default
  # `stopIfParameterNotFound = TRUE` must still succeed and stay silent: the
  # building block describes every model of the species, so a path this model
  # lacks is normal. Needing `stopIfParameterNotFound = FALSE` here would be
  # the regression.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .useRatIndividual(.testProject())
  expect_no_warning(
    built <- buildSimulations(project, scenarios = "testscenario")
  )
  expect_s3_class(built$testscenario$simulation, "Simulation")
  # A species constant that only the individual building block provides
  expect_equal(
    getParameter(
      "Organism|Lumen|ColonAscendens|Bile Salt concentration",
      built$testscenario$simulation
    )$value,
    5000
  )
})

test_that("the species constants are applied once, not once per layer", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .useRatIndividual(.testProject())
  applied <- 0L
  local_mocked_bindings(
    .speciesParametersFromBuildingBlock = function(
      individualCharacteristics,
      simulation
    ) {
      applied <<- applied + 1L
      list(paths = character(0), values = numeric(0), units = character(0))
    }
  )
  buildSimulations(project, scenarios = "testscenario")
  expect_identical(applied, 1L)
})

test_that("a user parameter path the model lacks still stops the build", {
  # The other half: silently ignoring a path the user wrote themselves would
  # hide a real mistake in their project, so the merged user layers stay strict
  # even though the species constants above do not.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .useRatIndividual(.testProject())
  expect_snapshot(
    buildSimulations(
      project,
      scenarios = "testscenario",
      customParams = list(
        paths = "Organism|NoSuchContainer|NoSuchParameter",
        values = 1,
        units = ""
      )
    ),
    error = TRUE
  )
})

# Initial conditions merge ----

test_that(".initialConditionSetToStructure flattens records into paths/values/units", {
  records <- list(
    list(path = "Organism|A", value = 1.5, unit = "mg/l"),
    list(path = "Organism|B", value = 2, unit = NULL)
  )
  out <- .initialConditionSetToStructure(records)
  expect_equal(out$paths, c("Organism|A", "Organism|B"))
  expect_equal(out$values, c(1.5, 2))
  expect_equal(out$units, c("mg/l", ""))
})

test_that(".initialConditionSetToStructure returns NULL on empty input", {
  expect_null(.initialConditionSetToStructure(NULL))
  expect_null(.initialConditionSetToStructure(list()))
})

test_that(".mergeScenarioInitialConditions returns NULL when no set is referenced", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["testscenario"]]
  scenario$initialConditions <- NULL
  expect_null(
    .mergeScenarioInitialConditions(scenario, project)
  )
})

test_that(".mergeScenarioInitialConditions folds referenced sets last-write-wins", {
  project <- .testProject()
  addInitialConditions(project, "icset")
  suppressMessages(
    addInitialConditionEntry(
      project,
      "icset",
      path = c("Organism|A", "Organism|B"),
      value = c(1, 2),
      unit = c("mg/l", "µmol/l")
    )
  )
  scenario <- project$definitions$scenarios[["testscenario"]]
  scenario$initialConditions <- "icset"
  merged <- .mergeScenarioInitialConditions(scenario, project)
  expect_equal(merged$paths, c("Organism|A", "Organism|B"))
  expect_equal(merged$values, c(1, 2))
})

test_that(".mergeScenarioInitialConditions silently skips an unknown set id", {
  project <- .testProject()
  addInitialConditions(project, "icset")
  suppressMessages(
    addInitialConditionEntry(project, "icset", "Organism|A", 1, "mg/l")
  )
  scenario <- project$definitions$scenarios[["testscenario"]]
  scenario$initialConditions <- c("icset", "DoesNotExist")
  merged <- .mergeScenarioInitialConditions(scenario, project)
  expect_equal(merged$paths, "Organism|A")
})

test_that(".runScenariosFromProject returns the documented per-scenario list shape (individual)", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  out <- .runScenariosFromProject(
    project,
    scenarioNames = "testscenario"
  )
  expect_named(out, "testscenario")
  expect_named(
    out$testscenario,
    c("simulation", "results", "outputValues", "population")
  )
  expect_s3_class(out$testscenario$simulation, "Simulation")
  expect_null(out$testscenario$population)
})

test_that(".runScenariosFromProject runs a steady-state scenario without error", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  out <- .runScenariosFromProject(
    project,
    scenarioNames = "testscenario_steadystate"
  )
  expect_s3_class(out$testscenario_steadystate$simulation, "Simulation")
})

test_that(".runScenariosFromProject applies a scenario's initialConditions", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  path <- "Organism|VenousBlood|Plasma|Aciclovir"
  addInitialConditions(project, "icset")
  suppressMessages(
    addInitialConditionEntry(project, "icset", path, 7, "µmol")
  )
  setScenario(project, "testscenario", initialConditions = "icset")

  out <- .runScenariosFromProject(
    project,
    scenarioNames = "testscenario"
  )
  applied <- ospsuite::getQuantityValuesByPath(
    quantityPaths = path,
    simulation = out$testscenario$simulation,
    units = "µmol"
  )
  expect_equal(applied, 7)
})

test_that(".runScenariosFromProject runs a population scenario and attaches a Population", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  out <- .runScenariosFromProject(
    project,
    scenarioNames = "populationscenario"
  )
  expect_s3_class(out$populationscenario$population, "Population")
})

test_that(".runScenariosFromProject runs a CSV-population scenario and attaches a Population", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  out <- .runScenariosFromProject(
    project,
    scenarioNames = "populationscenariofromcsv"
  )
  expect_s3_class(out$populationscenariofromcsv$population, "Population")
})

test_that(".runScenariosFromProject errors on unknown scenarioNames", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  # The non-canonical name is deliberate: the abort must name the id the
  # project would have filed it under, and the canonicalization says so.
  expect_warning(
    expect_error(
      .runScenariosFromProject(project, scenarioNames = "NopeNope"),
      regexp = "nopenope"
    ),
    "Canonicalized 1 id"
  )
})

# .buildScenarioSimulations ----

test_that(".buildScenarioSimulations resolves NULL to every scenario and returns the prep shape", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  # Building every scenario includes the fixture's two population scenarios,
  # which share one population id and resolve it two ways; that warning is
  # asserted on its own below.
  built <- suppressWarnings(.buildScenarioSimulations(project))
  expect_setequal(built$scenarioNames, names(project$definitions$scenarios))
  expect_named(built$prepared, built$scenarioNames)
  first <- built$prepared[[1]]
  expect_named(first, c("simulation", "population"))
  expect_s3_class(first$simulation, "Simulation")
})

test_that(".buildScenarioSimulations errors on an unknown scenario name", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  # The non-canonical name is deliberate: the abort must name the id the
  # project would have filed it under, and the canonicalization says so.
  expect_warning(
    expect_error(
      .buildScenarioSimulations(project, scenarioNames = "NopeNope"),
      regexp = "nopenope"
    ),
    "Canonicalized 1 id"
  )
})

test_that(".buildScenarioSimulations matches a scenario name case-insensitively and warns on the rewrite", {
  # A caller passing the mixed-case name they authored with resolves to the
  # canonical (lowercased) id the scenario is filed under; the rewrite warns,
  # naming the id it resolved to, so a mistyped label is surfaced.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  canonical <- names(project$definitions$scenarios)[[1]]
  built <- NULL
  expect_warning(
    built <- .buildScenarioSimulations(
      project,
      scenarioNames = toupper(canonical)
    ),
    regexp = canonical
  )
  expect_identical(built$scenarioNames, canonical)
})

test_that(".buildScenarioSimulations shares one build cache across scenarios in a call", {
  # Two scenarios referencing the same individual must build its
  # IndividualCharacteristics once, not once per scenario.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  duplicateScenario(project, "testscenario", "testscenario_twin")

  built <- 0L
  realCreateIC <- ospsuite::createIndividualCharacteristics
  local_mocked_bindings(
    createIndividualCharacteristics = function(...) {
      built <<- built + 1L
      realCreateIC(...)
    },
    .package = "ospsuite"
  )
  .buildScenarioSimulations(
    project,
    scenarioNames = c("testscenario", "testscenario_twin")
  )
  expect_identical(built, 1L)
})

# Steady state ----

# A stand-in for the one thing `.applyScenarioSteadyState()` reads off the
# simulation, so the tests below need no PK-Sim model loaded.
.fakeSimulation <- function(id = "sim1") {
  list(id = id)
}

test_that(".applyScenarioSteadyState is a no-op when the scenario does not ask for one", {
  called <- FALSE
  local_mocked_bindings(
    getSteadyState = function(...) {
      called <<- TRUE
      list()
    },
    .package = "ospsuite"
  )
  scenario <- Scenario(id = "sc", modelFile = "m.pkml", steadyState = FALSE)
  simulation <- .fakeSimulation()

  expect_identical(
    .applyScenarioSteadyState(simulation, scenario, NULL),
    simulation
  )
  expect_false(called)
})

test_that(".applyScenarioSteadyState solves at the scenario's time and writes the values back", {
  solved <- NULL
  written <- NULL
  local_mocked_bindings(
    getSteadyState = function(
      simulations,
      steadyStateTime,
      ignoreIfFormula,
      simulationRunOptions
    ) {
      solved <<- list(
        simulations = simulations,
        steadyStateTime = steadyStateTime,
        ignoreIfFormula = ignoreIfFormula,
        simulationRunOptions = simulationRunOptions
      )
      # `getSteadyState()` answers one entry per simulation it was handed. The
      # entry for the simulation under test comes second, so reading the result
      # positionally instead of by id picks up the other simulation's values.
      list(
        other = list(paths = "Organism|B", values = 99),
        sim1 = list(paths = c("Organism|A"), values = 3.5)
      )
    },
    setQuantityValuesByPath = function(quantityPaths, values, simulation) {
      written <<- list(
        quantityPaths = quantityPaths,
        values = values,
        simulation = simulation
      )
      invisible(NULL)
    },
    .package = "ospsuite"
  )
  scenario <- Scenario(
    id = "sc",
    modelFile = "m.pkml",
    steadyState = TRUE,
    steadyStateTime = 600,
    overwriteFormulasInSS = FALSE
  )
  simulation <- .fakeSimulation()
  runOptions <- ospsuite::SimulationRunOptions$new(numberOfCores = 1)

  .applyScenarioSteadyState(simulation, scenario, runOptions)

  expect_identical(solved$simulations, list(simulation))
  expect_identical(solved$steadyStateTime, list(600))
  expect_identical(solved$simulationRunOptions, runOptions)
  # The scenario's `overwriteFormulasInSS` is the inverse of `ignoreIfFormula`:
  # off means a formula-valued start value is left alone.
  expect_true(solved$ignoreIfFormula)

  # The solved values land on the simulation, keyed by its own id.
  expect_identical(written$quantityPaths, c("Organism|A"))
  expect_identical(written$values, 3.5)
  expect_identical(written$simulation, simulation)
})

test_that(".applyScenarioSteadyState overwrites formulas when the scenario says so", {
  ignoreIfFormula <- NULL
  local_mocked_bindings(
    getSteadyState = function(simulations, steadyStateTime, ...) {
      ignoreIfFormula <<- list(...)$ignoreIfFormula
      list(sim1 = list(paths = character(), values = numeric()))
    },
    setQuantityValuesByPath = function(...) invisible(NULL),
    .package = "ospsuite"
  )
  scenario <- Scenario(
    id = "sc",
    modelFile = "m.pkml",
    steadyState = TRUE,
    steadyStateTime = 600,
    overwriteFormulasInSS = TRUE
  )

  .applyScenarioSteadyState(.fakeSimulation(), scenario, NULL)
  expect_false(ignoreIfFormula)
})

# Population source resolution ----

test_that(".resolveScenarioPopulation resolves a programmatic entry from the runtime store", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  pc <- ospsuite::createPopulationCharacteristics(
    species = ospsuite::Species$Human,
    population = ospsuite::HumanPopulation$Asian_Tanaka_1996,
    numberOfIndividuals = 2L,
    proportionOfFemales = 50
  )
  pop <- ospsuite::createPopulation(pc)$population

  suppressWarnings(removePopulation(project, "testpopulation"))
  addPopulation(project, "testpopulation", pop)

  out <- .runScenariosFromProject(
    project,
    scenarioNames = "populationscenario"
  )
  expect_identical(out$populationscenario$population, pop)
})

test_that(".resolveScenarioPopulation aborts on an unresolved programmatic entry", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  # A programmatic sentinel with no backing object (as after a reload):
  # replace the existing spec entry so the lookup hits the sentinel.
  populations <- .getSection(project, "populations")
  populations[["testpopulation"]] <- .asPopulationSource(list(
    type = "programmatic"
  ))
  .setSection(project, "populations", populations)
  scenario <- project$definitions$scenarios[["populationscenario"]]
  cache <- new.env(parent = emptyenv())
  cache$populations <- list()
  expect_error(
    .resolveScenarioPopulation(scenario, project, cache),
    regexp = "injected in a previous session"
  )
})

test_that(".resolveScenarioPopulation keeps a spec and a csv population apart under one id, in either order", {
  # `populationscenario` and `populationscenariofromcsv` share the population id
  # `testpopulation`, and only the second sets `readPopulationFromCSV`, so one id
  # resolves two ways in one batch. Cached on the id alone, whichever scenario
  # ran first won and both got its population. The spec is set to 7 individuals
  # against the fixture csv's 2 so a crossover is visible in the counts.
  withr::local_options(lifecycle_verbosity = "quiet")
  counts <- function(scenarioNames) {
    project <- .testProject()
    setPopulation(project, "testpopulation", numberOfIndividuals = 7)
    built <- suppressWarnings(
      .buildScenarioSimulations(project, scenarioNames = scenarioNames)
    )
    vapply(built$prepared, function(p) p$population$count, integer(1))
  }

  specFirst <- counts(c("populationscenario", "populationscenariofromcsv"))
  csvFirst <- counts(c("populationscenariofromcsv", "populationscenario"))

  expect_identical(specFirst[["populationscenario"]], 7L)
  expect_identical(specFirst[["populationscenariofromcsv"]], 2L)
  expect_identical(csvFirst[["populationscenario"]], 7L)
  expect_identical(csvFirst[["populationscenariofromcsv"]], 2L)
})

test_that(".resolveScenarioPopulation warns when one id resolves two ways in a run", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  cache <- new.env(parent = emptyenv())
  cache$populations <- list()

  .resolveScenarioPopulation(
    project$definitions$scenarios[["populationscenario"]],
    project,
    cache
  )
  expect_snapshot(
    invisible(.resolveScenarioPopulation(
      project$definitions$scenarios[["populationscenariofromcsv"]],
      project,
      cache
    ))
  )
})

test_that(".resolveScenarioPopulation gives an injected population to a readPopulationFromCSV scenario", {
  # A `programmatic` entry carries an explicit `type`, so the scenario flag
  # cannot turn it into a csv read, and its cache key cannot collide with a spec
  # or csv population of the same id.
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  pop <- ospsuite::createPopulation(ospsuite::createPopulationCharacteristics(
    species = ospsuite::Species$Human,
    population = ospsuite::HumanPopulation$European_ICRP_2002,
    numberOfIndividuals = 3L,
    proportionOfFemales = 50
  ))$population
  suppressWarnings(removePopulation(project, "testpopulation"))
  addPopulation(project, "testpopulation", pop)

  built <- .buildScenarioSimulations(
    project,
    scenarioNames = c("populationscenario", "populationscenariofromcsv")
  )
  expect_identical(built$prepared$populationscenario$population, pop)
  expect_identical(built$prepared$populationscenariofromcsv$population, pop)
})

test_that(".resolveScenarioPopulation loads a csv entry from its own file", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  loaded <- structure(list(), class = "Population")
  entry <- .asPopulationSource(list(
    type = "csv",
    file = "custom.csv"
  ))
  file.create(file.path(project$paths$populationsFolder, "custom.csv"))
  .setSection(
    project,
    "populations",
    list(testpopulation = entry)
  )
  scenario <- project$definitions$scenarios[["populationscenario"]]
  cache <- new.env(parent = emptyenv())
  cache$populations <- list()

  seen <- NULL
  local_mocked_bindings(
    loadPopulation = function(path) {
      seen <<- path
      loaded
    },
    .package = "ospsuite"
  )
  result <- .resolveScenarioPopulation(scenario, project, cache)
  expect_identical(result, loaded)
  expect_match(seen, "custom\\.csv$")
})

# Model file resolution ----

test_that("a scenario with an absolute modelFile runs when simulationsFolder is NULL", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  absModel <- normalizePath(file.path(
    project$paths$simulationsFolder,
    "Aciclovir.pkml"
  ))
  setScenario(project, "testscenario", modelFile = absModel)
  project$paths$simulationsFolder <- NULL

  out <- runScenarios(project, scenarios = "testscenario")
  expect_false(is.null(out$testscenario$outputValues))
})

test_that("a relative modelFile with NULL simulationsFolder aborts with a clear message", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  project$paths$simulationsFolder <- NULL
  expect_snapshot(
    error = TRUE,
    runScenarios(project, scenarios = "testscenario")
  )
})

test_that("a relative modelFile that escapes the simulations folder is rejected", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  setScenario(project, "testscenario", modelFile = "../../../../etc/passwd")
  expect_snapshot(
    error = TRUE,
    runScenarios(project, scenarios = "testscenario")
  )
})

# Population file resolution ----

test_that("a CSV-population scenario names the missing csv file rather than failing in the backend", {
  # An absent file used to reach the backend, which aborts with a raw .NET
  # exception naming neither the scenario nor the folder (#1213).
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  file.remove(file.path(
    project$paths$populationsFolder,
    "testpopulation.csv"
  ))
  expect_snapshot(
    error = TRUE,
    runScenarios(project, scenarios = "populationscenariofromcsv"),
    transform = .redactTestProjectDir
  )
})

test_that("a CSV population resolves under the case its file is spelled with", {
  # The id is canonical (lowercase) and the file keeps the author's spelling, so
  # reading it must not depend on a case-insensitive filesystem (#1213).
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  folder <- project$paths$populationsFolder
  file.rename(
    file.path(folder, "testpopulation.csv"),
    file.path(folder, "TestPopulation.csv")
  )
  expect_no_error(
    runScenarios(project, scenarios = "populationscenariofromcsv")
  )
})

test_that("a CSV-population scenario with NULL populationsFolder aborts with a clear message", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  project$paths$populationsFolder <- NULL
  expect_snapshot(
    error = TRUE,
    runScenarios(project, scenarios = "populationscenariofromcsv")
  )
})

# Legacy Excel projects (#1213) ----

# #1213 item 2: the ontogenies the legacy fixture declares are what the runner
# actually receives once the importer reads them, one pair or two, in the
# comma-joined spelling the import folds them into.
test_that("one ontogeny, and a comma-joined pair of them, read fine", {
  expect_length(.readOntogeniesFromList("CYP3A4:CYP3A4"), 1L)
  expect_length(.readOntogeniesFromList("CYP3A4:CYP3A4,CYP2D6:CYP2C8"), 2L)
})

# #1213 item 6: a CSV population entry that names no `file` has its filename
# derived as `<population>.csv`, and the id is canonicalized, which lowercases
# it, while the copied file keeps the mixed case the workbook's author gave it.
# The derived name is matched against the folder listing case-insensitively, so
# the two spellings meet on a case-sensitive filesystem as well.
#
# Asserted on the strings and then on the resolved name, so the test states the
# case mismatch on every platform instead of passing on one and failing on
# another.
test_that("the derived population CSV filename resolves to the mixed-case file on disk", {
  projectDir <- localLegacyExcelProject()
  imported <- importLegacyExcelProject(projectDir)
  scenario <- imported$project$definitions$scenarios[["csvpopscenario"]]

  # The scenario reads its population from CSV, and the entry names no file, so
  # the runner derives one from the id.
  expect_true(scenario$readPopulationFromCSV)
  expect_null(imported$project$definitions$populations[["csvpop"]]$file)

  populationsFolder <- imported$project$paths$populationsFolder
  present <- list.files(populationsFolder)
  derived <- paste0(scenario$population, ".csv")

  expect_identical(present, "CsvPop.csv")
  expect_identical(derived, "csvpop.csv")

  # The two differ in case, and the file the run opens is the one on disk.
  expect_false(derived %in% present)
  expect_identical(
    .populationCsvFileName(scenario$population, populationsFolder),
    "CsvPop.csv"
  )
})

# Seeds ----

test_that("a population with a seed draws the same individuals on every run", {
  project <- .testProject()
  scenario <- project$definitions$scenarios[["populationscenario"]]
  drawWeights <- function() {
    popData <- project$definitions$populations[["testpopulation"]]
    population <- .resolveSpecPopulation(scenario, popData)
    population$getParameterValues("Organism|Weight")
  }

  first <- drawWeights()
  expect_false(identical(first, drawWeights()))

  setPopulation(project, "testpopulation", seed = 2024)
  seeded <- drawWeights()
  expect_identical(drawWeights(), seeded)
})

test_that("an individual with a seed has the same organ volumes on every build", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- .testProject()
  liverVolume <- function() {
    built <- buildSimulations(project, scenarios = "testscenario")
    ospsuite::getParameter(
      "Organism|Liver|Volume",
      built$testscenario$simulation
    )$value
  }

  expect_false(identical(liverVolume(), liverVolume()))

  setIndividual(project, "indiv1", seed = 2024)
  seeded <- liverVolume()
  expect_identical(liverVolume(), seeded)
})

# Population fields PK-Sim does not take ----

# Copy the TestProject, add `fields` to its population definition file the way
# a hand-edited or older file carries them, and load the copy. The copy is
# removed when the calling test ends.
.projectWithPopulationFields <- function(fields, envir = parent.frame()) {
  projectDir <- .copyTestProjectDir(envir)
  populationFile <- file.path(
    projectDir,
    "definitions",
    "populations",
    "testpopulation.json"
  )
  spec <- utils::modifyList(jsonlite::read_json(populationFile), fields)
  jsonlite::write_json(spec, populationFile, auto_unbox = TRUE, pretty = TRUE)
  loadProject(file.path(projectDir, "Project.json"))
}

test_that("a population file that sets gender and diseaseState runs, ignoring both", {
  # The authoring functions refuse both fields, but a definition file can still
  # carry them. The run neither stops nor warns, and draws the population the
  # same demographics give without them.
  expect_no_warning(
    project <- .projectWithPopulationFields(
      list(seed = 2024, gender = "FEMALE", diseaseState = "CKD")
    )
  )
  before <- project$definitions$populations[["testpopulation"]]
  expect_identical(
    before[c("gender", "diseaseState")],
    list(gender = "FEMALE", diseaseState = "CKD")
  )

  expect_no_warning(validation <- validateProject(project))
  expect_identical(
    list(
      critical_errors = validation$populations$critical_errors,
      warnings = validation$populations$warnings
    ),
    list(critical_errors = list(), warnings = list())
  )

  expect_no_warning(
    built <- buildSimulations(project, scenarios = "populationscenario")
  )
  expect_identical(project$definitions$populations[["testpopulation"]], before)

  # The demographics of `testpopulation.json`, without the two fields.
  expected <- ospsuite::createPopulation(
    ospsuite::createPopulationCharacteristics(
      species = "Human",
      population = "European_ICRP_2002",
      numberOfIndividuals = 2,
      proportionOfFemales = 0,
      weightUnit = "kg",
      heightUnit = "cm",
      ageMin = 18,
      ageMax = 65,
      BMIUnit = "kg/m\u00b2",
      seed = 2024L
    )
  )$population
  expect_equal(
    ospsuite::populationToDataFrame(built$populationscenario$population),
    ospsuite::populationToDataFrame(expected)
  )
})

test_that("a misspelled population field in a definition file still stops the run", {
  # Only `gender` and `diseaseState` are ignored; any other field PK-Sim does
  # not take is a mistake the modeler has to see.
  project <- .projectWithPopulationFields(list(diseaseStat = "CKD"))
  expect_snapshot(
    error = TRUE,
    buildSimulations(project, scenarios = "populationscenario")
  )
})
