test_that("loadScenarioResults reports a results folder that does not exist", {
  withr::local_dir(withr::local_tempdir())

  expect_snapshot(
    loadScenarioResults("testscenario", resultsFolder = "no-such-folder"),
    error = TRUE
  )
})

test_that("loadScenarioResults names the scenario and the files missing from the folder", {
  withr::local_dir(withr::local_tempdir())
  dir.create("results")

  expect_snapshot(
    loadScenarioResults("testscenario", resultsFolder = "results"),
    error = TRUE
  )
})

test_that("loadScenarioResults checks every scenario before loading any", {
  withr::local_dir(withr::local_tempdir())
  dir.create("results")
  # `first` has a csv but no pkml, as saveScenarioResults() leaves it with
  # `saveSimulationsToPKML = FALSE`.
  file.create(file.path("results", "first.csv"))

  expect_snapshot(
    loadScenarioResults("first", resultsFolder = "results"),
    error = TRUE
  )
  # Once `first` has both files, they are empty and would fail to load, so an
  # error about `Group/B` shows that no load ran before the check. It names
  # `Group/B` as given, not by its file-safe form.
  file.create(file.path("results", "first.pkml"))
  expect_snapshot(
    loadScenarioResults(c("first", "Group/B"), resultsFolder = "results"),
    error = TRUE
  )
})

test_that("loadScenarioResults error survives braces in the scenario name", {
  withr::local_dir(withr::local_tempdir())
  dir.create("results")

  expect_error(
    loadScenarioResults("dose {high}", resultsFolder = "results"),
    "dose {high}.pkml",
    fixed = TRUE
  )
})

test_that("save/load round trip preserves the four-field record (individual)", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  original <- runScenarios(project, scenarios = "testscenario")

  resultsFolder <- withr::local_tempdir()
  saveScenarioResults(original, project, outputFolder = resultsFolder)

  reloaded <- loadScenarioResults("testscenario", resultsFolder)

  expect_named(reloaded, "testscenario")
  expect_named(
    reloaded$testscenario,
    c("simulation", "results", "outputValues", "population")
  )
  expect_s3_class(reloaded$testscenario$simulation, "Simulation")
  expect_s3_class(reloaded$testscenario$results, "SimulationResults")
  expect_null(reloaded$testscenario$population)
  expect_equal(
    reloaded$testscenario$outputValues$data,
    original$testscenario$outputValues$data
  )
})

test_that("save/load round trip preserves population and outputValues (population)", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  original <- runScenarios(project, scenarios = "populationscenario")

  resultsFolder <- withr::local_tempdir()
  saveScenarioResults(original, project, outputFolder = resultsFolder)

  reloaded <- loadScenarioResults("populationscenario", resultsFolder)

  expect_named(
    reloaded$populationscenario,
    c("simulation", "results", "outputValues", "population")
  )
  expect_s3_class(reloaded$populationscenario$population, "Population")
  expect_equal(
    reloaded$populationscenario$outputValues$data,
    original$populationscenario$outputValues$data
  )
})

test_that("loadScenarioResults returns every output path saved in the csv", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  run <- runScenarios(project, scenarios = "testscenario")

  # Save a run that recorded one more output path than `testscenario`
  # declares (`aciclovir_pvb` only), as when the scenario was edited after
  # the save. The reload follows the saved files, not the scenario.
  simulation <- run$testscenario$simulation
  savedPaths <- c(
    project$definitions$outputPaths[["aciclovir_pvb"]],
    project$definitions$outputPaths[["aciclovir_fat_cell"]]
  )
  setOutputs(quantitiesOrPaths = savedPaths, simulation = simulation)
  results <- runSimulations(simulation)[[simulation$id]]
  resultsFolder <- withr::local_tempdir()
  saveScenarioResults(
    list(testscenario = list(simulation = simulation, results = results)),
    project,
    outputFolder = resultsFolder
  )

  reloaded <- loadScenarioResults("testscenario", resultsFolder)

  expect_setequal(
    setdiff(
      names(reloaded$testscenario$outputValues$data),
      c("IndividualId", "Time")
    ),
    savedPaths
  )
})

test_that("saveScenarioResults reports the real error rather than a path warning", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  original <- runScenarios(project, scenarios = "testscenario")

  # A simulated result whose `simulation` is not a Simulation forces
  # ospsuite::saveSimulation() to error; the warning must surface that error,
  # not a misleading "Cannot save to path" message.
  broken <- original
  broken$testscenario$simulation <- "not a simulation"

  resultsFolder <- withr::local_tempdir()
  # The embedded error carries the calling-function name from
  # ospsuite.utils::validateIsOfType, which differs between `devtools::test()`
  # and `R CMD check`. Scrub it to a stable placeholder so the snapshot stays
  # harness-independent while still asserting the scenario name and real error.
  expect_snapshot(
    invisible(saveScenarioResults(
      broken,
      project,
      outputFolder = resultsFolder
    )),
    transform = \(lines) gsub("`[^`]+\\(\\)`:", "`<caller>`:", lines)
  )
})

test_that("saveScenarioResults warning survives braces in the underlying error message", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  original <- runScenarios(project, scenarios = "testscenario")

  # A broken simulation field triggers saveSimulation() to error; the error
  # message contains literal braces. Before the fix, cli_warn() tried to
  # re-interpret those braces as glue expressions and crashed.
  broken <- original
  broken$testscenario$simulation <- "not {a} simulation"

  resultsFolder <- withr::local_tempdir()
  expect_warning(
    saveScenarioResults(broken, project, outputFolder = resultsFolder),
    regexp = "Failed to save results for scenario"
  )
})

test_that("saveScenarioResults warning shows the original scenario name, not the path-sanitized one", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  original <- runScenarios(project, scenarios = "testscenario")

  # Rename the entry to include a slash; saveScenarioResults replaces "/" with
  # "_" for file-path use. The warning must show the original "/" name, not the
  # sanitized "_" form.
  slashed <- setNames(original, "Group/A")
  slashed$`Group/A`$simulation <- "not a simulation"

  resultsFolder <- withr::local_tempdir()
  expect_warning(
    saveScenarioResults(slashed, project, outputFolder = resultsFolder),
    regexp = "Group/A",
    fixed = TRUE
  )
})

test_that("saveScenarioResults aborts when two names collide after sanitization", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  original <- runScenarios(project, scenarios = "testscenario")

  # "A/B" and "A_B" both sanitize to file name "A_B"; their result files would
  # silently overwrite each other, so the save must abort before writing.
  colliding <- setNames(c(original, original), c("A/B", "A_B"))
  resultsFolder <- withr::local_tempdir()
  expect_snapshot(
    saveScenarioResults(colliding, project, outputFolder = resultsFolder),
    error = TRUE
  )
  # Nothing was written.
  expect_length(list.files(resultsFolder), 0L)
})

test_that("saveScenarioResults() refuses a saveSimulationsToPKML that is not a single TRUE or FALSE", {
  expect_snapshot(
    saveScenarioResults(list(), testProject(), saveSimulationsToPKML = NA),
    error = TRUE
  )
})
