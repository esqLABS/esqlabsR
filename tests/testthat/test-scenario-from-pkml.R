# The test model in a folder of its own, outside any project. A copy, because
# several tests point a project's `simulationsFolder` at its folder.
pkmlFixture <- file.path(
  withr::local_tempdir(.local_envir = testthat::teardown_env()),
  "Aciclovir.pkml"
)
file.copy(testModelPath(), pkmlFixture)

# createScenariosFromPKML: input handling ----

test_that("createScenariosFromPKML errors on non-Project input", {
  expect_error(
    createScenariosFromPKML(pkmlFixture, project = "not a project"),
    "Project"
  )
})

test_that("createScenariosFromPKML is a no-op returning the project for empty pkmlFilePaths", {
  project <- testProject()
  before <- names(project$definitions$scenarios)
  expect_silent(result <- createScenariosFromPKML(character(), project))
  expect_identical(result, project)
  expect_identical(names(project$definitions$scenarios), before)
})

test_that("paramSheets argument is soft-deprecated", {
  withr::local_options(lifecycle_verbosity = "warning")
  project <- testProject()
  expect_warning(
    suppressMessages(createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "test1",
      parameterSets = "global",
      paramSheets = "Aciclovir"
    )),
    class = "lifecycle_warning_deprecated"
  )
})

# createScenariosFromPKML: in-place mutation ----

test_that("createScenariosFromPKML adds scenarios in place and returns the project invisibly", {
  project <- testProject()

  expect_snapshot(
    result <- createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "seeded"
    )
  )

  expect_identical(result, project)
  expect_true("seeded" %in% names(project$definitions$scenarios))
  expect_s3_class(project$definitions$scenarios[["seeded"]], "Scenario")
})

test_that("createScenariosFromPKML warns when the PKML is outside the simulations folder", {
  # A PKML kept outside `simulationsFolder` yields an escaping `../` relative
  # `modelFile` that aborts at run time; warn at creation rather than let it
  # fail silently later. The project is in-memory here (no project directory),
  # so the working-folder containment check does not apply and the folder can
  # point wherever the PKML's siblings do not.
  project <- testProject()
  outsideDir <- withr::local_tempdir()
  file.copy(pkmlInProject(project), file.path(outsideDir, "Aciclovir.pkml"))

  expect_warning(
    suppressMessages(createScenariosFromPKML(
      file.path(outsideDir, "Aciclovir.pkml"),
      project = project,
      scenarios = "outsider"
    )),
    "outside the project's"
  )
  expect_match(
    project$definitions$scenarios[["outsider"]]$modelFile,
    "^\\.\\."
  )
})

# createScenariosFromPKML: output path resolution ----

test_that("PKML-extracted output paths reuse existing project ids for known literal paths", {
  project <- testProject()
  idsBefore <- names(project$definitions$outputPaths)

  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded"
  ))

  sc <- project$definitions$scenarios[["seeded"]]
  # The PVB path is already registered as `Aciclovir_PVB`, so its id is reused.
  expect_true("aciclovir_pvb" %in% names(sc$outputPaths))
  expect_true(all(
    names(sc$outputPaths) %in% names(project$definitions$outputPaths)
  ))
})

test_that("PKML-extracted output paths register generated readable ids when unknown", {
  project <- .fakeProject(
    parameterSets = list(global = list())
  )
  project$paths$simulationsFolder <- dirname(pkmlFixture)

  suppressMessages(createScenariosFromPKML(
    pkmlFixture,
    project = project,
    scenarios = "seeded"
  ))

  sc <- project$definitions$scenarios[["seeded"]]
  expect_gt(length(sc$outputPaths), 0)
  # Every id used by the scenario must be registered on the project.
  expect_true(all(
    names(sc$outputPaths) %in% names(project$definitions$outputPaths)
  ))
  # Generated ids are readable (built from the path's last two segments).
  expect_match(names(sc$outputPaths), "^aciclovir_", all = TRUE)
})

test_that("user-supplied named outputPaths register under the user ids", {
  project <- .fakeProject()
  project$paths$simulationsFolder <- dirname(pkmlFixture)

  suppressMessages(createScenariosFromPKML(
    pkmlFixture,
    project = project,
    scenarios = "seeded",
    outputPaths = c(
      plasma = "Organism|VenousBlood|Plasma|Aciclovir|Concentration"
    )
  ))

  sc <- project$definitions$scenarios[["seeded"]]
  expect_named(sc$outputPaths, "plasma")
  expect_identical(
    project$definitions$outputPaths[["plasma"]],
    "Organism|VenousBlood|Plasma|Aciclovir|Concentration"
  )
})

test_that("user-supplied outputPaths reuse the existing id when the literal path already exists", {
  project <- testProject()
  existingPath <- project$definitions$outputPaths[["aciclovir_pvb"]]
  idsBefore <- names(project$definitions$outputPaths)

  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded",
    # User invents a different id for an already-registered path.
    outputPaths = stats::setNames(existingPath, "myAlias")
  ))

  sc <- project$definitions$scenarios[["seeded"]]
  # The registered id wins; the user alias is dropped, no new entry added.
  expect_named(sc$outputPaths, "aciclovir_pvb")
  expect_identical(names(project$definitions$outputPaths), idsBefore)
})

test_that("user alias ignored in favour of registered id emits an inform", {
  project <- testProject()
  existingPath <- project$definitions$outputPaths[["aciclovir_pvb"]]

  expect_snapshot(
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "seeded",
      outputPaths = stats::setNames(existingPath, "myAlias")
    )
  )
})

test_that("named outputPaths colliding with an existing id mapped to a different path abort and leave the project unchanged", {
  project <- testProject()
  idsBefore <- names(project$definitions$outputPaths)
  scenariosBefore <- names(project$definitions$scenarios)

  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "seeded",
      outputPaths = c(aciclovir_pvb = "Organism|Some|Other|Path")
    )
  )

  expect_identical(names(project$definitions$outputPaths), idsBefore)
  expect_identical(names(project$definitions$scenarios), scenariosBefore)
})

test_that("new outputPaths names that convert to existing ids abort naming every one and leave the project unchanged", {
  project <- testProject()
  outputPathsBefore <- project$definitions$outputPaths
  scenariosBefore <- names(project$definitions$scenarios)

  # Both names convert to ids the project already has ("aciclovir_pvb",
  # "aciclovir_fat_cell"), for paths it does not record under them.
  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "seeded",
      outputPaths = c(
        Aciclovir_PVB = "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container",
        Aciclovir_Fat_Cell = "Organism|Kidney|Intracellular|Aciclovir|Concentration in container"
      )
    )
  )

  expect_identical(project$definitions$outputPaths, outputPathsBefore)
  expect_identical(names(project$definitions$scenarios), scenariosBefore)
})

test_that("one new outputPaths name that converts to an existing id aborts and leaves the project unchanged", {
  project <- testProject()
  outputPathsBefore <- project$definitions$outputPaths
  scenariosBefore <- names(project$definitions$scenarios)
  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "seeded",
      outputPaths = c(
        Aciclovir_PVB = "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container"
      )
    )
  )
  expect_identical(project$definitions$outputPaths, outputPathsBefore)
  expect_identical(names(project$definitions$scenarios), scenariosBefore)
})

test_that("two new outputPaths names that differ only by letter case abort and leave the project unchanged", {
  project <- testProject()
  outputPathsBefore <- project$definitions$outputPaths
  scenariosBefore <- names(project$definitions$scenarios)

  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "seeded",
      outputPaths = c(
        Liver = "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container",
        liver = "Organism|Liver|Pericentral|Intracellular|Aciclovir|Concentration in container"
      )
    )
  )

  expect_identical(project$definitions$outputPaths, outputPathsBefore)
  expect_identical(names(project$definitions$scenarios), scenariosBefore)
})

test_that("comma-separated outputPaths strings are split and registered per scenario", {
  project <- .fakeProject()
  project$paths$simulationsFolder <- dirname(pkmlFixture)

  suppressMessages(createScenariosFromPKML(
    pkmlFixture,
    project = project,
    scenarios = "seeded",
    outputPaths = "Organism|A|Conc, Organism|B|Conc"
  ))

  sc <- project$definitions$scenarios[["seeded"]]
  expect_length(sc$outputPaths, 2)
  expect_setequal(
    unname(sc$outputPaths),
    c("Organism|A|Conc", "Organism|B|Conc")
  )
})

test_that("list-valued outputPaths assign per-scenario named vectors", {
  project <- .fakeProject()
  project$paths$simulationsFolder <- dirname(pkmlFixture)

  suppressMessages(createScenariosFromPKML(
    c(pkmlFixture, pkmlFixture),
    project = project,
    scenarios = c("a", "b"),
    outputPaths = list(
      c(p1 = "Organism|A|Conc"),
      c(p2 = "Organism|B|Conc")
    )
  ))

  expect_named(project$definitions$scenarios[["a"]]$outputPaths, "p1")
  expect_named(project$definitions$scenarios[["b"]]$outputPaths, "p2")
})

# createScenariosFromPKML: model parameter sets ----

test_that("comma-separated parameterSets are split and FK-validated", {
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded",
    parameterSets = "global, aciclovir"
  ))
  expect_identical(
    project$definitions$scenarios[["seeded"]]$parameterSets,
    c("global", "aciclovir")
  )
})

test_that("unknown parameterSets abort and leave the project unchanged", {
  project <- testProject()
  scenariosBefore <- names(project$definitions$scenarios)
  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "seeded",
      parameterSets = "DoesNotExist"
    )
  )
  expect_identical(names(project$definitions$scenarios), scenariosBefore)
})

# createScenariosFromPKML: application protocol ----

test_that("application defaults to NULL and the seeded scenario passes validation", {
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded"
  ))
  expect_null(project$definitions$scenarios[["seeded"]]$application)
  expect_false(isAnyCriticalErrors(validateProject(project)))
})

test_that("a user application is taken verbatim without Excel sanitization", {
  project <- testProject()
  # A canonical (already-lowercase) protocol id is taken as-is: no warning,
  # no Excel-specific mangling beyond id canonicalization.
  longProtocol <- "aciclovir_iv_250mg"
  expect_no_warning(suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded",
    application = longProtocol
  )))
  expect_identical(
    project$definitions$scenarios[["seeded"]]$application,
    longProtocol
  )
})

test_that("an unknown application aborts", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "seeded",
      application = "NoSuchProtocol"
    )
  )
})

# createScenariosFromPKML: duplicate name resolution ----

test_that("duplicate scenario names are expanded with numeric suffixes", {
  project <- .fakeProject()
  project$paths$simulationsFolder <- dirname(pkmlFixture)
  expect_snapshot(
    createScenariosFromPKML(
      c(pkmlFixture, pkmlFixture),
      project = project,
      scenarios = c("s", "s")
    )
  )
  expect_true(all(c("s", "s_2") %in% names(project$definitions$scenarios)))
})

test_that("duplicate-name expansion respects explicit later names", {
  project <- .fakeProject()
  project$paths$simulationsFolder <- dirname(pkmlFixture)
  suppressWarnings(suppressMessages(createScenariosFromPKML(
    rep(pkmlFixture, 3),
    project = project,
    scenarios = c("s", "s", "s_2")
  )))
  expect_true(all(
    c("s", "s_2", "s_2_2") %in% names(project$definitions$scenarios)
  ))
})

test_that("scenario names colliding with pre-existing project scenarios are suffixed", {
  project <- testProject()
  suppressWarnings(suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "testscenario"
  )))
  expect_true("testscenario_2" %in% names(project$definitions$scenarios))
})

test_that("a typed scenario name that is canonicalized warns as addScenario() does", {
  project <- testProject()
  expect_snapshot(
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "My PKML Scenario"
    )
  )
  expect_true("my_pkml_scenario" %in% names(project$definitions$scenarios))
})

test_that("a typed name matching a project scenario but for case is reported before its suffix", {
  # One canonicalization warning names the typed name and the typed parameter
  # set, and it comes before the duplicate warning it explains.
  project <- testProject()
  expect_snapshot(
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "TestScenario",
      parameterSets = "Global"
    )
  )
  expect_true("testscenario_2" %in% names(project$definitions$scenarios))
})

test_that("a scenario name taken from the PKML is canonicalized without a warning", {
  # The user did not type "Vergin 1995 IV"; the message naming the added
  # scenario already shows the id it got.
  project <- testProject()
  expect_no_warning(expect_message(
    createScenariosFromPKML(pkmlInProject(project), project = project),
    "vergin_1995_iv"
  ))
})

test_that("scenario names containing braces are reported verbatim", {
  # Canonicalization keeps `{` and `}`, so the messages naming scenarios must
  # not read them as cli expressions.
  project <- .fakeProject()
  project$paths$simulationsFolder <- dirname(pkmlFixture)
  expect_snapshot(
    createScenariosFromPKML(
      c(pkmlFixture, pkmlFixture),
      project = project,
      scenarios = "s{x}"
    )
  )
  expect_true(all(
    c("s{x}", "s{x}_2") %in% names(project$definitions$scenarios)
  ))
})

test_that("scenarios = NULL derives names from the simulation and dedupes a recycled PKML", {
  project <- .fakeProject()
  project$paths$simulationsFolder <- dirname(pkmlFixture)
  suppressWarnings(suppressMessages(createScenariosFromPKML(
    pkmlFixture,
    project = project,
    individual = NULL,
    population = NULL,
    simulationTime = c("0, 1, 1", "0, 2, 1", "0, 3, 1")
  )))
  # Three scenarios from one recycled PKML, names deduped off the sim name.
  expect_length(project$definitions$scenarios, 3)
  expect_equal(length(unique(names(project$definitions$scenarios))), 3)
})

# createScenariosFromPKML: simulation time ----

test_that("a scenario built from the extracted time grid simulates the PKML's own grid", {
  # The fixture displays its output intervals in hours, while ospsuite reports
  # them in minutes and points per minute, so every unit but minutes needs the
  # start, end, and resolution converted.
  project <- testProject()
  pkml <- pkmlInProject(project)
  intervalsOf <- function(simulation) {
    lapply(simulation$outputSchema$intervals, function(interval) {
      c(
        interval$startTime$value,
        interval$endTime$value,
        interval$resolution$value
      )
    })
  }
  expected <- intervalsOf(ospsuite::loadSimulation(pkml, loadFromCache = FALSE))
  units <- list(default = NULL, h = "h", days = "day(s)", min = "min")
  for (id in names(units)) {
    suppressMessages(createScenariosFromPKML(
      pkml,
      project = project,
      scenarios = id,
      simulationTimeUnit = units[[id]]
    ))
  }

  # Without a unit, the scenario keeps the model's display unit.
  sc <- project$definitions$scenarios[["default"]]
  expect_identical(sc$simulationTimeUnit, "h")
  expect_equal(
    sc$simulationTime,
    list(c(0, 0.25, 60), c(0.25, 24, 20), c(2, 24, 4))
  )

  built <- suppressMessages(buildSimulations(project, scenarios = names(units)))
  for (id in names(units)) {
    expect_equal(
      intervalsOf(built[[id]]$simulation),
      expected,
      label = paste0("intervals of scenario \"", id, "\"")
    )
  }
})

test_that("user simulationTime overrides PKML extraction", {
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded",
    simulationTime = "0, 24, 60",
    simulationTimeUnit = "h"
  ))
  sc <- project$definitions$scenarios[["seeded"]]
  expect_identical(sc$simulationTimeUnit, "h")
  expect_identical(sc$simulationTime, list(c(0, 24, 60)))
})

test_that("createScenariosFromPKML accepts the numeric simulation-time grid", {
  project <- testProject()
  # The numeric triple is one interval, not three scenarios, so it must not
  # inflate the scenario count derived from the vector arguments either.
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded",
    simulationTime = c(0, 24, 60),
    simulationTimeUnit = "h"
  ))
  sc <- project$definitions$scenarios[["seeded"]]
  expect_identical(sc$simulationTime, list(c(0, 24, 60)))
  expect_identical(sc$simulationTimeUnit, "h")
})

test_that("createScenariosFromPKML reads a simulation-time list as one grid per scenario", {
  project <- testProject()
  pkml <- pkmlInProject(project)
  suppressMessages(createScenariosFromPKML(
    c(pkml, pkml),
    project = project,
    scenarios = c("aciclovir_24h", "aciclovir_48h"),
    simulationTime = list(c(0, 24, 1), c(0, 48, 2)),
    simulationTimeUnit = "h"
  ))
  expect_equal(
    lapply(
      project$definitions$scenarios[c("aciclovir_24h", "aciclovir_48h")],
      `[[`,
      "simulationTime"
    ),
    list(
      aciclovir_24h = list(c(0, 24, 1)),
      aciclovir_48h = list(c(0, 48, 2))
    )
  )
})

test_that("createScenariosFromPKML names the per-scenario form of an invalid simulation time", {
  project <- testProject()
  before <- project$definitions$scenarios
  pkml <- pkmlInProject(project)
  # A grid without its resolution.
  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      pkml,
      project = project,
      scenarios = "aciclovir_24h",
      simulationTime = c(0, 24)
    )
  )
  # One grid per scenario, the second without its resolution.
  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      c(pkml, pkml),
      project = project,
      scenarios = c("aciclovir_24h", "aciclovir_48h"),
      simulationTime = list(c(0, 24, 1), c(0, 48))
    )
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("a user simulationTimeUnit is recorded on the extracted scenario", {
  # When simulationTime is left to PKML extraction, a user-supplied
  # simulationTimeUnit overrides the schema's own unit.
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded",
    simulationTimeUnit = "min"
  ))
  expect_identical(
    project$definitions$scenarios[["seeded"]]$simulationTimeUnit,
    "min"
  )
})

test_that("createScenariosFromPKML gives a simulationTime without a unit minutes", {
  # The model file shows its own intervals in hours.
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded",
    simulationTime = c(0, 24, 10)
  ))
  expect_identical(
    project$definitions$scenarios[["seeded"]][c(
      "simulationTime",
      "simulationTimeUnit"
    )],
    list(simulationTime = list(c(0, 24, 10)), simulationTimeUnit = "min")
  )
})

test_that("createScenariosFromPKML stops on a simulation unit that is not a time unit and adds nothing", {
  project <- testProject()
  pkml <- pkmlInProject(project)
  saveProject(project)
  .markValidated(project)
  scenariosBefore <- project$definitions$scenarios
  outputPathsBefore <- project$definitions$outputPaths
  statusBefore <- project$status

  # The unit is checked with a grid given in the call and with the grid of the
  # model file.
  for (simulationTime in list(c(0, 24, 10), NULL)) {
    for (unit in c("banana", "mg", "", NA_character_)) {
      expect_error(
        createScenariosFromPKML(
          pkml,
          project = project,
          scenarios = "seeded",
          simulationTime = simulationTime,
          simulationTimeUnit = unit
        ),
        regexp = "simulationTimeUnit must be a time unit"
      )
    }
  }
  # One unit per scenario, the second missing.
  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      pkml,
      project = project,
      scenarios = c("hours", "no_unit"),
      simulationTimeUnit = c("h", NA)
    )
  )
  expect_identical(project$definitions$scenarios, scenariosBefore)
  expect_identical(project$definitions$outputPaths, outputPathsBefore)
  expect_identical(project$status, statusBefore)
  expect_true(.isValidated(project))
})

# createScenariosFromPKML: steady state ----

test_that("steadyState = TRUE seeds a base-unit steadyStateTime and a unit", {
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "ss",
    steadyState = TRUE,
    steadyStateTime = 10,
    steadyStateTimeUnit = "h"
  ))
  sc <- project$definitions$scenarios[["ss"]]
  expect_true(sc$steadyState)
  # 10 h stored in base units (minutes).
  expect_equal(sc$steadyStateTime, 600)
  expect_identical(sc$steadyStateTimeUnit, "h")
})

test_that("steadyState defaults to 1000 min when no time is supplied", {
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "ss",
    steadyState = TRUE
  ))
  sc <- project$definitions$scenarios[["ss"]]
  expect_equal(sc$steadyStateTime, 1000)
  expect_identical(sc$steadyStateTimeUnit, "min")
})

test_that("createScenariosFromPKML stops on a steady-state unit that is not a time unit and adds nothing", {
  project <- testProject()
  scenariosBefore <- project$definitions$scenarios
  outputPathsBefore <- project$definitions$outputPaths

  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      pkmlInProject(project),
      project = project,
      scenarios = "ss",
      steadyState = TRUE,
      steadyStateTime = 10,
      steadyStateTimeUnit = "hours"
    )
  )
  expect_identical(project$definitions$scenarios, scenariosBefore)
  expect_identical(project$definitions$outputPaths, outputPathsBefore)
})

test_that("seeded scenarios match addScenario-created scenarios field for field", {
  fromPkml <- testProject()
  suppressMessages(createScenariosFromPKML(
    file.path(fromPkml$paths$simulationsFolder, "Aciclovir.pkml"),
    project = fromPkml,
    scenarios = "seeded",
    outputPaths = c(
      aciclovir_pvb = fromPkml$definitions$outputPaths[["aciclovir_pvb"]]
    ),
    simulationTime = "0, 24, 60",
    simulationTimeUnit = "h"
  ))

  viaAdd <- testProject()
  addScenario(
    viaAdd,
    id = "seeded",
    modelFile = "Aciclovir.pkml",
    outputPaths = "aciclovir_pvb",
    simulationTime = "0, 24, 60",
    simulationTimeUnit = "h"
  )

  expect_equal(
    fromPkml$definitions$scenarios[["seeded"]],
    viaAdd$definitions$scenarios[["seeded"]]
  )
})

# createScenariosFromPKML: model file resolution ----

test_that("modelFile is stored relative to project$paths$simulationsFolder as a plain character", {
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    file.path(project$paths$simulationsFolder, "Aciclovir.pkml"),
    project = project,
    scenarios = "seeded"
  ))
  sc <- project$definitions$scenarios[["seeded"]]
  expect_identical(sc$modelFile, "Aciclovir.pkml")
  expect_type(sc$modelFile, "character")
})

test_that("NULL simulationsFolder falls back to the absolute pkml path with a warning", {
  project <- .fakeProject()
  expect_null(project$paths$simulationsFolder)
  expect_snapshot(
    transform = .redactTmpDir,
    suppressMessages(createScenariosFromPKML(
      pkmlFixture,
      project = project,
      scenarios = "seeded"
    ))
  )
  sc <- project$definitions$scenarios[["seeded"]]
  expect_true(fs::is_absolute_path(sc$modelFile))
})

# createScenariosFromPKML: recycling errors and rollback ----

test_that("inconsistent vector argument lengths abort", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    createScenariosFromPKML(
      rep(pkmlInProject(project), 2),
      project = project,
      scenarios = c("A", "B", "C")
    )
  )
})

test_that("a failing addScenario rolls back scenarios and outputPaths", {
  project <- .fakeProject(
    parameterSets = list(global = list())
  )
  project$paths$simulationsFolder <- dirname(pkmlFixture)
  scenariosBefore <- names(project$definitions$scenarios)
  outputsBefore <- names(project$definitions$outputPaths)

  expect_error(
    suppressMessages(createScenariosFromPKML(
      rep(pkmlFixture, 2),
      project = project,
      scenarios = c("ok", "bad"),
      parameterSets = c("global", "doesnotexist")
    ))
  )

  expect_identical(names(project$definitions$scenarios), scenariosBefore)
  expect_identical(names(project$definitions$outputPaths), outputsBefore)
})

test_that("a rename warning turned into an error rolls back the added scenarios", {
  # The rename warnings are raised once the scenarios are added; with
  # `options(warn = 2)` each becomes an error, which must not leave them behind.
  withr::local_options(warn = 2)
  project <- .fakeProject()
  project$paths$simulationsFolder <- dirname(pkmlFixture)

  expect_error(
    suppressMessages(createScenariosFromPKML(
      rep(pkmlFixture, 2),
      project = project,
      scenarios = "s"
    )),
    "Duplicate scenario names"
  )

  expect_length(project$definitions$scenarios, 0)
  expect_length(project$definitions$outputPaths, 0)
})

test_that("a failing addScenario rollback preserves the validation flag", {
  project <- .fakeProject(
    parameterSets = list(global = list())
  )
  project$paths$simulationsFolder <- dirname(pkmlFixture)
  .markValidated(project)

  expect_error(
    suppressMessages(createScenariosFromPKML(
      rep(pkmlFixture, 2),
      project = project,
      scenarios = c("ok", "bad"),
      parameterSets = c("global", "doesnotexist")
    ))
  )

  expect_true(.isValidated(project))
})

test_that("a failing createScenariosFromPKML() leaves a saved project unchanged", {
  # After a failing call on a saved project, the project reports no unsaved
  # changes and holds the same scenarios as its files.
  project <- testProject()
  # Reach a clean baseline (memory == tree) so the assertion below proves the
  # rollback restores it.
  saveProject(project)
  expect_false(.isModified(project))

  expect_error(
    suppressMessages(createScenariosFromPKML(
      rep(pkmlInProject(project), 2),
      project = project,
      scenarios = c("ok", "bad"),
      parameterSets = c("global", "doesnotexist")
    ))
  )

  # The rollback restored the pre-call dirty bit: no phantom unsaved changes.
  expect_false(.isModified(project))
  reloaded <- loadProject(project$info$projectFilePath)
  expect_named(
    reloaded$definitions$scenarios,
    names(project$definitions$scenarios),
    ignore.order = TRUE
  )
})

# createScenariosFromPKML: end-to-end round trips ----

test_that("end-to-end: seed from PKML, write, loadProject round-trips", {
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "seeded"
  ))

  reloaded <- .reloadThroughInlineFile(project)

  expect_equal(
    reloaded$definitions$scenarios[["seeded"]],
    project$definitions$scenarios[["seeded"]]
  )
  expect_equal(
    reloaded$definitions$outputPaths,
    project$definitions$outputPaths
  )
})

test_that("end-to-end: steadyState = TRUE round-trips through write and load", {
  project <- testProject()
  suppressMessages(createScenariosFromPKML(
    pkmlInProject(project),
    project = project,
    scenarios = "ss",
    steadyState = TRUE,
    steadyStateTime = 10,
    steadyStateTimeUnit = "h"
  ))

  reloaded <- .reloadThroughInlineFile(project)

  expect_equal(
    reloaded$definitions$scenarios[["ss"]],
    project$definitions$scenarios[["ss"]]
  )
})

# Internal helpers ----

test_that(".dedupeScenarioNames probes suffixes against project and call names", {
  # Silent: `createScenariosFromPKML()` reports the renames once it has added
  # the scenarios.
  expect_silent(
    expect_identical(
      .dedupeScenarioNames(c("s", "s", "s_2"), character()),
      c("s", "s_2", "s_2_2")
    )
  )
  expect_identical(
    .dedupeScenarioNames(c("testscenario", "other"), "testscenario"),
    c("testscenario_2", "other")
  )
})

test_that(".extractSimulationTimeFromPkml joins intervals and converts to the target unit", {
  # A schema stub shaped like ospsuite's: values in minutes and points per
  # minute, whatever unit the intervals are displayed in.
  sim <- list(
    outputSchema = list(
      intervals = list(
        list(
          startTime = list(value = 0, displayUnit = "h"),
          endTime = list(value = 60, displayUnit = "h"),
          resolution = list(value = 2)
        ),
        list(
          startTime = list(value = 60, displayUnit = "h"),
          endTime = list(value = 120, displayUnit = "h"),
          resolution = list(value = 1)
        )
      )
    )
  )

  # No override: intervals are joined with "; " in the display unit, the
  # bounds in hours and the resolution in points per hour.
  kept <- .extractSimulationTimeFromPkml(sim)
  expect_identical(kept$simulationTimeUnit, "h")
  expect_identical(kept$simulationTime, "0, 1, 120; 1, 2, 60")

  # Override to minutes: the values are the ones ospsuite reports.
  converted <- .extractSimulationTimeFromPkml(sim, targetUnit = "min")
  expect_identical(converted$simulationTimeUnit, "min")
  expect_identical(converted$simulationTime, "0, 60, 2; 60, 120, 1")
})

test_that(".extractSimulationTimeFromPkml returns NULLs when the schema has no intervals", {
  out <- .extractSimulationTimeFromPkml(list(
    outputSchema = list(intervals = list())
  ))
  expect_null(out$simulationTime)
  expect_null(out$simulationTimeUnit)
})

test_that(".generateOutputPathId builds readable ids from the last two segments", {
  # Generated ids are canonical (lowercase) so addOutputPath() does not warn.
  expect_identical(
    .generateOutputPathId(
      "Organism|Fat|Intracellular|Aciclovir|Concentration in container",
      character()
    ),
    "aciclovir_concentration_in_container"
  )
  expect_identical(
    .generateOutputPathId(
      "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)",
      "aciclovir_plasma_peripheral_venous_blood"
    ),
    "aciclovir_plasma_peripheral_venous_blood_2"
  )
})

test_that(".resolveScenarioOutputPaths reuses, registers, and aborts per precedence", {
  project <- .fakeProject(
    outputPaths = list(known = "Organism|A|Conc")
  )

  # Reuse: a literal path already registered keeps its id.
  reuse <- .resolveScenarioOutputPaths("Organism|A|Conc", project, character())
  expect_identical(reuse$outputPathIds, "known")
  expect_length(reuse$newEntries, 0)

  # Register: a new unnamed path gets a generated id and a new entry.
  reg <- .resolveScenarioOutputPaths("Organism|B|Conc", project, character())
  expect_length(reg$newEntries, 1)
  expect_identical(reg$outputPathIds, names(reg$newEntries))

  # Abort: a user id colliding with an existing id on a different path.
  expect_error(
    .resolveScenarioOutputPaths(
      c(known = "Organism|Different|Path"),
      project,
      character()
    ),
    "already maps to a different path"
  )
})

test_that(".getScenarioCount returns an integer for scalar, vector, and empty input", {
  # Single pkml, all other args scalar -> exactly one scenario, as integer.
  single <- .getScenarioCount("model.pkml", individual = "indiv1")
  expect_type(single, "integer")
  expect_identical(single, 1L)

  # A vector argument of length > 1 sets the count, returned as integer.
  vectorized <- .getScenarioCount(
    "model.pkml",
    individual = c("a", "b", "c")
  )
  expect_type(vectorized, "integer")
  expect_identical(vectorized, 3L)

  # Empty pkmlFilePaths -> zero scenarios (a no-op), still integer-typed.
  empty <- .getScenarioCount(character())
  expect_type(empty, "integer")
  expect_identical(empty, 0L)
})
