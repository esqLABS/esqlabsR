# Tests for the Scenario class and the .parseScenarios helper.

test_that("Scenario has the documented field defaults", {
  sc <- Scenario(id = "sc")

  expect_s3_class(sc, "Scenario")
  expect_type(sc, "list")

  # Fields default to NULL except where the spec calls for a typed default.
  expect_identical(sc$id, "sc")
  expect_null(sc$modelFile)
  expect_null(sc$application)
  expect_null(sc$individual)
  expect_null(sc$population)
  expect_null(sc$outputPaths)
  expect_identical(sc$simulationType, "Individual")
  expect_false(sc$steadyState)
  expect_null(sc$simulationTime)
  expect_null(sc$simulationTimeUnit)
  expect_identical(sc$steadyStateTime, 1000)
  expect_null(sc$steadyStateTimeUnit)
  expect_false(sc$overwriteFormulasInSS)
  expect_null(sc$parameterSets)
  expect_null(sc$solverSettings)
})

test_that("as.list(Scenario()) exposes exactly the scenario fields", {
  sc <- Scenario(id = "sc")

  expect_named(
    as.list(sc),
    c(
      "id",
      "label",
      "modelFile",
      "application",
      "individual",
      "population",
      "outputPaths",
      "simulationType",
      "steadyState",
      "simulationTime",
      "simulationTimeUnit",
      "steadyStateTime",
      "steadyStateTimeUnit",
      "overwriteFormulasInSS",
      "parameterSets",
      "initialConditions",
      "solverSettings"
    )
  )
})

test_that(".scenarioFieldNames stays in sync with the Scenario() formals", {
  # Guards against silent drift between the two sources of the field set:
  # a formal added without updating the constant would be silently dropped,
  # and a constant entry without a matching formal errors at construction.
  expect_identical(.scenarioFieldNames, names(formals(Scenario)))
})

test_that("a Scenario record field has the name of its addScenario() argument", {
  # `simulationType` is derived from `population` and has no argument.
  expect_setequal(
    setdiff(.scenarioFieldNames, "simulationType"),
    setdiff(names(formals(addScenario)), c("project", "overwrite"))
  )
})

test_that("Scenario records have copy semantics", {
  sc <- Scenario(id = "A", modelFile = "m.pkml")
  copy <- sc
  copy$modelFile <- "other.pkml"

  expect_identical(sc$modelFile, "m.pkml")
})

test_that("Scenario requires an id", {
  expect_snapshot(error = TRUE, Scenario())
  expect_snapshot(error = TRUE, Scenario(id = NA_character_))
})

test_that("Scenario derives simulationType from population", {
  expect_identical(Scenario(id = "sc")$simulationType, "Individual")
  expect_identical(
    Scenario(id = "sc", population = "Pop")$simulationType,
    "Population"
  )
})

test_that(".parseScenarios returns list() for NULL input", {
  expect_identical(
    .parseScenarios(NULL),
    list()
  )
})

test_that(".parseScenarios copies basic fields for an individual scenario", {
  project <- exampleProject()
  sc <- project$definitions$scenarios[["aciclovir_iv"]]

  expect_s3_class(sc, "Scenario")
  expect_identical(sc$id, "aciclovir_iv")
  expect_identical(sc$modelFile, "Aciclovir.pkml")
  expect_identical(sc$individual, "adult_male")
  expect_identical(sc$application, "aciclovir_iv_250mg")
  expect_identical(sc$parameterSets, c("global", "aciclovir"))
  expect_null(sc$population)
  expect_identical(sc$simulationType, "Individual")
})

test_that(".parseScenarios reads a scenario's initialConditions references", {
  raw <- list(list(
    id = "WithIC",
    modelFile = "m.pkml",
    parameterSets = list("ps1"),
    initialConditions = list("ic1", "ic2")
  ))
  sc <- .parseScenarios(raw)[["WithIC"]]
  expect_identical(sc$initialConditions, c("ic1", "ic2"))
})

test_that(".parseScenarios leaves initialConditions NULL when JSON omits it", {
  raw <- list(list(id = "NoIC", modelFile = "m.pkml"))
  sc <- .parseScenarios(raw)[["NoIC"]]
  expect_null(sc$initialConditions)
})

test_that("a scenario's initialConditions round-trips through serialize/parse", {
  sc <- Scenario(
    id = "RT",
    modelFile = "m.pkml",
    initialConditions = c("ic1", "ic2")
  )
  json <- .scenarioToJson(sc)
  expect_identical(json$initialConditions, list("ic1", "ic2"))

  reparsed <- .parseScenarios(
    list(stats::setNames(
      list(json$id, json$modelFile, json$initialConditions),
      c("id", "modelFile", "initialConditions")
    ))
  )[["RT"]]
  expect_identical(reparsed$initialConditions, c("ic1", "ic2"))
})

test_that(".parseScenarios reads a scenario's solverSettings block verbatim", {
  raw <- list(list(
    id = "Stiff",
    modelFile = "m.pkml",
    solverSettings = list(relTol = 1e-6, checkForNegativeValues = FALSE)
  ))
  sc <- .parseScenarios(raw)[["Stiff"]]
  expect_identical(
    sc$solverSettings,
    list(relTol = 1e-6, checkForNegativeValues = FALSE)
  )
})

test_that(".parseScenarios leaves solverSettings NULL when JSON omits it", {
  raw <- list(list(id = "Plain", modelFile = "m.pkml"))
  expect_null(.parseScenarios(raw)[["Plain"]]$solverSettings)
})

test_that("a scenario's solverSettings round-trips through serialize/parse", {
  sc <- Scenario(
    id = "RTSolver",
    modelFile = "m.pkml",
    solverSettings = list(relTol = 1e-6, hMax = 0.5)
  )
  json <- .scenarioToJson(sc)
  expect_identical(json$solverSettings, list(relTol = 1e-6, hMax = 0.5))

  reparsed <- .parseScenarios(
    list(stats::setNames(
      list(json$id, json$modelFile, json$solverSettings),
      c("id", "modelFile", "solverSettings")
    ))
  )[["RTSolver"]]
  expect_identical(reparsed$solverSettings, list(relTol = 1e-6, hMax = 0.5))
})

test_that("a scenario without solverSettings emits no key at all", {
  # `null` is not an option: a `jsonlite` round-trip turns it into `{}`, which
  # `.assertNoEmptyObjectFields()` then rejects on load.
  json <- .scenarioToJson(Scenario(
    id = "Plain",
    modelFile = "m.pkml"
  ))
  expect_false("solverSettings" %in% names(json))
})

test_that("a hand-written empty solverSettings object is rejected on parse", {
  raw <- list(list(
    id = "Empty",
    modelFile = "m.pkml",
    solverSettings = stats::setNames(list(), character(0))
  ))
  expect_error(.parseScenarios(raw), "empty object")
})

test_that(".parseScenarios sets simulationType=Population when population present", {
  project <- exampleProject()
  sc <- project$definitions$scenarios[["aciclovir_iv_population"]]

  expect_identical(sc$population, "european_adults")
  expect_identical(sc$simulationType, "Population")
})

test_that(".parseScenarios leaves application NULL when JSON has null", {
  raw <- list(
    list(
      id = "X",
      individual = "i",
      modelFile = "m.pkml",
      application = NULL
    )
  )
  result <- .parseScenarios(raw)

  expect_length(result, 1L)
  expect_named(result[["X"]], .scenarioFieldNames)
  expect_null(result[["X"]]$application)
})

test_that(".parseScenarios converts steadyStateTime to base units (minutes)", {
  project <- exampleProject()
  sc <- project$definitions$scenarios[["aciclovir_iv_steadystate"]]

  expect_true(sc$steadyState)
  # 1 hour -> 60 minutes
  expect_equal(sc$steadyStateTime, 60)
  expect_identical(sc$steadyStateTimeUnit, "h")
})

test_that(".parseScenarios coerces a whole-number steadyStateTime to double", {
  # `jsonlite::fromJSON` reads a whole number as integer; a same-unit
  # conversion preserves that type, so without an explicit coercion the parsed
  # value would be integer while a freshly built scenario's default is double,
  # breaking a byte-equivalent round trip.
  raw <- list(
    list(
      id = "WholeSS",
      individual = "i",
      modelFile = "m.pkml",
      steadyStateTime = 1000L,
      steadyStateTimeUnit = "min"
    )
  )
  sc <- .parseScenarios(raw)[["WholeSS"]]

  expect_type(sc$steadyStateTime, "double")
  expect_identical(sc$steadyStateTime, 1000)
})

test_that(".parseScenarios leaves steadyState=FALSE when JSON omits/sets false", {
  project <- exampleProject()
  sc <- project$definitions$scenarios[["aciclovir_iv"]]

  expect_false(sc$steadyState)
  expect_null(sc$steadyStateTimeUnit)
  # The class default of 1000 stays put when JSON's steadyStateTime is null.
  expect_identical(sc$steadyStateTime, 1000)
})

test_that(".parseScenarios errors when steadyStateTime set without unit", {
  raw <- list(
    list(
      id = "BadSS",
      individual = "i",
      modelFile = "m.pkml",
      steadyStateTime = 5,
      steadyStateTimeUnit = NULL
    )
  )
  expect_error(
    .parseScenarios(raw),
    "BadSS.*steadyStateTime.*steadyStateTimeUnit"
  )
})

test_that(".parseScenarios gives a steady-state scenario without a unit minutes", {
  # The file turns steady state on but names neither the steady-state time nor
  # its unit: the time is the default 1000 min, so its unit is minutes.
  raw <- list(
    list(
      id = "aciclovir_iv_steadystate",
      individual = "indiv1",
      modelFile = "Aciclovir.pkml",
      steadyState = TRUE
    )
  )
  sc <- .parseScenarios(raw)[["aciclovir_iv_steadystate"]]

  expect_identical(
    sc[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(
      steadyState = TRUE,
      steadyStateTime = 1000,
      steadyStateTimeUnit = "min"
    )
  )
})

test_that("a loaded steady-state scenario with a unit and no time keeps its unit", {
  # The file names an hour unit but no time, so the time is the default
  # 1000 min, labelled in hours.
  raw <- list(
    list(
      id = "aciclovir_iv_steadystate",
      individual = "indiv1",
      modelFile = "Aciclovir.pkml",
      steadyState = TRUE,
      steadyStateTimeUnit = "h"
    )
  )
  expect_identical(
    .parseScenarios(raw)[["aciclovir_iv_steadystate"]][c(
      "steadyState",
      "steadyStateTime",
      "steadyStateTimeUnit"
    )],
    list(steadyState = TRUE, steadyStateTime = 1000, steadyStateTimeUnit = "h")
  )

  projectDir <- .copyTestProjectDir()
  steadyFile <- file.path(
    projectDir,
    "definitions",
    "scenarios",
    "testscenario_steadystate.json"
  )
  entry <- jsonlite::read_json(steadyFile)
  entry$steadyStateTime <- NULL
  entry$steadyStateTimeUnit <- "h"
  jsonlite::write_json(
    entry,
    steadyFile,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null"
  )
  project <- loadProject(file.path(projectDir, "Project.json"))

  setScenario(project, "populationscenario", simulationTimeUnit = "min")
  saveProject(project)
  # 1000 min is 50 / 3 h; the save writes the same duration in hours.
  saved <- jsonlite::read_json(steadyFile)
  expect_equal(
    saved[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(
      steadyState = TRUE,
      steadyStateTime = 50 / 3,
      steadyStateTimeUnit = "h"
    ),
    tolerance = 1e-6
  )
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$scenarios, project$definitions$scenarios)
})

test_that("a loaded steady-state scenario without a unit saves with minutes", {
  projectDir <- .copyTestProjectDir()
  scenarioDir <- file.path(projectDir, "definitions", "scenarios")
  steadyFile <- file.path(scenarioDir, "testscenario_steadystate.json")
  entry <- jsonlite::read_json(steadyFile)
  entry$steadyStateTime <- NULL
  entry$steadyStateTimeUnit <- NULL
  jsonlite::write_json(
    entry,
    steadyFile,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null"
  )
  # A scenario with steady state off, which must keep its file as it is.
  noSteadyFile <- file.path(scenarioDir, "testscenario.json")
  noSteadyBefore <- readLines(noSteadyFile)

  project <- loadProject(file.path(projectDir, "Project.json"))

  expect_identical(
    project$definitions$scenarios[["testscenario_steadystate"]][c(
      "steadyState",
      "steadyStateTime",
      "steadyStateTimeUnit"
    )],
    list(
      steadyState = TRUE,
      steadyStateTime = 1000,
      steadyStateTimeUnit = "min"
    )
  )
  # The unit is what the file means, not an edit: the project has nothing to
  # save.
  expect_false(project$isModified())
  expect_true(project$status$tree_in_sync)

  # Any later save writes the unit into the file.
  setScenario(project, "populationscenario", simulationTimeUnit = "min")
  saveProject(project)
  saved <- jsonlite::read_json(steadyFile)
  expect_identical(
    saved[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(
      steadyState = TRUE,
      steadyStateTime = 1000L,
      steadyStateTimeUnit = "min"
    )
  )
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$scenarios, project$definitions$scenarios)

  # The file of the scenario with steady state off gains no unit.
  expect_identical(readLines(noSteadyFile), noSteadyBefore)
})

test_that(".parseScenarios parses simulationTime to a list of length-3 numerics", {
  project <- exampleProject()
  sc <- project$definitions$scenarios[["aciclovir_iv"]]

  expect_type(sc$simulationTime, "list")
  expect_length(sc$simulationTime, 1L)
  expect_identical(sc$simulationTime[[1L]], c(0, 24, 60))
  expect_identical(sc$simulationTimeUnit, "h")
})

test_that("a loaded scenario reads its outputPaths ids as literal paths in declared order", {
  project <- exampleProject()
  sc <- project$definitions$scenarios[["aciclovir_iv_steadystate"]]

  expect_type(sc$outputPaths, "character")
  expect_length(sc$outputPaths, 2L)
  # Names are the ids, values are the literal paths; order follows JSON declaration.
  expect_named(sc$outputPaths, c("aciclovir_fat_cell", "aciclovir_pvb"))
  expect_identical(
    unname(sc$outputPaths),
    c(
      "Organism|Fat|Intracellular|Aciclovir|Concentration in container",
      "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
    )
  )
})

test_that("a loaded scenario with one outputPaths id reads a length-1 named character vector", {
  project <- exampleProject()
  sc <- project$definitions$scenarios[["aciclovir_iv"]]

  expect_type(sc$outputPaths, "character")
  expect_length(sc$outputPaths, 1L)
  expect_named(sc$outputPaths, "aciclovir_pvb")
  expect_identical(
    unname(sc$outputPaths),
    "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
  )
})

test_that(".fillScenarioOutputPaths keeps unknown outputPaths ids as dangling refs (lazy)", {
  # Referential integrity is lazy: an unknown output-path id does not abort
  # the read; it survives as a name with an NA literal path so the
  # cross-reference validator can flag it later.
  raw <- list(
    list(
      id = "BadRefs",
      individual = "i",
      modelFile = "m.pkml",
      outputPaths = list("Aciclovir_PVB", "Nope", "AlsoNope")
    )
  )
  outputPaths <- list(Aciclovir_PVB = "Organism|PVB|...")

  sc <- .fillScenarioOutputPaths(.parseScenarios(raw), outputPaths)[[
    "BadRefs"
  ]]
  expect_identical(
    sc$outputPaths,
    c(
      Aciclovir_PVB = "Organism|PVB|...",
      Nope = NA_character_,
      AlsoNope = NA_character_
    )
  )
})

test_that(".parseScenarios collapses duplicate outputPaths ids to one (first-seen order)", {
  # A repeated id is redundant, not an error: it must resolve to a single
  # entry so the path is never run or plotted twice, keeping first-seen order.
  raw <- list(
    list(
      id = "Dups",
      individual = "i",
      modelFile = "m.pkml",
      outputPaths = list("a", "a", "b", "a")
    )
  )
  outputPaths <- list(a = "PATH_A", b = "PATH_B")

  parsed <- .parseScenarios(raw)
  expect_identical(parsed[["Dups"]]$outputPaths, c("a", "b"))
  sc <- .fillScenarioOutputPaths(parsed, outputPaths)[["Dups"]]
  expect_identical(sc$outputPaths, c(a = "PATH_A", b = "PATH_B"))
})

test_that("a scenario written back by an authoring function follows a later setOutputPath", {
  # A scenario stores only its output-path ids, also after a write that starts
  # from a record read through the accessor (paths filled in), so no write
  # keeps a copy of a path that `setOutputPath()` would leave behind.
  project <- testProject()
  setScenario(project, "testscenario", simulationTime = "0, 12, 60")
  setScenario(
    project,
    "testscenario_steadystate",
    outputPaths = "aciclovir_pvb"
  )
  duplicateScenario(project, "testscenario", "copied")
  renameScenario(project, "copied", "renamed")
  duplicateScenario(
    project,
    "testscenario_steadystate",
    "duplicated",
    outputPaths = "aciclovir_pvb"
  )

  newPath <- "Organism|Kidney|Urine|Aciclovir|Concentration"
  setOutputPath(project, "aciclovir_pvb", newPath)

  for (id in c(
    "testscenario",
    "testscenario_steadystate",
    "renamed",
    "duplicated"
  )) {
    expect_identical(
      project$definitions$scenarios[[id]]$outputPaths,
      c(aciclovir_pvb = newPath),
      label = id
    )
  }
})

test_that(".parseScenarios leaves outputPaths NULL when JSON omits outputPaths", {
  raw <- list(
    list(
      id = "NoOutputs",
      individual = "i",
      modelFile = "m.pkml"
    )
  )
  result <- .parseScenarios(raw)

  expect_null(result[["NoOutputs"]]$outputPaths)
})

test_that("addScenario aborts when a referenced individual is unknown", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      id = "bad",
      modelFile = "Aciclovir.pkml",
      individual = "Ghost"
    )
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("addScenario suggests the closest existing id for a dangling reference", {
  # Authoring catches a dangling reference eagerly and `validateProject()`
  # catches it later; both name the near miss, so the same typo reads the same
  # way whichever path finds it.
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      id = "bad",
      modelFile = "Aciclovir.pkml",
      individual = "indiv2"
    )
  )
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      id = "bad",
      modelFile = "Aciclovir.pkml",
      outputPaths = "aciclovir_pv"
    )
  )
})

test_that("addScenario leaves the reference error bare when no id is close", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      id = "bad",
      modelFile = "Aciclovir.pkml",
      outputPaths = "somethingentirelyunrelated"
    )
  )
})

test_that("addScenario accepts a valid initialConditions reference", {
  project <- testProject()
  addInitialConditions(project, "icset")
  addScenario(
    project,
    id = "withic",
    modelFile = "Aciclovir.pkml",
    initialConditions = "icset"
  )
  expect_identical(
    project$definitions$scenarios[["withic"]]$initialConditions,
    "icset"
  )
})

test_that("addScenario aborts eagerly on a dangling initialConditions ref", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      id = "bad",
      modelFile = "Aciclovir.pkml",
      initialConditions = "ghostset"
    )
  )
})

test_that("addScenario accepts the numeric simulation-time grid", {
  project <- testProject()
  # The numeric triple and the string spell the same grid, so both must land as
  # the parsed list-of-intervals the record stores.
  addScenario(
    project,
    id = "numeric",
    modelFile = "Aciclovir.pkml",
    simulationTime = c(0, 42, 48),
    simulationTimeUnit = "h"
  )
  addScenario(
    project,
    id = "string",
    modelFile = "Aciclovir.pkml",
    simulationTime = "0, 42, 48",
    simulationTimeUnit = "h"
  )
  expect_equal(
    project$definitions$scenarios[["numeric"]]$simulationTime,
    list(c(0, 42, 48))
  )
  expect_identical(
    project$definitions$scenarios[["numeric"]]$simulationTime,
    project$definitions$scenarios[["string"]]$simulationTime
  )
})

test_that("setScenario accepts the numeric simulation-time grid", {
  project <- testProject()
  setScenario(project, "testscenario", simulationTime = c(0, 48, 120))
  expect_equal(
    project$definitions$scenarios[["testscenario"]]$simulationTime,
    list(c(0, 48, 120))
  )

  # A supplied NULL still clears the field rather than leaving it untouched.
  setScenario(project, "testscenario", simulationTime = NULL)
  expect_null(project$definitions$scenarios[["testscenario"]]$simulationTime)
})

test_that("addScenario names both simulation-time forms on a bad value", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      id = "bad",
      modelFile = "Aciclovir.pkml",
      simulationTime = c(0, 42)
    )
  )
})

test_that("setScenario updates and clears the initialConditions reference", {
  project <- testProject()
  addInitialConditions(project, "icset")
  addScenario(project, id = "sc", modelFile = "Aciclovir.pkml")

  setScenario(project, "sc", initialConditions = "icset")
  expect_identical(
    project$definitions$scenarios[["sc"]]$initialConditions,
    "icset"
  )

  setScenario(project, "sc", initialConditions = NULL)
  expect_null(project$definitions$scenarios[["sc"]]$initialConditions)
})

test_that("setScenario aborts eagerly on a dangling initialConditions ref", {
  project <- testProject()
  addScenario(project, id = "sc", modelFile = "Aciclovir.pkml")
  expect_snapshot(
    error = TRUE,
    setScenario(project, "sc", initialConditions = "ghostset")
  )
})

test_that("addScenario rejects NA-valued FK args", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      id = "S",
      modelFile = "Aciclovir.pkml",
      individual = NA_character_
    )
  )
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      id = "S",
      modelFile = "Aciclovir.pkml",
      outputPaths = c("Output1", NA_character_)
    )
  )
})

test_that("addScenario treats a zero-length reference vector as none", {
  # A definition file carries `[]` for a scenario that references no output
  # paths, parameter sets, or initial conditions, so `character(0)` means what
  # `NULL` means here: there are none. Rejecting it would make a value the
  # write path produces unusable as authoring input.
  project <- testProject()
  addScenario(
    project,
    id = "nonerefs",
    modelFile = "Aciclovir.pkml",
    outputPaths = character(0),
    parameterSets = character(0),
    initialConditions = character(0)
  )
  sc <- project$definitions$scenarios[["nonerefs"]]
  expect_null(sc$outputPaths)
  expect_null(sc$parameterSets)
  expect_null(sc$initialConditions)
})

test_that("addScenario treats the empty list jsonlite yields for [] as none", {
  # Reading a definition file with `jsonlite::fromJSON()` turns `[]` into
  # `list()`, not `character(0)`, so the zero-length rule has to cover both.
  project <- testProject()
  addScenario(
    project,
    id = "emptylist",
    modelFile = "Aciclovir.pkml",
    outputPaths = list(),
    parameterSets = list()
  )
  sc <- project$definitions$scenarios[["emptylist"]]
  expect_null(sc$outputPaths)
  expect_null(sc$parameterSets)
})

test_that("setScenario clears a reference field given a zero-length vector", {
  project <- testProject()
  setScenario(
    project,
    "testscenario",
    outputPaths = character(0),
    parameterSets = list()
  )
  expect_null(project$definitions$scenarios[["testscenario"]]$outputPaths)
  expect_null(project$definitions$scenarios[["testscenario"]]$parameterSets)
})

test_that("a scenario's own written reference fields are accepted back by addScenario", {
  # The round trip an imported project needs: read a scenario's fields straight
  # out of its definition file and hand them to `addScenario()`. Read the file
  # the way the package reads it (`simplifyVector = FALSE`), so an absent
  # reference list arrives as `list()` and a populated one as a list of strings.
  project <- testProject()
  addScenario(project, id = "written", modelFile = "Aciclovir.pkml")
  addScenario(
    project,
    id = "writtenrefs",
    modelFile = "Aciclovir.pkml",
    outputPaths = c("aciclovir_pvb", "aciclovir_fat_cell")
  )
  saveProject(project)

  readDefinition <- function(id) {
    jsonlite::fromJSON(
      file.path(
        project$info$projectDirPath,
        project$paths$definitionsFolder,
        "scenarios",
        paste0(id, ".json")
      ),
      simplifyVector = FALSE
    )
  }

  bare <- readDefinition("written")
  expect_length(bare$outputPaths, 0L)
  addScenario(
    project,
    id = "rebuiltbare",
    modelFile = bare$modelFile,
    outputPaths = bare$outputPaths,
    parameterSets = bare$parameterSets,
    initialConditions = bare$initialConditions
  )
  expect_null(project$definitions$scenarios[["rebuiltbare"]]$outputPaths)

  withRefs <- readDefinition("writtenrefs")
  expect_type(withRefs$outputPaths, "list")
  expect_length(withRefs$outputPaths, 2L)
  addScenario(
    project,
    id = "rebuiltrefs",
    modelFile = withRefs$modelFile,
    outputPaths = withRefs$outputPaths
  )
  expect_named(
    project$definitions$scenarios[["rebuiltrefs"]]$outputPaths,
    c("aciclovir_pvb", "aciclovir_fat_cell")
  )
})

test_that("addScenario() takes each reference list as a list of ids", {
  project <- testProject()
  addScenario(
    project,
    "aciclovir_listrefs",
    modelFile = "Aciclovir.pkml",
    parameterSets = list("global", "aciclovir"),
    initialConditions = list("testinitialset"),
    outputPaths = list("aciclovir_pvb", "aciclovir_fat_cell")
  )
  sc <- project$definitions$scenarios[["aciclovir_listrefs"]]
  expect_equal(
    list(
      parameterSets = sc$parameterSets,
      initialConditions = sc$initialConditions,
      outputPaths = names(sc$outputPaths)
    ),
    list(
      parameterSets = c("global", "aciclovir"),
      initialConditions = "testinitialset",
      outputPaths = c("aciclovir_pvb", "aciclovir_fat_cell")
    )
  )
})

test_that("addScenario keeps rejecting a reference list holding a non-string", {
  # Only an all-strings list flattens to a reference vector; anything else is
  # still a malformed argument, not a list of ids.
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      id = "badlist",
      modelFile = "Aciclovir.pkml",
      outputPaths = list("aciclovir_pvb", 1)
    )
  )
})

test_that("addScenario collapses duplicate outputPaths to one (first-seen order)", {
  project <- testProject()
  addScenario(
    project,
    id = "dupout",
    modelFile = "Aciclovir.pkml",
    outputPaths = c("aciclovir_pvb", "aciclovir_pvb", "aciclovir_fat_cell")
  )
  sc <- project$definitions$scenarios[["dupout"]]
  expect_named(sc$outputPaths, c("aciclovir_pvb", "aciclovir_fat_cell"))
})

test_that("setScenario collapses duplicate outputPaths to one (first-seen order)", {
  project <- testProject()
  setScenario(
    project,
    "testscenario",
    outputPaths = c(
      "aciclovir_fat_cell",
      "aciclovir_pvb",
      "aciclovir_fat_cell"
    )
  )
  sc <- project$definitions$scenarios[["testscenario"]]
  expect_named(sc$outputPaths, c("aciclovir_fat_cell", "aciclovir_pvb"))
})

test_that("removeScenario uses the id argument matching addScenario", {
  project <- testProject()
  addScenario(
    project,
    id = "toremove",
    modelFile = "Aciclovir.pkml"
  )
  expect_true("toremove" %in% names(project$definitions$scenarios))
  removeScenario(project, id = "toremove")
  expect_false("toremove" %in% names(project$definitions$scenarios))
})

test_that("removeScenario skips an id holding braces with a warning", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(removeScenario(project, "ghost{x}"))
  expect_identical(project$definitions$scenarios, before)
})

test_that("addScenario aborts on an existing id, replaces it with overwrite", {
  project <- testProject()
  existing <- names(project$definitions$scenarios)[[1]]
  expect_snapshot(
    error = TRUE,
    addScenario(project, id = existing, modelFile = "Aciclovir.pkml")
  )
  before <- length(project$definitions$scenarios)
  addScenario(
    project,
    id = existing,
    modelFile = "Aciclovir.pkml",
    simulationTimeUnit = "min",
    overwrite = TRUE
  )
  expect_length(project$definitions$scenarios, before)
  expect_identical(
    project$definitions$scenarios[[existing]]$simulationTimeUnit,
    "min"
  )
})

test_that("addScenario and removeScenario clear the validation cache", {
  project <- testProject()
  .markValidated(project)
  expect_true(.isValidated(project))

  addScenario(project, id = "x", modelFile = "Aciclovir.pkml")
  expect_false(.isValidated(project))

  .markValidated(project)
  removeScenario(project, id = "x")
  expect_false(.isValidated(project))
})

test_that("addScenario stores steadyStateTime in base units and round-trips the declared unit", {
  project <- testProject()
  addScenario(
    project,
    id = "ss",
    modelFile = "Aciclovir.pkml",
    individual = "indiv1",
    steadyState = TRUE,
    steadyStateTime = 10,
    steadyStateTimeUnit = "h"
  )

  # Stored value is the base unit (minutes): 10 h -> 600 min.
  expect_equal(project$definitions$scenarios[["ss"]]$steadyStateTime, 600)
  expect_equal(project$definitions$scenarios[["ss"]]$steadyStateTimeUnit, "h")

  # Saved JSON carries the declared 10 / "h" (the serializer converts the
  # base-unit value back to the declared unit).
  out <- withr::local_tempfile(fileext = ".json")
  .saveProjectJson(project, out)
  raw <- jsonlite::fromJSON(out, simplifyVector = FALSE)
  savedSS <- Filter(\(s) identical(s[["id"]], "ss"), raw$scenarios)[[1]]
  expect_equal(savedSS$steadyStateTime, 10)
  expect_equal(savedSS$steadyStateTimeUnit, "h")

  # Reload round-trips back to the base-unit value.
  reloaded <- loadProject(out)
  expect_equal(reloaded$definitions$scenarios[["ss"]]$steadyStateTime, 600)
  expect_equal(reloaded$definitions$scenarios[["ss"]]$steadyStateTimeUnit, "h")
})

test_that("addScenario gives a steady-state scenario minutes when its unit is NULL", {
  project <- testProject()

  addScenario(
    project,
    "aciclovir_steady",
    modelFile = "Aciclovir.pkml",
    individual = "indiv1",
    steadyState = TRUE,
    steadyStateTime = 120,
    steadyStateTimeUnit = NULL
  )

  sc <- project$definitions$scenarios[["aciclovir_steady"]]
  expect_identical(
    sc[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(steadyState = TRUE, steadyStateTime = 120, steadyStateTimeUnit = "min")
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$definitions$scenarios[["aciclovir_steady"]], sc)
})

test_that("addScenario takes no unit for a scenario without steady state", {
  project <- testProject()
  addScenario(
    project,
    "aciclovir_no_steady",
    modelFile = "Aciclovir.pkml",
    individual = "indiv1",
    steadyState = FALSE,
    steadyStateTimeUnit = NULL
  )
  expect_identical(
    project$definitions$scenarios[["aciclovir_no_steady"]][c(
      "steadyState",
      "steadyStateTime",
      "steadyStateTimeUnit"
    )],
    list(
      steadyState = FALSE,
      steadyStateTime = 1000,
      steadyStateTimeUnit = NULL
    )
  )
})

# Time units and steady-state values that `addScenario()`, `setScenario()` and
# `duplicateScenario()` stop on. The error names the first field. Shared by the
# tests of the three functions below.
invalidScenarioValues <- list(
  list(steadyState = "yes"),
  list(steadyState = 1),
  list(steadyState = NA),
  list(steadyState = NULL),
  list(overwriteFormulasInSS = NULL),
  list(steadyStateTime = NA),
  list(steadyStateTime = NULL),
  list(steadyStateTime = Inf),
  list(steadyStateTime = "120"),
  list(steadyStateTime = TRUE),
  list(steadyStateTime = -5),
  list(steadyStateTime = -5, steadyState = TRUE),
  list(steadyStateTime = 0, steadyState = TRUE),
  list(simulationTimeUnit = "banana"),
  list(simulationTimeUnit = "mg"),
  list(simulationTimeUnit = ""),
  list(simulationTimeUnit = NA_character_),
  list(steadyStateTimeUnit = ""),
  list(steadyStateTimeUnit = NA_character_),
  list(overwriteFormulasInSS = "yes"),
  list(overwriteFormulasInSS = 1)
)

test_that("addScenario stops on time units and steady-state values a scenario cannot be simulated with and adds nothing", {
  project <- testProject()
  # Saved, so the project starts with no unsaved changes and a write by a
  # failed call would show in its status.
  saveProject(project)
  .markValidated(project)
  before <- project$definitions$scenarios
  statusBefore <- project$status

  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "aciclovir_steady",
      modelFile = "Aciclovir.pkml",
      individual = "indiv1",
      simulationTimeUnit = "mg",
      steadyState = NA,
      steadyStateTime = "abc",
      steadyStateTimeUnit = "banana",
      overwriteFormulasInSS = NA
    )
  )
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "aciclovir_steady",
      modelFile = "Aciclovir.pkml",
      individual = "indiv1",
      steadyStateTimeUnit = ""
    )
  )
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "aciclovir_steady",
      modelFile = "Aciclovir.pkml",
      individual = "indiv1",
      steadyStateTimeUnit = NA_character_
    )
  )
  for (value in invalidScenarioValues) {
    expect_error(
      do.call(
        addScenario,
        c(
          list(
            project,
            "aciclovir_steady",
            modelFile = "Aciclovir.pkml",
            individual = "indiv1"
          ),
          value
        )
      ),
      regexp = paste(names(value)[[1]], "must")
    )
  }
  expect_identical(project$definitions$scenarios, before)
  expect_identical(project$status, statusBefore)
  expect_true(.isValidated(project))
})

test_that("addScenario gives a steady-state time other than the default minutes when no unit is passed", {
  project <- testProject()

  addScenario(
    project,
    "aciclovir_two_hours",
    modelFile = "Aciclovir.pkml",
    individual = "indiv1",
    steadyStateTime = 120,
    steadyStateTimeUnit = NULL
  )

  sc <- project$definitions$scenarios[["aciclovir_two_hours"]]
  expect_identical(
    sc[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(
      steadyState = FALSE,
      steadyStateTime = 120,
      steadyStateTimeUnit = "min"
    )
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$scenarios[["aciclovir_two_hours"]], sc)
})

test_that("setScenario rejects `overwrite` instead of quietly setting a different field", {
  # `overwrite` is a unique prefix of `overwriteFormulasInSS`, so R's partial
  # matching turned the habit picked up from `addScenario()` into a silent change
  # to a steady-state model option (#1213).
  project <- testProject()
  before <- project$definitions$scenarios[[
    "testscenario"
  ]]$overwriteFormulasInSS

  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", overwrite = TRUE)
  )
  expect_equal(
    project$definitions$scenarios[["testscenario"]]$overwriteFormulasInSS,
    before
  )

  # And the field itself still sets, under its full name.
  setScenario(project, "testscenario", overwriteFormulasInSS = TRUE)
  expect_true(
    project$definitions$scenarios[["testscenario"]]$overwriteFormulasInSS
  )
})

test_that("setScenario names a field it cannot set rather than dropping it", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    project$setScenario("testscenario", simulationType = "Population")
  )
})

test_that("setScenario requires its fields to be named", {
  # The fields arrive through `...` (as they do for `setIndividual()` and
  # `setPopulation()`), so a positional one carries no name to apply it under.
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", "Aciclovir.pkml")
  )
  expect_identical(project$definitions$scenarios, before)
})

# solverSettings ----

test_that("addScenario stores a solverSettings block", {
  project <- testProject()
  addScenario(
    project,
    "stiff",
    modelFile = "Aciclovir.pkml",
    solverSettings = list(relTol = 1e-6, hMax = 0.5)
  )
  expect_identical(
    project$definitions$scenarios[["stiff"]]$solverSettings,
    list(relTol = 1e-6, hMax = 0.5)
  )
})

test_that("addScenario() keeps a one-setting solverSettings block as a named list", {
  project <- testProject()
  addScenario(
    project,
    "stiff",
    modelFile = "Aciclovir.pkml",
    solverSettings = list(relTol = 1e-6)
  )
  expect_identical(
    project$definitions$scenarios[["stiff"]]$solverSettings,
    list(relTol = 1e-6)
  )
})

test_that("setScenario replaces the solverSettings block rather than merging", {
  project <- testProject()
  addScenario(
    project,
    "stiff",
    modelFile = "Aciclovir.pkml",
    solverSettings = list(relTol = 1e-6, hMax = 0.5)
  )

  setScenario(project, "stiff", solverSettings = list(relTol = 1e-8))
  expect_identical(
    project$definitions$scenarios[["stiff"]]$solverSettings,
    list(relTol = 1e-8)
  )
})

test_that("setScenario clears the solverSettings block with NULL", {
  project <- testProject()
  addScenario(
    project,
    "stiff",
    modelFile = "Aciclovir.pkml",
    solverSettings = list(relTol = 1e-6)
  )

  setScenario(project, "stiff", solverSettings = NULL)
  sc <- project$definitions$scenarios[["stiff"]]
  expect_null(sc$solverSettings)
  # Cleared, not dropped: the record keeps the full field shape, so the
  # serializer and the unknown-field validator still see a known field.
  expect_true("solverSettings" %in% names(sc))
})

test_that("a scenario's solverSettings survives a save and reload", {
  project <- testProject()
  addScenario(
    project,
    "stiff",
    modelFile = "Aciclovir.pkml",
    solverSettings = list(relTol = 1e-6, mxStep = 100000)
  )
  saveProject(project)

  reloaded <- loadProject(project$info$projectFilePath)
  # `expect_equal`, not `expect_identical`: JSON has one number type, so a
  # whole `mxStep` comes back as an integer. `.applySolverSettings()` coerces
  # it either way.
  expect_equal(
    reloaded$definitions$scenarios[["stiff"]]$solverSettings,
    list(relTol = 1e-6, mxStep = 100000)
  )
})

test_that("addScenario rejects an unsound solverSettings block", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "stiff",
      modelFile = "Aciclovir.pkml",
      solverSettings = list(reltol = 1e-6, mxStep = 1.5)
    )
  )
  expect_false("stiff" %in% names(project$definitions$scenarios))
})

test_that("setScenario rejects an unsound solverSettings block", {
  project <- testProject()
  before <- project$definitions$scenarios[["testscenario"]]$solverSettings
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", solverSettings = list(hMax = "big"))
  )
  expect_identical(
    project$definitions$scenarios[["testscenario"]]$solverSettings,
    before
  )
})

# A Scenario record is not an id ----

test_that("addScenario(), setScenario() and duplicateScenario() stop when given a Scenario record as id", {
  # A record read out of the project is not an id; copying a scenario is
  # `duplicateScenario()`. The error comes before `addScenario()` would miss its
  # `modelFile`, so it names the actual mistake.
  project <- testProject()
  before <- project$definitions$scenarios
  sc <- before[["testscenario"]]
  expect_snapshot(error = TRUE, addScenario(project, sc))
  expect_snapshot(error = TRUE, addScenario(project, sc, overwrite = TRUE))
  expect_snapshot(error = TRUE, setScenario(project, sc))
  expect_snapshot(error = TRUE, project$setScenario(sc))
  expect_snapshot(error = TRUE, duplicateScenario(project, sc, "copied"))
  expect_identical(project$definitions$scenarios, before)
})

# addScenario() field shapes ----

test_that("addScenario() reads a list of intervals as one grid for one scenario", {
  # A parsed multi-interval `simulationTime` is a list of length-3 numerics; with
  # one id that is one grid, not one value per id.
  project <- testProject()
  addScenario(
    project,
    "listgrid",
    modelFile = "Aciclovir.pkml",
    simulationTime = list(c(0, 42, 48), c(48, 96, 24)),
    simulationTimeUnit = "h"
  )
  expect_equal(
    project$definitions$scenarios[["listgrid"]]$simulationTime,
    list(c(0, 42, 48), c(48, 96, 24))
  )
})

test_that("addScenario() reads a list of strings as one grid", {
  project <- testProject()
  addScenario(
    project,
    "twostrings",
    modelFile = "Aciclovir.pkml",
    simulationTime = list("0, 24, 60", "24, 48, 1"),
    simulationTimeUnit = "h"
  )
  expect_equal(
    project$definitions$scenarios[["twostrings"]]$simulationTime,
    list(c(0, 24, 60), c(24, 48, 1))
  )
})

test_that("addScenario() stores named values without their names", {
  # A value picked from a named vector carries its name; `loadProject()` reads
  # the stored field back without one.
  project <- testProject()
  models <- c(iv = "Aciclovir.pkml", po = "Aciclovir_po.pkml")
  individuals <- c(adult = "indiv1")
  addScenario(
    project,
    "aciclovir_iv",
    modelFile = models["iv"],
    individual = individuals["adult"],
    label = c(iv = "Aciclovir IV"),
    parameterSets = c(base = "global", drug = "aciclovir"),
    initialConditions = c(start = "testinitialset")
  )
  sc <- project$definitions$scenarios[["aciclovir_iv"]]
  expect_identical(
    list(
      modelFile = sc$modelFile,
      individual = sc$individual,
      label = sc$label,
      parameterSets = sc$parameterSets,
      initialConditions = sc$initialConditions
    ),
    list(
      modelFile = "Aciclovir.pkml",
      individual = "indiv1",
      label = "Aciclovir IV",
      parameterSets = c("global", "aciclovir"),
      initialConditions = "testinitialset"
    )
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$scenarios[["aciclovir_iv"]], sc)
})

test_that("addScenario() refuses a one-element list for a single-value field", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    addScenario(project, "aciclovir_iv", modelFile = list("Aciclovir.pkml"))
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("addScenario() refuses a reference list wrapped in a list", {
  # A list holding one vector of ids is not a list of ids.
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "aciclovir_iv",
      modelFile = "Aciclovir.pkml",
      parameterSets = list(c("global", "aciclovir"))
    )
  )
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "aciclovir_iv",
      modelFile = "Aciclovir.pkml",
      outputPaths = list(c("aciclovir_pvb", "aciclovir_fat_cell"))
    )
  )
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "aciclovir_iv",
      modelFile = "Aciclovir.pkml",
      initialConditions = list(c("testinitialset", "testinitialset"))
    )
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("addScenario() stops when given several ids and adds nothing", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      c("aciclovir_iv", "aciclovir_po"),
      modelFile = "Aciclovir.pkml"
    )
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("addScenario() stops when given a list of several scenario records", {
  project <- testProject()
  before <- project$definitions$scenarios
  records <- list(
    before[["testscenario"]],
    before[["testscenario_steadystate"]]
  )
  expect_snapshot(
    error = TRUE,
    addScenario(project, records, overwrite = TRUE)
  )
  expect_identical(project$definitions$scenarios, before)
})

# setScenario ----

test_that("setScenario changes a field in memory and persists on save", {
  project <- testProject()
  dir <- file.path(project$info$projectDirPath, "definitions", "scenarios")

  setScenario(project, "testscenario", simulationTime = "0, 48, 120")

  expect_equal(
    project$definitions$scenarios[["testscenario"]]$simulationTime,
    list(c(0, 48, 120))
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(
    reloaded$definitions$scenarios[["testscenario"]]$simulationTime,
    list(c(0, 48, 120))
  )
  expect_true(file.exists(file.path(dir, "testscenario.json")))
})

test_that("setScenario partial update leaves other fields untouched", {
  project <- testProject()
  before <- project$definitions$scenarios[["testscenario"]]

  setScenario(project, "testscenario", simulationTimeUnit = "min")
  after <- project$definitions$scenarios[["testscenario"]]

  expect_equal(after$simulationTimeUnit, "min")
  # Every other field is unchanged.
  for (f in setdiff(names(before), "simulationTimeUnit")) {
    expect_equal(after[[f]], before[[f]])
  }
})

test_that("setScenario invalidates the validation cache", {
  project <- testProject()
  .markValidated(project)
  expect_true(.isValidated(project))

  setScenario(project, "testscenario", simulationTimeUnit = "min")

  expect_false(.isValidated(project))
})

test_that("setScenario can clear an optional field with NULL", {
  project <- testProject()
  expect_false(is.null(
    project$definitions$scenarios[["populationscenario"]]$individual
  ))

  setScenario(project, "populationscenario", individual = NULL)

  expect_null(
    project$definitions$scenarios[["populationscenario"]]$individual
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_null(
    reloaded$definitions$scenarios[["populationscenario"]]$individual
  )
})

test_that("setScenario aborts on a non-existent scenario", {
  project <- testProject()

  expect_snapshot(
    error = TRUE,
    setScenario(project, "Ghost", simulationTimeUnit = "min")
  )
})

test_that("saveProject() fails fast on a structural violation, disk untouched", {
  project <- testProject()
  saveProject(project)
  dir <- file.path(project$info$projectDirPath, "definitions", "scenarios")
  beforeFile <- readLines(file.path(dir, "testscenario.json"))

  # A record without a modelFile is a structural violation. `setScenario()`
  # refuses one, so it is written through the internal section seam; the abort
  # happens at save (the serialize-in-memory-first guarantee), leaving disk
  # unchanged.
  scenarios <- .getSection(project, "scenarios")
  scenarios[["testscenario"]]["modelFile"] <- list(NULL)
  .setSection(project, "scenarios", scenarios)
  expect_error(
    saveProject(project),
    "modelFile"
  )
  expect_identical(readLines(file.path(dir, "testscenario.json")), beforeFile)
})

test_that("setScenario refuses to clear the required modelFile", {
  project <- testProject()
  before <- project$definitions$scenarios

  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", modelFile = NULL)
  )
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", modelFile = NA)
  )
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", modelFile = "")
  )
  expect_equal(project$definitions$scenarios, before)
})

test_that("setScenario names a scenario whose id holds braces when a change is refused", {
  # Braces survive id conversion, so the message must print them as typed.
  project <- testProject()
  addScenario(project, "aciclovir{iv}", modelFile = "Aciclovir.pkml")
  before <- project$definitions$scenarios[["aciclovir{iv}"]]
  expect_snapshot(
    error = TRUE,
    setScenario(project, "aciclovir{iv}", individual = "Ghost")
  )
  expect_identical(project$definitions$scenarios[["aciclovir{iv}"]], before)
})

test_that("the write path allows a dangling outputPathId as a lazy referential finding", {
  project <- testProject()
  # The authoring functions check references eagerly, but the lower-level
  # write-through entry point (`.setSection()`) is structural-only: an unknown
  # output-path id is allowed at write time (referential checks are lazy); it
  # is the cross-reference validator that flags it later.
  scenarios <- .getSection(project, "scenarios")
  sc <- scenarios[["testscenario"]]
  sc$outputPaths <- c(sc$outputPaths, "Ghost")
  scenarios[["testscenario"]] <- sc
  expect_no_error(.setSection(project, "scenarios", scenarios))
})

test_that("setScenario stays in memory until saveProject()", {
  source <- testProject()
  dir <- file.path(source$info$projectDirPath, "definitions", "scenarios")
  sourceFile <- readLines(file.path(dir, "testscenario.json"))

  setScenario(source, "testscenario", simulationTimeUnit = "min")

  # The edit is in memory only; the on-disk file is untouched before a save.
  expect_equal(
    source$definitions$scenarios[["testscenario"]]$simulationTimeUnit,
    "min"
  )
  expect_identical(readLines(file.path(dir, "testscenario.json")), sourceFile)
})

test_that("setScenario unit-only steadyState change relabels without rescaling", {
  project <- testProject()
  addScenario(
    project,
    id = "ss",
    modelFile = "Aciclovir.pkml",
    individual = "indiv1",
    steadyState = TRUE,
    steadyStateTime = 10,
    steadyStateTimeUnit = "h"
  )
  # Seeded: 10 h -> 600 base-min.
  expect_equal(project$definitions$scenarios[["ss"]]$steadyStateTime, 600)

  setScenario(project, "ss", steadyStateTimeUnit = "min")

  # Pure relabel: the stored base duration is unchanged, only the unit label
  # moves to "min".
  expect_equal(project$definitions$scenarios[["ss"]]$steadyStateTime, 600)
  expect_equal(project$definitions$scenarios[["ss"]]$steadyStateTimeUnit, "min")
})

test_that("setScenario with steadyStateTime still converts under the effective unit", {
  project <- testProject()
  addScenario(
    project,
    id = "ss",
    modelFile = "Aciclovir.pkml",
    individual = "indiv1",
    steadyState = TRUE,
    steadyStateTime = 10,
    steadyStateTimeUnit = "h"
  )

  # Value + unit supplied together: convert under the new unit (5 h -> 300 min).
  setScenario(project, "ss", steadyStateTime = 5, steadyStateTimeUnit = "h")
  expect_equal(project$definitions$scenarios[["ss"]]$steadyStateTime, 300)
  expect_equal(project$definitions$scenarios[["ss"]]$steadyStateTimeUnit, "h")

  # Value supplied, unit inherited from the record (still "h"): 5 h -> 300 min.
  setScenario(project, "ss", steadyStateTime = 5)
  expect_equal(project$definitions$scenarios[["ss"]]$steadyStateTime, 300)
  expect_equal(project$definitions$scenarios[["ss"]]$steadyStateTimeUnit, "h")
})

test_that("setScenario gives a scenario without a unit minutes when it turns steady state on", {
  # `aciclovir_iv` names no steady-state time or unit in its definition file.
  project <- exampleProject()

  setScenario(project, "aciclovir_iv", steadyState = TRUE)

  sc <- project$definitions$scenarios[["aciclovir_iv"]]
  expect_identical(
    sc[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(
      steadyState = TRUE,
      steadyStateTime = 1000,
      steadyStateTimeUnit = "min"
    )
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$scenarios[["aciclovir_iv"]], sc)
})

test_that("setScenario reads a steady-state time given without a unit as minutes", {
  project <- testProject()

  setScenario(project, "testscenario", steadyState = TRUE, steadyStateTime = 5)

  expect_identical(
    project$definitions$scenarios[["testscenario"]][c(
      "steadyState",
      "steadyStateTime",
      "steadyStateTimeUnit"
    )],
    list(steadyState = TRUE, steadyStateTime = 5, steadyStateTimeUnit = "min")
  )
})

test_that("setScenario gives a scenario without a unit minutes when it sets the steady-state time", {
  # `aciclovir_iv` has steady state off and names no steady-state time or unit
  # in its definition file, which stores no time without a unit.
  project <- exampleProject()

  # A whole number, stored as the double the loader reads back.
  setScenario(project, "aciclovir_iv", steadyStateTime = 120L)

  stored <- .getSection(project, "scenarios")[["aciclovir_iv"]]
  expect_named(stored, .scenarioFieldNames)
  expect_identical(
    stored[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(
      steadyState = FALSE,
      steadyStateTime = 120,
      steadyStateTimeUnit = "min"
    )
  )
  sc <- project$definitions$scenarios[["aciclovir_iv"]]
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$definitions$scenarios[["aciclovir_iv"]], sc)

  # The same for a whole number given to a scenario that has a unit.
  setScenario(project, "aciclovir_iv", steadyStateTime = 90L)
  expect_identical(
    project$definitions$scenarios[["aciclovir_iv"]]$steadyStateTime,
    90
  )
})

test_that("setScenario keeps a steady-state time in minutes when it clears the unit", {
  project <- testProject()
  addScenario(
    project,
    "aciclovir_two_hours",
    modelFile = "Aciclovir.pkml",
    individual = "indiv1",
    steadyStateTime = 2,
    steadyStateTimeUnit = "h"
  )

  setScenario(project, "aciclovir_two_hours", steadyStateTimeUnit = NULL)

  sc <- project$definitions$scenarios[["aciclovir_two_hours"]]
  expect_identical(
    sc[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(
      steadyState = FALSE,
      steadyStateTime = 120,
      steadyStateTimeUnit = "min"
    )
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$scenarios[["aciclovir_two_hours"]], sc)

  # A time passed together with an empty unit is read in minutes.
  setScenario(
    project,
    "aciclovir_two_hours",
    steadyStateTime = 2,
    steadyStateTimeUnit = NULL
  )
  expect_identical(
    project$definitions$scenarios[["aciclovir_two_hours"]][c(
      "steadyStateTime",
      "steadyStateTimeUnit"
    )],
    list(steadyStateTime = 2, steadyStateTimeUnit = "min")
  )
})

test_that("setScenario clears the unit of a scenario it turns steady state off for at the default time", {
  project <- testProject()

  setScenario(
    project,
    "testscenario_steadystate",
    steadyState = FALSE,
    steadyStateTime = 1000,
    steadyStateTimeUnit = NULL
  )

  expect_identical(
    project$definitions$scenarios[["testscenario_steadystate"]][c(
      "steadyState",
      "steadyStateTime",
      "steadyStateTimeUnit"
    )],
    list(
      steadyState = FALSE,
      steadyStateTime = 1000,
      steadyStateTimeUnit = NULL
    )
  )
})

test_that("setScenario leaves a scenario at the default steady-state time without a unit", {
  # `aciclovir_iv` has steady state off and names no steady-state time or unit.
  project <- exampleProject()
  scenarioFile <- file.path(
    project$info$projectDirPath,
    "definitions",
    "scenarios",
    "aciclovir_iv.json"
  )
  fileBefore <- readLines(scenarioFile)

  setScenario(project, "aciclovir_iv", steadyState = FALSE)

  expect_null(
    project$definitions$scenarios[["aciclovir_iv"]]$steadyStateTimeUnit
  )
  saveProject(project)
  expect_identical(readLines(scenarioFile), fileBefore)
})

test_that("setScenario clears the unit of a scenario at the default time after a reload in hours", {
  # `testscenario` has steady state off and the default 1000 min. Written in
  # hours and read back, the time differs from 1000 min by a rounding error.
  project <- testProject()
  setScenario(project, "testscenario", steadyStateTimeUnit = "h")
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)

  setScenario(reloaded, "testscenario", steadyStateTimeUnit = NULL)

  sc <- reloaded$definitions$scenarios[["testscenario"]]
  expect_equal(sc$steadyStateTime, 1000)
  expect_null(sc$steadyStateTimeUnit)
})

test_that("addScenario and setScenario keep a time unit as it is typed", {
  project <- testProject()
  addScenario(
    project,
    "aciclovir_two_hours",
    modelFile = "Aciclovir.pkml",
    individual = "indiv1",
    simulationTime = c(0, 24, 10),
    simulationTimeUnit = "H",
    steadyStateTime = 2,
    steadyStateTimeUnit = "H"
  )
  setScenario(
    project,
    "testscenario",
    simulationTimeUnit = "H",
    steadyStateTime = 2,
    steadyStateTimeUnit = "H"
  )

  scenarios <- project$definitions$scenarios
  for (id in c("aciclovir_two_hours", "testscenario")) {
    expect_identical(
      scenarios[[id]][c(
        "simulationTimeUnit",
        "steadyStateTime",
        "steadyStateTimeUnit"
      )],
      list(
        simulationTimeUnit = "H",
        steadyStateTime = 120,
        steadyStateTimeUnit = "H"
      )
    )
  }
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  ids <- names(scenarios)
  expect_identical(reloaded$definitions$scenarios[ids], scenarios[ids])
})

test_that("setScenario stops on time units and steady-state values a scenario cannot be simulated with and changes nothing", {
  project <- testProject()
  # Saved, so the project starts with no unsaved changes and a write by a
  # failed call would show in its status.
  saveProject(project)
  .markValidated(project)
  before <- project$definitions$scenarios
  statusBefore <- project$status

  expect_snapshot(
    error = TRUE,
    setScenario(
      project,
      "testscenario",
      simulationTimeUnit = "mg",
      steadyState = NA,
      steadyStateTime = "abc",
      steadyStateTimeUnit = "banana",
      overwriteFormulasInSS = NA
    )
  )
  for (value in invalidScenarioValues) {
    expect_error(
      do.call(setScenario, c(list(project, "testscenario"), value)),
      regexp = paste(names(value)[[1]], "must")
    )
  }
  expect_identical(project$definitions$scenarios, before)
  expect_identical(project$status, statusBefore)
  expect_true(.isValidated(project))
})

test_that("setScenario gives a steady-state scenario minutes when its unit is NULL", {
  project <- testProject()
  setScenario(project, "testscenario_steadystate", steadyStateTimeUnit = "h")

  # Steady state already on: the time of 500 min stays, only the unit changes.
  setScenario(project, "testscenario_steadystate", steadyStateTimeUnit = NULL)
  # Steady state turned on in the same call, for a scenario at the default
  # 1000 min.
  setScenario(
    project,
    "testscenario",
    steadyState = TRUE,
    steadyStateTimeUnit = NULL
  )

  scenarios <- project$definitions$scenarios
  steadyFields <- c("steadyState", "steadyStateTime", "steadyStateTimeUnit")
  expect_identical(
    scenarios[["testscenario_steadystate"]][steadyFields],
    list(steadyState = TRUE, steadyStateTime = 500, steadyStateTimeUnit = "min")
  )
  expect_identical(
    scenarios[["testscenario"]][steadyFields],
    list(
      steadyState = TRUE,
      steadyStateTime = 1000,
      steadyStateTimeUnit = "min"
    )
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$definitions$scenarios, scenarios)
})

test_that("setScenario() stops when given several ids and changes nothing", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    setScenario(
      project,
      c("testscenario", "populationscenario"),
      simulationTimeUnit = "min"
    )
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("setScenario() stops when given a list of several scenario records", {
  project <- testProject()
  before <- project$definitions$scenarios
  records <- list(
    before[["testscenario"]],
    before[["testscenario_steadystate"]]
  )
  expect_snapshot(error = TRUE, setScenario(project, records))
  expect_identical(project$definitions$scenarios, before)
})

test_that("setScenario() stops when a field holds several values", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", simulationTimeUnit = c("h", "min"))
  )
  # A one-element list is not a single value either.
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", modelFile = list("Aciclovir.pkml"))
  )
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", individual = list("indiv1"))
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("setScenario() refuses a reference list wrapped in a list", {
  # A list holding one vector of ids is not a list of ids.
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    setScenario(
      project,
      "testscenario",
      parameterSets = list(c("global", "aciclovir"))
    )
  )
  expect_snapshot(
    error = TRUE,
    setScenario(
      project,
      "testscenario",
      outputPaths = list(c("aciclovir_pvb", "aciclovir_fat_cell"))
    )
  )
  expect_snapshot(
    error = TRUE,
    setScenario(
      project,
      "testscenario",
      initialConditions = list(c("testinitialset", "testinitialset"))
    )
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("setScenario() takes each reference list as a list of ids", {
  project <- testProject()
  setScenario(
    project,
    "testscenario",
    parameterSets = list("global", "aciclovir"),
    initialConditions = list("testinitialset"),
    outputPaths = list("aciclovir_pvb", "aciclovir_fat_cell")
  )
  sc <- project$definitions$scenarios[["testscenario"]]
  expect_equal(
    list(
      parameterSets = sc$parameterSets,
      initialConditions = sc$initialConditions,
      outputPaths = names(sc$outputPaths)
    ),
    list(
      parameterSets = c("global", "aciclovir"),
      initialConditions = "testinitialset",
      outputPaths = c("aciclovir_pvb", "aciclovir_fat_cell")
    )
  )
})

test_that("setScenario() reads a list of intervals as the scenario's time grid", {
  project <- testProject()
  setScenario(
    project,
    "testscenario",
    simulationTime = list(c(0, 42, 48), c(48, 96, 24))
  )
  expect_equal(
    project$definitions$scenarios[["testscenario"]]$simulationTime,
    list(c(0, 42, 48), c(48, 96, 24))
  )
})

test_that("setScenario() stores a named single value without its name", {
  # A value picked from a named vector carries its name; `loadProject()` reads
  # the stored field back without one.
  project <- testProject()
  models <- c(iv = "Aciclovir.pkml", po = "Aciclovir_po.pkml")
  units <- c(short = "min", long = "h")
  setScenario(
    project,
    "testscenario",
    modelFile = models["iv"],
    individual = c(adult = "indiv1"),
    simulationTimeUnit = units["short"],
    label = c(iv = "Aciclovir IV"),
    parameterSets = c(base = "global", drug = "aciclovir"),
    initialConditions = list(start = "testinitialset"),
    outputPaths = c(plasma = "aciclovir_pvb")
  )
  sc <- project$definitions$scenarios[["testscenario"]]
  expect_identical(
    list(
      modelFile = sc$modelFile,
      individual = sc$individual,
      simulationTimeUnit = sc$simulationTimeUnit,
      label = sc$label,
      parameterSets = sc$parameterSets,
      initialConditions = sc$initialConditions,
      outputPaths = names(sc$outputPaths)
    ),
    list(
      modelFile = "Aciclovir.pkml",
      individual = "indiv1",
      simulationTimeUnit = "min",
      label = "Aciclovir IV",
      parameterSets = c("global", "aciclovir"),
      initialConditions = "testinitialset",
      outputPaths = "aciclovir_pvb"
    )
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$scenarios[["testscenario"]], sc)
})

# renameScenario ----

test_that("renameScenario moves the definition file on save and changes the in-memory key", {
  project <- testProject()
  saveProject(project)
  dir <- file.path(project$info$projectDirPath, "definitions", "scenarios")
  before <- readLines(file.path(dir, "testscenario.json"))

  renameScenario(project, "testscenario", "renamed")

  # In-memory: old key gone, new key present.
  expect_false("testscenario" %in% names(project$definitions$scenarios))
  expect_true("renamed" %in% names(project$definitions$scenarios))
  # On disk after save: old file removed, new file written.
  saveProject(project)
  expect_false(file.exists(file.path(dir, "testscenario.json")))
  expect_true(file.exists(file.path(dir, "renamed.json")))

  # Content is preserved up to the name field: the only difference between the
  # old and new file is the line carrying the scenario name (now the new id).
  after <- readLines(file.path(dir, "renamed.json"))
  changed <- which(before != after)
  expect_length(changed, 1L)
  expect_match(before[changed], "testscenario")
  expect_match(after[changed], "renamed")
})

test_that("renameScenario updates the record's stored name so a reload round-trips", {
  project <- testProject()

  renameScenario(project, "testscenario", "renamed")

  expect_equal(
    project$definitions$scenarios[["renamed"]]$id,
    "renamed"
  )
  # A reload re-derives scenarios from the tree; the new key must validate and
  # round-trip (name == key invariant holds). Renaming does not rewrite the
  # definitions that referred to the old name, so the reload reports them.
  saveProject(project)
  expect_warning(
    reloaded <- loadProject(project$info$projectFilePath),
    "unresolved cross-reference"
  )
  expect_true("renamed" %in% names(reloaded$definitions$scenarios))
  expect_equal(
    reloaded$definitions$scenarios[["renamed"]]$id,
    "renamed"
  )
  expect_no_error(validateProject(reloaded))
})

test_that("renameScenario errors clearly on a non-existent id", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    renameScenario(project, "Ghost", "renamed")
  )
})

test_that("renameScenario errors when the target id already exists", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    renameScenario(project, "testscenario", "populationscenario")
  )
})

test_that("renameScenario canonicalizes newId, warning and landing on the canonical form", {
  project <- testProject()
  expect_snapshot(
    renameScenario(project, "testscenario", "New Name")
  )
  expect_true("new_name" %in% names(project$definitions$scenarios))
  expect_false("testscenario" %in% names(project$definitions$scenarios))
})

test_that("renameScenario stays in memory until saveProject()", {
  source <- testProject()
  saveProject(source)
  dir <- file.path(source$info$projectDirPath, "definitions", "scenarios")
  sourceFiles <- list.files(dir)

  renameScenario(source, "testscenario", "renamed")

  # The edit is in memory only; the on-disk tree is untouched before a save.
  expect_true("renamed" %in% names(source$definitions$scenarios))
  expect_setequal(list.files(dir), sourceFiles)
})

test_that("renameScenario warns when a dataCombined still references it", {
  project <- testProject()
  addDataCombined(
    project,
    "dc_ref",
    simulated = list(
      list(
        label = "ref",
        scenario = "testscenario",
        path = "Organism|A|Concentration"
      )
    )
  )
  expect_snapshot(renameScenario(project, "testscenario", "renamed"))
})

# duplicateScenario ----

test_that("duplicateScenario creates an independent copy in memory, persisted on save", {
  project <- testProject()
  dir <- file.path(project$info$projectDirPath, "definitions", "scenarios")

  duplicateScenario(project, "testscenario", "copy")

  # Both exist in memory; the original is untouched.
  expect_true(all(
    c("testscenario", "copy") %in% names(project$definitions$scenarios)
  ))
  expect_equal(project$definitions$scenarios[["copy"]]$id, "copy")
  # On save, the copy is a new definition file alongside the original.
  saveProject(project)
  expect_true(file.exists(file.path(dir, "testscenario.json")))
  expect_true(file.exists(file.path(dir, "copy.json")))
})

test_that("duplicateScenario produces an independent copy: mutating it leaves the original", {
  project <- testProject()
  originalBefore <- project$definitions$scenarios[["testscenario"]]

  duplicateScenario(project, "testscenario", "copy")
  setScenario(project, "copy", simulationTimeUnit = "min")

  expect_equal(
    project$definitions$scenarios[["copy"]]$simulationTimeUnit,
    "min"
  )
  # The original record (and its file) is unchanged.
  expect_equal(project$definitions$scenarios[["testscenario"]], originalBefore)
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(
    reloaded$definitions$scenarios[["testscenario"]]$simulationTimeUnit,
    originalBefore$simulationTimeUnit
  )
})

test_that("duplicateScenario errors on a non-existent source id", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    duplicateScenario(project, "Ghost", "copy")
  )
})

test_that("duplicateScenario errors when the target id already exists", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    duplicateScenario(project, "testscenario", "populationscenario")
  )
})

test_that("duplicateScenario stays in memory until saveProject()", {
  source <- testProject()
  saveProject(source)
  dir <- file.path(source$info$projectDirPath, "definitions", "scenarios")
  sourceFiles <- list.files(dir)

  duplicateScenario(source, "testscenario", "copy")

  expect_true("copy" %in% names(source$definitions$scenarios))
  # The copy is in memory only; the on-disk tree is untouched before a save.
  expect_setequal(list.files(dir), sourceFiles)
})

test_that("duplicateScenario gives the copy the fields passed in ...", {
  project <- testProject()
  setScenario(project, "testscenario", label = "Aciclovir IV 250 mg")
  parent <- project$definitions$scenarios[["testscenario"]]

  duplicateScenario(
    project,
    "testscenario",
    "testscenario_v2",
    modelFile = "Aciclovir_v2.pkml",
    simulationTime = c(0, 12, 60)
  )

  # Every other field is the parent's; the label names the parent, so the copy
  # has none.
  expected <- parent
  expected$id <- "testscenario_v2"
  expected["label"] <- list(NULL)
  expected$modelFile <- "Aciclovir_v2.pkml"
  expected$simulationTime <- list(c(0, 12, 60))
  expect_identical(
    project$definitions$scenarios[["testscenario_v2"]],
    expected
  )
  expect_identical(project$definitions$scenarios[["testscenario"]], parent)
})

test_that("duplicateScenario leaves a field passed as NULL empty in the copy", {
  project <- testProject()
  parent <- project$definitions$scenarios[["testscenario"]]

  duplicateScenario(
    project,
    "testscenario",
    "testscenario_no_individual",
    individual = NULL,
    simulationTime = NULL
  )

  # The cleared fields keep their slots, so the copy has every scenario field.
  expected <- parent
  expected$id <- "testscenario_no_individual"
  expected[c("individual", "simulationTime")] <- list(NULL)
  # Without an individual, only the application's parameter sets are shown.
  attr(expected, "referencedParameterSets")$individual <- NULL
  expect_identical(
    project$definitions$scenarios[["testscenario_no_individual"]],
    expected
  )
})

test_that("duplicateScenario converts steadyStateTime under the unit passed with it", {
  project <- testProject()
  duplicateScenario(
    project,
    "testscenario",
    "testscenario_steady",
    steadyState = TRUE,
    steadyStateTime = 5,
    steadyStateTimeUnit = "h"
  )
  copy <- project$definitions$scenarios[["testscenario_steady"]]
  # 5 h is stored as 300 min, the base unit.
  expect_identical(
    copy[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(steadyState = TRUE, steadyStateTime = 300, steadyStateTimeUnit = "h")
  )

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$scenarios[["testscenario_steady"]], copy)
})

test_that("duplicateScenario makes a population copy when given a population", {
  project <- testProject()
  duplicateScenario(
    project,
    "testscenario",
    "testscenario_population",
    population = "testpopulation"
  )
  copy <- project$definitions$scenarios[["testscenario_population"]]
  expect_identical(
    copy[c("population", "simulationType")],
    list(population = "testpopulation", simulationType = "Population")
  )
})

test_that("duplicateScenario stops on a field it does not know or that has no name", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    duplicateScenario(
      project,
      "testscenario",
      "testscenario_v2",
      modelfile = "Aciclovir_v2.pkml"
    )
  )
  # `overwrite` belongs to `addScenario()`; a copy never replaces a scenario.
  expect_snapshot(
    error = TRUE,
    duplicateScenario(
      project,
      "testscenario",
      "testscenario_v2",
      overwrite = TRUE
    )
  )
  expect_snapshot(
    error = TRUE,
    duplicateScenario(
      project,
      "testscenario",
      "testscenario_v2",
      "Aciclovir_v2.pkml"
    )
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("duplicateScenario stops on a reference that does not exist and changes nothing", {
  project <- testProject()
  .markValidated(project)
  before <- project$definitions$scenarios
  statusBefore <- project$status
  expect_snapshot(
    error = TRUE,
    duplicateScenario(
      project,
      "testscenario",
      "testscenario_female",
      individual = "adult_female"
    )
  )
  expect_identical(project$definitions$scenarios, before)
  expect_identical(project$status, statusBefore)
  expect_true(.isValidated(project))
})

test_that("duplicateScenario stops on a reference copied from a scenario whose definition was removed", {
  project <- testProject()
  # Every scenario of the test project records this output path, so removing it
  # warns; `removeOutputPath()` tests that warning.
  suppressWarnings(removeOutputPath(project, "aciclovir_pvb"))
  # Saved, so the project starts with no unsaved changes and a write by the
  # failed call would show in its status.
  saveProject(project)
  .markValidated(project)
  before <- project$definitions$scenarios
  statusBefore <- project$status

  expect_snapshot(
    error = TRUE,
    duplicateScenario(project, "testscenario", "testscenario_v2")
  )
  expect_identical(project$definitions$scenarios, before)
  expect_identical(project$status, statusBefore)
  expect_true(.isValidated(project))

  # Giving the copy an output path that exists lets it through.
  duplicateScenario(
    project,
    "testscenario",
    "testscenario_v2",
    outputPaths = "aciclovir_fat_cell"
  )
  expect_named(
    project$definitions$scenarios[["testscenario_v2"]]$outputPaths,
    "aciclovir_fat_cell"
  )
})

test_that("duplicateScenario gives a copy without a unit minutes when it turns steady state on", {
  # `aciclovir_iv` names no steady-state time or unit in its definition file.
  project <- exampleProject()
  parent <- project$definitions$scenarios[["aciclovir_iv"]]

  duplicateScenario(
    project,
    "aciclovir_iv",
    "aciclovir_iv_steadystate_copy",
    steadyState = TRUE
  )

  expected <- parent
  expected$id <- "aciclovir_iv_steadystate_copy"
  expected$steadyState <- TRUE
  expected$steadyStateTimeUnit <- "min"
  copy <- project$definitions$scenarios[["aciclovir_iv_steadystate_copy"]]
  expect_identical(copy, expected)
  expect_identical(project$definitions$scenarios[["aciclovir_iv"]], parent)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(
    reloaded$definitions$scenarios[["aciclovir_iv_steadystate_copy"]],
    copy
  )
})

test_that("duplicateScenario gives a steady-state copy minutes when its unit is NULL", {
  project <- testProject()
  setScenario(project, "testscenario_steadystate", steadyStateTimeUnit = "h")

  # Steady state copied from the original: the time of 500 min stays.
  duplicateScenario(
    project,
    "testscenario_steadystate",
    "steady_copy",
    steadyStateTimeUnit = NULL
  )
  # Steady state turned on in the copy, at the default 1000 min.
  duplicateScenario(
    project,
    "testscenario",
    "steady_turned_on",
    steadyState = TRUE,
    steadyStateTimeUnit = NULL
  )

  scenarios <- project$definitions$scenarios
  steadyFields <- c("steadyState", "steadyStateTime", "steadyStateTimeUnit")
  expect_identical(
    scenarios[["steady_copy"]][steadyFields],
    list(steadyState = TRUE, steadyStateTime = 500, steadyStateTimeUnit = "min")
  )
  expect_identical(
    scenarios[["steady_turned_on"]][steadyFields],
    list(
      steadyState = TRUE,
      steadyStateTime = 1000,
      steadyStateTimeUnit = "min"
    )
  )
  # The original keeps its own unit.
  expect_identical(
    scenarios[["testscenario_steadystate"]]$steadyStateTimeUnit,
    "h"
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  copies <- c("steady_copy", "steady_turned_on")
  expect_identical(reloaded$definitions$scenarios[copies], scenarios[copies])
})

test_that("duplicateScenario gives a copy without a unit minutes when it sets the steady-state time", {
  # `aciclovir_iv` names no steady-state time or unit in its definition file.
  project <- exampleProject()
  parent <- project$definitions$scenarios[["aciclovir_iv"]]

  duplicateScenario(
    project,
    "aciclovir_iv",
    "aciclovir_iv_two_hours",
    steadyStateTime = 120
  )

  expected <- parent
  expected$id <- "aciclovir_iv_two_hours"
  expected$steadyStateTime <- 120
  expected$steadyStateTimeUnit <- "min"
  copy <- project$definitions$scenarios[["aciclovir_iv_two_hours"]]
  expect_identical(copy, expected)
  expect_identical(project$definitions$scenarios[["aciclovir_iv"]], parent)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(
    reloaded$definitions$scenarios[["aciclovir_iv_two_hours"]],
    copy
  )
})

test_that("duplicateScenario keeps a steady-state time in minutes when it clears the unit", {
  project <- testProject()
  addScenario(
    project,
    "aciclovir_two_hours",
    modelFile = "Aciclovir.pkml",
    individual = "indiv1",
    steadyStateTime = 2,
    steadyStateTimeUnit = "h"
  )

  duplicateScenario(
    project,
    "aciclovir_two_hours",
    "aciclovir_two_hours_copy",
    steadyStateTimeUnit = NULL
  )

  copy <- project$definitions$scenarios[["aciclovir_two_hours_copy"]]
  expect_identical(
    copy[c("steadyState", "steadyStateTime", "steadyStateTimeUnit")],
    list(
      steadyState = FALSE,
      steadyStateTime = 120,
      steadyStateTimeUnit = "min"
    )
  )
  expect_identical(
    project$definitions$scenarios[["aciclovir_two_hours"]]$steadyStateTimeUnit,
    "h"
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$scenarios[["aciclovir_two_hours_copy"]],
    copy
  )
})

test_that("duplicateScenario stops on time units and steady-state values a scenario cannot be simulated with and adds nothing", {
  project <- testProject()
  # Saved, so the project starts with no unsaved changes and a write by a
  # failed call would show in its status.
  saveProject(project)
  .markValidated(project)
  before <- project$definitions$scenarios
  statusBefore <- project$status

  expect_snapshot(
    error = TRUE,
    duplicateScenario(
      project,
      "testscenario",
      "testscenario_copy",
      simulationTimeUnit = "mg",
      steadyState = NA,
      steadyStateTime = "abc",
      steadyStateTimeUnit = "banana",
      overwriteFormulasInSS = NA
    )
  )
  for (value in invalidScenarioValues) {
    expect_error(
      do.call(
        duplicateScenario,
        c(list(project, "testscenario", "testscenario_copy"), value)
      ),
      regexp = paste(names(value)[[1]], "must")
    )
  }
  expect_identical(project$definitions$scenarios, before)
  expect_identical(project$status, statusBefore)
  expect_true(.isValidated(project))
})

test_that("duplicateScenario stops on a steady-state value copied from the original", {
  project <- testProject()
  # A value no authoring function stores, put in place the way a hand-edited
  # definition file could bring it in.
  scenarios <- .getSection(project, "scenarios")
  scenarios[["testscenario"]]$overwriteFormulasInSS <- "yes"
  .setSection(project, "scenarios", scenarios)
  .markValidated(project)
  before <- project$definitions$scenarios
  statusBefore <- project$status

  expect_snapshot(
    error = TRUE,
    duplicateScenario(project, "testscenario", "testscenario_copy")
  )
  expect_identical(project$definitions$scenarios, before)
  expect_identical(project$status, statusBefore)
  expect_true(.isValidated(project))

  # Giving the copy its own value lets it through.
  duplicateScenario(
    project,
    "testscenario",
    "testscenario_copy",
    overwriteFormulasInSS = FALSE
  )
  expect_false(
    project$definitions$scenarios[["testscenario_copy"]]$overwriteFormulasInSS
  )
})

test_that("duplicateScenario refuses to leave the copy without a model file", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    duplicateScenario(
      project,
      "testscenario",
      "testscenario_v2",
      modelFile = NULL
    )
  )
  expect_identical(project$definitions$scenarios, before)
})

# Default time unit and positive steady-state time ----

test_that("a scenario with a simulation time and no unit gets minutes in addScenario(), setScenario() and duplicateScenario()", {
  project <- testProject()
  grid <- c(0, 24, 10)

  addScenario(
    project,
    "added_default",
    modelFile = "Aciclovir.pkml",
    simulationTime = grid
  )
  addScenario(
    project,
    "added_null",
    modelFile = "Aciclovir.pkml",
    simulationTime = grid,
    simulationTimeUnit = NULL
  )
  # A scenario without a simulation time or unit that is given a time.
  addScenario(
    project,
    "no_grid",
    modelFile = "Aciclovir.pkml",
    simulationTimeUnit = NULL
  )
  duplicateScenario(project, "no_grid", "copied_grid", simulationTime = grid)
  duplicateScenario(project, "no_grid", "changed_grid")
  setScenario(project, "changed_grid", simulationTime = grid)
  # A scenario in hours whose unit is cleared keeps its numbers.
  addScenario(
    project,
    "hours",
    modelFile = "Aciclovir.pkml",
    simulationTime = grid,
    simulationTimeUnit = "h"
  )
  duplicateScenario(project, "hours", "copied_null", simulationTimeUnit = NULL)
  duplicateScenario(project, "hours", "changed_null")
  setScenario(project, "changed_null", simulationTimeUnit = NULL)

  scenarios <- project$definitions$scenarios
  for (id in c(
    "added_default",
    "added_null",
    "copied_grid",
    "changed_grid",
    "copied_null",
    "changed_null"
  )) {
    expect_identical(
      scenarios[[id]][c("simulationTime", "simulationTimeUnit")],
      list(simulationTime = list(grid), simulationTimeUnit = "min"),
      label = paste("simulation time of", id)
    )
  }
  # The scenario the copies come from keeps its hours.
  expect_identical(scenarios[["hours"]]$simulationTimeUnit, "h")
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  ids <- names(scenarios)
  expect_identical(reloaded$definitions$scenarios[ids], scenarios[ids])
})

test_that("setScenario() keeps the unit of a scenario that is given a new simulation time", {
  project <- testProject()
  setScenario(project, "testscenario", simulationTime = c(0, 48, 10))
  expect_identical(
    project$definitions$scenarios[["testscenario"]][c(
      "simulationTime",
      "simulationTimeUnit"
    )],
    list(simulationTime = list(c(0, 48, 10)), simulationTimeUnit = "h")
  )
})

test_that("a scenario without a simulation time can have no unit", {
  project <- testProject()
  addScenario(
    project,
    "model_grid",
    modelFile = "Aciclovir.pkml",
    simulationTimeUnit = NULL
  )
  setScenario(
    project,
    "testscenario",
    simulationTime = NULL,
    simulationTimeUnit = NULL
  )

  scenarios <- project$definitions$scenarios
  for (id in c("model_grid", "testscenario")) {
    expect_identical(
      scenarios[[id]][c("simulationTime", "simulationTimeUnit")],
      list(simulationTime = NULL, simulationTimeUnit = NULL)
    )
  }
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  ids <- names(scenarios)
  expect_identical(reloaded$definitions$scenarios[ids], scenarios[ids])
})

test_that("a definition file with a simulation time and no unit loads in minutes", {
  projectDir <- .copyTestProjectDir()
  scenarioDir <- file.path(projectDir, "definitions", "scenarios")
  # One file with a grid and no unit, one with neither.
  gridFile <- file.path(scenarioDir, "testscenario.json")
  noGridFile <- file.path(scenarioDir, "testscenario_steadystate.json")
  gridLines <- readLines(gridFile)
  gridLines <- sub(
    '"simulationTimeUnit": "h"',
    '"simulationTimeUnit": null',
    gridLines,
    fixed = TRUE
  )
  writeLines(gridLines, gridFile)
  noGridLines <- readLines(noGridFile)
  noGridLines <- sub(
    '("simulationTime(Unit)?": )"[^"]*"',
    "\\1null",
    noGridLines
  )
  writeLines(noGridLines, noGridFile)

  project <- loadProject(file.path(projectDir, "Project.json"))

  scenarios <- project$definitions$scenarios
  timeFields <- c("simulationTime", "simulationTimeUnit")
  expect_identical(
    scenarios[["testscenario"]][timeFields],
    list(simulationTime = list(c(0, 24, 60)), simulationTimeUnit = "min")
  )
  expect_identical(
    scenarios[["testscenario_steadystate"]][timeFields],
    list(simulationTime = NULL, simulationTimeUnit = NULL)
  )
  # The unit is what the file means, not an edit: the project has nothing to
  # save.
  expect_false(project$isModified())
  expect_true(project$status$tree_in_sync)

  # Any later save writes the unit into the file with a grid and leaves the
  # other file as it is.
  setScenario(project, "populationscenario", simulationTimeUnit = "min")
  saveProject(project)
  expect_identical(jsonlite::read_json(gridFile)$simulationTimeUnit, "min")
  expect_identical(readLines(noGridFile), noGridLines)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$scenarios,
    project$definitions$scenarios
  )
})

test_that("a scenario with steady state on needs a steady-state time greater than 0", {
  project <- testProject()
  # Accepted while steady state is off.
  addScenario(
    project,
    "zero_off",
    modelFile = "Aciclovir.pkml",
    steadyStateTime = 0
  )
  expect_identical(
    project$definitions$scenarios[["zero_off"]]$steadyStateTime,
    0
  )
  saveProject(project)
  .markValidated(project)
  before <- project$definitions$scenarios
  statusBefore <- project$status

  # The time comes from the call, and is negative or 0.
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "negative",
      modelFile = "Aciclovir.pkml",
      steadyStateTime = -5
    )
  )
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "zero",
      modelFile = "Aciclovir.pkml",
      steadyState = TRUE,
      steadyStateTime = 0
    )
  )
  # With steady state on, 0 would not do either, so the message asks for more
  # than 0.
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "negative_on",
      modelFile = "Aciclovir.pkml",
      steadyState = TRUE,
      steadyStateTime = -5
    )
  )
  # Steady state is already on and the call gives only the time.
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario_steadystate", steadyStateTime = 0)
  )
  # The time is already 0 and the call only turns steady state on.
  expect_snapshot(
    error = TRUE,
    setScenario(project, "zero_off", steadyState = TRUE)
  )
  expect_snapshot(
    error = TRUE,
    duplicateScenario(project, "zero_off", "zero_on", steadyState = TRUE)
  )
  # A time that is not a number gives one problem line, not two.
  expect_snapshot(
    error = TRUE,
    setScenario(
      project,
      "testscenario",
      steadyState = TRUE,
      steadyStateTime = "abc"
    )
  )
  expect_identical(project$definitions$scenarios, before)
  expect_identical(project$status, statusBefore)
  expect_true(.isValidated(project))

  # A time given together with the flag lets the call through, and other fields
  # of the scenario can still change.
  setScenario(project, "zero_off", label = "No steady state")
  setScenario(project, "zero_off", steadyState = TRUE, steadyStateTime = 60)
  expect_identical(
    project$definitions$scenarios[["zero_off"]][c(
      "steadyState",
      "steadyStateTime",
      "steadyStateTimeUnit"
    )],
    list(steadyState = TRUE, steadyStateTime = 60, steadyStateTimeUnit = "min")
  )
})

test_that("setScenario checks a time together with the unit and flag the scenario already has", {
  # Values a hand-edited definition file can bring in.
  projectDir <- .copyTestProjectDir()
  scenarioFile <- file.path(
    projectDir,
    "definitions",
    "scenarios",
    "testscenario_steadystate.json"
  )
  entry <- jsonlite::read_json(scenarioFile)
  entry$simulationTimeUnit <- "banana"
  entry$steadyStateTime <- 0
  jsonlite::write_json(
    entry,
    scenarioFile,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null"
  )
  project <- loadProject(file.path(projectDir, "Project.json"))
  before <- project$definitions$scenarios

  # The new grid would be read in the unit of the scenario.
  expect_snapshot(
    error = TRUE,
    setScenario(
      project,
      "testscenario_steadystate",
      simulationTime = c(0, 24, 10)
    )
  )
  # The new unit would label the steady-state time of the scenario.
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario_steadystate", steadyStateTimeUnit = "h")
  )
  expect_identical(project$definitions$scenarios, before)
  expect_false(project$isModified())

  # A call that touches none of these fields goes through, and so does one that
  # gives the missing value too.
  setScenario(project, "testscenario_steadystate", label = "Steady state")
  setScenario(
    project,
    "testscenario_steadystate",
    simulationTime = c(0, 24, 10),
    simulationTimeUnit = "h",
    steadyStateTime = 2,
    steadyStateTimeUnit = "h"
  )
  expect_identical(
    project$definitions$scenarios[["testscenario_steadystate"]][c(
      "label",
      "simulationTime",
      "simulationTimeUnit",
      "steadyStateTime",
      "steadyStateTimeUnit"
    )],
    list(
      label = "Steady state",
      simulationTime = list(c(0, 24, 10)),
      simulationTimeUnit = "h",
      steadyStateTime = 120,
      steadyStateTimeUnit = "h"
    )
  )
})

test_that("duplicateScenario stops on a time unit or steady-state time copied from a definition file", {
  projectDir <- .copyTestProjectDir()
  scenarioFile <- file.path(
    projectDir,
    "definitions",
    "scenarios",
    "testscenario_steadystate.json"
  )
  entry <- jsonlite::read_json(scenarioFile)
  entry$simulationTimeUnit <- "banana"
  entry$steadyStateTime <- 0
  jsonlite::write_json(
    entry,
    scenarioFile,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null"
  )
  project <- loadProject(file.path(projectDir, "Project.json"))
  before <- project$definitions$scenarios

  expect_snapshot(
    error = TRUE,
    duplicateScenario(project, "testscenario_steadystate", "steady_copy")
  )
  expect_identical(project$definitions$scenarios, before)
  expect_false(project$isModified())
})

# Single-value fields and removeScenario ----

test_that("removeScenario warns when a dataCombined still references it", {
  project <- testProject()
  addDataCombined(
    project,
    "dc_ref",
    simulated = list(
      list(
        label = "ref",
        scenario = "testscenario",
        path = "Organism|A|Concentration"
      )
    )
  )
  expect_snapshot(removeScenario(project, "testscenario"))
})

test_that("addScenario() stops when a field holds several values", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    addScenario(project, "s1", modelFile = c("A.pkml", "B.pkml"))
  )
  # Several intervals of one grid go in one string or a list; two strings are
  # two values.
  expect_snapshot(
    error = TRUE,
    addScenario(
      project,
      "s1",
      modelFile = "Aciclovir.pkml",
      simulationTime = c("0, 24, 60", "24, 48, 1")
    )
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("removeScenario removes a vector of ids", {
  project <- testProject()
  addScenario(project, "s1", modelFile = "Aciclovir.pkml")
  addScenario(project, "s2", modelFile = "Aciclovir.pkml")
  removeScenario(project, c("s1", "s2"))
  expect_false(any(c("s1", "s2") %in% names(project$definitions$scenarios)))
})

# buildSimulations ----

test_that("buildSimulations returns simulation + population without running", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  built <- buildSimulations(project, scenarios = "testscenario")
  expect_named(built, "testscenario")
  expect_named(built$testscenario, c("simulation", "population"))
  expect_s3_class(built$testscenario$simulation, "Simulation")
  expect_null(built$testscenario$population)
})

test_that("buildSimulations attaches a Population for a population scenario", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  built <- buildSimulations(project, scenarios = "populationscenario")
  expect_s3_class(built$populationscenario$population, "Population")
})

test_that("buildSimulations applies customParams to the built simulation", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  path <- "Organism|Liver|EHC continuous fraction"
  built <- buildSimulations(
    project,
    scenarios = "testscenario",
    customParams = list(paths = path, values = 0.42, units = "")
  )
  applied <- ospsuite::getQuantityValuesByPath(
    quantityPaths = path,
    simulation = built$testscenario$simulation
  )
  expect_equal(applied, 0.42)
})

test_that("buildSimulations errors on an unknown scenario name", {
  withr::local_options(lifecycle_verbosity = "quiet")
  project <- testProject()
  # The non-canonical name is deliberate: the abort must name the id the
  # project would have filed it under, and the canonicalization says so.
  expect_warning(
    expect_error(
      buildSimulations(project, scenarios = "NopeNope"),
      regexp = "nopenope"
    ),
    "Canonicalized 1 id"
  )
})

test_that("buildSimulations rejects a non-Project", {
  expect_error(
    buildSimulations("not a project"),
    regexp = "must be a"
  )
})

# Print method ----

test_that("print.Scenario renders the configured fields", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$scenarios[["testscenario"]]))
})

test_that("print.Scenario leaves out the sets of an individual or application it no longer names", {
  scenario <- testProject()$definitions$scenarios[["testscenario"]]
  scenario$individual <- "another_individual"
  scenario["application"] <- list(NULL)

  printed <- utils::capture.output(print(scenario))
  expect_false(any(grepl("Parameter Sets (", printed, fixed = TRUE)))
})

test_that("print.Scenario drops the sets of a removed individual and application after a change", {
  project <- testProject()
  setScenario(project, "testscenario", steadyState = TRUE)
  suppressWarnings({
    removeIndividual(project, "indiv1")
    removeApplication(project, "aciclovir_iv_250mg")
  })

  printed <- utils::capture.output(
    print(project$definitions$scenarios[["testscenario"]])
  )
  expect_false(any(grepl("Parameter Sets (", printed, fixed = TRUE)))
})

test_that("print.Scenario lists output paths, flagging unresolved ids", {
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  scenario <- Scenario(
    id = "outputs",
    modelFile = "Aciclovir.pkml",
    outputPaths = c(
      plasma = "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)",
      kidney_urine = NA_character_
    )
  )
  expect_snapshot(print(scenario))
})

test_that("print.Scenario shows an empty output-path block when there are none", {
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  scenario <- Scenario(id = "nooutputs", modelFile = "Aciclovir.pkml")
  expect_snapshot(print(scenario))
})

# label ----

test_that("addScenario keeps a label exactly as typed while the id is canonicalized", {
  project <- testProject()
  expect_warning(
    addScenario(
      project,
      "Aciclovir_IV-2.5mg/kg",
      modelFile = "Aciclovir.pkml",
      label = "Aciclovir_IV-2.5mg/kg"
    ),
    "aciclovir_iv-2.5mg_kg"
  )

  sc <- project$definitions$scenarios[["aciclovir_iv-2.5mg_kg"]]
  expect_identical(sc$id, "aciclovir_iv-2.5mg_kg")
  expect_identical(sc$label, "Aciclovir_IV-2.5mg/kg")
})

test_that("addScenario sets no label unless one is passed", {
  project <- testProject()
  suppressWarnings(addScenario(
    project,
    "MyScenario",
    modelFile = "Aciclovir.pkml"
  ))
  saveProject(project)

  expect_null(project$definitions$scenarios[["myscenario"]]$label)
  file <- file.path(
    project$info$projectDirPath,
    "definitions",
    "scenarios",
    "myscenario.json"
  )
  expect_false("label" %in% names(jsonlite::read_json(file)))
})

test_that("a scenario label survives save and load", {
  project <- testProject()
  label <- "Aciclovir IV {250 mg} / Kidney"
  setScenario(project, "testscenario", label = label)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$scenarios[["testscenario"]]$label,
    label
  )

  # Written again from memory into a fresh folder, as a tree, the label still
  # reads back unchanged.
  rewritten <- .reloadThroughTree(reloaded)
  expect_identical(
    rewritten$definitions$scenarios[["testscenario"]]$label,
    label
  )
})

test_that("setScenario sets a label and clears it with NULL", {
  project <- testProject()

  setScenario(project, "testscenario", label = "Aciclovir IV")
  expect_identical(
    project$definitions$scenarios[["testscenario"]]$label,
    "Aciclovir IV"
  )

  setScenario(project, "testscenario", label = NULL)
  expect_null(project$definitions$scenarios[["testscenario"]]$label)
  expect_named(
    project$definitions$scenarios[["testscenario"]],
    .scenarioFieldNames
  )
})

test_that("addScenario stops on an empty modelFile and adds nothing", {
  project <- testProject()
  before <- project$definitions$scenarios
  expect_snapshot(
    error = TRUE,
    addScenario(project, "aciclovir_no_model", modelFile = "")
  )
  expect_identical(project$definitions$scenarios, before)
})

test_that("addScenario and setScenario refuse a label that is not one non-empty string", {
  project <- testProject()
  before <- project$definitions$scenarios

  expect_snapshot(
    error = TRUE,
    addScenario(project, "numbered", modelFile = "Aciclovir.pkml", label = 1)
  )
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", label = NA)
  )
  # An empty label would print in one place and not the other, and an Excel
  # round trip reads its blank cell back as no label.
  expect_snapshot(
    error = TRUE,
    setScenario(project, "testscenario", label = "")
  )
  expect_equal(project$definitions$scenarios, before)
})

test_that("validateProject reports a hand-edited label that is not one string", {
  project <- testProject()
  saveProject(project)
  file <- file.path(
    project$info$projectDirPath,
    "definitions",
    "scenarios",
    "testscenario.json"
  )
  entry <- jsonlite::read_json(file)
  entry$label <- list("Aciclovir", "IV")
  jsonlite::write_json(entry, file, auto_unbox = TRUE, null = "null")
  reloaded <- loadProject(project$info$projectFilePath)

  messages <- vapply(
    validateProject(reloaded)$scenarios$critical_errors,
    function(e) e$message,
    character(1)
  )
  expect_true(
    "Scenario 'testscenario' has a label that is not a single non-empty string" %in%
      messages
  )
})

test_that("print shows a scenario's label after its id, and the section lists it", {
  project <- testProject()
  setScenario(project, "testscenario", label = "Aciclovir IV 250 mg")

  expect_snapshot({
    print(project$definitions$scenarios[["testscenario"]])
    print(project$definitions$scenarios)
  })
})

test_that("print leaves out a label that is not one string, as the section print does", {
  project <- testProject()
  scenarios <- .getSection(project, "scenarios")
  scenarios[["testscenario"]]["label"] <- list(list("Aciclovir", "IV"))
  .setSection(project, "scenarios", scenarios)

  printed <- utils::capture.output(
    print(project$definitions$scenarios[["testscenario"]])
  )
  expect_false(any(grepl("Label", printed, fixed = TRUE)))
})

test_that("duplicateScenario gives the copy a label only when one is passed", {
  project <- testProject()
  setScenario(project, "testscenario", label = "Aciclovir IV 250 mg")

  duplicateScenario(project, "testscenario", "testscenario_copy")

  expect_identical(
    project$definitions$scenarios[["testscenario"]]$label,
    "Aciclovir IV 250 mg"
  )
  expect_null(project$definitions$scenarios[["testscenario_copy"]]$label)
  expect_named(
    project$definitions$scenarios[["testscenario_copy"]],
    .scenarioFieldNames
  )

  duplicateScenario(
    project,
    "testscenario",
    "testscenario_relabelled",
    label = "Aciclovir IV 250 mg, copy"
  )
  expect_identical(
    project$definitions$scenarios[["testscenario_relabelled"]]$label,
    "Aciclovir IV 250 mg, copy"
  )
})
