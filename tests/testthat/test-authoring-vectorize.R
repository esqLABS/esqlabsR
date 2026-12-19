test_that(".assertIdVector accepts a non-empty character vector", {
  expect_identical(.assertIdVector(c("a", "b")), c("a", "b"))
})

test_that(".assertIdVector rejects empty, NA, or non-character ids", {
  expect_snapshot(error = TRUE, .assertIdVector(character(0)))
  expect_snapshot(error = TRUE, .assertIdVector(c("a", NA)))
  expect_snapshot(error = TRUE, .assertIdVector(c("a", "")))
  expect_snapshot(error = TRUE, .assertIdVector(1:3))
})

test_that(".assertIdVector with allowEmpty accepts no ids", {
  expect_identical(
    .assertIdVector(character(0), allowEmpty = TRUE),
    character(0)
  )
})

test_that(".recycleField recycles a length-1 value to all N", {
  expect_identical(
    .recycleField("x", 3L, "f"),
    list("x", "x", "x")
  )
})

test_that(".recycleField aligns a length-N value by position", {
  expect_identical(
    .recycleField(c("a", "b", "c"), 3L, "f"),
    list("a", "b", "c")
  )
})

test_that(".recycleField passes NULL through as N NULLs", {
  expect_identical(.recycleField(NULL, 2L, "f"), list(NULL, NULL))
})

test_that(".recycleField aborts on a length that is neither 1 nor N", {
  expect_snapshot(error = TRUE, .recycleField(c("a", "b"), 3L, "weight"))
})

test_that(".wholeField applies a vector whole to every definition", {
  expect_identical(
    .wholeField(c("global", "def"), 2L),
    list(c("global", "def"), c("global", "def"))
  )
})

test_that(".wholeField aligns a length-N list of vectors per definition", {
  expect_identical(
    .wholeField(list(c("a", "b"), "c"), 2L),
    list(c("a", "b"), "c")
  )
})

test_that(".alignAuthoringArgs builds N per-definition field sets", {
  out <- .alignAuthoringArgs(
    id = c("a", "b"),
    scalarFields = list(species = "Human", gender = c("FEMALE", "MALE")),
    wholeFields = list(parameterSets = c("global", "def"))
  )
  expect_length(out, 2L)
  expect_identical(
    out[[1]],
    list(
      species = "Human",
      gender = "FEMALE",
      parameterSets = c("global", "def")
    )
  )
  expect_identical(
    out[[2]],
    list(species = "Human", gender = "MALE", parameterSets = c("global", "def"))
  )
})

test_that(".alignAuthoringArgs preserves NULL fields as present-but-NULL", {
  out <- .alignAuthoringArgs(
    id = "a",
    scalarFields = list(species = "Human", population = NULL)
  )
  expect_true("population" %in% names(out[[1]]))
  expect_null(out[[1]]$population)
})

test_that(".alignAuthoringArgs propagates a length error naming the field", {
  expect_snapshot(
    error = TRUE,
    .alignAuthoringArgs(
      id = c("a", "b", "c"),
      scalarFields = list(weight = c(60, 70))
    )
  )
})

test_that(".assertAuthoringFieldsNamed passes a fully named field list", {
  fields <- list(species = "Rat", weight = 0.25)
  expect_identical(.assertAuthoringFieldsNamed(fields), fields)
  expect_identical(.assertAuthoringFieldsNamed(list()), list())
})

test_that(".assertAuthoringFieldsNamed names the unnamed positions", {
  # Every field is looked up by name downstream, so an unnamed one used to
  # vanish without a word. It arrives that way when a `set*()` field is passed
  # positionally.
  expect_snapshot(error = TRUE, .assertAuthoringFieldsNamed(list("Rat")))
  expect_snapshot(
    error = TRUE,
    .assertAuthoringFieldsNamed(list(species = "Rat", "UNKNOWN"))
  )
})

test_that(".assertSingleId passes one id", {
  expect_identical(
    .assertSingleId("aciclovir_iv", "addScenario", "scenario"),
    "aciclovir_iv"
  )
  # No id at all is left to the caller's own id check, which says what an id
  # must be.
  expect_identical(
    .assertSingleId(character(0), "addScenario", "scenario"),
    character(0)
  )
  # So is an object passed as the id: its length counts its bindings, not ids.
  notAnId <- new.env()
  notAnId$species <- "Human"
  notAnId$weight <- 73
  expect_identical(
    .assertSingleId(notAnId, "addIndividual", "individual"),
    notAnId
  )
  # One scenario record passed back is one definition, not one per field.
  record <- Scenario(id = "aciclovir_iv", modelFile = "Aciclovir.pkml")
  expect_identical(
    .assertSingleId(record, "addScenario", "scenario"),
    record
  )
})

test_that(".assertSingleId names the function and the definition for several ids", {
  expect_snapshot(
    error = TRUE,
    .assertSingleId(
      c("aciclovir_iv", "aciclovir_po"),
      "addScenario",
      "scenario"
    )
  )
  expect_snapshot(
    error = TRUE,
    .assertSingleId(
      c("healthy_adult", "renal_impaired", "elderly"),
      "setIndividual",
      "individual"
    )
  )
  # Two scenario records passed back at once, as a list of the two.
  records <- list(
    Scenario(id = "aciclovir_iv", modelFile = "Aciclovir.pkml"),
    Scenario(id = "aciclovir_po", modelFile = "Aciclovir.pkml")
  )
  expect_snapshot(
    error = TRUE,
    .assertSingleId(records, "addScenario", "scenario")
  )
})

test_that(".assertSingleValueFields passes absent and single values", {
  fields <- list(
    species = "Human",
    weight = 73,
    gender = NULL,
    seed = NA
  )
  expect_identical(.assertSingleValueFields(fields), fields)
  expect_identical(.assertSingleValueFields(list()), list())
})

test_that(".assertSingleValueFields names a field with several, no or a list of values", {
  expect_snapshot(
    error = TRUE,
    .assertSingleValueFields(list(species = "Human", weight = c(73, 81)))
  )
  expect_snapshot(
    error = TRUE,
    .assertSingleValueFields(list(weight = numeric(0)))
  )
  expect_snapshot(
    error = TRUE,
    .assertSingleValueFields(list(gender = list("MALE")))
  )
  expect_snapshot(
    error = TRUE,
    .assertSingleValueFields(list(population = new.env()))
  )
  # A table is described by its kind, not as a list.
  expect_snapshot(
    error = TRUE,
    .assertSingleValueFields(
      list(population = data.frame(weight = c(73, 81)))
    )
  )
})

test_that(".assertSingleValueFields lets the named fields hold several values", {
  fields <- list(
    species = "Human",
    parameterSets = list("global", "aciclovir"),
    proteinOntogenies = c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  )
  expect_identical(
    .assertSingleValueFields(
      fields,
      except = c("parameterSets", "proteinOntogenies")
    ),
    fields
  )
  # The other fields are still checked.
  expect_snapshot(
    error = TRUE,
    .assertSingleValueFields(
      list(
        gender = c("MALE", "FEMALE"),
        parameterSets = c("global", "aciclovir")
      ),
      except = "parameterSets"
    )
  )
})

test_that(".assertSingleValueFields does not skip a field without a name", {
  expect_snapshot(
    error = TRUE,
    .assertSingleValueFields(list(species = "Human", c("MALE", "FEMALE")))
  )
})

test_that("setIndividual() rejects a positionally passed field", {
  project <- .fakeProject(
    individuals = list(indiv1 = list(species = "Human"))
  )
  expect_error(setIndividual(project, "indiv1", "Rat"), "must be named")
  # The silent-drop version left the individual untouched and said nothing.
  expect_identical(project$definitions$individuals$indiv1$species, "Human")
})

test_that("setPopulation() rejects a positionally passed field", {
  project <- .fakeProject(
    populations = list(pop1 = list(species = "Human"))
  )
  expect_error(setPopulation(project, "pop1", "Rat"), "must be named")
})

test_that("the unnamed-field hint points at no one set*() function", {
  # `setScenario()`, `setIndividual()` and `setPopulation()` all raise it, and
  # they share no field, so an example written for one misdirects the other two.
  # The abort header already names the function the caller used.
  project <- .fakeProject(
    populations = list(pop1 = list(species = "Human"))
  )
  err <- expect_error(setPopulation(project, "pop1", "Rat"))
  expect_no_match(
    conditionMessage(err),
    "setScenario|setIndividual|setPopulation"
  )
})

test_that(".coerceNumericField returns NULL for NULL and as.double otherwise", {
  # A NULL passes through as NULL so the set-path loops delete the key (clearing
  # the optional field); any other value coerces with as.double().
  expect_null(.coerceNumericField(NULL))
  expect_identical(.coerceNumericField(45), 45)
  expect_identical(.coerceNumericField("45"), 45)
})

test_that(".isUnsetNumericField treats NA as unset but NaN as a value", {
  # An empty workbook cell arrives as NA, so NA means "field not set".
  expect_true(.isUnsetNumericField(NA))
  expect_true(.isUnsetNumericField(NA_real_))
  expect_true(.isUnsetNumericField(NA_character_))
  # NaN satisfies is.na() but never comes from an empty cell: it comes from a
  # calculation that went wrong, so it is a value, and an invalid one.
  expect_false(.isUnsetNumericField(NaN))
  expect_false(.isUnsetNumericField(45))
  expect_false(.isUnsetNumericField(c(NA, NA)))
})

test_that(".isInvalidNumericField rejects NaN and anything not coercing to a number", {
  expect_true(.isInvalidNumericField(NaN))
  expect_true(.isInvalidNumericField(Inf))
  expect_true(.isInvalidNumericField("80kg"))
  expect_true(.isInvalidNumericField(c(1, 2)))
  # Not set, so not invalid.
  expect_false(.isInvalidNumericField(NULL))
  expect_false(.isInvalidNumericField(NA))
  # Set and usable, including a numeric-like string from a workbook.
  expect_false(.isInvalidNumericField(45))
  expect_false(.isInvalidNumericField("45"))
})

test_that("every add*() function rejects an overwrite that is not a single TRUE or FALSE", {
  # Each call targets a definition the test project already holds (or, for the
  # kinds it holds none of, a valid new one), so the value of `overwrite` is
  # what decides whether the call goes through.
  addCalls <- list(
    addApplication = function(project, overwrite) {
      addApplication(
        project,
        "aciclovir_iv_250mg",
        parameterSets = "aciclovir_iv_250mg_default",
        overwrite = overwrite
      )
    },
    addApplicationParameterSet = function(project, overwrite) {
      addApplicationParameterSet(
        project,
        "aciclovir_iv_250mg_default",
        overwrite = overwrite
      )
    },
    addIndividualParameterSet = function(project, overwrite) {
      addIndividualParameterSet(
        project,
        "indiv1_default",
        overwrite = overwrite
      )
    },
    addDataCombined = function(project, overwrite) {
      addDataCombined(
        project,
        "aciclovir_pvb_profile",
        simulated = list(list(
          label = "Simulated",
          scenario = "testscenario",
          path = "aciclovir_pvb"
        )),
        overwrite = overwrite
      )
    },
    addInitialConditionEntry = function(project, overwrite) {
      addInitialConditionEntry(
        project,
        "testinitialset",
        path = "Organism|VenousBlood|Plasma|Aciclovir",
        value = 0.5,
        unit = "µmol",
        overwrite = overwrite
      )
    },
    addInitialConditions = function(project, overwrite) {
      addInitialConditions(project, "testinitialset", overwrite = overwrite)
    },
    addObservedDataSource = function(project, overwrite) {
      addObservedDataSource(
        project,
        list(
          type = "excel",
          file = "Aciclovir_TimeValuesData.xlsx",
          importerConfiguration = "esqlabs_dataImporter_configuration.xml"
        ),
        id = "aciclovir_timevaluesdata",
        overwrite = overwrite
      )
    },
    addOutputPath = function(project, overwrite) {
      addOutputPath(
        project,
        "aciclovir_pvb",
        "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)",
        overwrite = overwrite
      )
    },
    addParameterEntry = function(project, overwrite) {
      addParameterEntry(
        project,
        "aciclovir",
        containerPath = "Aciclovir",
        parameterName = "Lipophilicity",
        value = -0.1,
        units = "Log Units",
        overwrite = overwrite
      )
    },
    addParameterSet = function(project, overwrite) {
      addParameterSet(project, "aciclovir", overwrite = overwrite)
    },
    addPIOutputMapping = function(project, overwrite) {
      addPIOutputMapping(
        project,
        "aciclovirsimple",
        outputPath = "aciclovir_pvb",
        observedData = testObservedDataId,
        scenarios = "testscenario",
        overwrite = overwrite
      )
    },
    addPIParameter = function(project, overwrite) {
      addPIParameter(
        project,
        "aciclovirsimple",
        path = "Organism|Liver|EHC continuous fraction",
        scenarios = "testscenario",
        minValue = 0.5,
        maxValue = 1.0,
        startValue = 0.8,
        overwrite = overwrite
      )
    },
    addPITask = function(project, overwrite) {
      addPITask(
        project,
        "aciclovirsimple",
        scenarios = "testscenario",
        overwrite = overwrite
      )
    },
    addScenario = function(project, overwrite) {
      addScenario(
        project,
        "testscenario",
        modelFile = "Aciclovir.pkml",
        overwrite = overwrite
      )
    }
  )
  invalidValues <- list(
    missing = NA,
    text = "yes",
    twoValues = c(TRUE, FALSE)
  )
  expectedMessage <- "`overwrite` must be a single `TRUE` or `FALSE`."

  project <- testProject()
  definitionsBefore <- project$definitions
  observed <- list()
  expected <- list()
  for (fn in names(addCalls)) {
    for (value in names(invalidValues)) {
      case <- paste(fn, value)
      observed[[case]] <- tryCatch(
        {
          addCalls[[fn]](project, invalidValues[[value]])
          "no error"
        },
        error = function(e) cli::ansi_strip(conditionMessage(e))
      )
      expected[[case]] <- expectedMessage
    }
  }
  expect_equal(observed, expected)
  # A rejected call leaves the project as it was.
  expect_equal(project$definitions, definitionsBefore)
})

test_that("an invalid overwrite names the add*() function in the error", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addParameterSet(project, "aciclovir", overwrite = NA)
  )
})
