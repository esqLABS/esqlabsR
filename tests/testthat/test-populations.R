test_that("addPopulation and setPopulation read NA as an unset numeric field", {
  # An empty workbook cell arrives as `NA`, and the Excel import already reads it
  # as an absent field, so hand-authoring the same value has to agree (#1213).
  project <- testProject()
  addPopulation(
    project,
    "nafields",
    species = "Human",
    numberOfIndividuals = 3,
    proportionOfFemales = NA,
    weightMin = NA_real_
  )
  entry <- project$definitions$populations[["nafields"]]
  expect_null(entry$proportionOfFemales)
  expect_null(entry$weightMin)

  # On the set path an `NA` clears a field that is set, as `NULL` does.
  setPopulation(project, "nafields", proportionOfFemales = 0.5)
  expect_equal(
    project$definitions$populations[["nafields"]]$proportionOfFemales,
    0.5
  )
  setPopulation(project, "nafields", proportionOfFemales = NA)
  expect_null(project$definitions$populations[["nafields"]]$proportionOfFemales)

  # A value that is not NA but does not coerce to a number is still a mistake.
  expect_error(
    addPopulation(
      project,
      "bad",
      species = "Human",
      numberOfIndividuals = 3,
      proportionOfFemales = "many"
    ),
    "single finite number"
  )
})

test_that("`sampleRandomValue()` rejects an unsupported distribution", {
  expect_error(
    sampleRandomValue("xyz", 5, 2, 10),
    messages$distributionNotSupported("xyz")
  )
})

test_that("`sampleRandomValue()` returns the requested number of values", {
  withr::local_seed(123)
  expect_length(sampleRandomValue(Distributions$Normal, 5, 2, 10), 10)
  expect_length(sampleRandomValue(Distributions$LogNormal, 5, 2, 10), 10)
})

# The exact draws are coupled to R's RNG stream (fragile across R versions), so
# these assert the sampler's statistical shape instead: over a large sample the
# mean and sd must match the requested target moments (both distributions are
# parameterized so their realized mean is `mean` and sd is `sd`), within a
# generous tolerance that still catches a broken sampler.
test_that("`sampleRandomValue()` Normal draws match the target mean and sd", {
  withr::local_seed(123)
  mean <- 5
  sd <- 2
  values <- sampleRandomValue(Distributions$Normal, mean, sd, 1e5)

  expect_equal(base::mean(values), mean, tolerance = 0.05)
  expect_equal(stats::sd(values), sd, tolerance = 0.05)
})

test_that("`sampleRandomValue()` LogNormal draws are positive and match target moments", {
  withr::local_seed(123)
  mean <- 5
  sd <- 2
  values <- sampleRandomValue(Distributions$LogNormal, mean, sd, 1e5)

  expect_true(all(values > 0))
  expect_equal(base::mean(values), mean, tolerance = 0.05)
  expect_equal(stats::sd(values), sd, tolerance = 0.05)
})

test_that("extendPopulationByUserDefinedParams works", {
  withr::local_seed(42)

  population <- ospsuite::loadPopulation(system.file(
    "extdata",
    "pop.csv",
    package = "ospsuite"
  ))

  esqlabsR::extendPopulationByUserDefinedParams(
    population = population,
    parameterPaths = c("Organism|Kidney|GFR"),
    meanValues = 0.12,
    sdValues = 0.001,
    distributions = "Normal"
  )

  expect_snapshot(
    population$getParameterValuesForIndividual(4)
  )
})

test_that("extendPopulationFromXLS works", {
  withr::with_tempfile(
    new = "PopulationParameters",
    fileext = ".xlsx",
    code = {
      .writeExcel(
        path = PopulationParameters,
        data = list(
          "UserDefinedVariability" = data.frame(
            `Container Path` = c("Organism|Kidney", "Organism|Kidney"),
            `Parameter Name` = c("GFR", "eGFR"),
            "Mean" = 0.12,
            "SD" = 0.001,
            "Distribution" = "Normal",
            check.names = FALSE
          )
        )
      )

      population <- ospsuite::loadPopulation(
        system.file(
          "extdata",
          "pop.csv",
          package = "ospsuite"
        )
      )

      withr::local_seed(42)
      extendPopulationFromXLS(
        population,
        PopulationParameters,
        sheet = "UserDefinedVariability"
      )
      expect_snapshot(
        population$getParameterValuesForIndividual(4)
      )
      expect_true(all(
        c("Organism|Kidney|GFR", "Organism|Kidney|eGFR") %in%
          population$allParameterPaths
      ))
    }
  )
})

test_that("extendPopulationFromXLS throws an error if the sheet has wrong structure", {
  withr::with_tempfile(
    new = "PopulationParameters",
    fileext = ".xlsx",
    code = {
      population <- ospsuite::loadPopulation(system.file(
        "extdata",
        "pop.csv",
        package = "ospsuite"
      ))

      .writeExcel(
        path = PopulationParameters,
        data = list(
          "UserDefinedVariability" = data.frame(
            `Container Path` = character(),
            `Parameter Name` = character(),
            "Mean" = numeric(),
            "SD" = numeric(),
            # "Distribution" = character(),  # Distribution column is missing
            check.names = FALSE
          )
        )
      )

      expect_error(
        extendPopulationFromXLS(
          population,
          PopulationParameters,
          sheet = "UserDefinedVariability"
        ),
        regexp = "has wrong structure"
      )

      .writeExcel(
        path = PopulationParameters,
        data = list(
          "UserDefinedVariability" = data.frame(
            "Container.Path" = character(), # column name is wrong
            `Parameter Name` = character(),
            "Mean" = numeric(),
            "SD" = numeric(),
            "Distribution" = character(),
            check.names = FALSE
          )
        )
      )

      expect_error(
        extendPopulationFromXLS(
          population,
          PopulationParameters,
          sheet = "UserDefinedVariability"
        ),
        regexp = "has wrong structure"
      )
    }
  )
})

test_that("extendPopulationFromXLS throws an error if specified sheet is empty or data is missing", {
  withr::with_tempfile(
    new = "PopulationParameters",
    fileext = ".xlsx",
    code = {
      .writeExcel(
        path = PopulationParameters,
        data = list(
          "UserDefinedVariability" = data.frame(
            `Container Path` = character(),
            `Parameter Name` = character(),
            "Mean" = numeric(),
            "SD" = numeric(),
            "Distribution" = character(), # Distribution column is missing
            check.names = FALSE
          )
        )
      )

      population <- ospsuite::loadPopulation(system.file(
        "extdata",
        "pop.csv",
        package = "ospsuite"
      ))

      expect_error(
        extendPopulationFromXLS(
          population,
          PopulationParameters,
          sheet = "UserDefinedVariability"
        ),
        regexp = "does not contain any rows with data"
      )

      .writeExcel(
        path = PopulationParameters,
        data = list(
          "UserDefinedVariability" = data.frame(
            `Container Path` = "Organism|Kidney",
            `Parameter Name` = "GFR",
            "Mean" = 0.12,
            "SD" = 0.001,
            "Distribution" = NA,
            check.names = FALSE
          )
        )
      )

      expect_snapshot(
        error = TRUE,
        extendPopulationFromXLS(
          population,
          PopulationParameters,
          sheet = "UserDefinedVariability"
        )
      )
    }
  )
})

# setPopulation ----

test_that("setPopulation changes a field in memory and persists on save", {
  project <- testProject()
  setPopulation(project, "testpopulation", numberOfIndividuals = 50)
  expect_equal(
    project$definitions$populations[["testpopulation"]]$numberOfIndividuals,
    50
  )

  # The edit reaches disk on save: a throwaway reload sees the new value.
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(
    reloaded$definitions$populations[["testpopulation"]]$numberOfIndividuals,
    50
  )
})

test_that("setPopulation coerces numeric fields like addPopulation", {
  project <- testProject()
  setPopulation(project, "testpopulation", proportionOfFemales = "75")
  expect_identical(
    project$definitions$populations[["testpopulation"]]$proportionOfFemales,
    75
  )
})

test_that("addPopulation and setPopulation accept proteinOntogenies", {
  # The Excel importer writes `proteinOntogenies` on a population the same way it
  # does on an individual, so the authoring API must accept it too; otherwise an
  # imported population could not be re-authored or edited (#1158).
  project <- testProject()
  addPopulation(
    project,
    "onto_pop",
    species = "Human",
    numberOfIndividuals = 5,
    proteinOntogenies = "CYP3A4"
  )
  expect_identical(
    project$definitions$populations[["onto_pop"]]$proteinOntogenies,
    "CYP3A4"
  )

  setPopulation(project, "onto_pop", proteinOntogenies = "CYP2D6")
  expect_identical(
    project$definitions$populations[["onto_pop"]]$proteinOntogenies,
    "CYP2D6"
  )
})

test_that("a population's ontogenies survive a save/load round trip as a vector", {
  # One entry per ontogeny is the authored shape, so the field is applied whole
  # to a population rather than split across ids, and it comes back off disk as
  # the same character vector (a JSON array reads as a list otherwise).
  project <- testProject()
  ontogenies <- c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  addPopulation(
    project,
    "onto_vec",
    species = "Human",
    numberOfIndividuals = 5,
    proteinOntogenies = ontogenies
  )
  expect_identical(
    project$definitions$populations[["onto_vec"]]$proteinOntogenies,
    ontogenies
  )

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$populations[["onto_vec"]]$proteinOntogenies,
    ontogenies
  )
})

test_that("a population stored with comma-joined ontogenies still loads", {
  # A project written before the Excel import emitted one entry per ontogeny
  # holds the pairs as a single comma-joined string. Such a file has to keep
  # loading, and the value it loads to has to still name both ontogenies.
  project <- testProject()
  path <- file.path(
    dirname(project$info$projectFilePath),
    "definitions",
    "populations",
    "testpopulation.json"
  )
  definition <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  definition$proteinOntogenies <- "CYP3A4:CYP3A4,CYP2D6:CYP2C8"
  jsonlite::write_json(definition, path, auto_unbox = TRUE, pretty = TRUE)

  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$populations[["testpopulation"]]$proteinOntogenies,
    "CYP3A4:CYP3A4,CYP2D6:CYP2C8"
  )
  expect_identical(
    .splitProteinOntogenies(
      reloaded$definitions$populations[["testpopulation"]]$proteinOntogenies
    ),
    c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  )
})

test_that("addPopulation refuses ontogenies given as a list", {
  project <- testProject()
  # A list is refused, a one-element list included, rather than unwrapped.
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "elderly",
      species = "Human",
      numberOfIndividuals = 5,
      proteinOntogenies = list("CYP3A4:CYP3A4")
    )
  )
  expect_null(project$definitions$populations[["elderly"]])
})

test_that("proteinOntogenies refuses a value it cannot store, at the call", {
  # An `ospsuite::MoleculeOntogeny` object used to be accepted and then reached
  # `saveProject()` as an R6 object the JSON writer cannot serialize, which left
  # the whole project unsaved. The rejection has to describe ontogenies: the
  # length-based one described a mismatch against the number of ids.
  project <- testProject()
  onto <- ospsuite::MoleculeOntogeny$new(
    molecule = "CYP3A4",
    ontogeny = ospsuite::StandardOntogeny$CYP3A4
  )
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "onto_r6",
      species = "Human",
      numberOfIndividuals = 5,
      proteinOntogenies = onto
    )
  )
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "testpopulation", proteinOntogenies = onto)
  )
  expect_snapshot(
    error = TRUE,
    setPopulation(
      project,
      "testpopulation",
      proteinOntogenies = c("CYP3A4:CYP3A4", NA)
    )
  )
  # The refused calls changed nothing, so the project is still saveable.
  expect_null(project$definitions$populations[["onto_r6"]])
  expect_no_error(saveProject(project))
})

test_that("setPopulation partial update leaves other fields untouched", {
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  setPopulation(project, "testpopulation", ageMin = 20)

  after <- project$definitions$populations[["testpopulation"]]
  expect_equal(after$ageMin, 20)
  for (f in setdiff(names(before), "ageMin")) {
    expect_equal(after[[f]], before[[f]])
  }
})

test_that("setPopulation clears a numeric field passed NULL", {
  # A NULL clears (removes) the optional field: the key must be ABSENT, not
  # present as numeric(0). The testpopulation fixture carries ageMin, so its
  # removal is observable.
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  setPopulation(project, "testpopulation", ageMin = NULL)

  after <- project$definitions$populations[["testpopulation"]]
  expect_false("ageMin" %in% names(after))
  expect_null(after$ageMin)
  # No other field changed, and no unexpected key was added.
  expect_setequal(names(after), setdiff(names(before), "ageMin"))
  for (f in setdiff(names(before), "ageMin")) {
    expect_equal(after[[f]], before[[f]])
  }
})

test_that("setPopulation clears the validation flag", {
  project <- testProject()
  .markValidated(project)
  setPopulation(project, "testpopulation", numberOfIndividuals = 10)
  expect_false(.isValidated(project))
})

test_that("setPopulation aborts on a non-existent population", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "Ghost", numberOfIndividuals = 10)
  )
})

test_that("setPopulation rejects a non-positive numberOfIndividuals", {
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "testpopulation", numberOfIndividuals = 0)
  )
  expect_equal(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation rejects a non-numeric range field", {
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  # "heavy" would silently coerce to NA via as.double(); it must abort instead,
  # mirroring the numeric-field guard on the individual set path.
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "testpopulation", weightMin = "heavy")
  )
  expect_equal(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation rejects a non-integer numberOfIndividuals", {
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  # 2.5 would be stored as-is; the set path must reject it the same way the
  # add path does.
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "testpopulation", numberOfIndividuals = 2.5)
  )
  expect_equal(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation stops when several ids are given", {
  project <- testProject()
  addPopulation(
    project,
    "elderly_europeans",
    species = "Human",
    numberOfIndividuals = 20
  )
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    setPopulation(
      project,
      c("testpopulation", "elderly_europeans"),
      numberOfIndividuals = 50
    )
  )
  expect_identical(project$definitions$populations, before)
})

test_that("setPopulation stops when a field has several values", {
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  expect_snapshot(
    error = TRUE,
    setPopulation(
      project,
      "testpopulation",
      population = c("European_ICRP_2002", "Asian_Tanaka_1996")
    )
  )
  expect_identical(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation refuses a list for a single-value field", {
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "testpopulation", ageMin = list(20))
  )
  expect_identical(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation refuses ontogenies given as a list", {
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  expect_snapshot(
    error = TRUE,
    setPopulation(
      project,
      "testpopulation",
      proteinOntogenies = list("CYP3A4:CYP3A4")
    )
  )
  expect_identical(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation names an unknown field even when it has several values", {
  # A misspelled field is reported as unknown, with the allowed fields, rather
  # than as a field with too many values.
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "testpopulation", numberOfIndividual = c(10, 20))
  )
  expect_identical(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation refuses gender and diseaseState", {
  # PK-Sim draws a population without either: `proportionOfFemales` sets the
  # split of the sexes, and a disease state cannot be applied to a population.
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "testpopulation", gender = "FEMALE")
  )
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "testpopulation", diseaseState = "CKD")
  )
  expect_identical(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation refuses an object given as species", {
  # A table given as `species` is not a species name; the error says so
  # instead of counting the table's columns as values.
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  expect_snapshot(
    error = TRUE,
    setPopulation(
      project,
      "testpopulation",
      species = data.frame(species = "Human")
    )
  )
  expect_identical(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation stops on a field without a name", {
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  expect_snapshot(error = TRUE, setPopulation(project, "testpopulation", "Rat"))
  expect_identical(project$definitions$populations[["testpopulation"]], before)
})

test_that("setPopulation stores named values as plain values", {
  # A value picked out of a named vector keeps its name in R; the definition
  # file stores the plain value, so the population must too.
  project <- testProject()
  expected <- project$definitions$populations[["testpopulation"]]
  populations <- c(elderly = "European_ICRP_2002")
  ageRanges <- c(elderly = 65)
  ontogenies <- c(elderly = "CYP3A4:CYP3A4")
  setPopulation(
    project,
    "testpopulation",
    population = populations["elderly"],
    ageMin = ageRanges["elderly"],
    proteinOntogenies = ontogenies["elderly"]
  )
  expected$population <- "European_ICRP_2002"
  expected$ageMin <- 65
  expected$proteinOntogenies <- "CYP3A4:CYP3A4"
  stored <- project$definitions$populations[["testpopulation"]]
  expect_identical(stored, expected)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$definitions$populations[["testpopulation"]], stored)
})

test_that("addPopulation rejects a numberOfIndividuals that is not a positive whole number", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "pediatric",
      species = "Human",
      numberOfIndividuals = 0
    )
  )
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "pediatric",
      species = "Human",
      numberOfIndividuals = 2.5
    )
  )
  expect_identical(project$definitions$populations, before)
})

test_that("setPopulation stays in memory until saveProject()", {
  source <- testProject()
  before <- source$definitions$populations[["testpopulation"]]
  setPopulation(source, "testpopulation", numberOfIndividuals = 7)

  expect_equal(
    source$definitions$populations[["testpopulation"]]$numberOfIndividuals,
    7
  )
  # The edit must not reach the on-disk tree before a save.
  reloaded <- loadProject(source$info$projectFilePath)
  expect_equal(reloaded$definitions$populations[["testpopulation"]], before)
})

# addPopulation ----

test_that("addPopulation stops when a field has several values", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "pediatric",
      species = "Human",
      numberOfIndividuals = 25,
      population = c("European_ICRP_2002", "Asian_Tanaka_1996")
    )
  )
  expect_identical(project$definitions$populations, before)
})

test_that("addPopulation names an unknown field holding several values as unknown", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "pediatric",
      species = "Human",
      numberOfIndividuals = 25,
      agemin = c(2, 12)
    )
  )
  expect_null(project$definitions$populations[["pediatric"]])
})

test_that("addPopulation refuses gender and diseaseState", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "ckd_women",
      species = "Human",
      numberOfIndividuals = 25,
      gender = "FEMALE"
    )
  )
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "ckd_women",
      species = "Human",
      numberOfIndividuals = 25,
      diseaseState = "CKD"
    )
  )
  expect_null(project$definitions$populations[["ckd_women"]])
})

test_that("addPopulation refuses a one-element list for a single-value field", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "pediatric",
      species = list("Human"),
      numberOfIndividuals = 25
    )
  )
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "pediatric",
      species = "Human",
      numberOfIndividuals = 25,
      ageMin = list(2)
    )
  )
  expect_identical(project$definitions$populations, before)
})

test_that("addPopulation stops on a field without a name", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "pediatric",
      species = "Human",
      numberOfIndividuals = 25,
      "European_ICRP_2002"
    )
  )
  expect_identical(project$definitions$populations, before)
})

test_that("addPopulation stores named values without their names", {
  project <- testProject()
  addPopulation(
    project,
    "pediatric",
    species = c(sp = "Human"),
    numberOfIndividuals = c(n = 25),
    ageMin = c(min = 2),
    population = c(pop = "European_ICRP_2002"),
    proteinOntogenies = c(liver = "CYP3A4:CYP3A4")
  )
  expected <- structure(
    list(
      species = "Human",
      numberOfIndividuals = 25,
      ageMin = 2,
      population = "European_ICRP_2002",
      proteinOntogenies = "CYP3A4:CYP3A4"
    ),
    class = c("Population", "list")
  )
  expect_identical(project$definitions$populations[["pediatric"]], expected)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$populations[["pediatric"]], expected)
})

test_that("addPopulation stops when several ids are given", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      c("pediatric", "elderly"),
      species = "Human",
      numberOfIndividuals = 25
    )
  )
  expect_identical(project$definitions$populations, before)
})

test_that("addPopulation aborts on an existing id, replaces it with overwrite", {
  project <- testProject()
  addPopulation(project, "pop", species = "Human", numberOfIndividuals = 5)
  expect_snapshot(
    error = TRUE,
    addPopulation(project, "pop", species = "Human", numberOfIndividuals = 9)
  )
  before <- length(project$definitions$populations)
  addPopulation(
    project,
    "pop",
    species = "Human",
    numberOfIndividuals = 9,
    overwrite = TRUE
  )
  expect_length(project$definitions$populations, before)
  expect_identical(project$definitions$populations$pop$numberOfIndividuals, 9)
})

test_that("removePopulation removes a vector of ids", {
  project <- testProject()
  addPopulation(project, "a", species = "Human", numberOfIndividuals = 5)
  addPopulation(project, "b", species = "Human", numberOfIndividuals = 5)
  removePopulation(project, c("a", "b"))
  expect_false(any(c("a", "b") %in% names(project$definitions$populations)))
})

test_that("removePopulation warns when still referenced by a scenario, removes anyway", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  # `testpopulation` is the `population` of a scenario in the fixture.
  expect_snapshot(removePopulation(project, "testpopulation"))
  expect_false("testpopulation" %in% names(project$definitions$populations))
})

# Print method ----

test_that("print.Population renders the configured fields", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$populations[["testpopulation"]]))
})

test_that("print.Population renders a minimal population", {
  project <- testProject()
  addPopulation(project, "minimal", species = "Human", numberOfIndividuals = 10)
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$populations[["minimal"]]))
})

# Source-typed populations (type discriminator) ----

test_that(".parsePopulations stamps a demographics spec as Population, a source entry as PopulationSource", {
  parsed <- .parsePopulations(list(
    list(id = "spec", species = "Human", numberOfIndividuals = 10),
    list(id = "fromcsv", type = "csv", file = "fromcsv.csv")
  ))
  expect_s3_class(parsed$spec, "Population")
  expect_false(inherits(parsed$spec, "PopulationSource"))
  expect_s3_class(parsed$fromcsv, "PopulationSource")
  expect_s3_class(parsed$fromcsv, "Population")
  expect_identical(parsed$fromcsv$type, "csv")
  expect_identical(parsed$fromcsv$file, "fromcsv.csv")
})

test_that(".validatePopulations does not require species for a csv entry", {
  populations <- list(
    fromcsv = .asPopulationSource(list(
      type = "csv",
      file = "p.csv"
    ))
  )
  result <- .validatePopulations(populations)
  expect_length(result$critical_errors, 0)
})

test_that(".validatePopulations requires file for a csv entry", {
  populations <- list(
    fromcsv = .asPopulationSource(list(type = "csv"))
  )
  result <- .validatePopulations(populations)
  expect_true(any(grepl("file", unlist(result$critical_errors))))
})

test_that(".validatePopulations flags an unrecognized type", {
  populations <- list(
    bad = .asPopulationSource(list(type = "excel"))
  )
  result <- .validatePopulations(populations)
  expect_identical(
    vapply(result$critical_errors, \(e) e$message, character(1)),
    "population 'bad' has invalid type 'excel'. Must be 'csv', or left out for a population defined by its demographics."
  )
})

# Population objects ----

# The entry a population read from `file` has in the populations section.
.csvPopulationEntry <- function(file) {
  structure(
    list(type = "csv", file = file),
    class = c("PopulationSource", "Population", "list")
  )
}

# The entry an object population has in the populations section: it reads the
# file `<id>.csv`.
.objectPopulationEntry <- function(id) {
  .csvPopulationEntry(paste0(id, ".csv"))
}

# The parameter values of `population`, one row per parameter. Reading a CSV file
# back can differ from the object in the last digits.
.populationValues <- function(population) {
  paths <- sort(population$allParameterPaths)
  t(vapply(paths, population$getParameterValues, numeric(population$count)))
}

# Expects that the project keeps the values of `population` for the unsaved
# population `id`.
.expectPendingPopulation <- function(project, id, population) {
  kept <- ospsuite::loadPopulation(project$getPendingPopulationPath(id))
  expect_equal(.populationValues(kept), .populationValues(population))
}

test_that("addPopulationObject keeps an entry that reads its CSV file and its own copy of the object", {
  project <- testProject()
  pop <- .populationObject()
  expect_silent(addPopulationObject(project, "asian_adults", pop))

  expect_identical(
    project$definitions$populations[["asian_adults"]],
    .objectPopulationEntry("asian_adults")
  )
  # A change to the object after the add does not reach the project.
  added <- .populationValues(pop)
  pop$setParameterValues("Organism|Weight", c(1, 2))
  kept <- ospsuite::loadPopulation(
    project$getPendingPopulationPath("asian_adults")
  )
  expect_equal(.populationValues(kept), added)
})

test_that("addPopulationObject stops when the project has no populations folder", {
  project <- testProject()
  project$paths$populationsFolder <- NULL
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulationObject(project, "adults", .populationObject())
  )
  expect_identical(project$definitions$populations, before)
})

test_that("saveProject stops when the temporary file of an unsaved population is gone", {
  project <- testProject()
  addPopulationObject(project, "adults", .populationObject())
  unlink(project$getPendingPopulationPath("adults"))
  expect_snapshot(error = TRUE, saveProject(project))
})

test_that("saveProject stops when a population file cannot be written", {
  project <- testProject()
  addPopulationObject(project, "adults", .populationObject())
  # A folder with the name of the file cannot be replaced by the file.
  dir.create(file.path(project$paths$populationsFolder, "adults.csv"))
  expect_error(
    saveProject(project),
    "Cannot write the data of population \"adults\""
  )
  expect_false(is.null(project$getPendingPopulationPath("adults")))
})

test_that("addPopulationObject stops when several ids are given", {
  project <- testProject()
  pop <- .populationObject()
  before <- project$definitions$populations
  expect_snapshot(error = TRUE, addPopulationObject(project, c("a", "b"), pop))
  expect_identical(project$definitions$populations, before)
  expect_null(project$getPendingPopulationPath("a"))
})

test_that("addPopulationObject stops when population is not a Population object", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulationObject(project, "adults", ospsuite::DataSet$new("adults"))
  )
  # A population definition of the project is classed "Population" too, and
  # `isOfType()` accepts a list of populations.
  notPopulations <- list(before$testpopulation, list(.populationObject()))
  for (notPopulation in notPopulations) {
    expect_error(
      addPopulationObject(project, "adults", notPopulation),
      "must be an <ospsuite::Population> object"
    )
  }
  expect_identical(project$definitions$populations, before)
})

test_that("addPopulationObject stops on an existing id and replaces it with overwrite", {
  project <- testProject()
  asian <- .populationObject()
  european <- .populationObject(ospsuite::HumanPopulation$European_ICRP_2002)
  addPopulationObject(project, "adults", asian)

  expect_snapshot(
    error = TRUE,
    addPopulationObject(project, "adults", european)
  )
  .expectPendingPopulation(project, "adults", asian)

  addPopulationObject(project, "adults", european, overwrite = TRUE)
  .expectPendingPopulation(project, "adults", european)
})

test_that("addPopulationObject replaces a demographics population with overwrite", {
  project <- testProject()
  pop <- .populationObject()
  addPopulation(project, "adults", "Human", numberOfIndividuals = 10)
  addPopulationObject(project, "adults", pop, overwrite = TRUE)

  expect_identical(
    project$definitions$populations$adults,
    .objectPopulationEntry("adults")
  )
  .expectPendingPopulation(project, "adults", pop)
})

test_that("addPopulation replaces a population object with overwrite, and saving writes no CSV file for it", {
  project <- testProject()
  addPopulationObject(project, "adults", .populationObject())
  addPopulation(
    project,
    "adults",
    "Human",
    numberOfIndividuals = 10,
    overwrite = TRUE
  )

  expect_identical(
    project$definitions$populations$adults,
    structure(
      list(species = "Human", numberOfIndividuals = 10),
      class = c("Population", "list")
    )
  )
  expect_null(project$getPendingPopulationPath("adults"))
  suppressMessages(saveProject(project))
  expect_false(file.exists(
    file.path(project$paths$populationsFolder, "adults.csv")
  ))
})

test_that("addPopulation stops on a species that is an object, not a string", {
  project <- testProject()
  pop <- .populationObject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulation(project, "adults", pop, numberOfIndividuals = 5)
  )
  expect_identical(project$definitions$populations, before)
})

test_that("setPopulation stops on a population object and keeps it", {
  project <- testProject()
  pop <- .populationObject()
  addPopulationObject(project, "asian_adults", pop)

  expect_snapshot(
    error = TRUE,
    setPopulation(project, "asian_adults", numberOfIndividuals = 10)
  )
  expect_identical(
    project$definitions$populations$asian_adults,
    .objectPopulationEntry("asian_adults")
  )
  .expectPendingPopulation(project, "asian_adults", pop)
})

test_that("setPopulation stops on a population read from a CSV file and keeps it", {
  project <- testProject()
  addPopulationFromCSV(project, "adults", "adults.csv")
  before <- project$definitions$populations

  expect_snapshot(
    error = TRUE,
    setPopulation(project, "adults", numberOfIndividuals = 10)
  )
  expect_identical(project$definitions$populations, before)
})

test_that("setPopulation stops on a population of an unknown type", {
  project <- testProject()
  .setPopulationEntry(project, "adults", list(type = "pksim"))
  before <- project$definitions$populations

  expect_snapshot(
    error = TRUE,
    setPopulation(project, "adults", numberOfIndividuals = 10)
  )
  expect_identical(project$definitions$populations, before)
})

test_that("removePopulation deletes the copy of an unsaved population object", {
  project <- testProject()
  addPopulationObject(project, "asian_adults", .populationObject())
  stagedPath <- project$getPendingPopulationPath("asian_adults")
  removePopulation(project, "asian_adults")
  expect_null(project$getPendingPopulationPath("asian_adults"))
  expect_false(file.exists(stagedPath))
  expect_false("asian_adults" %in% names(project$definitions$populations))
})

# Populations from a CSV file ----

test_that("addPopulationFromCSV writes a csv entry naming the file", {
  project <- testProject()
  expect_silent(addPopulationFromCSV(project, "adults", "Adults_PK-Sim.csv"))

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("Adults_PK-Sim.csv")
  )
})

test_that("addPopulationFromCSV stores the file name without its names", {
  project <- testProject()
  addPopulationFromCSV(project, "adults", c(table = "adults.csv"))

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("adults.csv")
  )
})

test_that("addPopulationFromCSV accepts a file in a subfolder of the populations folder", {
  project <- testProject()
  addPopulationFromCSV(project, "adults", "Study 1/adults.csv")

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("Study 1/adults.csv")
  )
})

test_that("addPopulationFromCSV stores an absolute path in the populations folder relative to it", {
  project <- testProject()
  addPopulationFromCSV(
    project,
    "adults",
    file.path(project$paths$populationsFolder, "testpopulation.csv")
  )

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("testpopulation.csv")
  )
  # Stored as typed, the absolute path would be looked up inside the
  # populations folder and reported as missing.
  setScenario(project, "populationscenario", population = "adults")
  results <- suppressWarnings(validateProject(project))
  warnings <- vapply(
    results$scenarios$warnings,
    \(w) w$message,
    character(1)
  )
  expect_false(any(grepl("reads population 'adults'", warnings, fixed = TRUE)))
})

test_that("addPopulationFromCSV stores an absolute path in a subfolder relative to the populations folder", {
  project <- testProject()
  addPopulationFromCSV(
    project,
    "adults",
    file.path(project$paths$populationsFolder, "Study 1", "adults.csv")
  )

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("Study 1/adults.csv")
  )
})

test_that("addPopulationFromCSV expands a path that starts with the home folder", {
  project <- testProject()
  folder <- project$paths$populationsFolder
  # `fs` reads the home folder from USERPROFILE on Windows.
  withr::local_envvar(HOME = dirname(folder), USERPROFILE = dirname(folder))
  addPopulationFromCSV(
    project,
    "adults",
    paste0("~/", basename(folder), "/testpopulation.csv")
  )

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("testpopulation.csv")
  )
})

test_that("addPopulationFromCSV stores backslashes in the file as forward slashes", {
  project <- testProject()
  addPopulationFromCSV(project, "adults", "Study 1\\adults.csv")

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("Study 1/adults.csv")
  )
})

test_that("addPopulationFromCSV keeps a relative file as typed", {
  project <- testProject()
  addPopulationFromCSV(project, "adults", "./Study 1/../Adults_PK-Sim.csv")

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("./Study 1/../Adults_PK-Sim.csv")
  )
})

test_that("a population from a CSV file survives a save and reload", {
  project <- testProject()
  addPopulationFromCSV(project, "adults", "Adults_PK-Sim.csv")
  suppressMessages(saveProject(project))

  file <- file.path(
    project$info$projectDirPath,
    "definitions",
    "populations",
    "adults.json"
  )
  expect_identical(
    jsonlite::read_json(file),
    list(id = "adults", type = "csv", file = "Adults_PK-Sim.csv")
  )
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$populations$adults,
    .csvPopulationEntry("Adults_PK-Sim.csv")
  )
})

test_that("addPopulationFromCSV stops on an existing id and replaces it with overwrite", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulationFromCSV(project, "testpopulation", "adults.csv")
  )
  expect_identical(project$definitions$populations, before)

  addPopulationFromCSV(
    project,
    "testpopulation",
    "adults.csv",
    overwrite = TRUE
  )
  expect_identical(
    project$definitions$populations$testpopulation,
    .csvPopulationEntry("adults.csv")
  )
})

test_that("addPopulationFromCSV replaces a population object with overwrite, and saving writes no CSV file from the object", {
  project <- testProject()
  addPopulationObject(project, "adults", .populationObject())
  addPopulationFromCSV(project, "adults", "adults.csv", overwrite = TRUE)

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("adults.csv")
  )
  suppressMessages(saveProject(project))
  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("adults.csv")
  )
  expect_false(file.exists(
    file.path(project$paths$populationsFolder, "adults.csv")
  ))
})

test_that("addPopulationObject replaces a population from a CSV file with overwrite", {
  project <- testProject()
  pop <- .populationObject()
  addPopulationFromCSV(project, "adults", "adults.csv")
  addPopulationObject(project, "adults", pop, overwrite = TRUE)

  expect_identical(
    project$definitions$populations$adults,
    .objectPopulationEntry("adults")
  )
  .expectPendingPopulation(project, "adults", pop)
})

test_that("addPopulationFromCSV stops when several ids are given", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulationFromCSV(project, c("adults", "children"), "adults.csv")
  )
  expect_identical(project$definitions$populations, before)
})

test_that("addPopulationFromCSV stops on a file that is not one file name", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(error = TRUE, {
    addPopulationFromCSV(project, "adults", c("adults.csv", "children.csv"))
  })
  expect_snapshot(error = TRUE, {
    addPopulationFromCSV(project, "adults", NA_character_)
  })
  expect_identical(project$definitions$populations, before)
})

test_that("addPopulationFromCSV stops on a file outside the populations folder", {
  project <- testProject()
  before <- project$definitions$populations
  expect_snapshot(
    error = TRUE,
    addPopulationFromCSV(project, "adults", "../adults.csv"),
    transform = .redactTestProjectDir
  )
  expect_identical(project$definitions$populations, before)
})

test_that("addPopulationFromCSV stops on the populations folder itself", {
  project <- testProject()
  before <- project$definitions$populations
  populationsFolder <- project$paths$populationsFolder
  expect_snapshot(
    error = TRUE,
    addPopulationFromCSV(project, "adults", populationsFolder),
    transform = .redactTestProjectDir
  )
  expect_snapshot(
    error = TRUE,
    addPopulationFromCSV(project, "adults", "."),
    transform = .redactTestProjectDir
  )
  expect_identical(project$definitions$populations, before)
})

test_that("addPopulationFromCSV accepts a file when the project has no populations folder", {
  # Without a folder there is nothing to check the file against yet; running a
  # scenario that uses the population reports the missing folder.
  project <- testProject()
  project$paths$populationsFolder <- NULL
  addPopulationFromCSV(project, "adults", "adults.csv")

  expect_identical(
    project$definitions$populations$adults,
    .csvPopulationEntry("adults.csv")
  )
})

test_that("validateProject reports a missing file of a population from a CSV file", {
  project <- testProject()
  addPopulationFromCSV(project, "adults", "adults.csv")
  setScenario(project, "populationscenario", population = "adults")

  results <- suppressWarnings(validateProject(project))
  warnings <- vapply(
    results$scenarios$warnings,
    \(w) w$message,
    character(1)
  )
  expect_contains(
    warnings,
    "Scenario 'populationscenario' reads population 'adults' from a non-existent csv file: adults.csv"
  )
})

test_that("saveProject writes a population object to the CSV file its entry reads", {
  project <- testProject()
  pop <- .populationObject()
  addPopulationObject(project, "injected", pop)
  suppressMessages(saveProject(project))

  csvPath <- file.path(project$paths$populationsFolder, "injected.csv")
  expect_true(file.exists(csvPath))

  entry <- .objectPopulationEntry("injected")
  expect_identical(project$definitions$populations[["injected"]], entry)
  # The copy is dropped once the population is saved.
  expect_null(project$getPendingPopulationPath("injected"))

  # The saved project reads the population from the file.
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$definitions$populations[["injected"]], entry)
})

test_that("validateProject does not report the missing CSV file of an unsaved population object", {
  project <- testProject()
  addPopulationObject(project, "asian_adults", .populationObject())
  setScenario(project, "populationscenario", population = "asian_adults")
  messagesOf <- function() {
    vapply(
      validateProject(project)$scenarios$warnings,
      \(w) w$message,
      character(1)
    )
  }
  expect_no_match(messagesOf(), "asian_adults")

  # Once saved, the file is what the scenario reads, so a missing one is
  # reported.
  suppressMessages(saveProject(project))
  file.remove(file.path(project$paths$populationsFolder, "asian_adults.csv"))
  expect_match(messagesOf(), "asian_adults\\.csv", all = FALSE)
})

test_that("print(project) counts the unsaved population objects", {
  project <- testProject()
  addPopulationObject(project, "asian_adults", .populationObject())
  expect_snapshot(print(project$definitions))
})

test_that("saveProject stops when the populations folder is gone from the project after the add", {
  project <- testProject()
  addPopulationObject(project, "injected", .populationObject())
  project$paths$populationsFolder <- NULL
  expect_snapshot(saveProject(project), error = TRUE)
})

# Writes a file no population definition names into the populations folder and
# returns its path.
.writeUnreadPopulationFile <- function(project, fileName) {
  path <- file.path(project$paths$populationsFolder, fileName)
  writeLines("data of another project", path)
  path
}

test_that("addPopulationObject stops when its CSV file already exists", {
  project <- testProject()
  pop <- .populationObject()
  .writeUnreadPopulationFile(project, "asian_adults.csv")
  .writeUnreadPopulationFile(project, "European_Adults.csv")
  addPopulation(project, "adults", "Human", numberOfIndividuals = 10)
  .writeUnreadPopulationFile(project, "adults.csv")
  before <- project$definitions$populations

  expect_snapshot(error = TRUE, {
    addPopulationObject(project, "asian_adults", pop)
    addPopulationObject(project, "european_adults", pop)
  })
  # `adults` is defined by its demographics, so it does not read the file.
  expect_snapshot(
    error = TRUE,
    addPopulationObject(project, "adults", pop, overwrite = TRUE)
  )
  expect_identical(project$definitions$populations, before)
  expect_null(project$getPendingPopulationPath("asian_adults"))
})

test_that("saveProject does not overwrite a population file that appeared after the add", {
  project <- testProject()
  addPopulationObject(project, "asian_adults", .populationObject())
  path <- .writeUnreadPopulationFile(project, "asian_adults.csv")

  expect_snapshot(error = TRUE, saveProject(project))
  expect_identical(readLines(path), "data of another project")
})

# Saves a population object as `adults` and makes the CSV populations `readers`
# read its file. Returns the project.
.projectWithSharedPopulationFile <- function(readers, envir = parent.frame()) {
  project <- testProject(envir)
  addPopulationObject(project, "adults", .populationObject())
  suppressMessages(saveProject(project))
  for (id in readers) {
    addPopulationFromCSV(project, id, "adults.csv")
  }
  project
}

test_that("addPopulationObject does not replace a population whose CSV file another population reads", {
  project <- .projectWithSharedPopulationFile("study_a")
  european <- .populationObject(ospsuite::HumanPopulation$European_ICRP_2002)

  expect_snapshot(
    error = TRUE,
    addPopulationObject(project, "adults", european, overwrite = TRUE)
  )
  expect_null(project$getPendingPopulationPath("adults"))
})

test_that("addPopulationObject stops when another population reads its CSV file, which is not there yet", {
  project <- testProject()
  addPopulationFromCSV(project, "study_a", "adults.csv")

  expect_snapshot(
    error = TRUE,
    addPopulationObject(project, "adults", .populationObject())
  )
  expect_null(project$definitions$populations$adults)
})

test_that("saveProject does not change the individuals of populations that started to read the file after the add", {
  project <- .projectWithSharedPopulationFile(character())
  path <- file.path(project$paths$populationsFolder, "adults.csv")
  saved <- readLines(path)
  addPopulationObject(
    project,
    "adults",
    .populationObject(ospsuite::HumanPopulation$European_ICRP_2002),
    overwrite = TRUE
  )
  for (id in c("study_a", "study_b")) {
    addPopulationFromCSV(project, id, "./adults.csv")
  }

  expect_snapshot(error = TRUE, saveProject(project))
  expect_identical(readLines(path), saved)
})

test_that("a saved population object can be replaced, also twice before the next save", {
  project <- testProject()
  asian <- .populationObject()
  european <- .populationObject(ospsuite::HumanPopulation$European_ICRP_2002)
  addPopulationObject(project, "adults", asian)
  suppressMessages(saveProject(project))

  addPopulationObject(project, "adults", asian, overwrite = TRUE)
  addPopulationObject(project, "adults", european, overwrite = TRUE)
  suppressMessages(saveProject(project))

  saved <- ospsuite::loadPopulation(
    file.path(project$paths$populationsFolder, "adults.csv")
  )
  expect_equal(.populationValues(saved), .populationValues(european))
})

test_that("an object can replace a population whose CSV file differs only in case", {
  project <- testProject()
  pop <- .populationObject()
  ospsuite::exportPopulationToCSV(
    pop,
    file.path(project$paths$populationsFolder, "Adults.csv")
  )
  addPopulationFromCSV(project, "adults", "Adults.csv")
  addPopulationObject(project, "adults", pop, overwrite = TRUE)
  expect_no_error(suppressMessages(saveProject(project)))
  expect_identical(
    project$definitions$populations$adults,
    .objectPopulationEntry("adults")
  )
})

test_that("a save that aborts leaves the population files unchanged and can be repeated", {
  project <- testProject()
  asian <- .populationObject()
  european <- .populationObject(ospsuite::HumanPopulation$European_ICRP_2002)
  addPopulationObject(project, "adults", asian)
  suppressMessages(saveProject(project))
  folder <- project$paths$populationsFolder
  path <- file.path(folder, "adults.csv")
  saved <- readLines(path)
  files <- list.files(folder, all.files = TRUE)

  addPopulationObject(project, "adults", european, overwrite = TRUE)
  scenarios <- .saveAbortingAfterPersist(project, folder)
  expect_identical(readLines(path), saved)
  expect_identical(list.files(folder, all.files = TRUE), files)
  .expectPendingPopulation(project, "adults", european)

  .setSection(project, "scenarios", scenarios)
  suppressMessages(saveProject(project))
  expect_null(project$getPendingPopulationPath("adults"))
  expect_equal(
    .populationValues(ospsuite::loadPopulation(path)),
    .populationValues(european)
  )
  expect_identical(list.files(folder, all.files = TRUE), files)
})

test_that("print.PopulationSource renders a csv source", {
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  csv <- .asPopulationSource(list(type = "csv", file = "p.csv"))
  expect_snapshot(print(csv))
})

test_that("addPopulation aborts on a NaN numeric field", {
  project <- testProject()

  expect_snapshot(
    error = TRUE,
    addPopulation(
      project,
      "nanweight",
      "Human",
      numberOfIndividuals = 10,
      weightMin = NaN
    )
  )
})

test_that("setPopulation aborts on a NaN numeric field and keeps the old value", {
  project <- testProject()
  addPopulation(
    project,
    "keepweight",
    "Human",
    numberOfIndividuals = 10,
    weightMin = 50
  )

  expect_error(setPopulation(project, "keepweight", weightMin = NaN))
  expect_equal(project$definitions$populations$keepweight$weightMin, 50)
})

test_that("a population's record and file use the addPopulation() argument names", {
  project <- testProject()
  addPopulation(
    project,
    "adults",
    species = "Human",
    numberOfIndividuals = 20,
    proportionOfFemales = 50
  )
  fields <- c("species", "numberOfIndividuals", "proportionOfFemales")

  expect_setequal(names(project$definitions$populations[["adults"]]), fields)
  saveProject(project)
  file <- file.path(
    project$info$projectDirPath,
    "definitions",
    "populations",
    "adults.json"
  )
  expect_setequal(names(jsonlite::read_json(file)), c("id", fields))
})

# Seed ----

test_that("addPopulation and setPopulation store a seed, and NULL removes it", {
  project <- testProject()
  addPopulation(
    project,
    "seeded_adults",
    species = "Human",
    population = "European_ICRP_2002",
    numberOfIndividuals = 20,
    seed = 2024
  )
  expect_identical(
    project$definitions$populations[["seeded_adults"]]$seed,
    2024
  )

  setPopulation(project, "seeded_adults", seed = 7)
  expect_identical(project$definitions$populations[["seeded_adults"]]$seed, 7)

  setPopulation(project, "seeded_adults", seed = NULL)
  expect_false(
    "seed" %in% names(project$definitions$populations[["seeded_adults"]])
  )
})

test_that("addPopulation and setPopulation refuse a seed that is not a whole number", {
  project <- testProject()
  before <- project$definitions$populations[["testpopulation"]]
  expect_snapshot(error = TRUE, {
    addPopulation(
      project,
      "seeded_adults",
      species = "Human",
      numberOfIndividuals = 20,
      seed = 1.5
    )
  })
  expect_snapshot(
    error = TRUE,
    setPopulation(project, "testpopulation", seed = 1e10)
  )
  expect_null(project$definitions$populations[["seeded_adults"]])
  expect_equal(project$definitions$populations[["testpopulation"]], before)
})

test_that(".validatePopulations flags a seed that is not a whole number", {
  populations <- .parsePopulations(list(
    list(id = "adults", species = "Human", numberOfIndividuals = 20, seed = 0.5)
  ))
  result <- .validatePopulations(populations)
  expect_identical(
    vapply(result$critical_errors, `[[`, "", "message"),
    "Field 'seed' in population 'adults' must be a whole number"
  )
})

test_that("a population seed survives a save and reload", {
  project <- testProject()
  setPopulation(project, "testpopulation", seed = 2024)
  reloaded <- .reloadThroughTree(project)
  expect_identical(
    reloaded$definitions$populations[["testpopulation"]]$seed,
    2024
  )
})

test_that(".validatePopulations flags a seed the file stores as text", {
  populations <- suppressWarnings(.parsePopulations(list(
    list(
      id = "adults",
      species = "Human",
      numberOfIndividuals = 20,
      seed = "2024a"
    )
  )))
  result <- .validatePopulations(populations)
  expect_identical(
    vapply(result$critical_errors, `[[`, "", "message"),
    "Field 'seed' in population 'adults' must be a whole number"
  )
})
