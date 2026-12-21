test_that(".parseIndividuals passes through unknown fields", {
  raw <- list(
    list(
      id = "I1",
      species = "Human",
      weight = 70,
      futureField = "kept"
    )
  )
  result <- .parseIndividuals(raw)

  expect_identical(result[["I1"]]$species, "Human")
  expect_identical(result[["I1"]]$weight, 70)
  expect_identical(result[["I1"]]$futureField, "kept")
})

test_that("an individual carrying an unknown field round-trips through serialization", {
  raw <- list(
    list(
      id = "I1",
      species = "Human",
      gender = "MALE",
      futureField = "kept"
    )
  )
  individuals <- .parseIndividuals(raw)
  project <- .fakeProject(individuals = individuals)

  out <- .individualsToJson(project)[[1L]]
  expect_identical(out$id, "I1")
  expect_identical(out$futureField, "kept")
  # id leads; the remaining fields pass through in record order.
  expect_identical(
    names(out),
    c("id", "species", "gender", "futureField")
  )
})

test_that("addIndividual + removeIndividual round-trip leaves the section unchanged", {
  project <- testProject()
  before <- project$definitions$individuals

  addIndividual(
    project,
    "newi",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "MALE"
  )
  expect_true("newi" %in% names(project$definitions$individuals))

  removeIndividual(project, "newi")
  expect_identical(project$definitions$individuals, before)
})

test_that("addIndividual aborts when the id already exists", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "indiv1",
      species = "Human",
      population = "European_ICRP_2002",
      gender = "MALE"
    )
  )
})

test_that("addIndividual overwrite = TRUE replaces an existing individual", {
  project <- testProject()
  before <- length(project$definitions$individuals)
  addIndividual(
    project,
    "indiv1",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "FEMALE",
    overwrite = TRUE
  )
  expect_length(project$definitions$individuals, before)
  expect_identical(project$definitions$individuals[["indiv1"]]$gender, "FEMALE")
})

test_that("addIndividual rejects a non-logical overwrite passed through ...", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "newi",
      species = "Human",
      population = "European_ICRP_2002",
      overwrite = "TRUE"
    )
  )
})

test_that("addIndividual stores no gender when none is given", {
  # A stored "UNKNOWN" fails for a human individual at run time, because the
  # human populations only have MALE and FEMALE. Without a gender, PK-Sim uses
  # its default gender for the species and population.
  project <- testProject()
  addIndividual(
    project,
    "adult",
    species = "Human",
    population = "European_ICRP_2002"
  )
  expect_false("gender" %in% names(project$definitions$individuals$adult))
})

test_that(".parseIndividuals stores no gender when the file has none", {
  parsed <- .parseIndividuals(list(
    list(id = "beagle", species = "Dog", weight = 10),
    list(id = "adult", species = "Human", gender = "FEMALE")
  ))
  expect_false("gender" %in% names(parsed$beagle))
  expect_identical(parsed$adult$gender, "FEMALE")
})

test_that("addIndividual and setIndividual refuse a human individual without a population", {
  # PK-Sim cannot create a human individual without a population, so the
  # scenario would stop when it runs. An animal species needs none.
  project <- testProject()
  expect_snapshot(error = TRUE, {
    addIndividual(project, "adult", species = "Human", gender = "MALE")
  })
  expect_null(project$definitions$individuals[["adult"]])

  addIndividual(project, "beagle", species = "Beagle", weight = 10)
  before <- project$definitions$individuals
  expect_snapshot(error = TRUE, {
    setIndividual(project, "indiv1", population = NULL)
  })
  expect_snapshot(error = TRUE, {
    setIndividual(project, "beagle", species = "Human")
  })
  expect_equal(project$definitions$individuals, before)
})

test_that("setIndividual removes the gender when it is set to NULL", {
  project <- testProject()
  addIndividual(
    project,
    "adult",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "FEMALE"
  )
  setIndividual(project, "adult", gender = NULL)
  expect_false("gender" %in% names(project$definitions$individuals$adult))
})

test_that("addIndividual aborts when gender is not a valid GenderInt token", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "newi",
      species = "Human",
      population = "European_ICRP_2002",
      gender = "banana"
    )
  )
  expect_false("newi" %in% names(project$definitions$individuals))
})

test_that("addIndividual accepts a valid GenderInt token", {
  project <- testProject()
  addIndividual(
    project,
    "newi",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "FEMALE"
  )
  expect_identical(project$definitions$individuals$newi$gender, "FEMALE")
})

test_that("addIndividual rejects a non-numeric weight/height/age", {
  project <- testProject()
  # "80kg" would silently coerce to NA via as.double(); it must abort instead.
  expect_error(
    addIndividual(
      project,
      "bad",
      species = "Human",
      population = "European_ICRP_2002",
      gender = "MALE",
      weight = "80kg"
    ),
    "weight must be a single finite number"
  )
  expect_false("bad" %in% names(project$definitions$individuals))
})

test_that("addIndividual stops when several ids are given", {
  project <- testProject()
  before <- project$definitions$individuals
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      c("adult_female", "adult_male"),
      species = "Human",
      population = "European_ICRP_2002",
      gender = "FEMALE"
    )
  )
  expect_identical(project$definitions$individuals, before)
})

test_that("addIndividual stops on a field passed without a name", {
  project <- testProject()
  before <- project$definitions$individuals
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "adult_male",
      "Human",
      "MALE",
      population = "European_ICRP_2002"
    )
  )
  expect_identical(project$definitions$individuals, before)
})

test_that("addIndividual stores a named value without its names", {
  # A definition file holds no names, so the value in memory has to equal the
  # one a reloaded project reads back.
  project <- testProject()
  addIndividual(
    project,
    "adult_male",
    species = c(sp = "Human"),
    population = c(pop = "European_ICRP_2002"),
    gender = c(g = "MALE"),
    proteinOntogenies = c(liver = "CYP3A4:CYP3A4"),
    parameterSets = c(adult = "global")
  )
  expected <- structure(
    list(
      species = "Human",
      gender = "MALE",
      population = "European_ICRP_2002",
      proteinOntogenies = "CYP3A4:CYP3A4",
      parameterSets = "global"
    ),
    class = c("Individual", "list")
  )
  expect_identical(project$definitions$individuals$adult_male, expected)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$individuals$adult_male[names(expected)],
    project$definitions$individuals$adult_male[names(expected)]
  )
})

test_that("addIndividual refuses parameter sets it cannot resolve", {
  # An id that names no parameter set, and a list holding a vector of ids
  # rather than single ids, both stop and add nothing.
  project <- testProject()
  before <- project$definitions$individuals
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "adult_male",
      "Human",
      population = "European_ICRP_2002",
      parameterSets = "ckd"
    )
  )
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "adult_male",
      "Human",
      population = "European_ICRP_2002",
      parameterSets = list(c("global", "aciclovir"))
    )
  )
  expect_identical(project$definitions$individuals, before)
})

test_that("addIndividual stores a list of parameter-set ids as the individual's sets", {
  # A definition file's JSON array of set ids is read as a list; given for one
  # individual, it is that individual's sets, in order.
  project <- testProject()
  addIndividual(
    project,
    "adult_male_ckd",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "MALE",
    parameterSets = list("global", "aciclovir")
  )
  expect_identical(
    project$definitions$individuals$adult_male_ckd$parameterSets,
    c("global", "aciclovir")
  )
})

test_that("addIndividual stores no parameterSets field for an empty one", {
  # `character(0)` and the empty list a definition file's `[]` reads as mean
  # the same as leaving the field out: the individual uses no parameter sets.
  project <- testProject()
  addIndividual(
    project,
    "no_sets_list",
    "Human",
    population = "European_ICRP_2002",
    parameterSets = list()
  )
  addIndividual(
    project,
    "no_sets_chr",
    "Human",
    population = "European_ICRP_2002",
    parameterSets = character(0)
  )
  expected <- structure(
    list(species = "Human", population = "European_ICRP_2002"),
    class = c("Individual", "list")
  )
  expect_identical(
    project$definitions$individuals[c("no_sets_list", "no_sets_chr")],
    list(no_sets_list = expected, no_sets_chr = expected)
  )
})

test_that("addIndividual refuses a list of protein ontogenies", {
  # A list is refused even with one entry, rather than read as that entry.
  project <- testProject()
  before <- project$definitions$individuals
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "adult_male_ontogeny",
      species = "Human",
      population = "European_ICRP_2002",
      proteinOntogenies = list("CYP3A4:CYP3A4")
    )
  )
  expect_identical(project$definitions$individuals, before)
})

test_that("removeIndividual warns when referenced by a scenario", {
  project <- testProject()
  referenced <- "indiv1"
  expect_warning(removeIndividual(project, referenced), "referenced")
  expect_false(referenced %in% names(project$definitions$individuals))
})

# setIndividual ----

test_that("setIndividual changes a field in memory and persists on save", {
  project <- testProject()
  setIndividual(project, "indiv1", weight = 80)
  expect_equal(project$definitions$individuals[["indiv1"]]$weight, 80)

  # The edit reaches disk on save: a throwaway reload sees the new value.
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(reloaded$definitions$individuals[["indiv1"]]$weight, 80)
})

test_that("setIndividual coerces numeric fields like addIndividual", {
  project <- testProject()
  setIndividual(project, "indiv1", age = "45")
  expect_identical(project$definitions$individuals[["indiv1"]]$age, 45)
})

test_that("setIndividual partial update leaves other fields untouched", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  setIndividual(project, "indiv1", height = 180)

  after <- project$definitions$individuals[["indiv1"]]
  expect_equal(after$height, 180)
  for (f in setdiff(names(before), "height")) {
    expect_equal(after[[f]], before[[f]])
  }
})

test_that("setIndividual clears a numeric field passed NULL", {
  # A NULL clears (removes) the optional field: the key must be ABSENT, not
  # present as numeric(0). The indiv1 fixture carries weight/height/age, so
  # each removal is observable.
  for (field in c("weight", "height", "age")) {
    project <- testProject()
    before <- project$definitions$individuals[["indiv1"]]

    do.call(
      setIndividual,
      c(list(project, "indiv1"), stats::setNames(list(NULL), field))
    )

    after <- project$definitions$individuals[["indiv1"]]
    expect_false(field %in% names(after))
    expect_null(after[[field]])
    # No other field changed, and no unexpected key was added.
    expect_setequal(names(after), setdiff(names(before), field))
    for (f in setdiff(names(before), field)) {
      expect_equal(after[[f]], before[[f]])
    }
  }
})

test_that("setIndividual clears the validation flag", {
  project <- testProject()
  .markValidated(project)
  setIndividual(project, "indiv1", weight = 80)
  expect_false(.isValidated(project))
})

test_that("setIndividual aborts on a non-existent individual", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    setIndividual(project, "Ghost", weight = 80)
  )
})

test_that("setIndividual rejects an empty gender like addIndividual", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(
    error = TRUE,
    setIndividual(project, "indiv1", gender = "")
  )
  # Memory unchanged after the rejected write.
  expect_equal(project$definitions$individuals[["indiv1"]], before)
})

test_that("setIndividual rejects a gender that is not a valid GenderInt token", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(
    error = TRUE,
    setIndividual(project, "indiv1", gender = "banana")
  )
  # Memory unchanged after the rejected write.
  expect_equal(project$definitions$individuals[["indiv1"]], before)
})

test_that("setIndividual rejects a non-numeric weight like addIndividual", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  # "80kg" would silently coerce to NA via as.double(); it must abort instead,
  # mirroring the add-path guard.
  expect_snapshot(
    error = TRUE,
    setIndividual(project, "indiv1", weight = "80kg")
  )
  # Memory unchanged after the rejected write.
  expect_equal(project$definitions$individuals[["indiv1"]], before)
})

test_that("setIndividual accepts a valid GenderInt token", {
  project <- testProject()
  setIndividual(project, "indiv1", gender = "FEMALE")
  expect_identical(project$definitions$individuals[["indiv1"]]$gender, "FEMALE")
})

test_that("setIndividual stays in memory until saveProject()", {
  source <- testProject()
  before <- source$definitions$individuals[["indiv1"]]
  setIndividual(source, "indiv1", weight = 99)

  expect_equal(source$definitions$individuals[["indiv1"]]$weight, 99)
  # The edit must not reach the on-disk tree before a save: a fresh load still
  # sees the original value.
  reloaded <- loadProject(source$info$projectFilePath)
  expect_equal(reloaded$definitions$individuals[["indiv1"]], before)
})

# setIndividual parameterSets replacement ----

test_that("setIndividual replaces the parameter-set refs and persists on save", {
  project <- testProject()
  # The fixture individual references "indiv1_default"; point it at another
  # existing set instead.
  setIndividual(project, "indiv1", parameterSets = "global")
  expect_identical(
    project$definitions$individuals[["indiv1"]]$parameterSets,
    "global"
  )

  # The edit reaches disk on save.
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$individuals[["indiv1"]]$parameterSets,
    "global"
  )
})

test_that("setIndividual aborts on an undefined parameter set", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(
    error = TRUE,
    setIndividual(project, "indiv1", parameterSets = "Ghost")
  )
  expect_identical(project$definitions$individuals[["indiv1"]], before)
})

test_that("setIndividual reads a list of parameter-set ids as one individual's sets", {
  # A definition file's list of ids is read as a list, e.g.
  # `list("global", "aciclovir")`; it is the individual's own list of sets.
  project <- testProject()
  setIndividual(
    project,
    "indiv1",
    parameterSets = list("global", "aciclovir")
  )
  expect_identical(
    project$definitions$individuals[["indiv1"]]$parameterSets,
    c("global", "aciclovir")
  )
})

test_that("setIndividual removes all parameter sets given NULL or an empty value", {
  for (none in list(NULL, character(0), list())) {
    project <- testProject()
    expected <- project$definitions$individuals[["indiv1"]]
    expected$parameterSets <- NULL
    setIndividual(project, "indiv1", parameterSets = none)
    expect_identical(project$definitions$individuals[["indiv1"]], expected)

    # The individual's file no longer lists the sets after a save.
    saveProject(project)
    reloaded <- loadProject(project$info$projectFilePath)
    expect_null(reloaded$definitions$individuals[["indiv1"]]$parameterSets)
  }
})

test_that("setIndividual stops when several ids are given", {
  project <- testProject()
  addIndividual(
    project,
    "renal_impaired",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "MALE"
  )
  before <- project$definitions$individuals
  expect_snapshot(
    error = TRUE,
    setIndividual(project, c("indiv1", "renal_impaired"), weight = 80)
  )
  expect_identical(project$definitions$individuals, before)
})

test_that("setIndividual stops when a field has several values", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(
    error = TRUE,
    setIndividual(project, "indiv1", weight = c(80, 90))
  )
  expect_identical(project$definitions$individuals[["indiv1"]], before)
})

test_that("setIndividual refuses ontogenies it cannot store", {
  # Only "Protein:Ontogeny" text can be saved. A list is refused, and so is an
  # `ospsuite::MoleculeOntogeny` object, which used to reach `saveProject()`
  # and leave the whole project unsaved.
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(
    error = TRUE,
    setIndividual(project, "indiv1", proteinOntogenies = list("CYP3A4:CYP3A4"))
  )
  expect_snapshot(
    error = TRUE,
    setIndividual(
      project,
      "indiv1",
      proteinOntogenies = ospsuite::MoleculeOntogeny$new(
        molecule = "CYP3A4",
        ontogeny = ospsuite::StandardOntogeny$CYP3A4
      )
    )
  )
  expect_identical(project$definitions$individuals[["indiv1"]], before)
  expect_no_error(saveProject(project))
})

test_that("setIndividual refuses a list for a single-value field", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(
    error = TRUE,
    setIndividual(project, "indiv1", weight = list(80))
  )
  expect_identical(project$definitions$individuals[["indiv1"]], before)
})

test_that("setIndividual refuses parameter sets given as one list element", {
  # `list(c(...))` is the one-vector-per-individual form; with one individual
  # per call it is not a list of ids.
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(
    error = TRUE,
    setIndividual(
      project,
      "indiv1",
      parameterSets = list(c("global", "aciclovir"))
    )
  )
  expect_identical(project$definitions$individuals[["indiv1"]], before)
})

test_that("setIndividual names a misspelled field and the allowed fields", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(error = TRUE, setIndividual(project, "indiv1", Weight = 80))
  # A misspelled field holding two values gets the same error, not the
  # single-value one.
  expect_snapshot(
    error = TRUE,
    setIndividual(project, "indiv1", wieght = c(70, 80))
  )
  expect_identical(project$definitions$individuals[["indiv1"]], before)
})

test_that("setIndividual stops on a field without a name", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(error = TRUE, setIndividual(project, "indiv1", "Rat"))
  expect_identical(project$definitions$individuals[["indiv1"]], before)
})

test_that("setIndividual stores named values as plain values", {
  # A value picked out of a named vector keeps its name in R; the definition
  # file stores the plain value, so the individual must too.
  project <- testProject()
  expected <- project$definitions$individuals[["indiv1"]]
  populations <- c(adult = "European_ICRP_2002")
  genders <- c(adult = "FEMALE")
  weights <- c(adult = 68)
  setIndividual(
    project,
    "indiv1",
    population = populations["adult"],
    gender = genders["adult"],
    weight = weights["adult"],
    parameterSets = c(adult = "global"),
    proteinOntogenies = c(liver = "CYP3A4:CYP3A4", gut = "CYP2D6:CYP2C8")
  )
  expected$population <- "European_ICRP_2002"
  expected$gender <- "FEMALE"
  expected$weight <- 68
  expected$parameterSets <- "global"
  expected$proteinOntogenies <- c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  stored <- project$definitions$individuals[["indiv1"]]
  expect_identical(stored, expected)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$definitions$individuals[["indiv1"]], stored)
})

# Vectorized authoring ----

test_that("addIndividual stores an ontogeny vector as a vector", {
  # One entry per ontogeny: the vector belongs to the individual as a whole, and
  # it survives the trip through JSON (where an array would otherwise read back
  # as a list).
  project <- testProject()
  ontogenies <- c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  addIndividual(
    project,
    "adult_male_ontogenies",
    species = "Human",
    population = "European_ICRP_2002",
    proteinOntogenies = ontogenies
  )
  expect_identical(
    project$definitions$individuals$adult_male_ontogenies$proteinOntogenies,
    ontogenies
  )

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$individuals$adult_male_ontogenies$proteinOntogenies,
    ontogenies
  )
})

test_that("an individual stored with comma-joined ontogenies still loads", {
  # A project written before the Excel import emitted one entry per ontogeny
  # holds the pairs as a single comma-joined string. Such a file has to keep
  # loading, and the value it loads to has to still name both ontogenies.
  project <- testProject()
  path <- file.path(
    dirname(project$info$projectFilePath),
    "definitions",
    "individuals",
    "indiv1.json"
  )
  definition <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  definition$proteinOntogenies <- "CYP3A4:CYP3A4,CYP2D6:CYP2C8"
  jsonlite::write_json(definition, path, auto_unbox = TRUE, pretty = TRUE)

  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$individuals$indiv1$proteinOntogenies,
    "CYP3A4:CYP3A4,CYP2D6:CYP2C8"
  )
  expect_identical(
    .splitProteinOntogenies(
      reloaded$definitions$individuals$indiv1$proteinOntogenies
    ),
    c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")
  )
})

test_that("addIndividual stops when a field holds several values", {
  project <- testProject()
  before <- project$definitions$individuals
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "adult",
      species = "Human",
      population = "European_ICRP_2002",
      gender = c("MALE", "FEMALE")
    )
  )
  expect_identical(project$definitions$individuals, before)
})

test_that("addIndividual names an unknown field even when it holds several values", {
  # The allowed fields are the useful hint for a mistyped name, so the
  # unknown-field error wins over the single-value one.
  project <- testProject()
  before <- project$definitions$individuals
  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "adult",
      species = "Human",
      population = "European_ICRP_2002",
      wieght = c(70, 80)
    )
  )
  expect_identical(project$definitions$individuals, before)
})

test_that("removeIndividual removes a vector of ids in one write-through", {
  project <- testProject()
  addIndividual(
    project,
    "a",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "MALE"
  )
  addIndividual(
    project,
    "b",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "MALE"
  )
  removeIndividual(project, c("a", "b"))
  expect_false(any(c("a", "b") %in% names(project$definitions$individuals)))
  reloaded <- loadProject(project$info$projectFilePath)
  expect_false(any(c("a", "b") %in% names(reloaded$definitions$individuals)))
})

# Print method ----

test_that("print.Individual renders the configured fields", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$individuals[["indiv1"]]))
})

test_that("print.Individual renders a minimal individual", {
  project <- testProject()
  addIndividual(
    project,
    "minimal",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "MALE"
  )
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$individuals[["minimal"]]))
})

test_that("a classed Individual still behaves as a list", {
  project <- testProject()
  indiv <- project$definitions$individuals[["indiv1"]]
  expect_type(indiv, "list")
  expect_identical(indiv[["species"]], "Human")
  expect_true("gender" %in% names(indiv))
})

test_that("addIndividual aborts on a NaN numeric field", {
  project <- testProject()

  expect_snapshot(
    error = TRUE,
    addIndividual(
      project,
      "nanweight",
      "Human",
      population = "European_ICRP_2002",
      weight = NaN
    )
  )
})

test_that("setIndividual aborts on a NaN numeric field and keeps the old value", {
  project <- testProject()
  addIndividual(
    project,
    "keepweight",
    "Human",
    population = "European_ICRP_2002",
    weight = 70
  )

  expect_snapshot(
    error = TRUE,
    setIndividual(project, "keepweight", weight = NaN)
  )
  # NaN must not be read as "clear the field": the stored weight survives.
  expect_equal(project$definitions$individuals$keepweight$weight, 70)
})

test_that("setIndividual still clears a numeric field given NA", {
  project <- testProject()
  addIndividual(
    project,
    "clearweight",
    "Human",
    population = "European_ICRP_2002",
    weight = 70
  )

  setIndividual(project, "clearweight", weight = NA)

  expect_null(project$definitions$individuals$clearweight$weight)
})

test_that("an individual's record and file use the addIndividual() argument names", {
  project <- testProject()
  addIndividual(
    project,
    "adult_female",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "FEMALE",
    weight = 60,
    parameterSets = "global"
  )
  fields <- c("species", "gender", "population", "weight", "parameterSets")

  expect_setequal(
    names(project$definitions$individuals[["adult_female"]]),
    fields
  )
  saveProject(project)
  file <- file.path(
    project$info$projectDirPath,
    "definitions",
    "individuals",
    "adult_female.json"
  )
  expect_setequal(names(jsonlite::read_json(file)), c("id", fields))
})

# Seed ----

test_that("addIndividual and setIndividual store a seed, and NULL removes it", {
  project <- testProject()
  addIndividual(
    project,
    "seeded_adult",
    species = "Human",
    population = "European_ICRP_2002",
    gender = "MALE",
    weight = 73,
    seed = 2024
  )
  expect_identical(
    project$definitions$individuals[["seeded_adult"]]$seed,
    2024
  )

  setIndividual(project, "seeded_adult", seed = 7)
  expect_identical(project$definitions$individuals[["seeded_adult"]]$seed, 7)

  setIndividual(project, "seeded_adult", seed = NULL)
  expect_false(
    "seed" %in% names(project$definitions$individuals[["seeded_adult"]])
  )
})

test_that("addIndividual and setIndividual refuse a seed that is not a whole number", {
  project <- testProject()
  before <- project$definitions$individuals[["indiv1"]]
  expect_snapshot(error = TRUE, {
    addIndividual(
      project,
      "seeded_adult",
      species = "Human",
      population = "European_ICRP_2002",
      gender = "MALE",
      seed = 1.5
    )
  })
  expect_snapshot(error = TRUE, setIndividual(project, "indiv1", seed = 1e10))
  expect_null(project$definitions$individuals[["seeded_adult"]])
  expect_equal(project$definitions$individuals[["indiv1"]], before)
})

test_that(".validateIndividuals flags a seed that is not a whole number", {
  individuals <- .parseIndividuals(list(
    list(
      id = "adult",
      species = "Human",
      population = "European_ICRP_2002",
      gender = "MALE",
      seed = 0.5
    )
  ))
  result <- .validateIndividuals(individuals)
  expect_identical(
    vapply(result$critical_errors, `[[`, "", "message"),
    "Field 'seed' in individual 'adult' must be a whole number"
  )
})

test_that(".validateIndividuals flags a seed the file stores as text", {
  individuals <- suppressWarnings(.parseIndividuals(list(
    list(
      id = "adult",
      species = "Human",
      population = "European_ICRP_2002",
      gender = "MALE",
      seed = "2024a"
    )
  )))
  result <- .validateIndividuals(individuals)
  expect_identical(
    vapply(result$critical_errors, `[[`, "", "message"),
    "Field 'seed' in individual 'adult' must be a whole number"
  )
})
