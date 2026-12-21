test_that("addOutputPath() clears the validation flag", {
  project <- testProject()
  .markValidated(project)
  expect_true(.isValidated(project))

  addOutputPath(project, "x", "Organism|A|Concentration in container")

  expect_false(.isValidated(project))
})

test_that("removeOutputPath() warns on missing key and is a no-op", {
  project <- testProject()
  .markValidated(project)
  expect_snapshot(removeOutputPath(project, "ghost"))
  # A no-op must not invalidate the validation cache.
  expect_true(.isValidated(project))
})

test_that("removeOutputPath() names every skipped id, braces included", {
  project <- testProject()
  before <- project$definitions$outputPaths
  expect_snapshot(removeOutputPath(project, c("aciclovir{liver}", "ghost")))
  expect_identical(project$definitions$outputPaths, before)
})

test_that("addOutputPath aborts on a duplicate id", {
  project <- testProject()
  existing <- names(project$definitions$outputPaths)[[1]]
  expect_snapshot(
    error = TRUE,
    addOutputPath(
      project,
      existing,
      "Organism|other|Concentration in container"
    )
  )
})

test_that("addOutputPath() stops on several ids and leaves the project unchanged", {
  project <- testProject()
  before <- project$definitions$outputPaths
  expect_snapshot(
    error = TRUE,
    addOutputPath(
      project,
      c("liver_conc", "kidney_conc"),
      "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container"
    )
  )
  expect_identical(project$definitions$outputPaths, before)
})

test_that("addOutputPath() stops when `path` holds several paths", {
  project <- testProject()
  before <- project$definitions$outputPaths
  expect_snapshot(
    error = TRUE,
    addOutputPath(
      project,
      "liver_conc",
      c(
        "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container",
        "Organism|Kidney|Intracellular|Aciclovir|Concentration in container"
      )
    )
  )
  expect_identical(project$definitions$outputPaths, before)
})

test_that("addOutputPath() stores a named path as the path alone", {
  project <- testProject()
  liverPath <- "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container"
  addOutputPath(project, "liver_conc", c(liver = liverPath))
  expect_identical(project$definitions$outputPaths[["liver_conc"]], liverPath)
})

test_that("addOutputPath overwrite = TRUE replaces an existing id", {
  project <- testProject()
  existing <- names(project$definitions$outputPaths)[[1]]
  before <- length(project$definitions$outputPaths)
  newPath <- "Organism|other|Concentration in container"
  addOutputPath(project, existing, newPath, overwrite = TRUE)
  expect_length(project$definitions$outputPaths, before)
  expect_identical(project$definitions$outputPaths[[existing]], newPath)
})

test_that("removeOutputPath warns when the id is referenced by a scenario, removes anyway", {
  project <- testProject()
  referenced <- intersect(
    names(project$definitions$outputPaths),
    unlist(lapply(project$definitions$scenarios, \(sc) names(sc$outputPaths)))
  )[[1]]

  expect_warning(removeOutputPath(project, referenced), "referenced")
  expect_false(referenced %in% names(project$definitions$outputPaths))
})

test_that("removeOutputPath does not over-report when an unreferenced id shares a path", {
  project <- testProject()
  # An id that IS referenced by a scenario, plus a second id resolving to the
  # SAME literal path but referenced by no scenario.
  referenced <- intersect(
    names(project$definitions$outputPaths),
    unlist(lapply(project$definitions$scenarios, \(sc) names(sc$outputPaths)))
  )[[1]]
  addOutputPath(
    project,
    "shared_copy",
    project$definitions$outputPaths[[referenced]]
  )

  # The reference check keys on the output-path id, not the resolved path, so
  # removing `shared_copy` (which no scenario references by id) must not warn,
  # even though its path value also appears under `referenced`.
  expect_no_warning(removeOutputPath(project, "shared_copy"))
  expect_false("shared_copy" %in% names(project$definitions$outputPaths))
})

# setOutputPath ----

test_that("setOutputPath changes the literal path in memory and persists on save", {
  project <- testProject()
  id <- names(project$definitions$outputPaths)[[1]]
  setOutputPath(project, id, "Organism|Lung|Concentration in container")

  expect_equal(
    project$definitions$outputPaths[[id]],
    "Organism|Lung|Concentration in container"
  )

  # The edit reaches disk on save: a throwaway reload sees the new path.
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_equal(
    reloaded$definitions$outputPaths[[id]],
    "Organism|Lung|Concentration in container"
  )
})

test_that("setOutputPath clears the validation flag", {
  project <- testProject()
  .markValidated(project)
  id <- names(project$definitions$outputPaths)[[1]]
  setOutputPath(project, id, "Organism|Lung|Concentration in container")
  expect_false(.isValidated(project))
})

test_that("setOutputPath leaves the other ids untouched", {
  project <- testProject()
  ids <- names(project$definitions$outputPaths)
  other <- ids[[2]]
  beforeOther <- project$definitions$outputPaths[[other]]

  setOutputPath(project, ids[[1]], "Organism|Lung|Concentration in container")
  expect_equal(project$definitions$outputPaths[[other]], beforeOther)
})

test_that("setOutputPath aborts on a non-existent id", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    setOutputPath(project, "Ghost", "Organism|A|Concentration in container")
  )
})

test_that("setOutputPath rejects an empty path", {
  project <- testProject()
  id <- names(project$definitions$outputPaths)[[1]]
  before <- project$definitions$outputPaths[[id]]
  expect_snapshot(
    error = TRUE,
    setOutputPath(project, id, "")
  )
  expect_equal(project$definitions$outputPaths[[id]], before)
})

test_that("setOutputPath checks the path before the id, as addOutputPath does", {
  # Both functions report an empty path the same way, whether or not the id
  # names an output path of the project.
  project <- testProject()
  expect_snapshot(error = TRUE, setOutputPath(project, "Ghost", ""))
  expect_snapshot(error = TRUE, addOutputPath(project, "Ghost", ""))
})

test_that("setOutputPath() stores a named path as the plain path a reload gives back", {
  project <- testProject()
  paths <- c(
    kidney = "Organism|Kidney|Urine|Aciclovir|Concentration",
    liver = "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container"
  )
  setOutputPath(project, "aciclovir_pvb", paths["kidney"])
  expect_identical(
    project$definitions$outputPaths[["aciclovir_pvb"]],
    "Organism|Kidney|Urine|Aciclovir|Concentration"
  )

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    project$definitions$outputPaths[["aciclovir_pvb"]],
    reloaded$definitions$outputPaths[["aciclovir_pvb"]]
  )
})

test_that("setOutputPath() changes one output path per call and stops on several ids", {
  project <- testProject()
  before <- project$definitions$outputPaths
  expect_snapshot(
    error = TRUE,
    setOutputPath(
      project,
      c("aciclovir_pvb", "aciclovir_fat_cell"),
      "Organism|Kidney|Urine|Aciclovir|Concentration"
    )
  )
  expect_identical(project$definitions$outputPaths, before)
})

test_that("setOutputPath() stops when `path` holds several paths", {
  project <- testProject()
  before <- project$definitions$outputPaths
  expect_snapshot(
    error = TRUE,
    setOutputPath(
      project,
      "aciclovir_pvb",
      c(
        "Organism|Kidney|Urine|Aciclovir|Concentration",
        "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container"
      )
    )
  )
  expect_identical(project$definitions$outputPaths, before)
})

test_that("setOutputPath stays in memory until saveProject()", {
  source <- testProject()
  id <- names(source$definitions$outputPaths)[[1]]
  before <- source$definitions$outputPaths[[id]]
  setOutputPath(source, id, "Organism|Lung|Concentration in container")

  expect_equal(
    source$definitions$outputPaths[[id]],
    "Organism|Lung|Concentration in container"
  )
  # The edit must not reach the on-disk tree before a save.
  reloaded <- loadProject(source$info$projectFilePath)
  expect_equal(reloaded$definitions$outputPaths[[id]], before)
})

# Scenarios that record an output-path id ----

# The output paths a run of `scenario` records: the columns of its output
# values other than the individual id and the time.
.recordedOutputPaths <- function(project, scenario) {
  results <- runScenarios(project, scenarios = scenario)
  setdiff(
    names(results[[scenario]]$outputValues$data),
    c("IndividualId", "Time")
  )
}

kidneyPath <- "Organism|Kidney|Urine|Aciclovir|Concentration"

test_that("setOutputPath reaches a scenario that records the id, in the session and after a reload", {
  project <- testProject()
  setOutputPath(project, "aciclovir_pvb", kidneyPath)

  sc <- project$definitions$scenarios[["testscenario"]]
  expect_identical(sc$outputPaths, c(aciclovir_pvb = kidneyPath))
  expect_output(print(sc), kidneyPath, fixed = TRUE)
  inSession <- .recordedOutputPaths(project, "testscenario")
  expect_identical(inSession, kidneyPath)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(.recordedOutputPaths(reloaded, "testscenario"), inSession)
})

test_that("addOutputPath(overwrite = TRUE) reaches a scenario that records the id, in the session and after a reload", {
  project <- testProject()
  addOutputPath(project, "aciclovir_pvb", kidneyPath, overwrite = TRUE)

  sc <- project$definitions$scenarios[["testscenario"]]
  expect_identical(sc$outputPaths, c(aciclovir_pvb = kidneyPath))
  expect_output(print(sc), kidneyPath, fixed = TRUE)
  inSession <- .recordedOutputPaths(project, "testscenario")
  expect_identical(inSession, kidneyPath)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(.recordedOutputPaths(reloaded, "testscenario"), inSession)
})

test_that("removeOutputPath leaves a scenario that still records the id with no path, and the run stops", {
  project <- testProject()
  # The id is also used by a parameter-identification task, which warns too.
  expect_match(
    capture_warnings(removeOutputPath(project, "aciclovir_pvb")),
    "still referenced by 4 scenarios",
    all = FALSE
  )

  sc <- project$definitions$scenarios[["testscenario"]]
  expect_identical(sc$outputPaths, c(aciclovir_pvb = NA_character_))
  expect_output(
    print(sc),
    "aciclovir_pvb (unknown output path)",
    fixed = TRUE
  )

  results <- validateProject(project)
  expect_true(results$crossReferences$hasCriticalErrors())
  expect_match(
    vapply(results$crossReferences$critical_errors, `[[`, "", "message"),
    "references undefined outputPaths: aciclovir_pvb",
    all = FALSE
  )
  expect_error(
    runScenarios(project, scenarios = "testscenario"),
    "critical validation error"
  )
})

# removeOutputPath and the path check ----

test_that("removeOutputPath removes a vector of ids in one write-through", {
  project <- testProject()
  addOutputPath(project, "a", "Organism|X")
  addOutputPath(project, "b", "Organism|X")
  removeOutputPath(project, c("a", "b"))
  expect_false(any(c("a", "b") %in% names(project$definitions$outputPaths)))
  reloaded <- loadProject(project$info$projectFilePath)
  expect_false(any(c("a", "b") %in% names(reloaded$definitions$outputPaths)))
})

test_that("addOutputPath rejects an empty or NA path", {
  project <- testProject()
  before <- names(project$definitions$outputPaths)
  expect_error(addOutputPath(project, "empty", ""), "non-empty")
  expect_error(addOutputPath(project, "missing", NA_character_), "non-empty")
  expect_identical(names(project$definitions$outputPaths), before)
})
