test_that("addApplication + removeApplication round-trip leaves the section unchanged", {
  project <- testProject()
  before <- project$definitions$applications

  addApplication(project, "newapp")
  expect_true("newapp" %in% names(project$definitions$applications))

  removeApplication(project, "newapp")
  expect_identical(project$definitions$applications, before)
})

test_that("addApplication takes the empty reference list a definition file writes", {
  # A definition file carries `[]` for an application with no parameter sets, and
  # a JSON reader hands that back as `list()`; both mean "there are none", the
  # same as `character(0)` and `NULL`, so an application's own written field goes
  # straight back in.
  project <- testProject()
  for (empty in list(list(), character(0), NULL)) {
    addApplication(project, "emptyapp", parameterSets = empty, overwrite = TRUE)
    expect_null(project$definitions$applications[["emptyapp"]]$parameterSets)
  }

  # And a JSON array read as a list of strings flattens to the ids it is.
  addApplication(
    project,
    "listedapp",
    parameterSets = list("global"),
    overwrite = TRUE
  )
  expect_equal(
    project$definitions$applications[["listedapp"]]$parameterSets,
    "global"
  )
})

test_that("removeApplication warns on missing key and is a no-op", {
  project <- testProject()
  expect_warning(removeApplication(project, "ghost"), "not found")
})

test_that("removeApplication warns when still referenced by a scenario, removes anyway", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  # `aciclovir_iv_250mg` is the application referenced by every scenario in
  # the fixture, so removing it leaves those scenarios with a dangling ref.
  expect_snapshot(removeApplication(project, "aciclovir_iv_250mg"))
  expect_false(
    "aciclovir_iv_250mg" %in% names(project$definitions$applications)
  )
})

# setApplicationParameterSets ----

test_that("setApplicationParameterSets replaces the refs and persists on save", {
  project <- testProject()
  # The fixture application references one set; point it at a different
  # existing set instead.
  setApplicationParameterSets(project, "aciclovir_iv_250mg", "global")
  expect_identical(
    project$definitions$applications[["aciclovir_iv_250mg"]]$parameterSets,
    "global"
  )

  # The edit reaches disk on save.
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$applications[["aciclovir_iv_250mg"]]$parameterSets,
    "global"
  )
})

test_that("setApplicationParameterSets aborts on an undefined parameter set", {
  project <- testProject()
  before <- project$definitions$applications[["aciclovir_iv_250mg"]]
  expect_snapshot(
    error = TRUE,
    setApplicationParameterSets(project, "aciclovir_iv_250mg", "Ghost")
  )
  expect_identical(
    project$definitions$applications[["aciclovir_iv_250mg"]],
    before
  )
})

test_that("setApplicationParameterSets stops on several ids and changes nothing", {
  project <- testProject()
  addApplication(project, "aciclovir_po_400mg")
  before <- project$definitions$applications
  expect_snapshot(
    error = TRUE,
    setApplicationParameterSets(
      project,
      c("aciclovir_iv_250mg", "aciclovir_po_400mg"),
      "global"
    )
  )
  expect_identical(project$definitions$applications, before)
})

test_that("setApplicationParameterSets stores a list of set ids as that application's sets", {
  # A definition file's JSON array of set ids is read as a list of strings; with
  # one application id it is that application's whole list of sets.
  project <- testProject()
  setApplicationParameterSets(
    project,
    "aciclovir_iv_250mg",
    list("global", "aciclovir")
  )
  expect_identical(
    project$definitions$applications[["aciclovir_iv_250mg"]]$parameterSets,
    c("global", "aciclovir")
  )

  # A list holding one vector of ids per application is not a list of ids.
  before <- project$definitions$applications
  expect_snapshot(
    error = TRUE,
    setApplicationParameterSets(
      project,
      "aciclovir_iv_250mg",
      list(c("global", "aciclovir"))
    )
  )
  expect_identical(project$definitions$applications, before)
})

test_that("setApplicationParameterSets names a converted id and its converted sets in one warning", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  expect_snapshot(
    setApplicationParameterSets(
      project,
      "Aciclovir_IV_250mg",
      c("Global", "Aciclovir")
    )
  )
  expect_identical(
    project$definitions$applications[["aciclovir_iv_250mg"]]$parameterSets,
    c("global", "aciclovir")
  )
})

test_that("setApplicationParameterSets stops on a missing application and changes nothing", {
  project <- testProject()
  before <- project$definitions$applications
  expect_snapshot(
    error = TRUE,
    setApplicationParameterSets(project, "ghostapp", "global")
  )
  expect_identical(project$definitions$applications, before)
})

test_that("setApplicationParameterSets clears the sets on NULL, character(0) and list()", {
  for (empty in list(NULL, character(0), list())) {
    project <- testProject()
    setApplicationParameterSets(project, "aciclovir_iv_250mg", empty)
    expect_null(
      project$definitions$applications[["aciclovir_iv_250mg"]]$parameterSets
    )
  }
})

test_that("addApplication and setApplicationParameterSets reject a non-character parameterSets with the same message", {
  # Both paths route through the shared `.resolveParameterSetRefs()`, so the
  # "must be a character vector of set ids" type-check message no longer drifts
  # between them.
  project <- testProject()
  expect_snapshot(error = TRUE, addApplication(project, "p", parameterSets = 1))
  expect_snapshot(
    error = TRUE,
    setApplicationParameterSets(project, "aciclovir_iv_250mg", 1)
  )
})

# addApplication and removeApplication ----

test_that("addApplication aborts on an existing id, replaces it with overwrite", {
  project <- testProject()
  expect_snapshot(
    error = TRUE,
    addApplication(project, "aciclovir_iv_250mg")
  )
  before <- length(project$definitions$applications)
  addApplication(
    project,
    "aciclovir_iv_250mg",
    parameterSets = "global",
    overwrite = TRUE
  )
  expect_length(project$definitions$applications, before)
  expect_identical(
    project$definitions$applications[["aciclovir_iv_250mg"]]$parameterSets,
    "global"
  )
})

test_that("addApplication stops when several ids are given", {
  project <- testProject()
  before <- project$definitions$applications
  expect_snapshot(
    error = TRUE,
    addApplication(
      project,
      c("aciclovir_iv_500mg", "aciclovir_po_400mg"),
      parameterSets = "global"
    )
  )
  expect_identical(project$definitions$applications, before)
})

test_that("addApplication stores a list of parameter-set ids as that protocol's sets", {
  # A definition file's JSON array of set ids is read as a list; given for one
  # protocol, it is that protocol's sets, in order.
  project <- testProject()
  addApplication(
    project,
    "aciclovir_iv_500mg",
    parameterSets = list("global", "aciclovir")
  )
  expect_identical(
    project$definitions$applications[["aciclovir_iv_500mg"]]$parameterSets,
    c("global", "aciclovir")
  )

  # A list holding one vector of ids per protocol is not a list of ids.
  expect_snapshot(
    error = TRUE,
    addApplication(
      project,
      "aciclovir_po_400mg",
      parameterSets = list(c("global", "aciclovir"))
    )
  )
  expect_false(
    "aciclovir_po_400mg" %in% names(project$definitions$applications)
  )
})

test_that("addApplication stops on an unknown parameter set and adds nothing", {
  project <- testProject()
  before <- project$definitions$applications
  expect_snapshot(
    error = TRUE,
    addApplication(project, "aciclovir_iv_500mg", parameterSets = "ghost")
  )
  expect_identical(project$definitions$applications, before)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$definitions$applications, before)
})

test_that("addApplication names a converted id and its converted sets in one warning", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  expect_snapshot(
    addApplication(
      project,
      "Aciclovir IV 500mg",
      parameterSets = c("Global", "Aciclovir")
    )
  )
  expect_identical(
    project$definitions$applications[["aciclovir_iv_500mg"]]$parameterSets,
    c("global", "aciclovir")
  )
})

test_that("removeApplication removes a vector of ids in one write-through", {
  project <- testProject()
  addApplication(project, "p1")
  addApplication(project, "p2")
  removeApplication(project, c("p1", "p2"))
  expect_false(any(c("p1", "p2") %in% names(project$definitions$applications)))
  reloaded <- loadProject(project$info$projectFilePath)
  expect_false(any(c("p1", "p2") %in% names(reloaded$definitions$applications)))
})

# Print method ----

test_that("print.Application renders its parameter-set references", {
  project <- testProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$applications[[
    "aciclovir_iv_250mg"
  ]]))
})

test_that("print.Application renders an empty protocol", {
  project <- testProject()
  addApplication(project, "empty")
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$applications[["empty"]]))
})

test_that("an application's record and file use the addApplication() argument names", {
  project <- testProject()
  addApplication(project, "aciclovir_iv_500mg", parameterSets = "aciclovir")

  expect_named(
    project$definitions$applications[["aciclovir_iv_500mg"]],
    "parameterSets"
  )
  saveProject(project)
  file <- file.path(
    project$info$projectDirPath,
    "definitions",
    "applications",
    "aciclovir_iv_500mg.json"
  )
  expect_setequal(names(jsonlite::read_json(file)), c("id", "parameterSets"))
})
