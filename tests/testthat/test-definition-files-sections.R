# Tests for the definition-files write-through generalization (Phase 2b):
# every Project section, not only scenarios, is persisted as a per-definition
# tree under `definitions/<kind>/`. Mirrors test-definition-files.R but exercises
# the other eight sections. The scenarios slice keeps its own dedicated tests.

test_that("loadProject reads every section from its definitions/<kind>/ tree", {
  project <- exampleProject()
  defs <- file.path(project$info$projectDirPath, "definitions")

  # The example fixture materializes each non-empty section as a tree, and
  # Project.json carries no inline copy of it.
  raw <- jsonlite::fromJSON(
    project$info$projectFilePath,
    simplifyVector = FALSE
  )

  expect_true(dir.exists(file.path(defs, "individuals")))
  expect_setequal(
    list.files(file.path(defs, "individuals"), pattern = "\\.json$"),
    paste0(names(project$definitions$individuals), ".json")
  )
  expect_length(raw$individuals, 0L)

  expect_true(dir.exists(file.path(defs, "parameter-sets")))
  expect_setequal(
    list.files(file.path(defs, "parameter-sets"), pattern = "\\.json$"),
    paste0(names(project$definitions$parameterSets), ".json")
  )
  expect_length(raw$parameterSets, 0L)

  expect_true(dir.exists(file.path(defs, "initial-conditions")))
  expect_setequal(
    list.files(file.path(defs, "initial-conditions"), pattern = "\\.json$"),
    paste0(names(project$definitions$initialConditions), ".json")
  )
  expect_length(raw$initialConditions, 0L)

  expect_true(dir.exists(file.path(defs, "output-paths")))
  expect_setequal(
    list.files(file.path(defs, "output-paths"), pattern = "\\.json$"),
    paste0(names(project$definitions$outputPaths), ".json")
  )
  expect_length(raw$outputPaths, 0L)
})

test_that("saveProject() writes one individual definition file; a removal deletes it", {
  project <- exampleProject()
  dir <- file.path(project$info$projectDirPath, "definitions", "individuals")

  addIndividual(project, "newindiv", species = "Human", gender = "MALE")
  expect_false(file.exists(file.path(dir, "newindiv.json")))
  saveProject(project)
  expect_true(file.exists(file.path(dir, "newindiv.json")))

  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$individuals[["newindiv"]]$species,
    project$definitions$individuals[["newindiv"]]$species
  )

  removeIndividual(project, "newindiv")
  saveProject(project)
  expect_false(file.exists(file.path(dir, "newindiv.json")))
})

test_that("saveProject() writes population / application / output-path definition files", {
  project <- exampleProject()
  defs <- file.path(project$info$projectDirPath, "definitions")

  addPopulation(project, "newpop", species = "Human", numberOfIndividuals = 5)
  addApplication(project, "newapp")
  addOutputPath(project, "newpath", "Organism|Drug|Concentration")
  saveProject(project)
  expect_true(file.exists(file.path(defs, "populations", "newpop.json")))
  expect_true(file.exists(file.path(defs, "applications", "newapp.json")))
  expect_true(file.exists(file.path(defs, "output-paths", "newpath.json")))

  reloaded <- loadProject(project$info$projectFilePath)
  expect_true("newpop" %in% names(reloaded$definitions$populations))
  expect_true("newapp" %in% names(reloaded$definitions$applications))
  expect_identical(
    reloaded$definitions$outputPaths[["newpath"]],
    "Organism|Drug|Concentration"
  )
})

test_that("saveProject() writes the parameter set's definition file", {
  project <- exampleProject()
  dir <- file.path(project$info$projectDirPath, "definitions", "parameter-sets")

  addParameterSet(project, "newset")
  addParameterEntry(project, "newset", "Organism", "Param", 1.5, "mg")
  saveProject(project)
  expect_true(file.exists(file.path(dir, "newset.json")))

  reloaded <- loadProject(project$info$projectFilePath)
  expect_length(reloaded$definitions$parameterSets[["newset"]], 1L)
  expect_identical(
    reloaded$definitions$parameterSets[["newset"]][[1]]$value,
    1.5
  )
})

# saveProject() writes if-different: a save after editing one definition
# rewrites only that definition's file, leaving every unchanged sibling's file
# (and its mtime) untouched. This keeps `git diff` showing exactly the
# definitions the user changed.
test_that("saveProject() rewrites only the changed definition's file (write-if-different)", {
  project <- exampleProject()
  dir <- file.path(project$info$projectDirPath, "definitions", "parameter-sets")

  addParameterSet(project, "seta")
  addParameterSet(project, "setb")
  saveProject(project)

  before <- file.info(list.files(dir, full.names = TRUE))$mtime
  names(before) <- list.files(dir)
  Sys.sleep(1.05) # coarse mtime resolution: separate the save in time

  # Mutate only setb, then save; only setb.json's mtime should advance.
  addParameterEntry(project, "setb", "Organism", "Param", 1.5, "mg")
  saveProject(project)

  after <- file.info(list.files(dir, full.names = TRUE))$mtime
  names(after) <- list.files(dir)
  changed <- names(after)[after > before[names(after)]]
  expect_identical(changed, "setb.json")
})

# Adding a definition must change only that definition in memory, never
# serialize the whole section: a serialize-on-every-add path costs
# O(section size) per add, i.e. O(N^2) for N adds. Counting serializer calls
# catches that without timing anything, so the check is immune to CI load.
test_that("adding parameter sets one at a time serializes nothing until saveProject()", {
  project <- exampleProject()

  calls <- c(section = 0L, sectionJson = 0L, tree = 0L, project = 0L)
  serializeParameterSetSet <- .serializeParameterSetSet
  parameterSetsToJson <- .parameterSetsToJson
  writeDefinitionTree <- .writeDefinitionTree
  projectToJson <- .projectToJson
  local_mocked_bindings(
    .serializeParameterSetSet = function(...) {
      calls[["section"]] <<- calls[["section"]] + 1L
      serializeParameterSetSet(...)
    },
    .parameterSetsToJson = function(...) {
      calls[["sectionJson"]] <<- calls[["sectionJson"]] + 1L
      parameterSetsToJson(...)
    },
    .writeDefinitionTree = function(...) {
      calls[["tree"]] <<- calls[["tree"]] + 1L
      writeDefinitionTree(...)
    },
    .projectToJson = function(...) {
      calls[["project"]] <<- calls[["project"]] + 1L
      projectToJson(...)
    }
  )

  for (i in seq_len(50L)) {
    addParameterSet(project, paste0("set", i))
  }
  expect_identical(
    calls,
    c(section = 0L, sectionJson = 0L, tree = 0L, project = 0L)
  )

  # The counters do see serialization: saving writes each parameter-set section
  # (general, individual and application) once, through the same functions.
  saveProject(project)
  expect_identical(calls[["section"]], 3L)
})

test_that("addPITask writes a per-task definition file; removePITask deletes it", {
  project <- exampleProject()
  dir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "parameter-identification"
  )

  param <- PIParameter(
    id = "p1",
    scenarios = "aciclovir_iv",
    path = "Aciclovir|Lipophilicity",
    minValue = -2,
    maxValue = 2,
    startValue = 0
  )
  mapping <- PIOutputMapping(
    id = "m1",
    scenarios = "aciclovir_iv",
    outputPath = "aciclovir_pvb",
    observedData = "obs"
  )
  addPITask(
    project,
    "newtask",
    scenarios = "aciclovir_iv",
    parameters = list(param),
    outputMappings = list(mapping)
  )
  saveProject(project)
  expect_true(file.exists(file.path(dir, "newtask.json")))

  # The mapping names an observed-data set the example project does not
  # define, so the reload reports it; the task itself still round-trips.
  expect_warning(
    reloaded <- loadProject(project$info$projectFilePath),
    "unresolved cross-reference"
  )
  expect_true(
    "newtask" %in% names(reloaded$definitions$parameterIdentification)
  )

  removePITask(project, "newtask")
  saveProject(project)
  expect_false(file.exists(file.path(dir, "newtask.json")))
})

test_that("the three plots parts write to data-combined / plots / plot-grids", {
  project <- exampleProject()
  defs <- file.path(project$info$projectDirPath, "definitions")
  dcDir <- file.path(defs, "data-combined")
  plotsDir <- file.path(defs, "plots")
  gridsDir <- file.path(defs, "plot-grids")

  # Each part persists one file per definition, keyed by its rationalized id,
  # on save.
  addDataCombined(
    project,
    "newdc",
    simulated = list(list(
      label = "sim",
      scenario = "aciclovir_iv",
      path = "Organism|Drug"
    ))
  )
  addPlot(project, "newplot", "newdc", "individual")
  addPlotGrid(project, "newgrid", plots = "newplot")
  saveProject(project)
  expect_true(file.exists(file.path(dcDir, "newdc.json")))
  expect_true(file.exists(file.path(plotsDir, "newplot.json")))
  expect_true(file.exists(file.path(gridsDir, "newgrid.json")))

  # A reload reads each of the three plots sections from its own folder.
  reloaded <- loadProject(project$info$projectFilePath)
  expect_true("newdc" %in% names(reloaded$definitions$dataCombined))
  expect_true("newplot" %in% names(reloaded$definitions$plots))
  expect_true("newgrid" %in% names(reloaded$definitions$plotGrids))
})

test_that("removing a plot definition deletes only its file on save, leaving siblings", {
  project <- exampleProject()
  plotsDir <- file.path(project$info$projectDirPath, "definitions", "plots")
  dcDir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "data-combined"
  )

  addPlot(project, "p_extra", "aciclovir_individual", "individual")
  saveProject(project)
  expect_true(file.exists(file.path(plotsDir, "p_extra.json")))
  # The pre-existing plot p1 and the dataCombined are untouched by this add.
  expect_true(file.exists(file.path(plotsDir, "p1.json")))
  expect_true(file.exists(file.path(dcDir, "aciclovir_individual.json")))

  removePlot(project, "p_extra")
  saveProject(project)
  expect_false(file.exists(file.path(plotsDir, "p_extra.json")))
  expect_true(file.exists(file.path(plotsDir, "p1.json")))
})

test_that("a section edit stays in memory until saveProject()", {
  source <- exampleProject()
  defs <- file.path(source$info$projectDirPath, "definitions")
  before <- list.files(file.path(defs, "individuals"))

  addIndividual(source, "notyetsaved", species = "Human", gender = "MALE")

  expect_true("notyetsaved" %in% names(source$definitions$individuals))
  # The edit is in memory only; the on-disk tree is untouched before a save.
  expect_setequal(list.files(file.path(defs, "individuals")), before)
  reloadedSource <- loadProject(source$info$projectFilePath)
  expect_false("notyetsaved" %in% names(reloadedSource$definitions$individuals))
})

# A `definitions/<kind>/` path that is a regular file (not a directory) is a
# corrupted tree, not an absent section. `dir.exists()` is FALSE for both, so
# without a guard the project would load as structurally-valid but empty. The
# load must abort naming the path.
test_that("a definitions/<kind>/ path that is a file aborts the load", {
  project <- exampleProject()
  jsonPath <- project$info$projectFilePath
  kindDir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "individuals"
  )

  unlink(kindDir, recursive = TRUE)
  writeLines("not a directory", kindDir)

  expect_snapshot(
    loadProject(jsonPath),
    error = TRUE,
    transform = .redactTmpPath
  )
})

test_that("a definitions/ root that is a file aborts the load", {
  project <- exampleProject()
  jsonPath <- project$info$projectFilePath
  defs <- file.path(project$info$projectDirPath, "definitions")

  unlink(defs, recursive = TRUE)
  writeLines("not a directory", defs)

  expect_snapshot(
    loadProject(jsonPath),
    error = TRUE,
    transform = .redactTmpPath
  )
})

# A keyed definition file missing its id field used to abort with an opaque base-R
# `list[[NULL]] <- x` error that named nothing. It must now abort naming the
# file and the missing field.
test_that("a keyed file missing its id field aborts naming the file", {
  project <- exampleProject()
  jsonPath <- project$info$projectFilePath
  dir <- file.path(project$info$projectDirPath, "definitions", "individuals")
  f <- list.files(dir, pattern = "\\.json$", full.names = TRUE)[[1]]

  obj <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  obj$id <- NULL
  jsonlite::write_json(obj, f, auto_unbox = TRUE, null = "null", pretty = TRUE)

  expect_snapshot(
    loadProject(jsonPath),
    error = TRUE,
    transform = .redactTmpPath
  )
})

# A keyed file whose inner id disagrees with its filename used to load keyed by
# the inner id, contradicting the "id is the filename" contract and breaking
# canonicalized references. It must now abort naming the file and the mismatch.
test_that("a keyed file whose inner id disagrees with its filename aborts", {
  project <- exampleProject()
  jsonPath <- project$info$projectFilePath
  dir <- file.path(project$info$projectDirPath, "definitions", "output-paths")
  f <- list.files(dir, pattern = "\\.json$", full.names = TRUE)[[1]]

  obj <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  obj$id <- "different"
  jsonlite::write_json(obj, f, auto_unbox = TRUE, null = "null", pretty = TRUE)

  expect_snapshot(
    loadProject(jsonPath),
    error = TRUE,
    transform = .redactTmpPath
  )
})

# Two output-path files declaring the same inner id used to silently collapse
# to one on load (silent loss). The filename-stem check makes that impossible:
# the file whose stem disagrees with its inner id aborts.
test_that("two files with the same inner id cannot silently collapse", {
  project <- exampleProject()
  jsonPath <- project$info$projectFilePath
  dir <- file.path(project$info$projectDirPath, "definitions", "output-paths")
  f <- list.files(dir, pattern = "\\.json$", full.names = TRUE)[[1]]

  obj <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  # A second file under a different name but carrying the first file's inner id.
  jsonlite::write_json(
    obj,
    file.path(dir, "duplicate.json"),
    auto_unbox = TRUE,
    null = "null",
    pretty = TRUE
  )

  expect_snapshot(
    loadProject(jsonPath),
    error = TRUE,
    transform = .redactTmpPath
  )
})

# The natural jsonlite hand-edit round-trip re-emits a JSON `null` as `{}`. A
# scalar field that became an empty object on a non-scenario kind used to slip
# through with no guard; it must now fail the load with a clear message.
test_that("an empty-object scalar field on a non-scenario kind aborts the load", {
  project <- exampleProject()
  jsonPath <- project$info$projectFilePath
  dir <- file.path(project$info$projectDirPath, "definitions", "individuals")
  f <- list.files(dir, pattern = "\\.json$", full.names = TRUE)[[1]]

  obj <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  # `"species": null` round-tripped the standard jsonlite way becomes {}.
  obj$species <- structure(list(), names = character(0))
  jsonlite::write_json(obj, f, auto_unbox = TRUE, null = "null", pretty = TRUE)

  expect_snapshot(
    loadProject(jsonPath),
    error = TRUE,
    transform = .redactTmpPath
  )
})

test_that("an inline-section project file loads identically to its tree source", {
  source <- exampleProject()
  reloaded <- .reloadThroughInlineFile(source)

  expect_named(
    reloaded$definitions$individuals,
    names(source$definitions$individuals),
    ignore.order = TRUE
  )
  expect_named(
    reloaded$definitions$parameterSets,
    names(source$definitions$parameterSets),
    ignore.order = TRUE
  )
  expect_named(
    reloaded$definitions$individualParameterSets,
    "adult_male_default"
  )
  expect_named(
    reloaded$definitions$applicationParameterSets,
    "aciclovir_iv_250mg_default"
  )
  expect_named(
    reloaded$definitions$outputPaths,
    names(source$definitions$outputPaths),
    ignore.order = TRUE
  )
  expect_named(
    reloaded$definitions$applications,
    names(source$definitions$applications),
    ignore.order = TRUE
  )
})

# Plots split into three kinds ----
#
# The plots concern is three independent top-level keyed sections
# (`dataCombined`, `plots`, `plotGrids`), each its own `definitions/<kind>/`
# tree. These exercise loading each section from its folder, the lazy
# referential contract across the three files, and the write-and-reload
# fixed point over the tree.

test_that("loadProject reads each plots section from its own folder", {
  project <- exampleProject()
  defs <- file.path(project$info$projectDirPath, "definitions")

  # The example fixture materializes each plots part as its own keyed tree.
  expect_setequal(
    list.files(file.path(defs, "data-combined"), pattern = "\\.json$"),
    paste0(names(project$definitions$dataCombined), ".json")
  )
  expect_setequal(
    list.files(file.path(defs, "plots"), pattern = "\\.json$"),
    paste0(names(project$definitions$plots), ".json")
  )
  expect_setequal(
    list.files(file.path(defs, "plot-grids"), pattern = "\\.json$"),
    paste0(names(project$definitions$plotGrids), ".json")
  )
  # Project.json carries no inline copy of the plots section.
  raw <- jsonlite::fromJSON(
    project$info$projectFilePath,
    simplifyVector = FALSE
  )
  expect_null(raw$plots)
})

test_that("a dangling cross-file plot ref is a lazy error, not a write abort", {
  project <- exampleProject()
  plotsDir <- file.path(project$info$projectDirPath, "definitions", "plots")

  # A plot referencing a non-existent dataCombined: the write itself is
  # structural-only (the plot's own shape), so it does not abort. The dangling
  # ref is caught lazily by validateProject(), exactly as before the split.
  pc <- .getSection(project, "plots")
  pc$p1$dataCombined <- "ghost_dc"
  .setSection(project, "plots", pc)
  saveProject(project)
  expect_true(file.exists(file.path(plotsDir, "p1.json")))

  reloaded <- loadProject(project$info$projectFilePath)
  results <- suppressWarnings(validateProject(reloaded))
  msgs <- vapply(
    results$plots$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_true(any(grepl("ghost_dc", msgs)))
})

test_that("a grid pointing at a missing plot stays a lazy error after reload", {
  project <- exampleProject()
  gridsDir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "plot-grids"
  )

  # Repoint the grid at a plot id that does not exist; the grid write succeeds
  # (its own structure is valid), the dangling plots ref is lazy.
  pg <- .getSection(project, "plotGrids")
  pg$individual_diagnostics$plots <- "ghost_plot"
  .setSection(project, "plotGrids", pg)
  saveProject(project)
  expect_true(file.exists(file.path(gridsDir, "individual_diagnostics.json")))

  reloaded <- loadProject(project$info$projectFilePath)
  results <- suppressWarnings(validateProject(reloaded))
  msgs <- vapply(
    results$plots$critical_errors,
    \(e) e$message,
    character(1)
  )
  expect_true(any(grepl("ghost_plot", msgs)))
})

test_that("a plot grid file keeps a plot id with a comma or a backslash as it is", {
  ids <- c("p1", "dose, 250 mg", "c:\\plots")
  project <- exampleProjectWithGridFiles(
    list(grid = as.list(ids)),
    envir = environment()
  )
  gridFile <- file.path(
    project$info$projectDirPath,
    "definitions",
    "plot-grids",
    "grid.json"
  )

  # Reading the file is not an edit.
  expect_identical(project$definitions$plotGrids$grid$plots, ids)
  expect_false(.isModified(project))

  # Saving writes each id as it is, and the project file and the definition
  # files read it back unchanged.
  .markModified(project)
  saveProject(project)
  expect_identical(jsonlite::read_json(gridFile)$plots, as.list(ids))
  expect_identical(
    loadProject(
      project$info$projectFilePath
    )$definitions$plotGrids$grid$plots,
    ids
  )
  expect_identical(
    .reloadThroughInlineFile(project)$definitions$plotGrids$grid$plots,
    ids
  )
})

test_that("an emptied plots part clears its folder's files on save", {
  project <- exampleProject()
  gridsDir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "plot-grids"
  )
  expect_true(file.exists(file.path(gridsDir, "individual_diagnostics.json")))

  removePlotGrid(project, "individual_diagnostics")
  saveProject(project)
  expect_false(file.exists(file.path(gridsDir, "individual_diagnostics.json")))

  reloaded <- loadProject(project$info$projectFilePath)
  expect_length(reloaded$definitions$plotGrids %||% list(), 0L)
})

test_that("writing and reloading the tree is a fixed point over the three plots folders", {
  # testProject()'s fixture has no dataCombined/plots/plotGrids, so the
  # whole-project fixed point in test-definition-files.R never exercises them;
  # exampleProject() populates all three.
  source <- exampleProject()
  expect_gt(length(source$definitions$dataCombined), 0)
  expect_gt(length(source$definitions$plots), 0)
  expect_gt(length(source$definitions$plotGrids), 0)
  reloaded <- .reloadThroughTree(source)

  # The three folders materialized in the reloaded project's folder.
  defs <- file.path(reloaded$info$projectDirPath, "definitions")
  expect_true(file.exists(file.path(
    defs,
    "data-combined",
    "aciclovir_individual.json"
  )))
  expect_true(file.exists(file.path(defs, "plots", "p1.json")))
  expect_true(file.exists(file.path(
    defs,
    "plot-grids",
    "individual_diagnostics.json"
  )))
  # The whole project, the three plots sections included, is a fixed point,
  # and the three sections are really serialized, not dropped to NULL.
  sourceJson <- .projectToJson(source)
  expect_identical(.projectToJson(reloaded), sourceJson)
  expect_length(
    sourceJson$dataCombined,
    length(source$definitions$dataCombined)
  )
  expect_length(sourceJson$plots, length(source$definitions$plots))
  expect_length(sourceJson$plotGrids, length(source$definitions$plotGrids))
})

# plots / PI serialize key-alignment guards ----

# The on-disk filename is the map key, but the record carries its own stored id.
# When they diverge the reload aborts (the load side compares the inner id to
# the filename), so the write must reject the mismatch up front rather than
# emit an unreadable file.
test_that("a plots entry whose stored id differs from its map key aborts", {
  entries <- list(p1 = list(id = "p2"))

  expect_snapshot(
    .serializePlotEntrySet(entries, "id", "plot"),
    error = TRUE
  )
})

test_that("a PI task whose $id differs from its map key aborts", {
  tasks <- list(task1 = list(id = "task2"))

  expect_snapshot(
    .serializePITaskSet(tasks),
    error = TRUE
  )
})

# Parameter-set folders ----

# The parameters each scenario of `p` applies, in scenario order.
mergedParameters <- function(p) {
  lapply(names(p$definitions$scenarios), function(id) {
    .mergeScenarioParameters(p$definitions$scenarios[[id]], p)
  })
}

# The sorted messages of every critical error and warning `validateProject()`
# reports for `p`, whichever section reports them.
validationProblems <- function(p) {
  results <- suppressWarnings(validateProject(p))
  entries <- unlist(
    lapply(results, function(r) {
      if (ospsuite.utils::isOfType(r, "validationResult")) {
        c(r$critical_errors, r$warnings)
      }
    }),
    recursive = FALSE
  )
  sort(vapply(entries, \(e) e$message, character(1), USE.NAMES = FALSE))
}

# Application parameter sets ----
#
# Application parameter sets live in their own folder,
# `definitions/application-parameter-sets/`, beside the general
# `definitions/parameter-sets/`. Both folders hold the same file format and
# share one set of ids, so a reference resolves whichever folder holds the set.

test_that("loadProject reads application parameter sets from their own folder", {
  project <- testProject()
  setsDir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "application-parameter-sets"
  )
  expect_identical(
    list.files(setsDir, pattern = "\\.json$"),
    "aciclovir_iv_250mg_default.json"
  )
  expect_identical(
    project$definitions$applicationParameterSets[[
      "aciclovir_iv_250mg_default"
    ]],
    .asParameterSet(list(list(
      containerPath = "Events|IV 250mg 10min|No formulation|Application_1|ProtocolSchemaItem",
      parameterName = "Dose",
      value = 250L,
      units = "mg"
    )))
  )
})

test_that("moving a set file between the two folders keeps every scenario's parameters", {
  project <- testProject()
  defs <- file.path(project$info$projectDirPath, "definitions")
  before <- mergedParameters(project)

  # The application set goes to the general folder and the general `global`
  # set, which every scenario references, goes to the application folder.
  file.rename(
    file.path(
      defs,
      "application-parameter-sets",
      "aciclovir_iv_250mg_default.json"
    ),
    file.path(defs, "parameter-sets", "aciclovir_iv_250mg_default.json")
  )
  file.rename(
    file.path(defs, "parameter-sets", "global.json"),
    file.path(defs, "application-parameter-sets", "global.json")
  )
  moved <- loadProject(project$info$projectFilePath)

  expect_identical(
    list(
      parameterSets = sort(names(moved$definitions$parameterSets)),
      applicationParameterSets = names(
        moved$definitions$applicationParameterSets
      )
    ),
    list(
      parameterSets = c("aciclovir", "aciclovir_iv_250mg_default"),
      applicationParameterSets = "global"
    )
  )
  expect_identical(mergedParameters(moved), before)
  # The same problems are found, whichever section reports them.
  expect_identical(validationProblems(moved), validationProblems(project))
})

test_that("saveProject() keeps each set's file in the folder of its section", {
  project <- testProject()
  defs <- file.path(project$info$projectDirPath, "definitions")
  addApplicationParameterSet(project, "iv_500mg_default")
  suppressWarnings(removeParameterSet(project, "aciclovir_iv_250mg_default"))
  addParameterSet(project, "fed_state")

  saveProject(project)

  expect_identical(
    list(
      general = sort(list.files(file.path(defs, "parameter-sets"))),
      application = list.files(file.path(defs, "application-parameter-sets"))
    ),
    list(
      general = c("aciclovir.json", "fed_state.json", "global.json"),
      application = "iv_500mg_default.json"
    )
  )
})

test_that("the same set id in two folders stops loadProject()", {
  project <- testProject()
  defs <- file.path(project$info$projectDirPath, "definitions")
  file.copy(
    file.path(defs, "parameter-sets", "global.json"),
    file.path(defs, "application-parameter-sets", "global.json")
  )

  expect_snapshot(loadProject(project$info$projectFilePath), error = TRUE)
})

test_that("an inline project file loads each parameter-set key into its own section", {
  jsonPath <- file.path(withr::local_tempdir(), "Project.json")
  doseEntry <- list(
    containerPath = "Events|IV 250mg|Application_1|ProtocolSchemaItem",
    parameterName = "Dose",
    value = 250,
    units = "mg"
  )
  liverEntry <- list(
    containerPath = "Organism|Liver",
    parameterName = "EHC continuous fraction",
    value = 1,
    units = ""
  )
  gfrEntry <- list(
    containerPath = "Organism|Kidney",
    parameterName = "GFR",
    value = 0.12,
    units = "l/min"
  )
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      parameterSets = list(global = list(liverEntry)),
      modelParameterSets = list(aciclovir = list(liverEntry)),
      individualParameterSets = list(adult_male_default = list(gfrEntry)),
      applicationParameterSets = list(iv_250mg_default = list(doseEntry))
    ),
    jsonPath,
    auto_unbox = TRUE,
    digits = NA
  )

  project <- loadProject(jsonPath)

  # `modelParameterSets`, the key of an earlier layout, joins the general sets.
  expect_equal(
    list(
      parameterSets = .unwrapDefinitionList(project$definitions$parameterSets),
      individualParameterSets = .unwrapDefinitionList(
        project$definitions$individualParameterSets
      ),
      applicationParameterSets = .unwrapDefinitionList(
        project$definitions$applicationParameterSets
      )
    ),
    list(
      parameterSets = list(
        global = .asParameterSet(list(liverEntry)),
        aciclovir = .asParameterSet(list(liverEntry))
      ),
      individualParameterSets = list(
        adult_male_default = .asParameterSet(list(gfrEntry))
      ),
      applicationParameterSets = list(
        iv_250mg_default = .asParameterSet(list(doseEntry))
      )
    )
  )
})

test_that("the same set id in two sections of an inline project file stops the load", {
  jsonPath <- file.path(withr::local_tempdir(), "Project.json")
  emptySet <- list()
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      parameterSets = list(global = emptySet),
      applicationParameterSets = list(global = emptySet)
    ),
    jsonPath,
    auto_unbox = TRUE
  )

  expect_snapshot(loadProject(jsonPath), error = TRUE)
})

test_that("a set id under parameterSets and modelParameterSets of an inline project file stops the load", {
  jsonPath <- file.path(withr::local_tempdir(), "Project.json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      parameterSets = list(global = list()),
      modelParameterSets = list(global = list())
    ),
    jsonPath,
    auto_unbox = TRUE
  )

  expect_snapshot(loadProject(jsonPath), error = TRUE)
})

# Individual parameter sets ----
#
# Individual parameter sets live in their own folder,
# `definitions/individual-parameter-sets/`, beside the general and the
# application parameter-set folders. All three hold the same file format and
# share one set of ids.

test_that("loadProject reads individual parameter sets from their own folder", {
  project <- testProject()
  setsDir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "individual-parameter-sets"
  )
  expect_identical(
    list(
      files = list.files(setsDir, pattern = "\\.json$"),
      set = project$definitions$individualParameterSets[["indiv1_default"]]
    ),
    list(
      files = "indiv1_default.json",
      set = .asParameterSet(list(list(
        containerPath = "Organism|Kidney",
        parameterName = "GFR",
        value = 90L,
        units = "ml/min"
      )))
    )
  )
})

test_that("moving set files into and out of the individual folder keeps every scenario's parameters", {
  project <- testProject()
  defs <- file.path(project$info$projectDirPath, "definitions")
  before <- mergedParameters(project)

  # The individual's set goes to the application folder, the application set
  # to the general folder, and the general `global` set, which every scenario
  # references, to the individual folder.
  file.rename(
    file.path(defs, "individual-parameter-sets", "indiv1_default.json"),
    file.path(defs, "application-parameter-sets", "indiv1_default.json")
  )
  file.rename(
    file.path(
      defs,
      "application-parameter-sets",
      "aciclovir_iv_250mg_default.json"
    ),
    file.path(defs, "parameter-sets", "aciclovir_iv_250mg_default.json")
  )
  file.rename(
    file.path(defs, "parameter-sets", "global.json"),
    file.path(defs, "individual-parameter-sets", "global.json")
  )
  moved <- loadProject(project$info$projectFilePath)

  expect_identical(
    list(
      parameterSets = sort(names(moved$definitions$parameterSets)),
      individualParameterSets = names(
        moved$definitions$individualParameterSets
      ),
      applicationParameterSets = names(
        moved$definitions$applicationParameterSets
      )
    ),
    list(
      parameterSets = c("aciclovir", "aciclovir_iv_250mg_default"),
      individualParameterSets = "global",
      applicationParameterSets = "indiv1_default"
    )
  )
  expect_identical(mergedParameters(moved), before)
  # The same problems are found, whichever section reports them.
  expect_identical(validationProblems(moved), validationProblems(project))
})

test_that("saveProject() writes and deletes individual set files in their own folder", {
  project <- testProject()
  defs <- file.path(project$info$projectDirPath, "definitions")
  addIndividualParameterSet(project, "adult_female_default")
  suppressWarnings(removeParameterSet(project, "indiv1_default"))
  addApplicationParameterSet(project, "iv_500mg_default")

  saveProject(project)

  expect_identical(
    list(
      general = sort(list.files(file.path(defs, "parameter-sets"))),
      individual = list.files(file.path(defs, "individual-parameter-sets")),
      application = sort(list.files(
        file.path(defs, "application-parameter-sets")
      ))
    ),
    list(
      general = c("aciclovir.json", "global.json"),
      individual = "adult_female_default.json",
      application = c(
        "aciclovir_iv_250mg_default.json",
        "iv_500mg_default.json"
      )
    )
  )
})

test_that("the same set id in the general and the individual folder stops loadProject()", {
  project <- testProject()
  defs <- file.path(project$info$projectDirPath, "definitions")
  file.copy(
    file.path(defs, "individual-parameter-sets", "indiv1_default.json"),
    file.path(defs, "parameter-sets", "indiv1_default.json")
  )

  expect_snapshot(loadProject(project$info$projectFilePath), error = TRUE)
})

test_that("the same set id in the individual and the application folder stops loadProject()", {
  project <- testProject()
  defs <- file.path(project$info$projectDirPath, "definitions")
  file.copy(
    file.path(defs, "individual-parameter-sets", "indiv1_default.json"),
    file.path(defs, "application-parameter-sets", "indiv1_default.json")
  )

  expect_snapshot(loadProject(project$info$projectFilePath), error = TRUE)
})

test_that("the same set id under parameterSets and individualParameterSets of an inline project file stops the load", {
  jsonPath <- file.path(withr::local_tempdir(), "Project.json")
  jsonlite::write_json(
    list(
      schemaVersion = "2.0",
      parameterSets = list(adult_male_default = list()),
      individualParameterSets = list(adult_male_default = list())
    ),
    jsonPath,
    auto_unbox = TRUE
  )

  expect_snapshot(loadProject(jsonPath), error = TRUE)
})
