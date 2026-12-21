# .validateDataCombined() tests ----
#
# The validator is static and spec-only: it reads the nested `simulated` /
# `observed` entry lists of the `dataCombined` section and reports missing
# required fields. It does not resolve references against scenario results or
# observed data (that is runtime work done in createDataCombined()) nor against
# other sections (the crossReferences phase owns that).

test_that(".validateDataCombined is empty-section-friendly", {
  expect_false(.validateDataCombined(NULL)$hasCriticalErrors())
  expect_false(.validateDataCombined(list())$hasCriticalErrors())
})

test_that(".validateDataCombined accepts a well-formed section", {
  dc <- list(
    DC = list(
      simulated = list(list(
        label = "sim",
        scenario = "s",
        path = "Organism|A|B"
      )),
      observed = list(list(label = "obs", dataSet = "d"))
    )
  )
  expect_false(.validateDataCombined(dc)$hasCriticalErrors())
})

test_that(".validateDataCombined accepts a simulated entry without a label", {
  # `label` is optional on a simulated entry: the curve is named by `path`.
  dc <- list(DC = list(simulated = list(list(scenario = "s", path = "p"))))
  expect_false(.validateDataCombined(dc)$hasCriticalErrors())
})

test_that(".validateDataCombined accepts an observed entry without a label", {
  # `label` is optional on an observed entry: the curve is named by `dataSet`.
  dc <- list(DC = list(observed = list(list(dataSet = "Laskin 1982"))))
  expect_false(.validateDataCombined(dc)$hasCriticalErrors())
})

test_that(".validateDataCombined flags a simulated entry missing scenario", {
  dc <- list(DC = list(simulated = list(list(label = "l", path = "p"))))
  expect_true(.validateDataCombined(dc)$hasCriticalErrors())
})

test_that(".validateDataCombined flags a simulated entry missing path", {
  dc <- list(DC = list(simulated = list(list(label = "l", scenario = "s"))))
  expect_true(.validateDataCombined(dc)$hasCriticalErrors())
})

test_that(".validateDataCombined flags an observed entry missing dataSet", {
  dc <- list(DC = list(observed = list(list(label = "l"))))
  expect_true(.validateDataCombined(dc)$hasCriticalErrors())
})

test_that(".validateDataCombined treats an empty string as missing", {
  dc <- list(
    DC = list(
      simulated = list(list(
        label = "l",
        scenario = "",
        path = "p"
      ))
    )
  )
  expect_true(.validateDataCombined(dc)$hasCriticalErrors())
})

test_that(".validateDataCombined flags duplicate dataCombined ids", {
  # A duplicate key is only reachable by constructing the list by hand; the
  # authoring API canonicalizes and de-duplicates ids.
  dc <- stats::setNames(
    list(
      list(simulated = list(list(label = "l", scenario = "s", path = "p"))),
      list(simulated = list(list(label = "l", scenario = "s", path = "p")))
    ),
    c("DC", "DC")
  )
  expect_true(.validateDataCombined(dc)$hasCriticalErrors())
})

test_that("validateProject runs the dataCombined adapter", {
  project <- .fakeProject(
    dataCombined = list(
      Bad = list(simulated = list(list(label = "l", path = "p")))
    )
  )
  results <- .runProjectValidation(
    project,
    sections = "dataCombined"
  )
  expect_true(results$dataCombined$hasCriticalErrors())
})

test_that(".validateDataCombined flags an empty observed dataSet reference", {
  project <- .fakeProject()
  addDataCombined(
    project,
    id = "dc1",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = "Organism|A"
    ))
  )
  # Inject an empty observed dataSet directly, mimicking a hand-edited
  # Project.json that bypassed the addDataCombined() guard. The section
  # accessor is read-only; an in-memory project writes through .setSection()
  # without validating, so the malformed record survives for the validator.
  dc <- .getSection(project, "dataCombined")
  dc$dc1$observed <- list(list(label = "obs", dataSet = ""))
  .setSection(project, "dataCombined", dc)
  result <- .dataCombinedValidatorAdapter(project)
  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_match(msgs, "dataSet", all = FALSE)
})


# createDataCombined(project, ...) tests ----

# The distinct curve labels of each DataCombined in a list, to compare a whole
# createDataCombined() result against the labels its definitions declare.
curveLabelsByDataCombined <- function(dataCombinedList) {
  lapply(dataCombinedList, function(dataCombined) {
    sort(unique(as.character(dataCombined$toDataFrame()$name)))
  })
}

# The example project plus the plot `p_standalone`, which is part of no plot
# grid and draws from its own DataCombined `aciclovir_iv_standalone`.
exampleProjectWithStandalonePlot <- function(envir = parent.frame()) {
  project <- exampleProject(envir = envir)
  addDataCombined(
    project,
    "aciclovir_iv_standalone",
    simulated = list(list(
      label = "Aciclovir IV standalone",
      scenario = "aciclovir_iv",
      path = project$definitions$outputPaths$aciclovir_pvb,
      group = "Aciclovir PVB"
    ))
  )
  addPlot(project, "p_standalone", "aciclovir_iv_standalone", "individual")
  project
}

test_that("createDataCombined errors on non-Project input", {
  expect_error(createDataCombined("not a project"), "expected <Project>")
})

test_that("createDataCombined returns empty list when no names given", {
  project <- testProject()
  expect_identical(createDataCombined(project), list())
})

test_that("createDataCombined errors when requested id not in project", {
  project <- testProject()
  # TestProject has plots = NULL, so any requested id is missing
  expect_error(
    createDataCombined(project, dataCombined = "Nonexistent"),
    "The following DataCombined ids are not defined"
  )
})

test_that("createDataCombined errors when a requested plotGrids name is unknown", {
  project <- exampleProject()
  # An unknown plot grid name must abort rather than being silently dropped
  # (the intersection would otherwise yield an incomplete or empty result).
  expect_snapshot(
    error = TRUE,
    createDataCombined(project, plotGrids = "DoesNotExist")
  )
})

test_that("createDataCombined errors when a requested plots id is unknown", {
  project <- exampleProject()
  expect_snapshot(
    error = TRUE,
    createDataCombined(project, plots = "ghost")
  )
})

test_that("createDataCombined(stopIfNotFound = FALSE) skips requested ids the project does not define", {
  project <- .fakeProject(dataCombined = list(dc_empty = list()))
  expect_snapshot(
    result <- createDataCombined(
      project,
      dataCombined = c("dc_empty", "dc_typo"),
      plotGrids = "grid_typo",
      plots = "plot_typo",
      stopIfNotFound = FALSE
    )
  )
  expect_named(result, "dc_empty")
})

test_that("createDataCombined stops on an unknown plot grid or plot before reading observed data", {
  project <- exampleProject()
  reads <- .localObservedDataReads()
  expect_error(
    createDataCombined(project, plotGrids = "DoesNotExist"),
    "plot grids are not defined"
  )
  expect_error(
    createDataCombined(project, plots = "ghost"),
    "plots are not defined"
  )
  expect_identical(reads(), character(0))
})

# A project whose plot grids and plots lead to DataCombined the project does
# not all define. Its DataCombined have no curves, so they build without
# simulation results. Each plot `p_<x>` draws from `dc_<x>`. The grid
# `iv_profiles` shows `p_iv_plasma`. `po_profiles` shows `p_po_plasma` and
# names `p_po_metabolite` and `p_po_bile`, which the project does not define.
# `draft_grid` names no plots, as a grid file with `"plots": []` loads.
# `p_iv_urine` draws from `dc_iv_kidney` and from `dc_iv_urine`, which the
# project does not define. `p_iv_box` has a plotType createPlots() cannot draw.
projectWithBrokenPlotLinks <- function() {
  plot <- function(id, dataCombined, plotType = "individual") {
    list(id = id, dataCombined = dataCombined, plotType = plotType)
  }
  .fakeProject(
    dataCombined = list(
      dc_iv_plasma = list(),
      dc_po_plasma = list(),
      dc_po_liver = list(),
      dc_iv_kidney = list()
    ),
    plots = list(
      p_iv_plasma = plot("p_iv_plasma", "dc_iv_plasma"),
      p_po_plasma = plot("p_po_plasma", "dc_po_plasma"),
      p_iv_urine = plot("p_iv_urine", list("dc_iv_kidney", "dc_iv_urine")),
      p_iv_box = plot("p_iv_box", "dc_iv_plasma", plotType = "boxWhisker")
    ),
    plotGrids = list(
      iv_profiles = list(id = "iv_profiles", plots = "p_iv_plasma"),
      po_profiles = list(
        id = "po_profiles",
        plots = c("p_po_plasma", "p_po_metabolite", "p_po_bile")
      ),
      draft_grid = list(id = "draft_grid", plots = character())
    )
  )
}

test_that("createDataCombined stops on a plot or DataCombined the project does not define", {
  project <- projectWithBrokenPlotLinks()
  expect_snapshot(
    createDataCombined(
      project,
      plotGrids = "po_profiles",
      plots = "p_iv_urine"
    ),
    error = TRUE
  )
})

test_that("createDataCombined(stopIfNotFound = FALSE) skips only the plots and DataCombined the project does not define", {
  project <- projectWithBrokenPlotLinks()
  # `dc_po_plasma` is still built for the plot `po_profiles` shows next to the
  # undefined ones, `dc_iv_kidney` for `p_iv_urine` next to the undefined
  # `dc_iv_urine`, and `dc_po_liver` because it is requested directly.
  expect_snapshot(
    result <- createDataCombined(
      project,
      dataCombined = "dc_po_liver",
      plotGrids = c("iv_profiles", "po_profiles"),
      plots = "p_iv_urine",
      stopIfNotFound = FALSE
    )
  )
  expect_named(
    result,
    c("dc_iv_plasma", "dc_po_plasma", "dc_po_liver", "dc_iv_kidney")
  )
})

test_that("createDataCombined does not check the plot grids and plots it follows", {
  project <- projectWithBrokenPlotLinks()
  # A grid with no plots adds no DataCombined, and a plot's own critical error
  # (its plotType) does not keep its DataCombined from being built.
  expect_silent(
    result <- createDataCombined(
      project,
      plotGrids = "draft_grid",
      plots = "p_iv_box"
    )
  )
  expect_named(result, "dc_iv_plasma")
})

test_that("createDataCombined(plots) builds only the DataCombined the plot draws from", {
  # The result holds the DataCombined of the plot outside every plot grid, and
  # not the one the example grid uses.
  project <- exampleProjectWithStandalonePlot()
  simulated <- runScenarios(project, scenarios = "aciclovir_iv")

  result <- createDataCombined(
    project,
    plots = "p_standalone",
    scenarioResults = simulated
  )

  expect_equal(
    curveLabelsByDataCombined(result),
    list(aciclovir_iv_standalone = "Aciclovir IV standalone")
  )
})

test_that("createDataCombined builds the union of dataCombined, plotGrids and plots", {
  project <- exampleProjectWithStandalonePlot()
  addDataCombined(
    project,
    "aciclovir_iv_direct",
    simulated = list(list(
      label = "Aciclovir IV direct",
      scenario = "aciclovir_iv",
      path = project$definitions$outputPaths$aciclovir_pvb,
      group = "Aciclovir PVB"
    ))
  )
  simulated <- runScenarios(project, scenarios = "aciclovir_iv")

  # `aciclovir_individual` is reached through the example grid and through its
  # plot `p1`; `aciclovir_iv_standalone` through `dataCombined` and through
  # `p_standalone`. Each DataCombined is built once.
  result <- createDataCombined(
    project,
    dataCombined = c("aciclovir_iv_direct", "aciclovir_iv_standalone"),
    plotGrids = "individual_diagnostics",
    plots = c("p1", "p_standalone"),
    scenarioResults = simulated
  )

  labels <- curveLabelsByDataCombined(result)
  expect_equal(
    labels[order(names(labels))],
    list(
      aciclovir_individual = c("Aciclovir observed", "Aciclovir simulated"),
      aciclovir_iv_direct = "Aciclovir IV direct",
      aciclovir_iv_standalone = "Aciclovir IV standalone"
    )
  )
})

test_that("createDataCombined builds DataCombined for Example project", {
  project <- exampleProject()
  simulated <- runScenarios(project, scenarios = "aciclovir_iv")
  dcName <- names(project$definitions$dataCombined)[[1]]

  result <- createDataCombined(
    project,
    dataCombined = dcName,
    scenarioResults = simulated
  )

  expect_named(result, dcName)
  expect_s3_class(result[[dcName]], "DataCombined")
  df <- result[[dcName]]$toDataFrame()
  expect_setequal(unique(df$dataType), c("simulated", "observed"))
})

test_that("createDataCombined aborts cleanly on a dataCombined missing a required field", {
  project <- .fakeProject()
  addDataCombined(
    project,
    id = "dc1",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = "Organism|A"
    ))
  )
  # Corrupt the stored entry (dropping its scenario), mimicking a hand-edited
  # definition file that bypassed the addDataCombined() write-gate.
  dc <- .getSection(project, "dataCombined")
  dc$dc1$simulated[[1]]$scenario <- NULL
  .setSection(project, "dataCombined", dc)

  # The section check must abort with a clean message, not crash mid-build
  # on the NULL field.
  expect_snapshot(
    error = TRUE,
    createDataCombined(project, dataCombined = "dc1")
  )
})

test_that("createDataCombined(stopIfNotFound = FALSE) leaves out a DataCombined missing a required field", {
  project <- .fakeProject()
  addDataCombined(
    project,
    id = "dc1",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = "Organism|A"
    ))
  )
  # `dc1` loses its scenario as a hand edit could; `dc_empty` has no curve
  # and builds as an empty DataCombined.
  dc <- .getSection(project, "dataCombined")
  dc$dc1$simulated[[1]]$scenario <- NULL
  dc$dc_empty <- list()
  .setSection(project, "dataCombined", dc)

  expect_snapshot(
    result <- createDataCombined(
      project,
      dataCombined = c("dc1", "dc_empty"),
      stopIfNotFound = FALSE
    )
  )
  expect_named(result, "dc_empty")
})

test_that("createDataCombined(stopIfNotFound = FALSE) leaves out a DataCombined whose output path is broken", {
  project <- .fakeProject(
    scenarios = list(testscenario = list(modelFile = "Aciclovir.pkml")),
    outputPaths = list(plasma = "Organism|A")
  )
  addDataCombined(
    project,
    id = "dc_plasma",
    simulated = list(list(scenario = "testscenario", path = "plasma"))
  )
  # A hand edit empties the `plasma` output path that `dc_plasma` names;
  # `dc_empty` has no curve and builds as an empty DataCombined.
  .setSection(project, "outputPaths", list(plasma = ""))
  dc <- .getSection(project, "dataCombined")
  dc$dc_empty <- list()
  .setSection(project, "dataCombined", dc)

  expect_snapshot(
    result <- createDataCombined(
      project,
      dataCombined = c("dc_plasma", "dc_empty"),
      stopIfNotFound = FALSE
    )
  )
  expect_named(result, "dc_empty")
})

test_that("createDataCombined errors when dataCombined is not a string", {
  project <- testProject()
  # The leading call-context in the validator message is context-dependent,
  # so match only the stable type-mismatch portion.
  expect_error(
    createDataCombined(project, dataCombined = 123),
    "is of type <numeric>, but expected <character>"
  )
})

test_that("createDataCombined resolves an output-path id in a simulated path", {
  project <- testProject()
  # `aciclovir_pvb` is an outputPaths id; passing it as `path` must resolve to
  # the literal model path when the DataCombined is built.
  addDataCombined(
    project,
    "dc_byid",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = "aciclovir_pvb",
      group = "g"
    ))
  )
  simulated <- runScenarios(project, scenarios = "testscenario")

  result <- createDataCombined(
    project,
    dataCombined = "dc_byid",
    scenarioResults = simulated
  )

  # The id is stored verbatim in the spec, not expanded to the literal path.
  storedPath <- project$definitions$dataCombined$dc_byid$simulated[[1]]$path
  expect_identical(storedPath, "aciclovir_pvb")
  # The built DataCombined nonetheless carries the resolved simulated data.
  df <- result$dc_byid$toDataFrame()
  expect_true("simulated" %in% df$dataType)
})

test_that("createDataCombined applies declared offsets and scale factors", {
  project <- testProject()
  path <- project$definitions$outputPaths$aciclovir_pvb
  addDataCombined(
    project,
    "dc_plain",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = path,
      group = "g"
    ))
  )
  addDataCombined(
    project,
    "dc_offset",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = path,
      group = "g",
      xOffsets = 1,
      xOffsetsUnits = "h",
      yScaleFactors = 2
    ))
  )
  simulated <- runScenarios(project, scenarios = "testscenario")

  result <- createDataCombined(
    project,
    dataCombined = c("dc_plain", "dc_offset"),
    scenarioResults = simulated
  )
  plain <- result$dc_plain$toDataFrame()
  offset <- result$dc_offset$toDataFrame()

  # 1 h x-offset shifts time by 60 (base unit minutes); yScaleFactor doubles y.
  expect_equal(min(offset$xValues), min(plain$xValues) + 60)
  expect_equal(offset$yValues, plain$yValues * 2)
})

test_that("createDataCombined(stopIfNotFound = FALSE) drops a wrong-path entry with offsets", {
  project <- testProject()
  addDataCombined(
    project,
    "dc_wrong",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = "Organism|NotAReal|Path",
      group = "g",
      xOffsets = 1,
      xOffsetsUnits = "h"
    ))
  )
  simulated <- runScenarios(project, scenarios = "testscenario")

  expect_warning(
    result <- createDataCombined(
      project,
      dataCombined = "dc_wrong",
      scenarioResults = simulated,
      stopIfNotFound = FALSE
    ),
    "has not been simulated"
  )
  expect_s3_class(result$dc_wrong, "DataCombined")
  # The skipped row must not reach the transform block.
  expect_null(result$dc_wrong$toDataFrame())
})

test_that("createDataCombined(stopIfNotFound = FALSE) leaves out a DataCombined naming a missing data set", {
  project <- testProject()
  addDataCombined(
    project,
    "dc_obs_wrong",
    observed = list(list(
      label = "obs",
      dataSet = "NotARealDataSet",
      group = "g",
      xOffsets = 1,
      xOffsetsUnits = "h"
    ))
  )
  simulated <- runScenarios(project, scenarios = "testscenario")

  # The DataCombined is left out whole: building it without the missing curve
  # would show a figure that does not match its definition.
  expect_warning(
    result <- createDataCombined(
      project,
      dataCombined = "dc_obs_wrong",
      scenarioResults = simulated,
      stopIfNotFound = FALSE
    ),
    "undefined data set 'NotARealDataSet'"
  )
  expect_length(result, 0)
})

test_that("createDataCombined reports a scenario absent from results distinctly", {
  project <- testProject()
  path <- project$definitions$outputPaths$aciclovir_pvb
  addDataCombined(
    project,
    "dc_missing_scenario",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = path,
      group = "g"
    ))
  )
  # The scenario was never run, so it is absent from scenarioResults: the error
  # must name the scenario reference, not blame the output path.
  expect_error(
    createDataCombined(
      project,
      dataCombined = "dc_missing_scenario",
      scenarioResults = list()
    ),
    "not present in"
  )
})

test_that("createDataCombined reports a failed scenario run distinctly", {
  project <- testProject()
  path <- project$definitions$outputPaths$aciclovir_pvb
  addDataCombined(
    project,
    "dc_failed",
    simulated = list(list(
      label = "sim",
      scenario = "testscenario",
      path = path,
      group = "g"
    ))
  )
  # A failed run is present in scenarioResults but carries results = NULL. The
  # key must match the scenario casing so the lookup resolves and the code
  # reaches the results = NULL failed-run branch (not the missing-scenario one).
  failedRun <- list(
    testscenario = list(
      simulation = NULL,
      results = NULL,
      outputValues = NULL,
      population = NULL
    )
  )

  expect_snapshot(
    error = TRUE,
    createDataCombined(
      project,
      dataCombined = "dc_failed",
      scenarioResults = failedRun
    )
  )
})

test_that("createDataCombined returns empty DataCombined when spec has no entries", {
  project <- .fakeProject(
    dataCombined = list(
      EmptyDC = list(name = "EmptyDC", simulated = list(), observed = list())
    )
  )

  result <- createDataCombined(project, dataCombined = "EmptyDC")

  expect_named(result, "EmptyDC")
  expect_s3_class(result$EmptyDC, "DataCombined")
  expect_null(result$EmptyDC$toDataFrame())
})

# Output-path reference matching ----

test_that(".matchOutputPathIds matches exactly, then canonically", {
  outputPaths <- list(aciclovir_pvb = "Organism|A|B")

  expect_identical(
    .matchOutputPathIds("aciclovir_pvb", outputPaths),
    "aciclovir_pvb"
  )
  # A reference resolves the way every other project reference does, so the
  # spelling need not be the canonical one.
  expect_identical(
    .matchOutputPathIds("Aciclovir_PVB", outputPaths),
    "aciclovir_pvb"
  )
  expect_identical(.matchOutputPathIds("unknown", outputPaths), character(0))
  # A value carrying the OSP separator is a model path in every case.
  expect_identical(
    .matchOutputPathIds("Organism|A|B", outputPaths),
    character(0)
  )
  expect_identical(.matchOutputPathIds(NULL, outputPaths), character(0))
  expect_identical(.matchOutputPathIds("", outputPaths), character(0))
})

test_that(".resolveOutputPathValue resolves an id and leaves a model path alone", {
  outputPaths <- list(aciclovir_pvb = "Organism|A|B")

  expect_identical(
    .resolveOutputPathValue("Aciclovir_PVB", outputPaths),
    list(path = "Organism|A|B", fromId = "aciclovir_pvb")
  )

  expect_identical(
    .resolveOutputPathValue("Organism|C|D", outputPaths),
    list(path = "Organism|C|D", fromId = NULL)
  )

  # A single-segment quantity path that names no id stays a model path.
  expect_identical(
    .resolveOutputPathValue("Lonely", outputPaths),
    list(path = "Lonely", fromId = NULL)
  )
})

test_that(".resolveOutputPathValue aborts on an ambiguous reference", {
  # Only reachable in a hand-edited tree: authoring rejects two ids that
  # canonicalize alike.
  outputPaths <- list(
    Aciclovir_PVB = "Organism|A|B",
    aciclovir_pvb = "Organism|C|D"
  )
  expect_error(
    .resolveOutputPathValue("ACICLOVIR_PVB", outputPaths),
    "matches several output path ids"
  )
})

# Default curve labels ----

test_that("a simulated entry without a label is named by its path as written", {
  project <- testProject()
  addDataCombined(
    project,
    "dc_default_label",
    simulated = list(list(scenario = "testscenario", path = "Aciclovir_PVB"))
  )
  simulated <- runScenarios(project, scenarios = "testscenario")

  result <- createDataCombined(
    project,
    dataCombined = "dc_default_label",
    scenarioResults = simulated
  )

  df <- result$dc_default_label$toDataFrame()
  # The id resolves canonically to its literal path, but the curve keeps the
  # spelling the definition used.
  expect_identical(unique(as.character(df$name)), "Aciclovir_PVB")
})

test_that("a defaulted-label curve gets its own transformations", {
  project <- testProject()
  path <- project$definitions$outputPaths$aciclovir_pvb
  addDataCombined(
    project,
    "dc_plain_default",
    simulated = list(list(scenario = "testscenario", path = path))
  )
  addDataCombined(
    project,
    "dc_offset_default",
    simulated = list(list(
      scenario = "testscenario",
      path = path,
      yScaleFactors = 2
    ))
  )
  simulated <- runScenarios(project, scenarios = "testscenario")

  result <- createDataCombined(
    project,
    dataCombined = c("dc_plain_default", "dc_offset_default"),
    scenarioResults = simulated
  )

  expect_equal(
    result$dc_offset_default$toDataFrame()$yValues,
    result$dc_plain_default$toDataFrame()$yValues * 2
  )
})

test_that("a written label wins over the path", {
  project <- testProject()
  addDataCombined(
    project,
    "dc_written_label",
    simulated = list(list(
      label = "Aciclovir simulated",
      scenario = "testscenario",
      path = "aciclovir_pvb"
    ))
  )
  simulated <- runScenarios(project, scenarios = "testscenario")

  result <- createDataCombined(
    project,
    dataCombined = "dc_written_label",
    scenarioResults = simulated
  )
  expect_identical(
    unique(as.character(result$dc_written_label$toDataFrame()$name)),
    "Aciclovir simulated"
  )
})

test_that("addDataCombined stores simulated and observed entries without a label as written", {
  project <- testProject()
  simulated <- list(list(scenario = "testscenario", path = "aciclovir_pvb"))
  observed <- list(list(dataSet = testObservedDataId))
  expect_silent(addDataCombined(
    project,
    "dc_no_label",
    simulated = simulated,
    observed = observed
  ))
  expect_identical(
    project$definitions$dataCombined$dc_no_label,
    structure(
      list(simulated = simulated, observed = observed),
      class = c("DataCombined", "list")
    )
  )
})

test_that("createDataCombined names an observed curve without a label by its data set", {
  project <- testProject()
  # The scale factor checks that the curve's transforms find it by that name.
  addDataCombined(
    project,
    "laskin_iv",
    observed = list(list(dataSet = testObservedDataId, yScaleFactors = 2))
  )
  dataSet <- loadObservedData(project)[[testObservedDataId]]

  df <- createDataCombined(project, "laskin_iv")$laskin_iv$toDataFrame()

  expect_equal(
    data.frame(name = as.character(df$name), yValues = df$yValues),
    data.frame(name = testObservedDataId, yValues = 2 * dataSet$yValues)
  )
})

test_that("addDataCombined names the DataCombined of an entry without its path", {
  project <- testProject()
  expect_snapshot(error = TRUE, {
    addDataCombined(
      project,
      "dc_no_path",
      simulated = list(
        list(scenario = "testscenario", path = "aciclovir_pvb"),
        list(scenario = "testscenario")
      )
    )
  })
  expect_false("dc_no_path" %in% names(project$definitions$dataCombined))
})

test_that("addDataCombined stops when several ids are given and leaves the project unchanged", {
  project <- testProject()
  before <- project$definitions$dataCombined
  simulated <- list(list(scenario = "testscenario", path = "aciclovir_pvb"))
  expect_snapshot(error = TRUE, {
    addDataCombined(
      project,
      c("aciclovir_pvb_iv", "aciclovir_pvb_po"),
      simulated = simulated
    )
  })
  expect_snapshot(error = TRUE, {
    addDataCombined(
      project,
      list("aciclovir_pvb_iv", "aciclovir_pvb_po"),
      simulated = simulated
    )
  })
  expect_identical(project$definitions$dataCombined, before)
})

test_that("addDataCombined stops without any entry and leaves the project unchanged", {
  project <- testProject()
  before <- project$definitions$dataCombined
  expect_snapshot(error = TRUE, {
    addDataCombined(project, "dc_empty")
  })
  expect_identical(project$definitions$dataCombined, before)
})

test_that("addDataCombined reads simulated and observed as the entries of its one DataCombined", {
  project <- testProject()
  simulated <- list(
    list(
      label = "Simulated IV",
      scenario = "TestScenario",
      path = "aciclovir_pvb"
    ),
    list(
      label = "Simulated IV, grouped",
      scenario = "testscenario",
      path = "aciclovir_pvb",
      group = "Aciclovir IV"
    )
  )
  observed <- list(
    list(label = "Laskin 1982", dataSet = testObservedDataId)
  )
  # The scenario id is stored converted, so it matches the scenario definition.
  expect_warning(
    addDataCombined(
      project,
      "aciclovir_pvb_iv",
      simulated = simulated,
      observed = observed
    ),
    '"TestScenario" -> "testscenario"',
    fixed = TRUE
  )
  expectedSimulated <- simulated
  expectedSimulated[[1]]$scenario <- "testscenario"
  expected <- structure(
    list(simulated = expectedSimulated, observed = observed),
    class = c("DataCombined", "list")
  )
  expect_identical(project$definitions$dataCombined$aciclovir_pvb_iv, expected)

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$definitions$dataCombined$aciclovir_pvb_iv, expected)
})

test_that("an entry naming its output by id names both id and path when not simulated", {
  project <- testProject()
  addOutputPath(project, "ghost_path", "Organism|NotAReal|Path")
  addDataCombined(
    project,
    "dc_ghost",
    simulated = list(list(scenario = "testscenario", path = "ghost_path"))
  )
  simulated <- runScenarios(project, scenarios = "testscenario")

  expect_error(
    createDataCombined(
      project,
      dataCombined = "dc_ghost",
      scenarioResults = simulated
    ),
    "ghost_path"
  )
})

# Unique labels within one DataCombined ----

test_that("createDataCombined aborts on a repeated label in a hand-written definition", {
  project <- .fakeProject()
  addDataCombined(
    project,
    id = "aciclovir_pk",
    simulated = list(list(
      label = "Aciclovir plasma",
      scenario = "aciclovir_iv",
      path = "Organism|PeripheralVenousBlood|Aciclovir|Plasma"
    )),
    observed = list(list(label = "Laskin 1982", dataSet = "laskin_1982"))
  )
  # Give the observed curve the simulated curve's label in the stored entry,
  # as a hand-edited definition file can: `addDataCombined()` refuses it.
  dc <- .getSection(project, "dataCombined")
  dc$aciclovir_pk$observed[[1]]$label <- "Aciclovir plasma"
  .setSection(project, "dataCombined", dc)

  expect_snapshot(
    error = TRUE,
    createDataCombined(project, dataCombined = "aciclovir_pk")
  )
})

test_that("addDataCombined aborts on duplicate labels, simulated and observed together", {
  project <- testProject()
  expect_error(
    addDataCombined(
      project,
      "dc_dupe_author",
      simulated = list(
        list(scenario = "testscenario", path = "aciclovir_pvb"),
        list(
          label = "aciclovir_pvb",
          scenario = "testscenario",
          path = "Organism|A"
        )
      )
    ),
    "curves with the label"
  )
  expect_false("dc_dupe_author" %in% names(project$definitions$dataCombined))

  expect_error(
    addDataCombined(
      project,
      "dc_dupe_mixed",
      simulated = list(list(
        label = "x",
        scenario = "testscenario",
        path = "Organism|A"
      )),
      observed = list(list(label = "x", dataSet = "d"))
    ),
    "curves with the label"
  )
})

test_that("an observed entry without a label counts by its data set name among the labels", {
  project <- testProject()
  simulated <- list(list(
    label = "Laskin 1982",
    scenario = "testscenario",
    path = "aciclovir_pvb"
  ))
  observed <- list(list(dataSet = "Laskin 1982"))

  expect_snapshot(error = TRUE, {
    addDataCombined(
      project,
      "aciclovir_laskin",
      simulated = simulated,
      observed = observed
    )
  })
  result <- .validateDataCombined(list(
    aciclovir_laskin = list(simulated = simulated, observed = observed)
  ))
  expect_identical(
    vapply(result$critical_errors, \(e) e$message, character(1)),
    "DataCombined 'aciclovir_laskin' has several curves with the same label: Laskin 1982"
  )
})

test_that("the same label may be reused in different DataCombined", {
  project <- testProject()
  addDataCombined(
    project,
    "dc_one",
    simulated = list(list(
      label = "x",
      scenario = "testscenario",
      path = "Organism|A"
    ))
  )
  expect_silent(addDataCombined(
    project,
    "dc_two",
    simulated = list(list(
      label = "x",
      scenario = "testscenario",
      path = "Organism|A"
    ))
  ))
})

test_that(".validateDataCombined reports duplicate labels as a critical error", {
  dc <- list(
    DC = list(
      simulated = list(list(scenario = "s", path = "p")),
      observed = list(list(label = "p", dataSet = "d"))
    )
  )
  result <- .validateDataCombined(dc)
  expect_true(result$hasCriticalErrors())
  # Labels differing only in case are two distinct curves.
  ok <- list(
    DC = list(
      simulated = list(list(scenario = "s", path = "p")),
      observed = list(list(label = "P", dataSet = "d"))
    )
  )
  expect_false(.validateDataCombined(ok)$hasCriticalErrors())
})

# Observed data of the requested DataCombined only ----

test_that("createDataCombined builds a DataCombined while another source cannot be read", {
  # The file of `cohort_b_export` is missing, and two sources provide a data set
  # named "Digitized plasma". The DataCombined uses neither.
  project <- .projectWithBrokenSources()
  addDataCombined(
    project,
    "laskin_iv",
    observed = list(list(label = "Laskin 1982", dataSet = testObservedDataId))
  )

  expect_no_warning(result <- createDataCombined(project, "laskin_iv"))

  df <- result$laskin_iv$toDataFrame()
  expect_identical(unique(as.character(df$name)), "Laskin 1982")
  expect_identical(unique(as.character(df$dataType)), "observed")
})

test_that("createDataCombined(stopIfNotFound = FALSE) aborts on a data set not found while a source cannot be read", {
  # The data set is probably in the source that cannot be read, so it is not
  # dropped with a warning as a data set no source provides would be.
  project <- .projectWithBrokenSources()
  addDataCombined(
    project,
    "cohort_b",
    observed = list(list(label = "Cohort B", dataSet = "Cohort B plasma"))
  )

  expect_snapshot(
    error = TRUE,
    createDataCombined(project, "cohort_b", stopIfNotFound = FALSE),
    transform = \(x) gsub("'[^']*[/\\\\]Data[/\\\\]", "'<data>/", x)
  )
})

test_that("createDataCombined aborts on a data set no source provides", {
  # Two readable sources provide a data set named "Digitized plasma", which the
  # DataCombined does not use.
  project <- testProject()
  addObservedDataSource(
    project,
    digitizedPlasmaDataSet(),
    id = "digitized_plasma_session"
  )
  .addDigitizedPkmlSource(project)
  addDataCombined(
    project,
    "cohort_b",
    observed = list(list(label = "Cohort B", dataSet = "Cohort B plasma"))
  )

  expect_snapshot(error = TRUE, createDataCombined(project, "cohort_b"))
})
