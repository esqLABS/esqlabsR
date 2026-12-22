test_that(".parseNestedDataCombined re-keys by id and drops the id field", {
  raw <- list(
    list(
      id = "DC1",
      simulated = list(list(label = "a")),
      observed = list()
    ),
    list(
      id = "DC2",
      simulated = list(),
      observed = list(list(label = "b"))
    )
  )
  parsed <- .parseNestedDataCombined(raw)
  expect_named(parsed, c("DC1", "DC2"))
  expect_named(parsed$DC1, c("simulated", "observed"))
  expect_equal(parsed$DC1$simulated[[1]]$label, "a")
  expect_equal(parsed$DC2$observed[[1]]$label, "b")
})

test_that(".parseNestedDataCombined returns empty list for NULL or empty input", {
  expect_identical(.parseNestedDataCombined(NULL), list())
  expect_identical(.parseNestedDataCombined(list()), list())
})

test_that(".parsePlotEntries re-keys by id and drops absent fields", {
  raw <- list(
    list(id = "P1", plotType = "individual", title = "T1"),
    list(id = "P2", plotType = "population")
  )
  parsed <- .parsePlotEntries(raw, "id", "Plot")
  expect_named(parsed, c("P1", "P2"))
  expect_s3_class(parsed$P1, "Plot")
  expect_equal(parsed$P1$title, "T1")
  # An absent optional field is simply absent (no NA cell).
  expect_false("title" %in% names(parsed$P2))
})

test_that(".parsePlotEntries returns an empty list for NULL or empty", {
  expect_identical(.parsePlotEntries(NULL, "id", "Plot"), list())
  expect_identical(
    .parsePlotEntries(list(), "id", "Plot"),
    list()
  )
})

test_that("addPlotGrid aborts when no plots are defined", {
  project <- testProject()
  .setSection(project, "plots", list())
  expect_snapshot(
    error = TRUE,
    addPlotGrid(project, "G1", plots = "MissingPlot")
  )
})

# Overwrite policy ----

test_that("addDataCombined aborts on an existing id, replaces it with overwrite", {
  project <- exampleProject()
  mk <- function(lbl) {
    list(list(
      label = lbl,
      scenario = "aciclovir_iv_population",
      path = project$definitions$outputPaths$aciclovir_pvb
    ))
  }
  addDataCombined(project, "dc", simulated = mk("first"))
  expect_snapshot(
    error = TRUE,
    addDataCombined(project, "dc", simulated = mk("second"))
  )
  before <- length(project$definitions$dataCombined)
  addDataCombined(project, "dc", simulated = mk("second"), overwrite = TRUE)
  expect_length(project$definitions$dataCombined, before)
  expect_identical(
    project$definitions$dataCombined$dc$simulated[[1]]$label,
    "second"
  )
})

test_that("addPlot aborts on an existing id, replaces it with overwrite", {
  project <- exampleProject()
  addDataCombined(
    project,
    "dc",
    simulated = list(list(
      label = "s",
      scenario = "aciclovir_iv_population",
      path = project$definitions$outputPaths$aciclovir_pvb
    ))
  )
  addPlot(project, "p", "dc", "population", title = "first")
  expect_snapshot(
    error = TRUE,
    addPlot(project, "p", "dc", "population", title = "second")
  )
  before <- length(project$definitions$plots)
  addPlot(project, "p", "dc", "population", title = "second", overwrite = TRUE)
  expect_length(project$definitions$plots, before)
  expect_identical(project$definitions$plots$p$title, "second")
})

test_that("addPlotGrid aborts on an existing id, replaces it with overwrite", {
  project <- exampleProject()
  addDataCombined(
    project,
    "dc",
    simulated = list(list(
      label = "s",
      scenario = "aciclovir_iv_population",
      path = project$definitions$outputPaths$aciclovir_pvb
    ))
  )
  addPlot(project, "p", "dc", "population")
  addPlotGrid(project, "g", plots = "p", title = "first")
  expect_snapshot(
    error = TRUE,
    addPlotGrid(project, "g", plots = "p", title = "second")
  )
  before <- length(project$definitions$plotGrids)
  addPlotGrid(project, "g", plots = "p", title = "second", overwrite = TRUE)
  expect_length(project$definitions$plotGrids, before)
  expect_identical(project$definitions$plotGrids$g$title, "second")
})

# Adding plots and plot grids ----

test_that("addPlot stops when several ids are given", {
  project <- exampleProject()
  before <- project$definitions$plots

  expect_snapshot(
    error = TRUE,
    addPlot(
      project,
      id = c("aciclovir_profile", "aciclovir_ovs"),
      dataCombined = "aciclovir_individual",
      plotType = "individual"
    )
  )
  expect_identical(project$definitions$plots, before)
})

test_that("addPlot stops when dataCombined or plotType is not one non-empty string", {
  project <- exampleProject()
  before <- project$definitions$plots

  expect_snapshot(error = TRUE, {
    addPlot(
      project,
      "aciclovir_profile",
      dataCombined = c("aciclovir_individual", "aciclovir_population"),
      plotType = "individual"
    )
    addPlot(
      project,
      "aciclovir_profile",
      dataCombined = list("aciclovir_individual"),
      plotType = "individual"
    )
    addPlot(
      project,
      "aciclovir_profile",
      dataCombined = "aciclovir_individual",
      plotType = c("individual", "observedVsSimulated")
    )
    addPlot(
      project,
      "aciclovir_profile",
      dataCombined = "aciclovir_individual",
      plotType = list("individual")
    )
    addPlot(
      project,
      "aciclovir_profile",
      dataCombined = NULL,
      plotType = "individual"
    )
    addPlot(
      project,
      "aciclovir_profile",
      dataCombined = NA_character_,
      plotType = "individual"
    )
    addPlot(
      project,
      "aciclovir_profile",
      dataCombined = "aciclovir_individual",
      plotType = NA
    )
  })
  expect_identical(project$definitions$plots, before)
})

test_that("addPlot stops on a plot type it does not know", {
  project <- exampleProject()
  before <- project$definitions$plots

  expect_snapshot(
    error = TRUE,
    addPlot(project, "aciclovir_profile", "aciclovir_individual", "timeProfile")
  )
  expect_identical(project$definitions$plots, before)
})

test_that("addPlot stops on a field given without a name", {
  project <- exampleProject()
  before <- project$definitions$plots

  expect_snapshot(
    error = TRUE,
    addPlot(
      project,
      "aciclovir_profile",
      "aciclovir_individual",
      "individual",
      "Aciclovir plasma"
    )
  )
  expect_identical(project$definitions$plots, before)
})

test_that("addPlot adds nothing when its DataCombined does not exist", {
  project <- exampleProject()
  before <- project$definitions$plots
  plotsDir <- file.path(project$info$projectDirPath, "definitions", "plots")
  filesBefore <- list.files(plotsDir)

  expect_snapshot(
    error = TRUE,
    addPlot(
      project,
      id = "aciclovir_profile",
      dataCombined = "aciclovir_renal",
      plotType = "individual"
    )
  )
  expect_identical(project$definitions$plots, before)
  expect_setequal(list.files(plotsDir), filesBefore)
})

test_that("addPlot rejects unknown fields and invalid values, writing nothing", {
  project <- exampleProject()
  addDataCombined(
    project,
    "dc_ok",
    simulated = list(list(
      label = "s",
      scenario = "aciclovir_iv",
      path = project$definitions$outputPaths$aciclovir_pvb
    ))
  )
  before <- names(project$definitions$plots)

  # `lineColour` is a misspelled field, `"lin"` the 5.x scale spelling, and
  # `"reddish"` no color; all are rejected before anything is added.
  expect_snapshot(
    error = TRUE,
    addPlot(
      project,
      id = "p_style",
      dataCombined = "dc_ok",
      plotType = "individual",
      lineColour = "red",
      linesColor = "reddish",
      yAxisScale = "lin"
    )
  )
  expect_identical(names(project$definitions$plots), before)
})

test_that("addPlot stores the supported fields as given", {
  project <- exampleProject()
  addDataCombined(
    project,
    "dc_ok",
    simulated = list(list(
      label = "s",
      scenario = "aciclovir_iv",
      path = project$definitions$outputPaths$aciclovir_pvb
    ))
  )

  addPlot(
    project,
    "p_ovs",
    "dc_ok",
    "observedVsSimulated",
    xAxisScale = "linear",
    yAxisScale = "linear",
    foldDistance = c(1.5, 2),
    lloqOnBothAxes = FALSE
  )

  expect_equal(
    unclass(project$definitions$plots$p_ovs),
    list(
      id = "p_ovs",
      dataCombined = "dc_ok",
      plotType = "observedVsSimulated",
      xAxisScale = "linear",
      yAxisScale = "linear",
      foldDistance = "1.5, 2",
      lloqOnBothAxes = FALSE
    )
  )
})

test_that("addPlot stores named and list values as the plain values a reload gives", {
  project <- exampleProject()

  addPlot(
    project,
    c(plot = "aciclovir_population_range"),
    dataCombined = c(dc = "aciclovir_individual"),
    plotType = c(type = "population"),
    title = c(main = "Aciclovir IV"),
    quantiles = list(0.05, 0.5, 0.95)
  )

  expected <- list(
    id = "aciclovir_population_range",
    dataCombined = "aciclovir_individual",
    plotType = "population",
    title = "Aciclovir IV",
    quantiles = "0.05, 0.5, 0.95"
  )
  expect_identical(
    unclass(project$definitions$plots$aciclovir_population_range),
    expected
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    unclass(reloaded$definitions$plots$aciclovir_population_range),
    expected
  )
})

test_that("addPlot keeps the first value of a field given twice", {
  project <- exampleProject()

  addPlot(
    project,
    "aciclovir_profile",
    "aciclovir_individual",
    "individual",
    title = "Aciclovir IV",
    title = "Aciclovir oral"
  )

  expected <- list(
    id = "aciclovir_profile",
    dataCombined = "aciclovir_individual",
    plotType = "individual",
    title = "Aciclovir IV"
  )
  expect_identical(
    unclass(project$definitions$plots$aciclovir_profile),
    expected
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    unclass(reloaded$definitions$plots$aciclovir_profile),
    expected
  )
})

test_that("addPlot keeps the first of two overwrite values", {
  project <- exampleProject()

  # The example project has plot "p1"; the first `overwrite` lets it be
  # replaced.
  addPlot(
    project,
    "p1",
    "aciclovir_individual",
    "population",
    overwrite = TRUE,
    overwrite = FALSE
  )

  expect_identical(
    unclass(project$definitions$plots$p1),
    list(
      id = "p1",
      dataCombined = "aciclovir_individual",
      plotType = "population"
    )
  )
})

test_that(".validatePlots reports field problems as critical errors", {
  dataCombined <- list(
    DC1 = list(
      simulated = list(list(label = "L1", scenario = "S1", path = "P"))
    )
  )
  plot <- function(id, plotType, ...) {
    list(id = id, dataCombined = "DC1", plotType = plotType, ...)
  }
  plotConfig <- list(
    p_unknown = plot("p_unknown", "individual", lineColour = "red"),
    p_lin = plot("p_lin", "individual", xAxisScale = "lin"),
    p_values = plot(
      "p_values",
      "individual",
      linesColor = "#4ABDCB, reddish",
      titleFontFace = "heavy",
      linesAlpha = 2,
      xAxisLimits = "0, 12, 24"
    ),
    p_ovs = plot(
      "p_ovs",
      "observedVsSimulated",
      xAxisScale = "log",
      yAxisScale = "linear"
    ),
    p_lloq = plot("p_lloq", "individual", lloqDirection = "vertical"),
    p_lloq_ovs = plot(
      "p_lloq_ovs",
      "observedVsSimulated",
      lloqDirection = "both",
      lloqOnBothAxes = FALSE
    ),
    p_ticks = plot(
      "p_ticks",
      "individual",
      xAxisTicks = "0, 12",
      xAxisTicksLabels = "start, middle, end"
    )
  )

  result <- .validatePlots(dataCombined, plotConfig, list())

  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_snapshot(cat(msgs, sep = "\n"))
})

test_that(".validatePlots names the plots missing a required field", {
  dataCombined <- list(
    aciclovir_iv = list(
      simulated = list(list(
        label = "Aciclovir IV",
        scenario = "aciclovir_iv",
        path = "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
      ))
    )
  )
  plotConfig <- list(
    pk_iv = list(id = "pk_iv", plotType = "individual"),
    pk_oral = list(id = "pk_oral", plotType = "individual"),
    pk_po = list(id = "pk_po", dataCombined = "aciclovir_iv"),
    # A hand-edited file filed under a key whose record lost its `id`.
    pk_iv_log = list(dataCombined = "aciclovir_iv", plotType = "individual")
  )

  result <- .validatePlots(dataCombined, plotConfig, list())

  msgs <- vapply(result$critical_errors, \(e) e$message, character(1))
  expect_snapshot(cat(msgs, sep = "\n"))
})

test_that("validateProject() reports a plot grid file that names no plots", {
  # `[]` and `null` in the grid file.
  project <- exampleProjectWithGridFiles(list(
    empty_list = list(),
    null_plots = NULL
  ))

  results <- validateProject(project)

  msgs <- vapply(results$plots$critical_errors, \(e) e$message, character(1))
  expect_snapshot(cat(msgs, sep = "\n"))
})

test_that("validateProject() reports unknown and invalid fields in a plot grid file", {
  project <- exampleProject()
  gridsDir <- file.path(
    project$info$projectDirPath,
    "definitions",
    "plot-grids"
  )
  # Grid files as a modeler may write them by hand: a misspelled field, the
  # `plotList` of `PlotGridConfiguration`, and values outside their rule.
  grids <- list(
    misspelled = list(id = "misspelled", plots = list("p1"), nColumn = 2),
    plot_list = list(id = "plot_list", plots = list("p1"), plotList = "p1"),
    bad_values = list(
      id = "bad_values",
      plots = list("p1"),
      nColumns = 0,
      widths = list(2, "wide"),
      guides = "colect"
    ),
    # An infinite number of columns, as the text "Inf" in a hand-written file.
    infinite = list(id = "infinite", plots = list("p1"), nColumns = "Inf"),
    valid = list(
      id = "valid",
      plots = list("p1"),
      caption = "Aciclovir IV, 250 mg",
      nColumns = 1,
      widths = list(2, 1),
      byRow = TRUE
    )
  )
  for (id in names(grids)) {
    jsonlite::write_json(
      grids[[id]],
      file.path(gridsDir, paste0(id, ".json")),
      auto_unbox = TRUE,
      pretty = TRUE
    )
  }
  project <- loadProject(project$info$projectFilePath)

  results <- validateProject(project)

  errors <- results$plots$critical_errors
  expect_snapshot(cat(
    vapply(
      errors,
      \(e) paste0(e$category, ": ", e$message),
      character(1)
    ),
    sep = "\n"
  ))
})

test_that("validateProject() reports an unknown plot grid field in an inline Project.json", {
  project <- exampleProject()
  grids <- .getSection(project, "plotGrids")
  grids$individual_diagnostics$nColumn <- 2
  grids$individual_diagnostics$guides <- "colect"
  .setSection(project, "plotGrids", grids)
  # One Project.json that holds every section, with no definitions folder.
  project <- .reloadThroughInlineFile(project)
  expect_false(dir.exists(
    file.path(project$info$projectDirPath, "definitions", "plot-grids")
  ))

  results <- validateProject(project)

  expect_snapshot(cat(
    vapply(results$plots$critical_errors, \(e) e$message, character(1)),
    sep = "\n"
  ))
})

test_that(".validatePlots accepts the 5.x plot settings", {
  dataCombined <- list(
    DC1 = list(
      simulated = list(list(label = "L1", scenario = "S1", path = "P"))
    )
  )
  plotConfig <- list(
    p_ind = list(
      id = "p_ind",
      dataCombined = "DC1",
      plotType = "individual",
      title = "Aciclovir, IV",
      titleColor = "navy",
      titleMargin = "20, 2, 10, 2",
      legendPosition = "insideTopRight",
      linesColor = "#4ABDCB, red",
      linesLinetype = "solid, 2",
      xAxisTicks = "0, 12, 24",
      xAxisTicksLabels = "start, middle, end",
      yAxisTicksLabels = "log",
      xGridLinetype = "dotted",
      lloqDirection = "horizontal"
    ),
    p_ovs = list(
      id = "p_ovs",
      dataCombined = "DC1",
      plotType = "observedVsSimulated",
      pointsColor = "red",
      lloqDirection = "vertical",
      lloqOnBothAxes = FALSE,
      foldLinesLegend = TRUE
    )
  )

  result <- .validatePlots(dataCombined, plotConfig, list())

  expect_length(result$critical_errors, 0)
  expect_length(result$warnings, 0)
})

test_that(".validatePlots warns about plot fields that have no effect", {
  dataCombined <- list(
    DC1 = list(
      simulated = list(list(label = "L1", scenario = "S1", path = "P"))
    )
  )
  plotConfig <- list(
    p_rvs = list(
      id = "p_rvs",
      dataCombined = "DC1",
      plotType = "residualsVsSimulated",
      xUnit = "h",
      ribbonsAlpha = 0.3
    ),
    p_ind = list(
      id = "p_ind",
      dataCombined = "DC1",
      plotType = "individual",
      pointsColor = "red",
      titleColor = "navy",
      watermark = "DRAFT",
      watermarkSize = 20,
      displayLLOQ = FALSE
    ),
    p_ovs = list(
      id = "p_ovs",
      dataCombined = "DC1",
      plotType = "observedVsSimulated",
      linesLinetype = "dotted",
      foldLinesLegendDiagonal = TRUE
    )
  )

  result <- .validatePlots(dataCombined, plotConfig, list())

  expect_length(result$critical_errors, 0)
  msgs <- vapply(result$warnings, \(w) w$message, character(1))
  expect_snapshot(cat(msgs, sep = "\n"))
})

test_that("the plot fields are the 5.x configuration fields plus the Plot-only fields", {
  # The fields of `DefaultPlotConfiguration` in OSPSuite-R v13.0.1
  # (`R/default-plot-configuration.R`), the plot settings of esqlabsR 5.x.
  configurationFields <- c(
    "xUnit",
    "yUnit",
    "title",
    "titleColor",
    "titleSize",
    "titleFontFace",
    "titleFontFamily",
    "titleAngle",
    "titleAlign",
    "titleMargin",
    "subtitle",
    "subtitleColor",
    "subtitleSize",
    "subtitleFontFace",
    "subtitleFontFamily",
    "subtitleAngle",
    "subtitleAlign",
    "subtitleMargin",
    "caption",
    "captionColor",
    "captionSize",
    "captionFontFace",
    "captionFontFamily",
    "captionAngle",
    "captionAlign",
    "captionMargin",
    "xLabel",
    "xLabelColor",
    "xLabelSize",
    "xLabelFontFace",
    "xLabelFontFamily",
    "xLabelAngle",
    "xLabelAlign",
    "xLabelMargin",
    "yLabel",
    "yLabelColor",
    "yLabelSize",
    "yLabelFontFace",
    "yLabelFontFamily",
    "yLabelAngle",
    "yLabelAlign",
    "yLabelMargin",
    "legendPosition",
    "legendTitle",
    "legendTitleSize",
    "legendTitleColor",
    "legendTitleFontFamily",
    "legendTitleFontFace",
    "legendTitleAngle",
    "legendTitleAlign",
    "legendTitleMargin",
    "legendBackgroundColor",
    "legendBackgroundAlpha",
    "legendBorderColor",
    "legendBorderType",
    "legendBorderSize",
    "legendKeysSize",
    "legendKeysColor",
    "legendKeysFontFamily",
    "legendKeysFontFace",
    "legendKeysAngle",
    "legendKeysAlign",
    "legendKeysMargin",
    "xAxisLimits",
    "xValuesLimits",
    "xAxisScale",
    "xAxisTicks",
    "xAxisTicksLabels",
    "xAxisLabelTicksSize",
    "xAxisLabelTicksColor",
    "xAxisLabelTicksFontFamily",
    "xAxisLabelTicksFontFace",
    "xAxisLabelTicksAngle",
    "xAxisLabelTicksAlign",
    "xAxisLabelTicksMargin",
    "yAxisLimits",
    "yValuesLimits",
    "yAxisScale",
    "yAxisTicks",
    "yAxisTicksLabels",
    "yAxisLabelTicksSize",
    "yAxisLabelTicksColor",
    "yAxisLabelTicksFontFamily",
    "yAxisLabelTicksFontFace",
    "yAxisLabelTicksAngle",
    "yAxisLabelTicksAlign",
    "yAxisLabelTicksMargin",
    "watermark",
    "watermarkSize",
    "watermarkColor",
    "watermarkFontFamily",
    "watermarkFontFace",
    "watermarkAngle",
    "watermarkAlign",
    "watermarkMargin",
    "plotBackgroundFill",
    "plotBackgroundColor",
    "plotBackgroundSize",
    "plotBackgroundLinetype",
    "plotPanelBackgroundFill",
    "plotPanelBackgroundColor",
    "plotPanelBackgroundSize",
    "plotPanelBackgroundLinetype",
    "xAxisColor",
    "xAxisSize",
    "xAxisLinetype",
    "xAxisExpand",
    "yAxisColor",
    "yAxisSize",
    "yAxisLinetype",
    "yAxisExpand",
    "xGridColor",
    "xGridSize",
    "xGridLinetype",
    "yGridColor",
    "yGridSize",
    "yGridLinetype",
    "linesColor",
    "linesSize",
    "linesLinetype",
    "linesAlpha",
    "pointsColor",
    "pointsShape",
    "pointsSize",
    "pointsAlpha",
    "ribbonsFill",
    "ribbonsSize",
    "ribbonsLinetype",
    "ribbonsAlpha",
    "errorbarsSize",
    "errorbarsCapSize",
    "errorbarsLinetype",
    "errorbarsAlpha",
    "displayLLOQ",
    "lloqDirection",
    "foldLinesLegend",
    "foldLinesLegendDiagonal"
  )
  plotOnlyFields <- c(
    "aggregation",
    "quantiles",
    "nsd",
    "foldDistance",
    "lloqOnBothAxes"
  )

  expect_setequal(
    names(.plotFields),
    c(configurationFields, plotOnlyFields)
  )
})

test_that("addPlot keeps a comma inside one value of a multi-value field", {
  project <- exampleProject()
  addDataCombined(
    project,
    "dc_ok",
    simulated = list(list(
      label = "s",
      scenario = "aciclovir_iv",
      path = project$definitions$outputPaths$aciclovir_pvb
    ))
  )

  addPlot(
    project,
    "p_labels",
    "dc_ok",
    "individual",
    xAxisTicks = c(0, 12, 24),
    xAxisTicksLabels = c("start", "12 h, dose 2", "end")
  )

  stored <- project$definitions$plots$p_labels$xAxisTicksLabels
  expect_identical(
    .parsePlotFieldValue(stored, .plotFields$xAxisTicksLabels),
    c("start", "12 h, dose 2", "end")
  )
})

test_that(".namedDotsAsFields stores a list value as the values it holds", {
  expect_identical(
    .namedDotsAsFields(
      title = list("Aciclovir IV"),
      quantiles = list(0.05, 0.5, 0.95),
      xAxisTicksLabels = list("start", "12 h, dose 2")
    ),
    list(
      title = "Aciclovir IV",
      quantiles = "0.05, 0.5, 0.95",
      xAxisTicksLabels = "start, \"12 h, dose 2\""
    )
  )
  # A list holding no value is an absent field, like `NULL`.
  expect_identical(
    .namedDotsAsFields(title = list(NULL), subtitle = "Plasma"),
    list(subtitle = "Plasma")
  )
})

test_that("addPlotGrid accepts a list of plot ids", {
  project <- exampleProject()
  addDataCombined(
    project,
    "dc_s",
    simulated = list(list(
      label = "s",
      scenario = "aciclovir_iv",
      path = project$definitions$outputPaths$aciclovir_pvb
    ))
  )
  addPlot(project, "sp1", "dc_s", "individual")
  addPlot(project, "sp2", "dc_s", "individual")

  addPlotGrid(project, "single_grid", plots = list("sp1", "sp2"))

  expect_identical(
    project$definitions$plotGrids$single_grid$plots,
    c("sp1", "sp2")
  )
})

test_that("addPlotGrid canonicalizes a comma out of a plot id and still resolves it", {
  project <- exampleProject()
  addDataCombined(
    project,
    "dc_c",
    simulated = list(list(
      label = "s",
      scenario = "aciclovir_iv",
      path = project$definitions$outputPaths$aciclovir_pvb
    ))
  )
  # A comma is canonicalized to `_` (#1158): the plot's id and the grid's
  # membership reference are canonicalized identically, so the grid still
  # resolves to the plot after both drop the comma.
  suppressWarnings(addPlot(project, "p,evil", "dc_c", "individual"))
  suppressWarnings(addPlotGrid(project, "comma_grid", plots = c("p,evil")))
  expect_true("p_evil" %in% names(project$definitions$plots))

  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(reloaded$definitions$plotGrids$comma_grid$plots, "p_evil")
})

test_that("addPlotGrid stops when several ids are given", {
  project <- exampleProject()
  before <- project$definitions$plotGrids
  expect_snapshot(
    error = TRUE,
    addPlotGrid(project, c("iv_overview", "po_overview"), plots = "p1")
  )
  expect_identical(project$definitions$plotGrids, before)
})

test_that("addPlotGrid stores list-valued and named values as the grid's plain values", {
  # A definition file's JSON array is read as a list, and a value picked from a
  # named vector keeps its name; the grid stores the plain values either way,
  # the same values a reload of its file gives back.
  project <- exampleProject()
  addPlotGrid(
    project,
    c(grid = "aciclovir_overview"),
    plots = list(first = "p1"),
    title = list("Aciclovir overview"),
    subtitle = c(compartment = "Plasma, venous blood")
  )

  expected <- structure(
    list(
      id = "aciclovir_overview",
      plots = "p1",
      title = "Aciclovir overview",
      subtitle = "Plasma, venous blood"
    ),
    class = c("PlotGrid", "list")
  )
  expect_identical(
    project$definitions$plotGrids[["aciclovir_overview"]],
    expected
  )
  # `project$asList` lists the plot ids like the file does, also for one plot.
  asListGrids <- project$asList$plotGrids
  gridIds <- vapply(asListGrids, \(g) g$id, character(1))
  expect_identical(
    asListGrids[[which(gridIds == "aciclovir_overview")]]$plots,
    list("p1")
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$plotGrids[["aciclovir_overview"]],
    expected
  )
})

test_that("addPlotGrid stops on a field without a name and adds nothing", {
  project <- exampleProject()
  before <- project$definitions$plotGrids
  expect_snapshot(
    error = TRUE,
    addPlotGrid(project, "aciclovir_overview", plots = "p1", "Aciclovir")
  )
  expect_identical(project$definitions$plotGrids, before)
})

test_that("addPlotGrid keeps the first value of a field given twice", {
  project <- exampleProject()
  addPlotGrid(
    project,
    "aciclovir_overview",
    plots = "p1",
    title = "Aciclovir IV",
    title = "Aciclovir PO"
  )
  expected <- structure(
    list(id = "aciclovir_overview", plots = "p1", title = "Aciclovir IV"),
    class = c("PlotGrid", "list")
  )
  expect_identical(
    project$definitions$plotGrids[["aciclovir_overview"]],
    expected
  )
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_identical(
    reloaded$definitions$plotGrids[["aciclovir_overview"]],
    expected
  )
})

test_that("addPlotGrid stops on an unknown plot id given in a list and adds nothing", {
  project <- exampleProject()
  before <- project$definitions$plotGrids
  expect_snapshot(
    error = TRUE,
    addPlotGrid(project, "aciclovir_overview", plots = list("p1", "p_oral"))
  )
  expect_identical(project$definitions$plotGrids, before)
})

test_that("addPlotGrid stops on an empty list of plot ids and adds nothing", {
  project <- exampleProject()
  before <- project$definitions$plotGrids
  expect_snapshot(
    error = TRUE,
    addPlotGrid(project, "aciclovir_overview", plots = list())
  )
  expect_identical(project$definitions$plotGrids, before)
})

test_that("the plot grid fields are the fields of PlotGridConfiguration except plotList", {
  expect_identical(
    names(.plotGridFields),
    setdiff(names(PlotGridConfiguration$public_fields), "plotList")
  )
})

test_that("the Grid fields table of the reference vignette lists every plot grid field", {
  vignettePath <- testthat::test_path(
    "../../vignettes/reference-definition-fields.Rmd"
  )
  # The vignettes are not installed, so the test runs from the source tree.
  skip_if_not(file.exists(vignettePath))
  lines <- readLines(vignettePath, encoding = "UTF-8")
  # The section runs from its heading to the next heading.
  start <- which(lines == "### Grid fields")
  end <- start + which(grepl("^#", lines[-seq_len(start)]))[[1]] - 1L
  tableRows <- grep("^\\| `", lines[start:end], value = TRUE)
  firstColumn <- vapply(
    strsplit(tableRows, " | ", fixed = TRUE),
    function(cells) sub("^\\| ", "", cells[[1]]),
    character(1)
  )
  names <- unlist(regmatches(firstColumn, gregexpr("`[^`]+`", firstColumn)))
  names <- gsub("`", "", names)
  # `<text>Color` stands for `titleColor`, `subtitleColor`, and `captionColor`.
  placeholder <- grepl("<text>", names, fixed = TRUE)
  expanded <- unlist(lapply(names[placeholder], function(name) {
    vapply(
      c("title", "subtitle", "caption"),
      function(text) sub("<text>", text, name, fixed = TRUE),
      character(1),
      USE.NAMES = FALSE
    )
  }))
  documented <- unique(c(names[!placeholder], expanded))

  expect_setequal(documented, names(.plotGridFields))
})

test_that("addPlotGrid stops on an unknown field, lists the grid fields, and adds nothing", {
  project <- exampleProject()
  before <- project$definitions$plotGrids
  # `nColumn` is a misspelled `nColumns`.
  expect_snapshot(
    error = TRUE,
    addPlotGrid(project, "aciclovir_overview", plots = "p1", nColumn = 2)
  )
  expect_identical(project$definitions$plotGrids, before)
})

test_that("addPlotGrid stops on plotList and adds nothing", {
  project <- exampleProject()
  before <- project$definitions$plotGrids
  expect_snapshot(
    error = TRUE,
    addPlotGrid(project, "aciclovir_overview", plots = "p1", plotList = "p1")
  )
  expect_identical(project$definitions$plotGrids, before)
})

test_that("addPlotGrid stops on grid field values outside their rule and adds nothing", {
  project <- exampleProject()
  before <- project$definitions$plotGrids
  expect_snapshot(
    error = TRUE,
    addPlotGrid(
      project,
      "aciclovir_overview",
      plots = "p1",
      nColumns = "two",
      nRows = 2.5,
      byRow = "rowwise",
      widths = c(2, -1),
      guides = "colect",
      tagPosition = "upper left",
      tagLevels = "x",
      titleMargin = c(20, 2),
      captionColor = "reddish"
    )
  )
  expect_identical(project$definitions$plotGrids, before)
})

test_that("addPlotGrid takes a single NA as an unset field, and refuses an NA among several values", {
  project <- exampleProject()
  # A single NA, as an empty Excel cell gives, is accepted and leaves the
  # field unset when the grid is drawn.
  addPlotGrid(
    project,
    "aciclovir_overview",
    plots = "p1",
    widths = NA,
    byRow = NA
  )
  grid <- project$definitions$plotGrids[["aciclovir_overview"]]
  config <- .plotGridConfigurationForEntry(
    grid,
    createEsqlabsPlotGridConfiguration()
  )
  expect_identical(
    list(
      stored = unclass(grid)[c("widths", "byRow")],
      drawn = list(widths = config$widths, byRow = config$byRow)
    ),
    list(
      stored = list(widths = NA, byRow = NA),
      drawn = list(widths = NULL, byRow = NULL)
    )
  )

  # An NA among several values breaks the rule of the field.
  before <- project$definitions$plotGrids
  expect_snapshot(
    error = TRUE,
    addPlotGrid(project, "aciclovir_widths", plots = "p1", widths = c(2, NA))
  )
  expect_identical(project$definitions$plotGrids, before)
})

test_that("addPlotGrid stores grid fields as given, a vector as one comma-separated value", {
  project <- exampleProject()
  addPlotGrid(
    project,
    "aciclovir_overview",
    plots = "p1",
    caption = "Aciclovir IV, 250 mg",
    nColumns = 2,
    byRow = FALSE,
    widths = c(2, 1),
    tagLevels = "A"
  )
  expect_identical(
    project$definitions$plotGrids[["aciclovir_overview"]],
    structure(
      list(
        id = "aciclovir_overview",
        plots = "p1",
        caption = "Aciclovir IV, 250 mg",
        nColumns = 2,
        byRow = FALSE,
        widths = "2, 1",
        tagLevels = "A"
      ),
      class = c("PlotGrid", "list")
    )
  )
})

# Validation ----

test_that(".validatePlots names the closest existing id for a dangling reference", {
  result <- .validatePlots(
    dataCombined = list(aciclovir_pvb = list()),
    plotConfig = list(
      p1 = list(
        id = "p1",
        dataCombined = "aciclovir_pbv",
        plotType = "individual"
      )
    ),
    plotGrids = list(grid = list(id = "grid", plots = "p2"))
  )

  expect_snapshot(cat(
    vapply(result$critical_errors, function(e) e$message, character(1)),
    sep = "\n"
  ))
})

test_that(".validatePlots reports an undefined reference once per plot and plot grid, owned by it", {
  # `p_po` draws from one defined and two undefined DataCombined; `po_grid`
  # names one defined and two undefined plots.
  result <- .validatePlots(
    dataCombined = list(dc_iv_plasma = list(), dc_po_plasma = list()),
    plotConfig = list(
      p_iv = list(
        id = "p_iv",
        dataCombined = "dc_iv_urine",
        plotType = "individual"
      ),
      p_po = list(
        id = "p_po",
        dataCombined = list("dc_po_plasma", "dc_po_bile", "dc_po_feces"),
        plotType = "individual"
      )
    ),
    plotGrids = list(
      iv_grid = list(id = "iv_grid", plots = c("p_iv", "p_iv_liver")),
      po_grid = list(
        id = "po_grid",
        plots = c("p_po", "p_po_bile", "p_po_feces")
      )
    )
  )

  expect_snapshot(lapply(result$critical_errors, function(e) {
    list(message = e$message, definitions = e$definitions)
  }))
})

test_that(".validatePlots reports an empty reference, which the missing-field loop lets through", {
  # `""` is not `NULL`, so the required-field loop accepts it. It must still be
  # reported here: the section check `createPlots()` runs is the only thing
  # that stops it.
  result <- .validatePlots(
    dataCombined = list(aciclovir_pvb = list()),
    plotConfig = list(
      p1 = list(id = "p1", dataCombined = "", plotType = "individual")
    ),
    plotGrids = list()
  )

  messages <- vapply(
    result$critical_errors,
    function(e) e$message,
    character(1)
  )
  expect_true(any(grepl(
    "draws from a DataCombined the project does not define",
    messages
  )))
})

test_that("removePlot removes a vector of ids in one pass and warns on misses", {
  project <- exampleProject()
  addDataCombined(
    project,
    "dc_r",
    simulated = list(list(
      label = "s",
      scenario = "aciclovir_iv",
      path = project$definitions$outputPaths$aciclovir_pvb
    ))
  )
  addPlot(project, "rp1", "dc_r", "individual")
  addPlot(project, "rp2", "dc_r", "individual")

  suppressWarnings(removePlot(project, c("rp1", "rp2", "ghost")))
  saveProject(project)
  reloaded <- loadProject(project$info$projectFilePath)
  expect_false(any(
    c("rp1", "rp2") %in% names(reloaded$definitions$plots)
  ))
})

test_that("removePlot warns when a plot grid still lists the removed plot", {
  project <- exampleProject()
  # The example grid "individual_diagnostics" lists plot p1.
  expect_snapshot(removePlot(project, "p1"))
  expect_false("p1" %in% names(project$definitions$plots))
})

test_that("removePlot warning counts plots and plot grids separately", {
  project <- exampleProject()
  addPlotGrid(project, "p1_again", plots = "p1")
  # One plot listed in two grids: "individual_diagnostics" and "p1_again".
  expect_snapshot(removePlot(project, "p1"))

  project <- exampleProject()
  addPlot(project, "p2", "aciclovir_individual", "individual")
  addPlot(project, "p3", "aciclovir_individual", "individual")
  addPlot(project, "p4", "aciclovir_individual", "individual")
  addPlotGrid(project, "pair", plots = c("p2", "p3"))
  # Two plots listed in one grid. p4 is in no grid, so the warning leaves it
  # out.
  expect_snapshot(removePlot(project, c("p2", "p3", "p4")))
  expect_false(any(
    c("p2", "p3", "p4") %in% names(project$definitions$plots)
  ))
})

# removeDataCombined ----

test_that("removeDataCombined drops the entry and deletes its definition file", {
  project <- exampleProject()
  dcFile <- file.path(
    project$info$projectDirPath,
    "definitions",
    "data-combined",
    "aciclovir_individual.json"
  )
  # The example defines the "aciclovir_individual" dataCombined.
  expect_true(
    "aciclovir_individual" %in% names(project$definitions$dataCombined)
  )
  expect_true(file.exists(dcFile))

  # It is still referenced by plot p1, so removal warns about the dangling
  # reference but removes the dataCombined record itself.
  suppressWarnings(removeDataCombined(project, "aciclovir_individual"))
  expect_false(
    "aciclovir_individual" %in% names(project$definitions$dataCombined)
  )

  # The data-combined kind is one-file-per-entry: on save, removing the entry
  # deletes its file (the plotConfiguration row that referenced it is left
  # intact, that is the dangling reference the warning named) and it is gone from
  # a fresh reload.
  saveProject(project)
  expect_false(file.exists(dcFile))
  reloaded <- loadProject(project$info$projectFilePath)
  expect_false(
    "aciclovir_individual" %in% names(reloaded$definitions$dataCombined)
  )
  # The referencing plot survives (lazy referential), so reload still has p1.
  expect_true("p1" %in% names(reloaded$definitions$plots))
})

test_that("removeDataCombined warns and is a no-op on an unknown id", {
  project <- exampleProject()
  before <- project$definitions$dataCombined
  expect_warning(removeDataCombined(project, "ghost"), "not found")
  expect_identical(project$definitions$dataCombined, before)
})

# Print methods ----

test_that("print.Plot renders a single plot configuration", {
  project <- exampleProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$plots[["p1"]]))
})

test_that("print.PlotGrid renders a single plot grid", {
  project <- exampleProject()
  addPlot(project, "p2", "aciclovir_individual", "individual")
  addPlotGrid(project, "pair", plots = c("p1", "p2"), title = "Aciclovir")
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$plotGrids[["pair"]]))
})

test_that("print.DataCombined renders simulated and observed counts", {
  project <- exampleProject()
  withr::local_options(cli.unicode = FALSE)
  local_reproducible_output()
  expect_snapshot(print(project$definitions$dataCombined[[
    "aciclovir_individual"
  ]]))
})

test_that("classed plot definitions still behave as lists", {
  project <- exampleProject()
  plot <- project$definitions$plots[["p1"]]
  grid <- project$definitions$plotGrids[["individual_diagnostics"]]
  dc <- project$definitions$dataCombined[["aciclovir_individual"]]
  expect_type(plot, "list")
  expect_identical(plot[["id"]], "p1")
  expect_type(grid, "list")
  expect_identical(grid[["id"]], "individual_diagnostics")
  expect_type(dc, "list")
  expect_true(all(c("simulated", "observed") %in% names(dc)))
})

# A field has one name: the one the authoring argument takes, the definition
# file stores, and the record read from `project$definitions` carries.
test_that("a DataCombined record and file use the addDataCombined() argument names", {
  project <- exampleProject()
  addDataCombined(
    project,
    "aciclovir_urine",
    simulated = list(list(
      label = "Urine",
      scenario = "aciclovir_iv",
      path = "aciclovir_pvb"
    )),
    observed = list(list(label = "Observed", dataSet = "Laskin 1982"))
  )
  arguments <- setdiff(
    names(formals(addDataCombined)),
    c("project", "id", "overwrite")
  )

  expect_setequal(
    names(project$definitions$dataCombined[["aciclovir_urine"]]),
    arguments
  )
  saveProject(project)
  file <- file.path(
    project$info$projectDirPath,
    "definitions",
    "data-combined",
    "aciclovir_urine.json"
  )
  expect_setequal(names(jsonlite::read_json(file)), c("id", arguments))
})

test_that("a plot record and file use the addPlot() argument names", {
  project <- exampleProject()
  addPlot(
    project,
    "p2",
    dataCombined = "aciclovir_individual",
    plotType = "individual",
    title = "Aciclovir plasma"
  )
  fields <- c("id", "dataCombined", "plotType", "title")

  expect_setequal(names(project$definitions$plots[["p2"]]), fields)
  saveProject(project)
  file <- file.path(
    project$info$projectDirPath,
    "definitions",
    "plots",
    "p2.json"
  )
  expect_setequal(names(jsonlite::read_json(file)), fields)
})

test_that("a plot grid record and file use the addPlotGrid() argument names", {
  project <- exampleProject()
  # A name on a plot id is not kept: the file lists the ids.
  addPlotGrid(project, "overview", plots = c(first = "p1"), title = "Overview")
  fields <- c("id", "plots", "title")

  expect_setequal(names(project$definitions$plotGrids[["overview"]]), fields)
  expect_identical(project$definitions$plotGrids[["overview"]]$plots, "p1")
  saveProject(project)
  file <- file.path(
    project$info$projectDirPath,
    "definitions",
    "plot-grids",
    "overview.json"
  )
  expect_setequal(names(jsonlite::read_json(file)), fields)
  expect_identical(jsonlite::read_json(file)$plots, list("p1"))
})
