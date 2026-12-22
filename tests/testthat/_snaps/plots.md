# addPlotGrid aborts when no plots are defined

    Code
      addPlotGrid(project, "G1", plots = "MissingPlot")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "G1" -> "g1"
      Error in `addPlotGrid()`:
      ! no plots are defined; add plots before creating a plot grid.
      i use `addPlot()` to add plots referenced by `plots`.

# addDataCombined aborts on an existing id, replaces it with overwrite

    Code
      addDataCombined(project, "dc", simulated = mk("second"))
    Condition
      Error in `addDataCombined()`:
      ! DataCombined "dc" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addPlot aborts on an existing id, replaces it with overwrite

    Code
      addPlot(project, "p", "dc", "population", title = "second")
    Condition
      Error in `addPlot()`:
      ! plot "p" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addPlotGrid aborts on an existing id, replaces it with overwrite

    Code
      addPlotGrid(project, "g", plots = "p", title = "second")
    Condition
      Error in `addPlotGrid()`:
      ! plot grid "g" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addPlot stops when several ids are given

    Code
      addPlot(project, id = c("aciclovir_profile", "aciclovir_ovs"), dataCombined = "aciclovir_individual",
      plotType = "individual")
    Condition
      Error in `addPlot()`:
      ! `id` must be a single id, but 2 were given.
      i `addPlot()` adds one plot per call. Call it once for each plot.

# addPlot stops when dataCombined or plotType is not one non-empty string

    Code
      addPlot(project, "aciclovir_profile", dataCombined = c("aciclovir_individual",
        "aciclovir_population"), plotType = "individual")
    Condition
      Error in `addPlot()`:
      ! `dataCombined` must be a single value.
      x It has 2 values.
    Code
      addPlot(project, "aciclovir_profile", dataCombined = list(
        "aciclovir_individual"), plotType = "individual")
    Condition
      Error in `addPlot()`:
      ! `dataCombined` must be a single value.
      x It is a list.
    Code
      addPlot(project, "aciclovir_profile", dataCombined = "aciclovir_individual",
        plotType = c("individual", "observedVsSimulated"))
    Condition
      Error in `addPlot()`:
      ! `plotType` must be a single value.
      x It has 2 values.
    Code
      addPlot(project, "aciclovir_profile", dataCombined = "aciclovir_individual",
        plotType = list("individual"))
    Condition
      Error in `addPlot()`:
      ! `plotType` must be a single value.
      x It is a list.
    Code
      addPlot(project, "aciclovir_profile", dataCombined = NULL, plotType = "individual")
    Condition
      Error in `addPlot()`:
      ! `dataCombined` must be a non-empty string
    Code
      addPlot(project, "aciclovir_profile", dataCombined = NA_character_, plotType = "individual")
    Condition
      Error in `addPlot()`:
      ! `dataCombined` must be a non-empty string
    Code
      addPlot(project, "aciclovir_profile", dataCombined = "aciclovir_individual",
        plotType = NA)
    Condition
      Error in `addPlot()`:
      ! `plotType` must be a non-empty string

# addPlot stops on a plot type it does not know

    Code
      addPlot(project, "aciclovir_profile", "aciclovir_individual", "timeProfile")
    Condition
      Error in `addPlot()`:
      ! Invalid plotType "timeProfile".
      i Must be one of: "individual", "population", "observedVsSimulated", "residualsVsSimulated", and "residualsVsTime".

# addPlot stops on a field given without a name

    Code
      addPlot(project, "aciclovir_profile", "aciclovir_individual", "individual",
        "Aciclovir plasma")
    Condition
      Error in `addPlot()`:
      ! Every field must be named.
      x No name on field 1.
      i Pass each field as `name = value`.

# addPlot adds nothing when its DataCombined does not exist

    Code
      addPlot(project, id = "aciclovir_profile", dataCombined = "aciclovir_renal",
        plotType = "individual")
    Condition
      Error in `addPlot()`:
      ! dataCombined "aciclovir_renal" not found in project

# addPlot rejects unknown fields and invalid values, writing nothing

    Code
      addPlot(project, id = "p_style", dataCombined = "dc_ok", plotType = "individual",
        lineColour = "red", linesColor = "reddish", yAxisScale = "lin")
    Condition
      Error in `addPlot()`:
      ! Invalid plot configuration fields:
      x Plot "p_style" has unknown field lineColour. See `vignette("reference-definition-fields")` for the plot fields.
      x Plot "p_style" has linesColor "reddish". Expected: color names or hexadecimal color codes.
      x Plot "p_style" has yAxisScale "lin". Allowed values: "linear" and "log". Use "linear" instead of "lin".

# .validatePlots reports field problems as critical errors

    Code
      cat(msgs, sep = "\n")
    Output
      Plot "p_unknown" has unknown field lineColour. See `vignette("reference-definition-fields")` for the plot fields.
      Plot "p_lin" has xAxisScale "lin". Allowed values: "linear" and "log". Use "linear" instead of "lin".
      Plot "p_values" has linesColor "#4ABDCB, reddish". Expected: color names or hexadecimal color codes.
      Plot "p_values" has titleFontFace "heavy". Expected: one of: plain, bold, italic, bold.italic.
      Plot "p_values" has linesAlpha "2". Expected: numbers from 0 to 1.
      Plot "p_values" has xAxisLimits "0, 12, 24". Expected: 2 values.
      Plot "p_ovs" is an "observedVsSimulated" plot with xAxisScale "log" and yAxisScale "linear". Both axes of this plot type use one scale: set both fields to the same value, or set only one of them.
      Plot "p_lloq" has lloqDirection "vertical", which a plot of type "individual" cannot draw. Allowed: "horizontal".
      Plot "p_lloq_ovs" has lloqDirection "both" and lloqOnBothAxes FALSE, which disagree. "both" draws the LLOQ on both axes, "vertical" only on the observed axis: set one of the two fields.
      Plot "p_ticks" has 3 tick labels in xAxisTicksLabels but not the same number of ticks in xAxisTicks. Label texts need one tick each.

# .validatePlots names the plots missing a required field

    Code
      cat(msgs, sep = "\n")
    Output
      Plot 'pk_iv_log' is missing required field 'id'
      Plot 'pk_iv' is missing required field 'dataCombined'
      Plot 'pk_oral' is missing required field 'dataCombined'
      Plot 'pk_po' is missing required field 'plotType'

# validateProject() reports a plot grid file that names no plots

    Code
      cat(msgs, sep = "\n")
    Output
      Plot grid 'empty_list' names no plots: set its 'plots' field to the ids of the plots it shows
      Plot grid 'null_plots' names no plots: set its 'plots' field to the ids of the plots it shows

# validateProject() reports unknown and invalid fields in a plot grid file

    Code
      cat(vapply(errors, function(e) paste0(e$category, ": ", e$message), character(1)),
      sep = "\n")
    Output
      Invalid Field: Plot grid "bad_values" has nColumns "0". Expected: a whole number of at least 1.
      Invalid Field: Plot grid "bad_values" has widths "2, wide". Expected: numbers.
      Invalid Field: Plot grid "bad_values" has guides "colect". Expected: one of: collect, keep, auto.
      Invalid Field: Plot grid "infinite" has nColumns "Inf". Expected: a whole number of at least 1.
      Invalid Field: Plot grid "misspelled" has unknown field nColumn. See `vignette("reference-definition-fields")` for the plot grid fields.
      Invalid Field: Plot grid "plot_list" sets plotList, which is not a plot grid field. Name the plots of a grid in its plots field.

# validateProject() reports an unknown plot grid field in an inline Project.json

    Code
      cat(vapply(results$plots$critical_errors, function(e) e$message, character(1)),
      sep = "\n")
    Output
      Plot grid "individual_diagnostics" has unknown field nColumn. See `vignette("reference-definition-fields")` for the plot grid fields.
      Plot grid "individual_diagnostics" has guides "colect". Expected: one of: collect, keep, auto.

# .validatePlots warns about plot fields that have no effect

    Code
      cat(msgs, sep = "\n")
    Output
      Plot 'p_rvs' of plotType 'residualsVsSimulated' sets 'xUnit', which only applies to plotType 'individual', 'population', 'residualsVsTime' and is ignored.
      Plot 'p_rvs' of plotType 'residualsVsSimulated' sets 'ribbonsAlpha', which only applies to plotType 'population' and is ignored.
      Plot 'p_ind' sets 'watermark', 'watermarkSize', 'displayLLOQ', which the OSP Suite plot functions cannot draw yet. The settings have no effect.
      Plot 'p_ind' of plotType 'individual' sets 'pointsColor', which only applies to plotType 'observedVsSimulated', 'residualsVsSimulated', 'residualsVsTime' and is ignored. On a time profile, observed points take the color of their curve: use 'linesColor'.
      Plot 'p_ind' sets 'titleColor' but not 'title', so there is no text to style and the setting is ignored.
      Plot 'p_ovs' sets 'foldLinesLegendDiagonal', which the OSP Suite plot functions cannot draw yet. The setting has no effect.
      Plot 'p_ovs' of plotType 'observedVsSimulated' sets 'linesLinetype', which only applies to plotType 'individual', 'population', 'residualsVsSimulated', 'residualsVsTime' and is ignored.

# addPlotGrid stops when several ids are given

    Code
      addPlotGrid(project, c("iv_overview", "po_overview"), plots = "p1")
    Condition
      Error in `addPlotGrid()`:
      ! `id` must be a single id, but 2 were given.
      i `addPlotGrid()` adds one plot grid per call. Call it once for each plot grid.

# addPlotGrid stops on a field without a name and adds nothing

    Code
      addPlotGrid(project, "aciclovir_overview", plots = "p1", "Aciclovir")
    Condition
      Error in `addPlotGrid()`:
      ! Every field must be named.
      x No name on field 1.
      i Pass each field as `name = value`.

# addPlotGrid stops on an unknown plot id given in a list and adds nothing

    Code
      addPlotGrid(project, "aciclovir_overview", plots = list("p1", "p_oral"))
    Condition
      Error in `addPlotGrid()`:
      ! `plots` references unknown plot ids:
      x "p_oral"

# addPlotGrid stops on an empty list of plot ids and adds nothing

    Code
      addPlotGrid(project, "aciclovir_overview", plots = list())
    Condition
      Error in `.requireNonEmptyStringVector()`:
      ! `plots` must be a non-empty character vector

# addPlotGrid stops on an unknown field, lists the grid fields, and adds nothing

    Code
      addPlotGrid(project, "aciclovir_overview", plots = "p1", nColumn = 2)
    Condition
      Error in `addPlotGrid()`:
      ! Invalid plot grid field:
      x Plot grid "aciclovir_overview" has unknown field nColumn. See `vignette("reference-definition-fields")` for the plot grid fields.
      i Plot grid fields: title, titleColor, titleSize, titleFontFace, titleFontFamily, titleHorizontalJustification, titleVerticalJustification, titleAngle, titleMargin, subtitle, subtitleColor, subtitleSize, subtitleFontFace, subtitleFontFamily, subtitleHorizontalJustification, subtitleVerticalJustification, subtitleAngle, subtitleMargin, caption, captionColor, captionSize, captionFontFace, captionFontFamily, captionHorizontalJustification, captionVerticalJustification, captionAngle, captionMargin, nColumns, nRows, byRow, widths, heights, guides, design, tagLevels, tagPrefix, tagSuffix, tagSeparator, tagPosition, tagColor, tagSize, tagFontFace, tagFontFamily, tagHorizontalJustification, tagVerticalJustification, tagAngle, tagLineHeight, and tagMargin.

# addPlotGrid stops on plotList and adds nothing

    Code
      addPlotGrid(project, "aciclovir_overview", plots = "p1", plotList = "p1")
    Condition
      Error in `addPlotGrid()`:
      ! Invalid plot grid field:
      x Plot grid "aciclovir_overview" sets plotList, which is not a plot grid field. Name the plots of a grid in its plots field.

# addPlotGrid stops on grid field values outside their rule and adds nothing

    Code
      addPlotGrid(project, "aciclovir_overview", plots = "p1", nColumns = "two",
        nRows = 2.5, byRow = "rowwise", widths = c(2, -1), guides = "colect",
        tagPosition = "upper left", tagLevels = "x", titleMargin = c(20, 2),
        captionColor = "reddish")
    Condition
      Error in `addPlotGrid()`:
      ! Invalid plot grid fields:
      x Plot grid "aciclovir_overview" has nColumns "two". Expected: a whole number of at least 1.
      x Plot grid "aciclovir_overview" has nRows "2.5". Expected: a whole number of at least 1.
      x Plot grid "aciclovir_overview" has byRow "rowwise". Expected: TRUE or FALSE.
      x Plot grid "aciclovir_overview" has widths "2, -1". Expected: numbers from 0 to Inf.
      x Plot grid "aciclovir_overview" has guides "colect". Expected: one of: collect, keep, auto.
      x Plot grid "aciclovir_overview" has tagPosition "upper left". Expected: one of: topleft, top, topright, left, right, bottomleft, bottom, bottomright.
      x Plot grid "aciclovir_overview" has tagLevels "x". Expected: one of: a, A, 1, i, I.
      x Plot grid "aciclovir_overview" has titleMargin "20, 2". Expected: 4 values.
      x Plot grid "aciclovir_overview" has captionColor "reddish". Expected: color names or hexadecimal color codes.

# addPlotGrid takes a single NA as an unset field, and refuses an NA among several values

    Code
      addPlotGrid(project, "aciclovir_widths", plots = "p1", widths = c(2, NA))
    Condition
      Error in `addPlotGrid()`:
      ! Invalid plot grid field:
      x Plot grid "aciclovir_widths" has widths "2, NA". Expected: numbers.

# .validatePlots names the closest existing id for a dangling reference

    Code
      cat(vapply(result$critical_errors, function(e) e$message, character(1)), sep = "\n")
    Output
      Plot 'p1' draws from a DataCombined the project does not define: aciclovir_pbv (did you mean 'aciclovir_pvb'?)
      Plot grid 'grid' names a plot the project does not define: p2 (did you mean 'p1'?)

# .validatePlots reports an undefined reference once per plot and plot grid, owned by it

    Code
      lapply(result$critical_errors, function(e) {
        list(message = e$message, definitions = e$definitions)
      })
    Output
      [[1]]
      [[1]]$message
      [1] "Plot 'p_iv' draws from a DataCombined the project does not define: dc_iv_urine"
      
      [[1]]$definitions
      [[1]]$definitions$plots
      [1] "p_iv"
      
      
      
      [[2]]
      [[2]]$message
      [1] "Plot 'p_po' draws from DataCombined the project does not define: dc_po_bile, dc_po_feces"
      
      [[2]]$definitions
      [[2]]$definitions$plots
      [1] "p_po"
      
      
      
      [[3]]
      [[3]]$message
      [1] "Plot grid 'iv_grid' names a plot the project does not define: p_iv_liver"
      
      [[3]]$definitions
      [[3]]$definitions$plotGrids
      [1] "iv_grid"
      
      
      
      [[4]]
      [[4]]$message
      [1] "Plot grid 'po_grid' names plots the project does not define: p_po_bile, p_po_feces"
      
      [[4]]$definitions
      [[4]]$definitions$plotGrids
      [1] "po_grid"
      
      
      

# removePlot warns when a plot grid still lists the removed plot

    Code
      removePlot(project, "p1")
    Condition
      Warning:
      Removed plot "p1" is still listed in 1 plot grid:
      * individual_diagnostics
      i Update or remove this plot grid.

# removePlot warning counts plots and plot grids separately

    Code
      removePlot(project, "p1")
    Condition
      Warning:
      Removed plot "p1" is still listed in 2 plot grids:
      * individual_diagnostics and p1_again
      i Update or remove these plot grids.

---

    Code
      removePlot(project, c("p2", "p3", "p4"))
    Condition
      Warning:
      Removed plots "p2" and "p3" are still listed in 1 plot grid:
      * pair
      i Update or remove this plot grid.

# print.Plot renders a single plot configuration

    Code
      print(project$definitions$plots[["p1"]])
    Output
      <Plot>
        * Plot Id: p1
        * DataCombined Id: aciclovir_individual
        * Plot Type: individual
        * Title: Aciclovir IV 250 mg

# print.PlotGrid renders a single plot grid

    Code
      print(project$definitions$plotGrids[["pair"]])
    Output
      <PlotGrid>
        * Plot Grid Id: pair
        * Plot Ids: p1, p2
        * Title: Aciclovir

# print.DataCombined renders simulated and observed counts

    Code
      print(project$definitions$dataCombined[["aciclovir_individual"]])
    Output
      <DataCombined>
        * Simulated Entries: 1
        * Observed Entries: 1

