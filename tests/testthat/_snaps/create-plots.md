# .assertPlotGridsBuildable aborts on a grid missing its id

    Code
      .assertPlotGridsBuildable(list(list(plots = "p1")), plotIDs = "p1")
    Condition
      Error in `.assertPlotGridsBuildable()`:
      ! Every plot grid must declare an id.

# .assertPlotConfigurationsBuildable aborts on a plot missing its id

    Code
      .assertPlotConfigurationsBuildable(list(list(dataCombined = "dc", plotType = "individual")),
      dataCombinedNames = "dc")
    Condition
      Error in `.assertPlotConfigurationsBuildable()`:
      ! Every plot must declare an id.

# .assertPlotConfigurationsBuildable names the plots without a DataCombined

    Code
      .assertPlotConfigurationsBuildable(list(pk_iv = list(id = "pk_iv", plotType = "individual"),
      pk_po = list(id = "pk_po", dataCombined = "aciclovir_po", plotType = "individual"),
      pk_oral = list(id = "pk_oral", plotType = "individual")), dataCombinedNames = "aciclovir_po")
    Condition
      Error in `.assertPlotConfigurationsBuildable()`:
      ! Every plot must name the DataCombined it draws from in its dataCombined field. Plots without one: "pk_iv" and "pk_oral"

# .assertPlotConfigurationsBuildable names a DataCombined missing from dataCombinedList

    Code
      .assertPlotConfigurationsBuildable(list(pk_iv = list(id = "pk_iv",
        dataCombined = "aciclovir_iv", plotType = "individual")), dataCombinedNames = "aciclovir_po")
    Condition
      Error in `.assertPlotConfigurationsBuildable()`:
      ! The requested plots draw from DataCombined "aciclovir_iv", but it is not in `dataCombinedList`. Include every DataCombined these plots use, or leave `dataCombinedList` as `NULL` to build them from the project.

# .assertPlotConfigurationsBuildable names the plot ids used more than once

    Code
      .assertPlotConfigurationsBuildable(list(list(id = "pk_iv", dataCombined = "aciclovir_iv",
        plotType = "individual"), list(id = "pk_iv", dataCombined = "aciclovir_po",
        plotType = "individual")), dataCombinedNames = c("aciclovir_iv",
        "aciclovir_po"))
    Condition
      Error in `.assertPlotConfigurationsBuildable()`:
      ! Plot ids must be unique, but the following ids are used more than once: "pk_iv"

# .assertPlotConfigurationsBuildable names the plots without a plotType

    Code
      .assertPlotConfigurationsBuildable(list(pk_iv = list(id = "pk_iv",
        dataCombined = "aciclovir_iv"), pk_po = list(id = "pk_po", dataCombined = "aciclovir_po",
        plotType = "individual")), dataCombinedNames = c("aciclovir_iv",
        "aciclovir_po"))
    Condition
      Error in `.assertPlotConfigurationsBuildable()`:
      ! Every plot must set its plotType. Plots without one: "pk_iv"

# createPlots aborts on unknown plotGrids when stopIfNotFound

    Code
      createPlots(project, plotGrids = "DoesNotExist", scenarioResults = simulated,
        validate = FALSE, stopIfNotFound = TRUE)
    Condition
      Error in `createPlots()`:
      ! The following plot grids are not defined in the project: "DoesNotExist"

# createPlots(plots) aborts on an unknown plot id when stopIfNotFound

    Code
      createPlots(project, plots = "ghost_plot", scenarioResults = simulated,
        validate = FALSE, stopIfNotFound = TRUE)
    Condition
      Error in `createPlots()`:
      ! The following plots are not defined in the project: "ghost_plot"

# createPlots aborts on an unknown plotType even when validate = FALSE

    Code
      suppressWarnings(createPlots(project, plots = "p_bad", scenarioResults = simulated,
        validate = FALSE))
    Condition
      Error in `.assertPlotConfigurationsBuildable()`:
      ! Invalid plotType "timeprofile" for plot "p_bad".
      i Must be one of: "individual", "population", "observedVsSimulated", "residualsVsSimulated", and "residualsVsTime".

# the build guard rejects field problems even when validate = FALSE

    Code
      .assertPlotConfigurationsBuildable(list(p1 = list(id = "p1", dataCombined = "dc",
        plotType = "observedVsSimulated", xAxisScale = "log", yAxisScale = "linear",
        pointSize = 2)), dataCombinedNames = "dc")
    Condition
      Error in `.assertPlotConfigurationsBuildable()`:
      ! Invalid plot configuration fields:
      x Plot "p1" has unknown field pointSize. See `vignette("reference-definition-fields")` for the plot fields.
      x Plot "p1" is an "observedVsSimulated" plot with xAxisScale "log" and yAxisScale "linear". Both axes of this plot type use one scale: set both fields to the same value, or set only one of them.

