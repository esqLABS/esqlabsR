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

# createPlots(dataCombinedList = ) matches a name like a DataCombined id

    Code
      result <- createPlots(project, plots = "p_laskin", dataCombinedList = list(
        DC_Laskin = laskin))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "DC_Laskin" -> "dc_laskin"

# createPlots(dataCombinedList = ) names the plot whose DataCombined is in neither the list nor the project

    Code
      createPlots(project, dataCombinedList = list(dc_digitized = .dataCombinedOf(
        digitizedPlasmaDataSet())), validate = FALSE)
    Condition
      Error in `createDataCombined()`:
      x Plot "p_laskin" draws from DataCombined "dc_laskin", which is not defined in the project.
      i Correct the plot's dataCombined, or add the DataCombined with `addDataCombined()`.

# createPlots(stopIfNotFound = FALSE) skips what it cannot resolve in a DataCombined it builds

    Code
      result <- createPlots(project, dataCombinedList = dataCombinedList,
        stopIfNotFound = FALSE)
    Condition
      Warning:
      The DataCombined "dc_digitized" references scenario <testscenario>, but that scenario is not present in `scenarioResults`. Check the scenario name and that it was included in the `runScenarios()` call.

# createPlots(dataCombinedList = ) aborts on a value that is not a named list of DataCombined objects

    Code
      createPlots(project, dataCombinedList = laskin)
    Condition
      Error in `createPlots()`:
      ! `dataCombinedList` must be `NULL` or a named list of <DataCombined> objects.
      x It is a <DataCombined>, not a list.

---

    Code
      createPlots(project, dataCombinedList = list(laskin))
    Condition
      Error in `createPlots()`:
      ! `dataCombinedList` must be `NULL` or a named list of <DataCombined> objects.
      x Entry 1 has no name.
      i Name each entry by the name the project uses for it, as in `list("<name>" = <object>)`.

---

    Code
      createPlots(project, dataCombinedList = list(dc_laskin = correctedLaskinDataSet()))
    Condition
      Error in `createPlots()`:
      ! `dataCombinedList` must be `NULL` or a named list of <DataCombined> objects.
      x Entry "dc_laskin" is a <DataSet>, not a <DataCombined>.

---

    Code
      createPlots(project, dataCombinedList = list(dc_laskin = list(dc_laskin = laskin)))
    Condition
      Error in `createPlots()`:
      ! `dataCombinedList` must be `NULL` or a named list of <DataCombined> objects.
      x Entry "dc_laskin" is a <list>, not a <DataCombined>.
      i Pass the list `createDataCombined()` returns as it is, not inside another list.

---

    Code
      createPlots(project, dataCombinedList = list(DC_Laskin = laskin, dc_laskin = laskin))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "DC_Laskin" -> "dc_laskin"
      Error in `createPlots()`:
      ! `dataCombinedList` must be `NULL` or a named list of <DataCombined> objects.
      x Entry name "dc_laskin" is used more than once.
      i Give each name once; an entry replaces the project's entry of that name.

