# createPlots stops on a plot grid file without plots

    Code
      createPlots(project)
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createPlots: project has 1 critical validation error.
      x [plots] Plot grid 'individual_diagnostics' names no plots: set its 'plots' field to the ids of the plots it shows
      i Run `validateProject(project)` for a full report.

# createPlots aborts on unknown plotGrids when stopIfNotFound

    Code
      createPlots(project, plotGrids = "DoesNotExist", scenarioResults = simulated,
        stopIfNotFound = TRUE)
    Condition
      Error in `createPlots()`:
      ! The following plot grids are not defined in the project: "DoesNotExist"

# createPlots skips unknown plotGrids with a warning when not stopIfNotFound

    Code
      result <- createPlots(project, plotGrids = "DoesNotExist", scenarioResults = simulated,
        stopIfNotFound = FALSE)
    Condition
      Warning:
      ! Skipping requested ids the project does not define.
      x Plot grid: "DoesNotExist".

# createPlots stops on a requested plot whose DataCombined names an undefined scenario

    Code
      createPlots(project, plots = "p_oral")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createPlots: project has 1 critical validation error.
      x [crossReferences] dataCombined references undefined scenarios: aciclovir_po (did you mean 'aciclovir_iv'?)
      i Run `validateProject(project)` for a full report.

# createPlots(plots) aborts on an unknown plot id when stopIfNotFound

    Code
      createPlots(project, plots = "ghost_plot", scenarioResults = simulated,
        stopIfNotFound = TRUE)
    Condition
      Error in `createPlots()`:
      ! The following plots are not defined in the project: "ghost_plot"

# createPlots(dataCombinedList = ) matches a name like a DataCombined id

    Code
      result <- createPlots(project, plots = "p_laskin", dataCombinedList = list(
        DC_Laskin = laskin))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "DC_Laskin" -> "dc_laskin"

# createPlots(stopIfNotFound = FALSE) skips what it cannot resolve in a DataCombined it builds

    Code
      result <- createPlots(project, dataCombinedList = dataCombinedList,
        stopIfNotFound = FALSE)
    Condition
      Warning:
      The DataCombined "dc_digitized" references scenario <testscenario>, but that scenario is not present in `scenarioResults`. Check the scenario name and that it was included in the `runScenarios()` call.

# createPlots(dataCombinedList = ) draws a listed DataCombined whose project definition names an unknown data set

    Code
      stopped <- createPlots(project, plots = "p_laskin", dataCombinedList = list(
        dc_laskin = laskin))
    Message
      `validateProject(project)` reports 1 more critical error in definitions this call does not use.
    Code
      notStopped <- createPlots(project, plots = "p_laskin", dataCombinedList = list(
        dc_laskin = laskin), stopIfNotFound = FALSE)
    Message
      `validateProject(project)` reports 1 more critical error in definitions this call does not use.

# createPlots(dataCombinedList = ) still checks a DataCombined it builds

    Code
      createPlots(project, plots = c("p_laskin", "p_digitized"), dataCombinedList = dataCombinedList)
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createPlots: project has 1 critical validation error.
      x [crossReferences] dataCombined references undefined scenarios: aciclovir_iv_child
      i Run `validateProject(project)` for a full report.

---

    Code
      result <- createPlots(project, plots = c("p_laskin", "p_digitized"),
      dataCombinedList = dataCombinedList, stopIfNotFound = FALSE)
    Condition
      Warning:
      ! `createPlots()` leaves out 1 figure that uses a definition with a critical error: "p_digitized".
      x [crossReferences] dataCombined references undefined scenarios: aciclovir_iv_child
      i The other figures are built. Fix the definitions above, or set `stopIfNotFound = TRUE` to stop on these errors instead.

# createPlots(dataCombinedList = ) checks an output path a DataCombined it builds uses

    Code
      createPlots(project, dataCombinedList = dataCombinedList["dc_laskin"])
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createPlots: project has 1 critical validation error.
      x [outputPaths] Empty output path values for IDs: aciclovir_pvb
      i Run `validateProject(project)` for a full report.

---

    Code
      result <- createPlots(project, dataCombinedList = dataCombinedList)
    Message
      `validateProject(project)` reports 1 more critical error in definitions this call does not use.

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

