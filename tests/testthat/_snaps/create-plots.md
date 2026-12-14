# createPlots names a DataCombined missing from dataCombinedList

    Code
      createPlots(project, dataCombinedList = list())
    Condition
      Error in `.abortOnMissingDataCombined()`:
      ! The requested plots draw from DataCombined "aciclovir_individual", but it is not in `dataCombinedList`. Include every DataCombined these plots use, or leave `dataCombinedList` as `NULL` to build them from the project.

# a plot grid without plots stops validateProject() and createPlots()

    Code
      vapply(results$plots$critical_errors, function(e) e$message, character(1))
    Output
      [1] "plotGrids entry 'individual_diagnostics' is missing required field 'plots' (the plots the grid shows)"

---

    Code
      createPlots(project)
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createPlots: project has 1 critical validation error.
      x [plots] plotGrids entry 'individual_diagnostics' is missing required field 'plots' (the plots the grid shows)
      i Run `validateProject(project)` for a full report.

# createPlots aborts on unknown plotGrids when stopIfNotFound

    Code
      createPlots(project, plotGrids = "DoesNotExist", scenarioResults = simulated,
        stopIfNotFound = TRUE)
    Condition
      Error in `createPlots()`:
      ! The following plot grids are not defined in the project: "DoesNotExist"

# createPlots(plots) aborts on an unknown plot id when stopIfNotFound

    Code
      createPlots(project, plots = "ghost_plot", scenarioResults = simulated,
        stopIfNotFound = TRUE)
    Condition
      Error in `createPlots()`:
      ! The following plots are not defined in the project: "ghost_plot"

