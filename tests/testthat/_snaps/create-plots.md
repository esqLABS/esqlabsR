# createPlots names a DataCombined missing from dataCombinedList

    Code
      createPlots(project, dataCombinedList = list())
    Condition
      Error in `createPlots()`:
      ! The requested plots draw from DataCombined "aciclovir_individual", but it is not in `dataCombinedList`. Include every DataCombined these plots use, or leave `dataCombinedList` as `NULL` to build them from the project.

# createPlots stops on a plot grid file without plots

    Code
      createPlots(project)
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createPlots: project has 1 critical validation error.
      x [plots] Plot grid 'individual_diagnostics' names no plots: set its 'plots' field to the ids of the plots it shows
      i Run `validateProject(project)` for a full report.

# createPlots(stopIfNotFound = FALSE) leaves out a plot grid whose plots are not a list of plot ids

    Code
      result <- createPlots(project, plotGrids = "number_entry", stopIfNotFound = FALSE)
    Condition
      Warning:
      ! `createPlots()` leaves out 1 figure that uses a definition with a critical error: "number_entry".
      x [plots] Plot grid 'number_entry': 'plots' must be a list of plot ids, for example ["pk_iv", "pk_po"]
      i The other figures are built. Fix the definitions above, or set `stopIfNotFound = TRUE` to stop on these errors instead.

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

