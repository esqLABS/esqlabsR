# createDataCombined errors when a requested plotGrids name is unknown

    Code
      createDataCombined(project, plotGrids = "DoesNotExist")
    Condition
      Error in `createDataCombined()`:
      ! The following plot grids are not defined in the project: "DoesNotExist"

# createDataCombined errors when a requested plots id is unknown

    Code
      createDataCombined(project, plots = "ghost", stopIfNotFound = FALSE)
    Condition
      Error in `createDataCombined()`:
      ! The following plots are not defined in the project: "ghost"

# createDataCombined names a selected plot grid that names no plots

    Code
      createDataCombined(project, plotGrids = "empty")
    Condition
      Error in `createDataCombined()`:
      x Plot grid "empty" names no plots.
      i Set its plots field to the ids of the plots it shows.

# createDataCombined names the undefined plots of a selected plot grid

    Code
      createDataCombined(project, plotGrids = "mixed")
    Condition
      Error in `createDataCombined()`:
      x Plot grid "mixed" names plots that are not defined in the project: "ghost".
      i Correct the grid's plots, or add the plot with `addPlot()`.

# createDataCombined stops on every selected plot grid it cannot build before reading observed data

    Code
      createDataCombined(project, plotGrids = c("individual_diagnostics", "empty",
        "unreadable", "ghost_only", "mixed"), stopIfNotFound = FALSE)
    Condition
      Error in `createDataCombined()`:
      x Plot grid "empty" names no plots.
      x Plot grid "unreadable" has a plots field that is not a list of plot ids.
      i Set the plots field of these grids to the ids of the plots they show.
      x Plot grid "ghost_only" names plots that are not defined in the project: "ghost".
      x Plot grid "mixed" names plots that are not defined in the project: "ghost".
      i Correct these grids' plots, or add the plots with `addPlot()`.

# createDataCombined names the plot whose DataCombined is not defined

    Code
      createDataCombined(project, plots = "p_standalone")
    Condition
      Error in `createDataCombined()`:
      x Plot "p_standalone" draws from DataCombined "aciclovir_iv_standalone", which is not defined in the project.
      i Correct the plot's dataCombined, or add the DataCombined with `addDataCombined()`.

# createDataCombined aborts cleanly on a dataCombined missing a required field

    Code
      createDataCombined(project, dataCombined = "dc1")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createDataCombined: project has 1 critical validation error.
      x [dataCombined] DataCombined 'dc1' has a simulated entry missing required field: scenario
      i Run `validateProject(project)` for a full report.

# createDataCombined reports a failed scenario run distinctly

    Code
      createDataCombined(project, dataCombined = "dc_failed", scenarioResults = failedRun)
    Condition
      Error in `createDataCombined()`:
      ! The DataCombined "dc_failed" references the output path 'Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)' of scenario <testscenario>, but that scenario produced no results. Re-run the scenario and check that it completed successfully.

# createDataCombined aborts on a repeated label in a hand-written definition

    Code
      createDataCombined(project, dataCombined = "aciclovir_pk")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createDataCombined: project has 1 critical validation error.
      x [dataCombined] DataCombined 'aciclovir_pk' has several curves with the same label: Aciclovir plasma
      i Run `validateProject(project)` for a full report.

# createDataCombined(stopIfNotFound = FALSE) aborts on a data set not found while a source cannot be read

    Code
      createDataCombined(project, "cohort_b", stopIfNotFound = FALSE)
    Condition
      Error in `createDataCombined()`:
      x Observed data set "Cohort B plasma" not found.
      ! Observed-data source "cohort_b_export" could not be read, and this data set may be in it.
      Caused by error in `createDataCombined()`:
      ! Observed-data source file not found: '<data>/cohort_b_export.pkml'.

# createDataCombined aborts on a data set no source provides

    Code
      createDataCombined(project, "cohort_b")
    Condition
      Error in `createDataCombined()`:
      ! The following data sets are not present in `observedData`: "Cohort B plasma"

