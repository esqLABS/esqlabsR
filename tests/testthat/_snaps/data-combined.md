# createDataCombined errors when a requested plotGrids name is unknown

    Code
      createDataCombined(project, plotGrids = "DoesNotExist")
    Condition
      Error in `createDataCombined()`:
      ! The following plot grids are not defined in the project: "DoesNotExist"

# createDataCombined errors when a requested plots id is unknown

    Code
      createDataCombined(project, plots = "ghost")
    Condition
      Error in `createDataCombined()`:
      ! The following plots are not defined in the project: "ghost"

# createDataCombined(stopIfNotFound = FALSE) skips requested ids the project does not define

    Code
      result <- createDataCombined(project, dataCombined = c("dc_empty", "dc_typo"),
      plotGrids = "grid_typo", plots = "plot_typo", stopIfNotFound = FALSE)
    Condition
      Warning:
      ! Skipping requested ids the project does not define.
      x Plot grid: "grid_typo".
      x Plot: "plot_typo".
      x DataCombined: "dc_typo".

# createDataCombined stops on a requested plot grid or plot it cannot build

    Code
      createDataCombined(project, plotGrids = c("draft_grid", "po_profiles"), plots = "p_iv_urine")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createDataCombined: project has 3 critical validation errors.
      x [plots] Plot 'p_iv_urine' draws from a DataCombined the project does not define: dc_iv_urine
      x [plots] Plot grid 'draft_grid' names no plots: set its 'plots' field to the ids of the plots it shows
      x [plots] Plot grid 'po_profiles' names a plot the project does not define: p_po_metabolite
      i Run `validateProject(project)` for a full report.

# createDataCombined stops on a requested plot with a critical error of its own

    Code
      createDataCombined(project, plots = "p_iv_box")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createDataCombined: project has 1 critical validation error.
      x [plots] plotConfiguration has unknown plotType(s): boxWhisker. Must be one of: individual, population, observedVsSimulated, residualsVsSimulated, residualsVsTime
      i `validateProject(project)` reports 3 more critical errors in definitions this call does not use.
      i Run `validateProject(project)` for a full report.

# createDataCombined stops on, or leaves out, a requested plot grid whose plots are not a list of plot ids

    Code
      createDataCombined(project, plotGrids = "odd_grid")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createDataCombined: project has 1 critical validation error.
      x [plots] Plot grid 'odd_grid': 'plots' must be a list of plot ids, for example ["pk_iv", "pk_po"]
      i `validateProject(project)` reports 3 more critical errors in definitions this call does not use.
      i Run `validateProject(project)` for a full report.

---

    Code
      result <- createDataCombined(project, plotGrids = c("iv_profiles", "odd_grid"),
      stopIfNotFound = FALSE)
    Condition
      Warning:
      ! `createDataCombined()` leaves out 1 requested definition that uses a definition with a critical error: "odd_grid".
      x [plots] Plot grid 'odd_grid': 'plots' must be a list of plot ids, for example ["pk_iv", "pk_po"]
      i `validateProject(project)` reports 3 more critical errors in definitions this call does not use.
      i The other requested definitions are built. Fix the definitions above, or set `stopIfNotFound = TRUE` to stop on these errors instead.

# createDataCombined(stopIfNotFound = FALSE) leaves out a plot grid or plot it cannot build

    Code
      result <- createDataCombined(project, dataCombined = "dc_po_plasma", plotGrids = c(
        "iv_profiles", "draft_grid", "po_profiles"), plots = "p_iv_urine",
      stopIfNotFound = FALSE)
    Condition
      Warning:
      ! `createDataCombined()` leaves out 3 requested definitions that use a definition with a critical error: "po_profiles", "draft_grid", and "p_iv_urine".
      x [plots] Plot 'p_iv_urine' draws from a DataCombined the project does not define: dc_iv_urine
      x [plots] Plot grid 'draft_grid' names no plots: set its 'plots' field to the ids of the plots it shows
      x [plots] Plot grid 'po_profiles' names a plot the project does not define: p_po_metabolite
      i The other requested definitions are built. Fix the definitions above, or set `stopIfNotFound = TRUE` to stop on these errors instead.

# createDataCombined(stopIfNotFound = FALSE) names a left-out plot grid a requested definition

    Code
      result <- createDataCombined(project, plotGrids = c("iv_profiles", "draft_grid"),
      stopIfNotFound = FALSE)
    Condition
      Warning:
      ! `createDataCombined()` leaves out 1 requested definition that uses a definition with a critical error: "draft_grid".
      x [plots] Plot grid 'draft_grid' names no plots: set its 'plots' field to the ids of the plots it shows
      i `validateProject(project)` reports 2 more critical errors in definitions this call does not use.
      i The other requested definitions are built. Fix the definitions above, or set `stopIfNotFound = TRUE` to stop on these errors instead.

# a broken plot grid that is not requested does not stop createDataCombined

    Code
      result <- createDataCombined(project, plotGrids = "iv_profiles")
    Message
      `validateProject(project)` reports 3 more critical errors in definitions this call does not use.

# createDataCombined aborts cleanly on a dataCombined missing a required field

    Code
      createDataCombined(project, dataCombined = "dc1")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createDataCombined: project has 1 critical validation error.
      x [dataCombined] DataCombined 'dc1' has a simulated entry missing required field: scenario
      i Run `validateProject(project)` for a full report.

# createDataCombined(stopIfNotFound = FALSE) leaves out a DataCombined missing a required field

    Code
      result <- createDataCombined(project, dataCombined = c("dc1", "dc_empty"),
      stopIfNotFound = FALSE)
    Condition
      Warning:
      ! `createDataCombined()` leaves out 1 DataCombined definition that uses a definition with a critical error: "dc1".
      x [dataCombined] DataCombined 'dc1' has a simulated entry missing required field: scenario
      i The other DataCombined definitions are built. Fix the definitions above, or set `stopIfNotFound = TRUE` to stop on these errors instead.

# createDataCombined(stopIfNotFound = FALSE) leaves out a DataCombined whose output path is broken

    Code
      result <- createDataCombined(project, dataCombined = c("dc_plasma", "dc_empty"),
      stopIfNotFound = FALSE)
    Condition
      Warning:
      ! `createDataCombined()` leaves out 1 DataCombined definition that uses a definition with a critical error: "dc_plasma".
      x [outputPaths] Empty output path values for IDs: plasma
      i The other DataCombined definitions are built. Fix the definitions above, or set `stopIfNotFound = TRUE` to stop on these errors instead.

# createDataCombined reports a failed scenario run distinctly

    Code
      createDataCombined(project, dataCombined = "dc_failed", scenarioResults = failedRun)
    Condition
      Error in `createDataCombined()`:
      ! The DataCombined "dc_failed" references the output path 'Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)' of scenario <testscenario>, but that scenario produced no results. Re-run the scenario and check that it completed successfully.

# addDataCombined accepts a simulated entry without a label but not an observed one

    Code
      addDataCombined(project, "dc_obs_no_label", observed = list(list(dataSet = "Aciclovir_iv_250mg")))
    Condition
      Error in `addDataCombined()`:
      ! The DataCombined "dc_obs_no_label" has an entry in `observed` without label. Give every entry in `observed` a label.

# addDataCombined names the DataCombined of an entry without its path

    Code
      addDataCombined(project, c("dc_complete", "dc_no_path"), simulated = list(list(
        list(scenario = "testscenario", path = "aciclovir_pvb")), list(list(scenario = "testscenario"))))
    Condition
      Error in `addDataCombined()`:
      ! The DataCombined "dc_no_path" has an entry in `simulated` without path. Give every entry in `simulated` a path.

# createDataCombined aborts on a repeated label in a hand-written definition

    Code
      createDataCombined(project, dataCombined = "aciclovir_pk")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createDataCombined: project has 3 critical validation errors.
      x [dataCombined] DataCombined 'aciclovir_pk' has several curves with the same label: Aciclovir plasma
      x [crossReferences] dataCombined references undefined scenarios: aciclovir_iv
      x [crossReferences] DataCombined 'aciclovir_pk' references undefined data set 'laskin_1982'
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

