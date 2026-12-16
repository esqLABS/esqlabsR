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

