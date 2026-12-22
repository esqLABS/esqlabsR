# .validateDataCombined names the missing required field of each entry

    Code
      vapply(result$critical_errors, function(e) e$message, character(1))
    Output
      [1] "DataCombined 'aciclovir_no_scenario' has a simulated entry missing required field: scenario"   
      [2] "DataCombined 'aciclovir_blank_scenario' has a simulated entry missing required field: scenario"
      [3] "DataCombined 'aciclovir_no_path' has a simulated entry missing required field: path"           
      [4] "DataCombined 'aciclovir_no_data_set' has an observed entry missing required field: dataSet"    
      [5] "DataCombined 'aciclovir_blank_data_sets' has an observed entry missing required field: dataSet"
      [6] "DataCombined 'aciclovir_blank_data_sets' has an observed entry missing required field: dataSet"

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

# createDataCombined stops when a requested plot grid or plot links to a plot or DataCombined the project does not define

    Code
      createDataCombined(project, plotGrids = "po_profiles", plots = "p_iv_urine")
    Condition
      Error in `createDataCombined()`:
      x Plot grid "po_profiles" names plots the project does not define: "p_po_metabolite" and "p_po_bile".
      x Plot "p_iv_urine" draws from a DataCombined the project does not define: "dc_iv_urine".
      i Correct the grid's plots and the plot's dataCombined, or add the missing definitions.

# createDataCombined(stopIfNotFound = FALSE) skips only the plots and DataCombined the project does not define

    Code
      result <- createDataCombined(project, dataCombined = "dc_po_liver", plotGrids = c(
        "iv_profiles", "po_profiles"), plots = "p_iv_urine", stopIfNotFound = FALSE)
    Condition
      Warning:
      ! Skipping references the project does not define.
      x Plot grid "po_profiles" names plots the project does not define: "p_po_metabolite" and "p_po_bile".
      x Plot "p_iv_urine" draws from a DataCombined the project does not define: "dc_iv_urine".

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

# addDataCombined names the DataCombined of an entry without its path

    Code
      addDataCombined(project, "dc_no_path", simulated = list(list(scenario = "testscenario",
        path = "aciclovir_pvb"), list(scenario = "testscenario")))
    Condition
      Error in `addDataCombined()`:
      ! The DataCombined "dc_no_path" has an entry in `simulated` without path. Give every entry in `simulated` a path.

# addDataCombined stops when several ids are given and leaves the project unchanged

    Code
      addDataCombined(project, c("aciclovir_pvb_iv", "aciclovir_pvb_po"), simulated = simulated)
    Condition
      Error in `addDataCombined()`:
      ! `id` must be a single id, but 2 were given.
      i `addDataCombined()` adds one DataCombined per call. Call it once for each DataCombined.

---

    Code
      addDataCombined(project, list("aciclovir_pvb_iv", "aciclovir_pvb_po"),
      simulated = simulated)
    Condition
      Error in `addDataCombined()`:
      ! `id` must be a single id, but 2 were given.
      i `addDataCombined()` adds one DataCombined per call. Call it once for each DataCombined.

# addDataCombined stops without any entry and leaves the project unchanged

    Code
      addDataCombined(project, "dc_empty")
    Condition
      Error in `addDataCombined()`:
      ! addDataCombined requires at least one simulated or observed entry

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

# addDataCombined counts an observed entry without a label by its data set name

    Code
      addDataCombined(project, "aciclovir_laskin", simulated = list(list(label = "Laskin 1982",
        scenario = "testscenario", path = "aciclovir_pvb")), observed = list(list(
        dataSet = "Laskin 1982")))
    Condition
      Error in `addDataCombined()`:
      ! The DataCombined "aciclovir_laskin" has several curves with the label "Laskin 1982". Curve labels must be unique within one DataCombined; give each curve its own label.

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

