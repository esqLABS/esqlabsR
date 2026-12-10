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

