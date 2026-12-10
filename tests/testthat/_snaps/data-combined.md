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

# createDataCombined(stopIfNotFound = FALSE) aborts on a data set not found while a source cannot be read

    Code
      createDataCombined(project, "cohort_b", stopIfNotFound = FALSE)
    Condition
      Error in `createDataCombined()`:
      x Observed data set "Cohort B plasma" not found in the observed-data sources that could be read.
      ! Observed-data source "cohort_b_export" could not be read, and this data set may be in it.
      Caused by error in `.resolveDataPath()`:
      ! Observed-data source file not found: '<data>/cohort_b_export.pkml'.

# createDataCombined aborts on a data set whose source is gone since its names were read

    Code
      createDataCombined(project, "digitized")
    Condition
      Error in `createDataCombined()`:
      x Observed data set "Digitized plasma" not found in the observed-data sources that could be read.
      ! Observed-data source "digitized_plasma" could not be read, and this data set may be in it.
      Caused by error in `.resolveDataPath()`:
      ! Observed-data source file not found: '<data>/digitized_plasma.pkml'.

# createDataCombined(stopIfNotFound = FALSE) warns on a data set no source provides

    Code
      result <- createDataCombined(project, "plasma", stopIfNotFound = FALSE)
    Condition
      Warning:
      The following data sets are not present in `observedData`: "Cohort B plasma". Data can not be added to `DataCombined` object.

# createDataCombined aborts on a data set no source provides

    Code
      createDataCombined(project, "cohort_b")
    Condition
      Error in `createDataCombined()`:
      ! The following data sets are not present in `observedData`: "Cohort B plasma"

# createDataCombined aborts on a data set it uses that two sources provide

    Code
      createDataCombined(project, "digitized")
    Condition
      Error in `createDataCombined()`:
      x Duplicate observed-data set name across sources: "Digitized plasma".
      i Each loaded <DataSet> must have a unique name; rename the source or the data set.

