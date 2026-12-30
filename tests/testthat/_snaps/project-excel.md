# exportProjectToExcel names the scenarios whose solverSettings it cannot carry

    Code
      cat(conditionMessage(warning))
    Output
      ! The Excel scenario sheet has no solver-settings columns, so the solverSettings block of 1 scenario was not written: "aciclovir_iv".
      i Keep the JSON project as the source of truth for this scenario. A project re-imported from these workbooks solves it with the project's defaultSolverSettings, which the workbooks do carry, and in a parameter identification with the task's own simulationRunOptions on top. A setting none of these gives keeps the value stored in the model file.

# importProjectFromExcel reports an invalid DefaultSolverSettings sheet

    Code
      importProjectFromExcel(workbook, outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      ! defaultSolverSettings is not valid.
      x defaultSolverSettings sets 'relTol' in more than one row
      x defaultSolverSettings has a value with no setting in row 4 of the DefaultSolverSettings sheet
      x defaultSolverSettings has unknown setting 'reltol'; the settings are absTol, checkForNegativeValues, h0, hMax, hMin, mxStep, relTol, useJacobian
      x defaultSolverSettings$mxStep must be a single whole number between 1 and 2147483647
      x defaultSolverSettings$useJacobian must be TRUE or FALSE
      i Check the "DefaultSolverSettings" sheet of '<tmp-path>/Project.xlsx'.

# importProjectFromExcel aborts on a DefaultSolverSettings sheet without its columns

    Code
      importProjectFromExcel(workbook, outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error:
      x The "DefaultSolverSettings" sheet is missing required columns: Setting and Value.
      i Add them to the workbook, or re-export the project with `exportProjectToExcel()` to get a sheet with the columns this version reads.

# importProjectFromExcel aborts over an existing JSON project unless overwrite = TRUE

    Code
      suppressWarnings(importProjectFromExcel(testProjectExcelPath(), outputDir = out,
      silent = TRUE))
    Condition
      Error in `importProjectFromExcel()`:
      ! A JSON project already exists in '<tmp-path>'.
      x Re-importing replaces it with the Excel project and deletes any definitions that exist only on the JSON side.
      i Pass `overwrite = TRUE` to replace the existing JSON project with the Excel state, or import into a different `outputDir`.

# importProjectFromExcel refuses an NA path and TRUE / FALSE arguments that are not one value

    Code
      importProjectFromExcel(NA_character_)
    Condition
      Error in `importProjectFromExcel()`:
      ! `projectConfigPath` must not be `NA`.
    Code
      importProjectFromExcel("Project.xlsx", overwrite = NA)
    Condition
      Error in `importProjectFromExcel()`:
      ! `overwrite` must be a single `TRUE` or `FALSE`.
    Code
      importProjectFromExcel("Project.xlsx", silent = c(TRUE, FALSE))
    Condition
      Error in `importProjectFromExcel()`:
      ! `silent` must be a single `TRUE` or `FALSE`.
    Code
      importProjectFromExcel("Project.xlsx", copyAssets = NA)
    Condition
      Error in `importProjectFromExcel()`:
      ! `copyAssets` must be a single `TRUE` or `FALSE`.

# importProjectFromExcel checks its preconditions before reading the workbook

    Code
      importProjectFromExcel(unreadable, outputDir = out, silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      ! A JSON project already exists in '<tmp-path>'.
      x Re-importing replaces it with the Excel project and deletes any definitions that exist only on the JSON side.
      i Pass `overwrite = TRUE` to replace the existing JSON project with the Excel state, or import into a different `outputDir`.

---

    Code
      importProjectFromExcel(file.path(out, "Missing.xlsx"), outputDir = out, silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      ! File not found: '<tmp-path>'

# importProjectFromExcel names itself when the workbook cannot be read

    Code
      importProjectFromExcel(workbook, outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      ! '<tmp-path>/Project.xlsx' cannot be read as an Excel workbook.
      Caused by error in `utils::unzip()`:
      ! zip file '<tmp-path>/Project.xlsx' cannot be opened

# importProjectFromExcel names a project workbook with a damaged sheet

    Code
      importProjectFromExcel(workbook, outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      ! '<tmp-path>/Project.xlsx' cannot be read as an Excel workbook.
      Caused by error in `readExcel()`:
      ! Sheet 'Project': Invalid sheet xml

# importProjectFromExcel refuses the esqlabsR 5 snapshot JSON and writes nothing

    Code
      importProjectFromExcel(snapshot)
    Condition
      Error in `importProjectFromExcel()`:
      ! '<tmp-path>' cannot be read as an Excel workbook.

---

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.json"))
    Condition
      Error in `importProjectFromExcel()`:
      ! '<tmp-path>' cannot be read as an Excel workbook.

# importProjectFromExcel refuses any other file that is not an Excel file and writes nothing

    Code
      importProjectFromExcel(project$info$projectFilePath)
    Condition
      Error in `importProjectFromExcel()`:
      ! '<tmp-path>' cannot be read as an Excel workbook.

---

    Code
      importProjectFromExcel(broken)
    Condition
      Error in `importProjectFromExcel()`:
      ! '<tmp-path>' cannot be read as an Excel workbook.

---

    Code
      importProjectFromExcel(table)
    Condition
      Error in `importProjectFromExcel()`:
      ! '<tmp-path>' cannot be read as an Excel workbook.

# importProjectFromExcel refuses a workbook without a schemaVersion row and writes nothing

    Code
      importProjectFromExcel(test_path("data", "TestProjectV5",
        "ProjectConfiguration.xlsx"), outputDir = outputDir)
    Condition
      Error in `importProjectFromExcel()`:
      x 'data/TestProjectV5/ProjectConfiguration.xlsx' is not in the workbook layout of esqlabsR 6: its first sheet has no `schemaVersion` row.
      i Convert an esqlabsR 5 project with `convertProjectToV6()`.
      i For workbooks built by hand in the esqlabsR 6 layout, add a row with Property `schemaVersion` and Value `2.0`.

# importProjectFromExcel reads a schemaVersion of 2 as 2.0 and refuses other values

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x '<tmp-path>' is not in the workbook layout of esqlabsR 6: its first sheet has no `schemaVersion` row.
      i Convert an esqlabsR 5 project with `convertProjectToV6()`.
      i For workbooks built by hand in the esqlabsR 6 layout, add a row with Property `schemaVersion` and Value `2.0`.

---

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x The `schemaVersion` row of '<tmp-path>' has the value "3.1", but this version of esqlabsR reads workbooks of `schemaVersion` `2.0`.
      i Set the Value of the `schemaVersion` row to `2.0`.

# importProjectFromExcel stops when configurationsFolder is empty or names no folder

    Code
      importProjectFromExcel(file.path(empty, "ProjectConfiguration.xlsx"),
      outputDir = out)
    Condition
      Error in `importProjectFromExcel()`:
      ! Cannot import the project: the configurationsFolder in 'ProjectConfiguration.xlsx' is missing or does not exist.
    Code
      importProjectFromExcel(file.path(wrong, "ProjectConfiguration.xlsx"),
      outputDir = out)
    Condition
      Error in `importProjectFromExcel()`:
      ! Cannot import the project: the configurationsFolder in 'ProjectConfiguration.xlsx' is missing or does not exist.

# importProjectFromExcel aborts on an applications workbook without ApplicationProtocols

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x '<tmp-path>' has no "ApplicationProtocols" sheet, so it defines no application.
      i Add the sheet with the columns ApplicationId and ParameterSets, one row per application. Leave it without rows when the project has no application.

# importProjectFromExcel aborts on a parameter-identification workbook without PITasks

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x '<tmp-path>' has no PITasks sheet, so it holds no parameter-identification task to import.
      i List the tasks on a PITasks sheet, one row per task, as `exportProjectToExcel()` writes it.

# the individuals and populations import stay quiet on a sheet with no Protein Ontogenies column

    Code
      .parseExcelIndividuals(dplyr::tibble(Species = "Human", Gender = "MALE"))
    Condition
      Error:
      x The "IndividualBiometrics" sheet is missing required columns: IndividualId and Population.
      i Add them to the workbook, or re-export the project with `exportProjectToExcel()` to get a sheet with the columns this version reads.

---

    Code
      .parseExcelPopulations(dplyr::tibble(species = "Human"))
    Condition
      Error:
      x The "Demographics" sheet is missing required columns: PopulationName and population.
      i Add them to the workbook, or re-export the project with `exportProjectToExcel()` to get a sheet with the columns this version reads.

# importProjectFromExcel aborts on a dataFolder or dataFile outside the project

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = outputDir, silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x dataFolder "/srv/shared/Data" resolves outside the project folder.
      i It must stay under '<tmp-path>'. A project file cannot reference a path outside the project.

---

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = outputDir, silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x dataFolder "../Data" resolves outside the project folder.
      i It must stay under '<tmp-path>'. A project file cannot reference a path outside the project.

---

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = outputDir, silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x dataFile "../TestProject_TimeValuesData.xlsx" points outside dataFolder.
      i The data file is read from dataFolder. Move the file into that folder, or point dataFolder at the folder that holds it.

# importProjectFromExcel aborts on a sheet that is not a parameter sheet

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = outputDir, silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x Sheets of '<tmp-path>' are not parameter sheets:
      * Sheet "Indiv1" has no Container Path column.
      * Sheet "Notes {draft}" has no Container Path, Parameter Name, and Units columns.
      i Every sheet of the workbook, except "IndividualBiometrics" and "ApplicationProtocols", is a parameter set with the columns Container Path, Parameter Name, Value, and Units. Correct the column names, or remove the sheets from the workbook.

# importProjectFromExcel aborts on a parameter Value that is not a number

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = outputDir, silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x 2 Value cells in '<tmp-path>' do not hold a number:
      * Sheet "Protocol_250mg", row 4: "1,5".
      * Sheet "Protocol_250mg", row 5: "lower".
      i Enter a number, with "." as the decimal separator, or leave the cell empty.

# importProjectFromExcel aborts when two ids canonicalize to the same value

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `.canonicalizeId()`:
      ! Ids collide after canonicalization:
      x "Aciclovir_PVB" and "aciclovir_pvb" -> "aciclovir_pvb"
      i Two distinct ids that canonicalize to the same id are ambiguous; rename so they differ by more than case or forbidden characters.

# importProjectFromExcel aborts on two parameter sheets that canonicalize alike

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = outputDir, silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x Parameter-set ids are given by more than one sheet:
      * "global_settings": sheet "Global Settings" of 'ModelParameters.xlsx', sheet "Global_Settings" of 'ModelParameters.xlsx'.
      * "indiv1": sheet "INDIV1" of 'ModelParameters.xlsx', sheet "Indiv1" of 'Individuals.xlsx'.
      i Each sheet becomes a parameter set named after the sheet, in lowercase and with spaces and other characters an id cannot hold replaced by "_", and all parameter sets of a project share one list of ids. Rename the sheets so their names differ by more than that, and change the cells that name them.

# importProjectFromExcel rejects a projectFileName that is a path

    Code
      importProjectFromExcel(testProjectExcelPath(), outputDir = withr::local_tempdir(),
      silent = TRUE, projectFileName = "../Project.json")
    Condition
      Error in `importProjectFromExcel()`:
      ! `projectFileName` must be a single filename without path separators.
      x The name "../Project.json" contains a path separator or is "." / "..", so it could write outside `outputDir`.
      i Pass a single filename segment, for example "Project.json" (the default) or "MyStudy"; a .json extension is appended when the name does not already end in one.

# importProjectFromExcel keeps an observed-data file already in outputDir and says so

    Code
      writeLines(importAssetLines(importProjectFromExcel(file.path(projectDir,
        "ProjectConfiguration.xlsx"), outputDir = outputDir)))
    Output
      Warning: 1 observed-data file was not copied: 'TestProject_TimeValuesData.xlsx'. The new project already holds a file of that name and reads it instead (pass `overwrite = TRUE` to replace it).

# projectStatus() reports the Excel axis as NA (and warns) when the side-car is unreadable

    Code
      projectStatus(project, silent = FALSE)
    Message
      v No unsaved changes: the project matches the files on disk.
    Condition
      Warning:
      Cannot compare the Excel configuration files to the project.
      i The excel_in_sync status is reported as "NA".
      Caused by error in `.compareJsonToExcel()`:
      ! '<tmp-path>/Project.xlsx' cannot be read as an Excel workbook.
      Caused by error in `utils::unzip()`:
      ! zip file '<tmp-path>/Project.xlsx' cannot be opened

# .parseExcelScenarios aborts on an unparseable boolean cell

    Code
      .parseExcelScenarios(scenarioDf)
    Condition
      Error in `.toLogical()`:
      ! Cannot interpret SteadyState value "maybe" as a logical.
      i Use a boolean-like value ("TRUE"/"FALSE", "1"/"0", "Yes"/"No").

# .parseExcelScenarios aborts on a renamed required column

    Code
      .parseExcelScenarios(scenarioDf)
    Condition
      Error:
      x The "Scenarios" sheet is missing a required column: OutputPathsIds.
      i Add it to the workbook, or re-export the project with `exportProjectToExcel()` to get a sheet with the columns this version reads.

# .warnIncompleteObservedCurves names the affected combinations

    Code
      .warnIncompleteObservedCurves(list(list(id = "plasma", simulated = list(list(
        label = "sim")), observed = list(list(label = "obs"))), list(id = "urine",
        observed = list(list(label = "obs", dataSet = "d1"))), list(id = "fat",
        observed = list(list(label = "obs", dataSet = "")))))
    Condition
      Warning:
      ! 2 imported data combinations have an observed curve that names no data set: "plasma" and "fat".
      i The DataCombined sheet marked the row "observed" but left its dataSet cell empty, so there is nothing to resolve against. The row is kept as it was authored, not dropped.
      i `validateProject()` reports each one as a critical error until the cell is filled in Excel and the project imported again, or the curve is completed with `addDataCombined()`.

# initProject() writes all eight workbooks, each with its sheets and headers

    Code
      configurationColumns(dir)
    Output
      $Applications.xlsx
      $Applications.xlsx$ApplicationProtocols
      [1] "ApplicationId" "ParameterSets"
      
      
      $Individuals.xlsx
      $Individuals.xlsx$IndividualBiometrics
       [1] "IndividualId"       "Species"            "Population"        
       [4] "Gender"             "Weight [kg]"        "Height [cm]"       
       [7] "Age [year(s)]"      "Seed"               "Protein Ontogenies"
      [10] "ParameterSets"     
      
      
      $InitialConditions.xlsx
      $InitialConditions.xlsx$DefaultSet
      [1] "Container Path"      "Molecule Name"       "Is Present"         
      [4] "Value"               "Units"               "Scale Divisor"      
      [7] "Neg. Values Allowed"
      
      
      $ModelParameters.xlsx
      $ModelParameters.xlsx$DefaultSet
      [1] "Container Path" "Parameter Name" "Value"          "Units"         
      
      
      $ParameterIdentification.xlsx
      $ParameterIdentification.xlsx$PITasks
       [1] "taskId"                                            
       [2] "scenarios"                                         
       [3] "config.algorithm"                                  
       [4] "config.ciMethod"                                   
       [5] "config.printEvaluationFeedback"                    
       [6] "config.autoEstimateCI"                             
       [7] "config.simulationRunOptions.numberOfCores"         
       [8] "config.simulationRunOptions.checkForNegativeValues"
       [9] "config.objectiveFunction.type"                     
      [10] "config.objectiveFunction.residualWeightingMethod"  
      [11] "config.objectiveFunction.robustMethod"             
      [12] "config.objectiveFunction.scaleVar"                 
      [13] "config.objectiveFunction.linScaleCV"               
      [14] "config.objectiveFunction.logScaleSD"               
      
      $ParameterIdentification.xlsx$PIParameters
      [1] "taskId"     "id"         "scenarios"  "path"       "units"     
      [6] "minValue"   "maxValue"   "startValue"
      
      $ParameterIdentification.xlsx$PIOutputMappings
       [1] "taskId"       "id"           "scenarios"    "outputPath"   "observedData"
       [6] "scaling"      "xOffset"      "yOffset"      "xFactor"      "yFactor"     
      [11] "weight"      
      
      
      $Plots.xlsx
      $Plots.xlsx$DataCombined
       [1] "DataCombinedName" "dataType"         "label"            "scenario"        
       [5] "path"             "dataSet"          "group"            "xOffsets"        
       [9] "xOffsetsUnits"    "yOffsets"         "yOffsetsUnits"    "xScaleFactors"   
      [13] "yScaleFactors"   
      
      $Plots.xlsx$plotConfiguration
       [1] "plotId"        "dataCombined"  "plotType"      "title"        
       [5] "xUnit"         "yUnit"         "xAxisScale"    "yAxisScale"   
       [9] "xValuesLimits" "yValuesLimits" "aggregation"   "quantiles"    
      [13] "nsd"           "foldDistance"  "subtitle"     
      
      $Plots.xlsx$plotGrids
      [1] "plotGridId" "plots"      "title"      "subtitle"  
      
      
      $Populations.xlsx
      $Populations.xlsx$Demographics
       [1] "PopulationName"      "species"             "population"         
       [4] "numberOfIndividuals" "proportionOfFemales" "weightMin"          
       [7] "weightMax"           "weightUnit"          "heightMin"          
      [10] "heightMax"           "heightUnit"          "ageMin"             
      [13] "ageMax"              "ageUnit"             "BMIMin"             
      [16] "BMIMax"              "BMIUnit"             "seed"               
      [19] "Protein Ontogenies" 
      
      $Populations.xlsx$CSVPopulations
      [1] "PopulationName" "file"          
      
      
      $Scenarios.xlsx
      $Scenarios.xlsx$Scenarios
       [1] "Scenario_name"         "Label"                 "IndividualId"         
       [4] "PopulationId"          "ModelParameterSheets"  "InitialConditions"    
       [7] "ApplicationProtocol"   "SimulationTime"        "SimulationTimeUnit"   
      [10] "SteadyState"           "SteadyStateTime"       "SteadyStateTimeUnit"  
      [13] "OverwriteFormulasInSS" "ModelFile"             "OutputPathsIds"       
      
      $Scenarios.xlsx$OutputPaths
      [1] "OutputPathId" "OutputPath"  
      
      

# an export stops before it writes when two workbooks have the same file name

    Code
      exportProjectToExcel(shared, outputDir = out)
    Condition
      Error in `exportProjectToExcel()`:
      ! Cannot export two Excel workbooks to the same file.
      x modelParamsFile and individualsFile: 'Sets.xlsx' and 'sets.xlsx'.
      x scenariosFile and plotsFile: 'Scenarios.xlsx'.
      i In the excel settings of the project file, give each workbook its own name. Names that differ only in upper and lower case count as one name.

# an export stops before it writes when it cannot write a workbook under its name

    Code
      exportProjectToExcel(outsideFolder, outputDir = out)
    Condition
      Error in `exportProjectToExcel()`:
      x configurationsFolder "../Shared" resolves outside the project folder.
      i It must stay under '<tmp>/Study'. A project file cannot reference a path outside the project.
    Code
      exportProjectToExcel(outsideFile, outputDir = out)
    Condition
      Error in `exportProjectToExcel()`:
      x plotsFile "../Plots.xlsx" resolves outside the project folder.
      i It must stay under '<tmp>/Study/Configurations'. A project file cannot reference a path outside the project.
    Code
      exportProjectToExcel(oldFormat, outputDir = out)
    Condition
      Error in `exportProjectToExcel()`:
      ! The export writes only '.xlsx' workbooks.
      x modelParamsFile names 'MyParameters.xls'.
      i In the excel settings of the project file, give each workbook a name that ends in '.xlsx'.

# an export stops before it writes when the variable in its folder is not set

    Code
      exportProjectToExcel(literal, outputDir = out)
    Condition
      Error in `exportProjectToExcel()`:
      ! Cannot export the Excel workbooks to "${ESQLABSR_TEST_NOPE}".
      x The environment variable `ESQLABSR_TEST_NOPE` is not set.
      i Set it, for example with `Sys.setenv()`, or change configurationsFolder in the excel settings of the project file.

# exportProjectToExcel aborts over existing workbooks unless overwrite = TRUE

    Code
      exportProjectToExcel(project)
    Condition
      Error in `exportProjectToExcel()`:
      ! The export would replace files that already exist.
      x '<tmp>/Study/Trial.xlsx' and '<tmp>/Study/Workbooks/MyPlots.xlsx'. Changes made in these files would be lost.
      i Pass `overwrite = TRUE` to replace them, or export into a different `outputDir`.

# importProjectFromExcel stops when Populations.xlsx lacks one of its sheets

    Code
      .importCsvPopulationsSheet(NULL)
    Condition
      Error:
      x 'Populations.xlsx' has no "CSVPopulations" sheet.
      i Add the sheet with the columns PopulationName and file. Leave it without rows when the project has no population of this kind.

---

    Code
      importLegacyExcelProject(projectDir)
    Condition
      Error:
      x 'Populations.xlsx' has no "Demographics" sheet.
      i Add the sheet with the columns PopulationName, species, and population. Leave it without rows when the project has no population of this kind.

# importProjectFromExcel refuses a CSVPopulations sheet it cannot read

    Code
      .importCsvPopulationsSheet(data.frame(PopulationName = "Adults"))
    Condition
      Error:
      x The "CSVPopulations" sheet is missing a required column: file.
      i Add it to the workbook, or re-export the project with `exportProjectToExcel()` to get a sheet with the columns this version reads.

---

    Code
      .importCsvPopulationsSheet(data.frame(PopulationName = c("Adults", "Children"),
      file = c("Adults.csv", NA)))
    Condition
      Error:
      x The "CSVPopulations" sheet names no CSV file for population "Children".
      i Enter the name of the CSV file in the file column, relative to the populations folder, for example 'Adults.csv'.

---

    Code
      .importCsvPopulationsSheet(data.frame(PopulationName = "Adults", file = "../Adults.csv"))
    Condition
      Error:
      x Cannot read population "Adults" from the file given in the "CSVPopulations" sheet.
      Caused by error:
      ! `file` must name a file in the populations folder or one of its subfolders.
      x '../Adults.csv' is not a file in '<tmp-path>'.

# importProjectFromExcel refuses a population that is in both sheets

    Code
      .importCsvPopulationsSheet(data.frame(PopulationName = "adultpop", file = "Adults.csv"))
    Condition
      Error:
      x Population "adultpop" is in both the "Demographics" sheet and the "CSVPopulations" sheet.
      i Enter another PopulationName in the "CSVPopulations" sheet, and use it as PopulationId of the scenarios that read the CSV file.

# importProjectFromExcel refuses a population listed twice in the CSVPopulations sheet

    Code
      .importCsvPopulationsSheet(data.frame(PopulationName = c("Adults", "Children",
        "adults"), file = c("Adults.csv", "Children.csv", "Adults_2.csv")))
    Condition
      Error:
      x The "CSVPopulations" sheet lists population "adults" more than once.
      i Give each row its own PopulationName.

# exportProjectToExcel names the CSV files it wrote

    Code
      invisible(exportProjectToExcel(project, outputDir = withr::local_tempdir()))
    Message
      i Wrote the population added with `addPopulationObject()` to 'extended_adults.csv' in '<tmp-path>'.
      i The project itself is not saved. Use `saveProject()` to keep the population in it.

# exporting into another folder replaces a population CSV file only with overwrite

    Code
      exportProjectToExcel(kinds$project, outputDir = excelDir)
    Condition
      Error in `exportProjectToExcel()`:
      ! The export would replace a file that already exists.
      x '<tmp>/Study/Populations/extended_adults.csv'. Changes made in this file would be lost.
      i Pass `overwrite = TRUE` to replace it, or export into a different `outputDir`.

# an export never replaces a file in the project that the population does not own

    Code
      exportProjectToExcel(project, overwrite = TRUE)
    Condition
      Error in `exportProjectToExcel()`:
      x Population "extended_adults" would be saved to 'extended_adults.csv', but the populations folder already holds 'extended_adults.csv'.
      i Move or delete the existing file if no scenario needs it, or remove the population with `removePopulation()` and add the <Population> object again under another `id`.

# an export stops when another population reads the CSV file of a population object

    Code
      exportProjectToExcel(project, outputDir = excelDir, overwrite = TRUE)
    Condition
      Error in `exportProjectToExcel()`:
      x Population "extended_adults" would be saved to 'extended_adults.csv', but population "study_a" reads that file, so its individuals would change.
      i Remove population "extended_adults" with `removePopulation()` and add the <Population> object again under another `id`.

# exporting a population object asks for a populations folder

    Code
      exportProjectToExcel(project, outputDir = excelDir)
    Condition
      Error in `exportProjectToExcel()`:
      x Cannot write population "extended_adults" to a CSV file: the project names no populations folder.
      i Set the folder with `project$paths$populationsFolder <- "Populations"`, then try again.

