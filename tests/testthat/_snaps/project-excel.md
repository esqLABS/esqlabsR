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
      ! '<tmp-path>/Project.xlsx' is not a readable Excel project file.
      i It must be a valid .xlsx workbook (the project's 'Project.xlsx').
      Caused by error in `utils::unzip()`:
      ! zip file '<tmp-path>/Project.xlsx' cannot be opened

# importProjectFromExcel refuses the esqlabsR 5 snapshot JSON and writes nothing

    Code
      importProjectFromExcel(snapshot)
    Condition
      Error in `importProjectFromExcel()`:
      x '<tmp-path>' is not an Excel file. `importProjectFromExcel()` reads the 'Project.xlsx' or 'ProjectConfiguration.xlsx' workbook of a project.

---

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.json"))
    Condition
      Error in `importProjectFromExcel()`:
      x '<tmp-path>' is not an Excel file. `importProjectFromExcel()` reads the 'Project.xlsx' or 'ProjectConfiguration.xlsx' workbook of a project.

# importProjectFromExcel refuses any other file that is not an Excel file and writes nothing

    Code
      importProjectFromExcel(project$info$projectFilePath)
    Condition
      Error in `importProjectFromExcel()`:
      x '<tmp-path>' is not an Excel file. `importProjectFromExcel()` reads the 'Project.xlsx' or 'ProjectConfiguration.xlsx' workbook of a project.

---

    Code
      importProjectFromExcel(broken)
    Condition
      Error in `importProjectFromExcel()`:
      x '<tmp-path>' is not an Excel file. `importProjectFromExcel()` reads the 'Project.xlsx' or 'ProjectConfiguration.xlsx' workbook of a project.

---

    Code
      importProjectFromExcel(table)
    Condition
      Error in `importProjectFromExcel()`:
      x '<tmp-path>' is not an Excel file. `importProjectFromExcel()` reads the 'Project.xlsx' or 'ProjectConfiguration.xlsx' workbook of a project.

# importProjectFromExcel reads no workbook when the project names no configurationsFolder

    Code
      importProjectFromExcel(file.path(work, "ProjectConfiguration.xlsx"), outputDir = out)
    Message
      Imported '<tmp-path>' into the JSON project '<tmp-path>'.
      -- Definitions -----------------------------------------------------------------
        * Observed Data Sources: 1
      11 sections imported no definitions: applications, dataCombined, individuals, initialConditions, outputPaths, parameterIdentification, parameterSets, plotGrids, plots, populations, and scenarios.
    Condition
      Warning:
      1 folder named by the project configuration was not copied: 'PopulationsCSV'. It is absent from the Excel project, points outside it, or already holds files in the new project (pass `overwrite = TRUE` to replace it). A definition pointing into it will not resolve until you place it in the new project.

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

# an unpairable ontogeny declaration warns instead of dropping it in silence

    Code
      indiv <- .parseExcelIndividuals(.legacyOntogenyIndividual("Indiv1",
        "CYP3A4,CYP2D6", "CYP3A4"))
    Condition
      Warning:
      ! The protein ontogenies of individual "Indiv1" are not imported: the Protein and Ontogeny columns cannot be paired.
      i 2 proteins against 1 ontogeny; each protein needs exactly one ontogeny.
      i Fix the workbook, or write the pairs into a single Protein Ontogenies cell as "Protein:Ontogeny,Protein:Ontogeny".

---

    Code
      pop <- .parseExcelPopulations(.legacyOntogenyPopulation("Pop1", "CYP3A4", NA))
    Condition
      Warning:
      ! The protein ontogenies of population "Pop1" are not imported: the Protein and Ontogeny columns cannot be paired.
      i 1 protein against 0 ontogenies; each protein needs exactly one ontogeny.
      i Fix the workbook, or write the pairs into a single Protein Ontogenies cell as "Protein:Ontogeny,Protein:Ontogeny".

# importProjectFromExcel aborts when two ids canonicalize to the same value

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `.canonicalizeId()`:
      ! Ids collide after canonicalization:
      x "Aciclovir_PVB" and "aciclovir_pvb" -> "aciclovir_pvb"
      i Two distinct ids that canonicalize to the same id are ambiguous; rename so they differ by more than case or forbidden characters.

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

# importProjectFromExcel warns naming each renamed duplicate parameter set

    Code
      cat(renameWarning)
    Output
      ! 1 parameter set in 'Individuals.xlsx' reuses an id that is already taken, so it was renamed:
      * "Global" -> "Global_2"
      i All parameter sets share one list of ids, whichever workbook holds them, so one sheet name cannot serve two sets. References made in 'Individuals.xlsx' point at the renamed set; rename the sheet in Excel to choose the id yourself.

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
      ! '<tmp-path>/Project.xlsx' is not a readable Excel project file.
      i It must be a valid .xlsx workbook (the project's 'Project.xlsx').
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
      [13] "ageMax"              "BMIMin"              "BMIMax"             
      [16] "BMIUnit"             "seed"                "Protein Ontogenies" 
      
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
      x modelParamsFile and individualsFile: 'Sets.xlsx'.
      x scenariosFile and plotsFile: 'Scenarios.xlsx'.
      i In the excel settings of the project file, give each workbook its own name.
    Code
      exportProjectToExcel(topLevel, outputDir = out)
    Condition
      Error in `exportProjectToExcel()`:
      ! Cannot export two Excel workbooks to the same file.
      x scenariosFile: 'project.xlsx', which is also the top-level workbook.
      i In the excel settings of the project file, give each workbook its own name.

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
      ! The export would replace an Excel file that already exists.
      x '<tmp>/Study/Workbooks/MyPlots.xlsx'. Changes made in this file would be lost.
      i Pass `overwrite = TRUE` to replace it, or export into a different `outputDir`.

---

    Code
      exportProjectToExcel(project)
    Condition
      Error in `exportProjectToExcel()`:
      ! The export would replace Excel files that already exist.
      x '<tmp>/Study/Trial.xlsx' and '<tmp>/Study/Workbooks/MyPlots.xlsx'. Changes made in these files would be lost.
      i Pass `overwrite = TRUE` to replace them, or export into a different `outputDir`.

# a project with only CSV populations survives an Excel export and import

    Code
      names(sheets$Demographics)
    Output
       [1] "PopulationName"      "species"             "population"         
       [4] "numberOfIndividuals" "proportionOfFemales" "weightMin"          
       [7] "weightMax"           "weightUnit"          "heightMin"          
      [10] "heightMax"           "heightUnit"          "ageMin"             
      [13] "ageMax"              "BMIMin"              "BMIMax"             
      [16] "BMIUnit"             "seed"                "Protein Ontogenies" 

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
      x The CSV file 'extended_adults.csv' already exists in '<tmp-path>'.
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

