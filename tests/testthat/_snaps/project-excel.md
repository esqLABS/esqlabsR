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

# exportProjectToExcel aborts over existing workbooks unless overwrite = TRUE

    Code
      exportProjectToExcel(project, outputDir = excelOut, silent = TRUE)
    Condition
      Error in `exportProjectToExcel()`:
      ! Excel workbooks already exist in '<tmp-path>'.
      x Exporting overwrites 'Project.xlsx' and the 'Configurations' workbooks, discarding any hand-edits they carry.
      i Pass `overwrite = TRUE` to replace the existing workbooks, or export into a different `outputDir`.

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
      Error in `.parseExcelScenarios()`:
      ! The Scenarios sheet is missing required column: "OutputPathsIds".
      i Expected columns: "Scenario_name", "IndividualId", "PopulationId", "ReadPopulationFromCSV", "ModelParameterSheets", "ApplicationProtocol", "SimulationTime", "SimulationTimeUnit", "SteadyState", "SteadyStateTime", "SteadyStateTimeUnit", "ModelFile", and "OutputPathsIds".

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

# an application sheet named like a general set is renamed on import

    Code
      jsonPath <- importProjectFromExcel(file.path(projectDir,
        "ProjectConfiguration.xlsx"), outputDir = out, silent = TRUE)
    Condition
      Warning:
      ! 1 parameter set in 'Applications.xlsx' reuses an id that is already taken, so it was renamed:
      * "Global" -> "Global_2"
      i All parameter sets share one list of ids, whichever workbook holds them, so one sheet name cannot serve two sets. References made in 'Applications.xlsx' point at the renamed set; rename the sheet in Excel to choose the id yourself.

# exportProjectToExcel() stops on an application set named like the protocols sheet

    Code
      exportProjectToExcel(project, outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `exportProjectToExcel()`:
      ! Cannot export parameter set "applicationprotocols" as a sheet of 'Applications.xlsx':
      x The workbook already has the sheet "ApplicationProtocols", and Excel does not tell sheet names apart by case.
      i Create a set with another id (`addApplicationParameterSet()`, `addParameterEntry()`), name it in the applications that use this one (`setApplicationParameterSets()`), and remove this one (`removeParameterSet()`). Or move its file to the 'parameter-sets' folder, which exports it to 'ModelParameters.xlsx'.

# exportProjectToExcel() stops on an individual set named like the biometrics sheet

    Code
      exportProjectToExcel(project, outputDir = out, silent = TRUE)
    Condition
      Error in `exportProjectToExcel()`:
      ! Cannot export parameter set "individualbiometrics" as a sheet of 'Individuals.xlsx':
      x The workbook already has the sheet "IndividualBiometrics", and Excel does not tell sheet names apart by case.
      i Create a set with another id (`addIndividualParameterSet()`, `addParameterEntry()`), name it in the individuals that use this one (`setIndividual()`), and remove this one (`removeParameterSet()`). Or move its file to the 'parameter-sets' folder, which exports it to 'ModelParameters.xlsx'.

# a re-export removes Applications.xlsx and says so when no application set is left

    Code
      exportProjectToExcel(project, outputDir = out, overwrite = TRUE)
    Message
      i Removed 1 workbook of an earlier export that this project no longer fills: 'Applications.xlsx'.
        Its content is no longer in the project, so a re-import must not read it.

# a re-export stops when a workbook it should remove cannot be deleted

    Code
      exportProjectToExcel(project, outputDir = out, overwrite = TRUE)
    Message
      i Removed 1 workbook of an earlier export that this project no longer fills: 'ModelParameters.xlsx'.
        Its content is no longer in the project, so a re-import must not read it.
    Condition
      Error in `exportProjectToExcel()`:
      ! Failed to delete 1 workbook of an earlier export from the 'Configurations' folder.
      x 'Applications.xlsx'
      i The project no longer fills it, and a re-import would read its parameter sets. Delete it manually, or close the program that has it open, then export again.

