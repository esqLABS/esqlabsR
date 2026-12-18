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
      importProjectFromExcel(test_path("data", "TestProjectExcel",
        "ProjectConfiguration.xlsx"), outputDir = outputDir)
    Condition
      Error in `importProjectFromExcel()`:
      x 'data/TestProjectExcel/ProjectConfiguration.xlsx' is not in the workbook layout of esqlabsR 6: its first sheet has no `schemaVersion` row.
      i Convert an esqlabsR 5 project with `convertProjectToV6()`.
      i For workbooks built by hand in the esqlabsR 6 layout, add a row with Property `schemaVersion` and Value `2.0`.

# exportProjectToExcel aborts over existing workbooks unless overwrite = TRUE

    Code
      exportProjectToExcel(project, outputDir = excelOut, silent = TRUE)
    Condition
      Error in `exportProjectToExcel()`:
      ! Excel workbooks already exist in '<tmp-path>'.
      x Exporting overwrites 'Project.xlsx' and the 'Configurations' workbooks, discarding any hand-edits they carry.
      i Pass `overwrite = TRUE` to replace the existing workbooks, or export into a different `outputDir`.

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

# importProjectFromExcel names the sheets of the individuals and applications workbooks it does not read

    Code
      importProjectFromExcel(file.path(projectDir, "ProjectConfiguration.xlsx"),
      outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Warning:
      ! 2 sheets of '<tmp-path>' were not read: "Indiv1" and "Indiv2".
      i Only the IndividualBiometrics sheet of this workbook is read. Put parameter sets in the model-parameters workbook, one sheet per set, and name them in the ParameterSets column.
      Warning:
      ! 1 sheet of '<tmp-path>' was not read: "Aciclovir_iv_250mg".
      i Only the ApplicationProtocols sheet of this workbook is read. Put parameter sets in the model-parameters workbook, one sheet per set, and name them in the ParameterSets column.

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
      outputDir = withr::local_tempdir(), silent = TRUE)
    Condition
      Error in `importProjectFromExcel()`:
      x Sheets of '<tmp-path>' give the same parameter-set id:
      * "Global Settings" and "Global_Settings" -> "global_settings"
      i Each sheet becomes a parameter set named after the sheet, in lowercase and with spaces and other characters an id cannot hold replaced by "_". Rename the sheets so their names differ by more than that.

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

