# an excel source without sheets names itself when a sheet does not fit

    Code
      cat(rlang::cnd_message(cnd, inherit = FALSE))
    Output
      Could not load observed-data source "aciclovir_notes" from 'aciclovir_notes.xlsx'.
      i The source lists no sheets, so every sheet of the workbook is imported, and each sheet must fit the importer configuration.
      i If a sheet does not fit, such as a sheet of notes, list only the sheets to import in the source's sheets field.

# loadObservedData and getObservedDataNames error when an entry has invalid type

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      x Invalid type "invalid_type" in an observed-data source.
      i Must be one of: "excel" or "pkml".
    Code
      getObservedDataNames(project)
    Condition
      Error in `getObservedDataNames()`:
      x Invalid type "invalid_type" in an observed-data source.
      i Must be one of: "excel" or "pkml".

# loadObservedData errors when excel entry is missing required fields

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      ! Observed-data source 1 (type "excel") is missing required field importerConfiguration.

# loadObservedData errors when a pkml source file is missing

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      ! Observed-data source file not found: '<dataFolder>/no-such-file.pkml'.

# loadObservedData errors when an excel source file is missing

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      ! Observed-data source file not found: '<data>/Aciclovir_TimeValuesData.xlsx'.

# loadObservedData errors when the importer configuration of an excel source is missing

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      ! Observed-data source file not found: '<data>/esqlabs_dataImporter_configuration.xml'.

# loadObservedData rejects an observed-data file that escapes the data folder

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      x file "../../../../etc/passwd" resolves outside the project folder.
      i It must stay under '<project>/Data'. A project file cannot reference a path outside the project.

# addObservedDataSource rejects an entry that is neither a DataSet nor a list with a type

    Code
      addObservedDataSource(project, entry = 42)
    Condition
      Error in `addObservedDataSource()`:
      ! An observed-data source must be a <DataSet> or a configuration list
    Code
      addObservedDataSource(project, entry = list(file = "a.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! An observed-data source must include a type field

# addObservedDataSource asks for `id =` when the id comes before the source

    Code
      addObservedDataSource(project, "scratch", scratch)
    Condition
      Error in `addObservedDataSource()`:
      ! `entry` must be a <DataSet> or a list, not a string.
      i The source comes before the id. Pass the id by name: `addObservedDataSource(project, entry, id = ...)`.
    Code
      addObservedDataSource(project, "laskin_iv", list(type = "pkml", file = "laskin_iv.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! `entry` must be a <DataSet> or a list, not a string.
      i The source comes before the id. Pass the id by name: `addObservedDataSource(project, entry, id = ...)`.

# addObservedDataSource rejects a script entry

    Code
      addObservedDataSource(project, entry = list(type = "script", file = "make_dataset.R"))
    Condition
      Error in `addObservedDataSource()`:
      x Invalid type "script" in an observed-data source.
      i Must be one of: "excel" or "pkml".

# loadObservedData errors when dataFolder is not declared

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      ! dataFolder is not declared in `filePaths`; cannot resolve 'x.pkml'.

# addObservedDataSource rejects an under-specified config entry, naming every gap at once

    Code
      addObservedDataSource(project, entry = list(type = "excel", file = "x.xlsx"))
    Condition
      Error in `addObservedDataSource()`:
      ! Observed-data source 2 (type "excel") is missing required field importerConfiguration.

---

    Code
      addObservedDataSource(project, entry = list(type = "excel"))
    Condition
      Error in `addObservedDataSource()`:
      ! Observed-data source 2 (type "excel") is missing required fields file and importerConfiguration.

# a DataSet whose id is taken aborts, and overwrite replaces it under the same name

    Code
      addObservedDataSource(project, entry = ds2)
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "prog_ds" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addObservedDataSource checks a DataSet name against the names already loaded

    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Digitized plasma"),
      id = "digitized_plasma_rerun")
    Condition
      Error in `addObservedDataSource()`:
      x Another observed-data source already provides a data set named "Digitized plasma".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedDataSource()`.

# a DataSet name known under another id aborts, also with overwrite

    Code
      addObservedDataSource(project, rerun, id = "main")
    Condition
      Error in `addObservedDataSource()`:
      x Another observed-data source already provides a data set named "Plasma cohort A".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedDataSource()`.
    Code
      addObservedDataSource(project, rerun, id = "main", overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x Another observed-data source already provides a data set named "Plasma cohort A".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedDataSource()`.

# a DataSet saved earlier is replaced with overwrite under the same name

    Code
      addObservedDataSource(project, entry = scratch)
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "scratch_measurement" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addObservedDataSource refuses a DataSet whose PKML file another source reads

    Code
      addObservedDataSource(project, entry = ospsuite::DataSet$new(name = "Cohort B"))
    Condition
      Error in `addObservedDataSource()`:
      x The <DataSet> would be saved to 'cohort_b.pkml', the data file of source "cohort_b_lab".
      i Pass another `id`. Removing that source with `removeObservedDataSource()` leaves 'cohort_b.pkml' in the data folder, so it must also be moved or deleted before a <DataSet> can be saved there.

# loadObservedData aborts on an unknown source id, listing the ids

    Code
      loadObservedData(project, sources = c("aciclovir_timevaluesdata", "laskin_po"))
    Condition
      Error in `loadObservedData()`:
      ! Unknown `sources`: "laskin_po". Available: "aciclovir_timevaluesdata", "digitized_plasma_session", "digitized_plasma", and "cohort_b_export".

---

    Code
      emptyProject$loadObservedData(sources = "laskin_po")
    Condition
      Error:
      ! Unknown `sources`: "laskin_po". The project has no observed-data sources specified.

# loadObservedData rejects sources that are not source ids

    Code
      loadObservedData(project, sources = NA_character_)
    Condition
      Error in `loadObservedData()`:
      ! `sources` must be a character vector with no NA or empty element.
    Code
      loadObservedData(project, sources = 1L)
    Condition
      Error in `loadObservedData()`:
      ! `sources` must be a character vector with no NA or empty element.
    Code
      loadObservedData(project, sources = "")
    Condition
      Error in `loadObservedData()`:
      ! `sources` must be a character vector with no NA or empty element.

# loadObservedData canonicalizes a source id as removeObservedDataSource does

    Code
      result <- loadObservedData(project, sources = "Laskin IV")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin IV" -> "laskin_iv"

# loadObservedData aborts on two spellings of one source id

    Code
      loadObservedData(project, sources = c("Laskin_IV", "laskin_iv"))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin_IV" -> "laskin_iv"
      Error in `loadObservedData()`:
      ! Ids collide after canonicalization:
      x "Laskin_IV" and "laskin_iv" -> "laskin_iv"
      i Two distinct ids that canonicalize to the same id are ambiguous; rename so they differ by more than case or forbidden characters.

# getObservedDataNames aborts on a named source that cannot be read

    Code
      getObservedDataNames(project, sources = c("aciclovir_timevaluesdata",
        "cohort_b_export"))
    Condition
      Error in `getObservedDataNames()`:
      ! Observed-data source file not found: '<data>/cohort_b_export.pkml'.

# getObservedDataNames canonicalizes a source id as loadObservedData does

    Code
      dataSetNames <- getObservedDataNames(project, sources = "Laskin IV")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin IV" -> "laskin_iv"

---

    Code
      getObservedDataNames(project, sources = c("Laskin_IV", "laskin_iv"))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin_IV" -> "laskin_iv"
      Error in `getObservedDataNames()`:
      ! Ids collide after canonicalization:
      x "Laskin_IV" and "laskin_iv" -> "laskin_iv"
      i Two distinct ids that canonicalize to the same id are ambiguous; rename so they differ by more than case or forbidden characters.

# names found by separate calls still abort on a name two sources provide

    Code
      getObservedDataNames(project)
    Condition
      Error in `getObservedDataNames()`:
      x Duplicate observed-data set name across sources: "Digitized plasma".
      i Each loaded <DataSet> must have a unique name; rename the source or the data set.

# sources whose files share a name take one id, and the second add aborts

    Code
      addObservedDataSource(project, entry = list(type = "pkml", file = "dirB/obs.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "obs" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedDataSource(project, entry = list(type = "pkml", file = "data.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "data" already exists.
      i Pass `overwrite = TRUE` to replace it.

# a config entry that reads the file of a pending DataSet aborts the add

    Code
      addObservedDataSource(project, list(type = "pkml", file = "collide.pkml"), id = "other")
    Condition
      Error in `addObservedDataSource()`:
      x Saving the project writes the <DataSet> of source "collide" to 'collide.pkml', the file this entry reads.
      i Use another file, or remove that source with `removeObservedDataSource()`.

# addObservedDataSource refuses a DataSet when there is no dataFolder

    Code
      addObservedDataSource(project, entry = ds)
    Condition
      Error in `addObservedDataSource()`:
      x Cannot add the <DataSet> as observed-data source "nofolderset": dataFolder is not declared in `filePaths`.
      i Saving the project writes the <DataSet> to 'nofolderset.pkml' in the data folder. Declare dataFolder, then add the <DataSet> again.

# saveProject refuses a folder in place of a DataSet's data file

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x Cannot write the data of observed-data source "trial" to '<dataFolder>/trial.pkml'.
      i Check that the data folder can be written to, then save again. The <DataSet> stays in the project until a save succeeds.

# a pending DataSet whose temporary copy is gone says so

    Code
      loadObservedData(project, "trial")
    Condition
      Error in `loadObservedData()`:
      x The unsaved data of observed-data source "trial" is gone.
      i The project kept it in a temporary file, which was deleted. Add the <DataSet> again with `addObservedDataSource()` and `overwrite = TRUE`, then save the project.
    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x The unsaved data of observed-data source "trial" is gone.
      i The project kept it in a temporary file, which was deleted. Add the <DataSet> again with `addObservedDataSource()` and `overwrite = TRUE`, then save the project.

# print(project) counts the unsaved observed-data sources

    Code
      print(project$definitions)
    Output
      
      -- Definitions -----------------------------------------------------------------
        * Scenarios: 4
        * Individuals: 1
        * Populations: 1
        * Parameter Sets: 4
        * Initial Conditions: 1
        * Applications: 1
        * Output Paths: 2
        * Observed Data Sources: 2 (1 unsaved)
        * Parameter Identification: 1

# loadObservedDataSets aborts on a named data set two sources provide

    Code
      project$loadObservedDataSets("Digitized plasma")
    Condition
      Error:
      x Duplicate observed-data set name across sources: "Digitized plasma".
      i Each loaded <DataSet> must have a unique name; rename the source or the data set.

# loadObservedDataSets aborts on a data set not found while a source cannot be read

    Code
      project$loadObservedDataSets(c(testObservedDataId, "Cohort B plasma"))
    Condition
      Error:
      x Observed data set "Cohort B plasma" not found.
      ! Observed-data source "cohort_b_export" could not be read, and this data set may be in it.
      Caused by error:
      ! Observed-data source file not found: '<data>/cohort_b_export.pkml'.

---

    Code
      project$loadObservedDataSets(c("Cohort B plasma", "Cohort C plasma"))
    Condition
      Error:
      x Observed data sets "Cohort B plasma" and "Cohort C plasma" not found.
      ! Observed-data sources "cohort_b_export" and "cohort_c_export" could not be read, and these data sets may be in them.
      i The error below is from "cohort_b_export".
      Caused by error:
      ! Observed-data source file not found: '<data>/cohort_b_export.pkml'.

# addObservedDataSource rejects a duplicate declared id

    Code
      addObservedDataSource(project, entry = list(id = "obs", type = "pkml", file = "b.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "obs" already exists.
      i Pass `overwrite = TRUE` to replace it.

# the id argument wins over the entry's id, which wins over the source

    Code
      addObservedDataSource(project, list(id = "laskin_entry", type = "pkml", file = "Laskin IV.pkml"),
      id = "laskin_argument")
      addObservedDataSource(project, entry = list(id = "laskin_entry", type = "pkml",
        file = "Laskin IV.pkml"))
      addObservedDataSource(project, entry = list(type = "pkml", file = "sub/Cohort B.pkml"))
      addObservedDataSource(project, c(list(id = "group_b_entry"), groupB), id = "group_b_argument")
      addObservedDataSource(project, entry = c(list(id = "group_b_entry"), groupB))
      addObservedDataSource(project, entry = groupB)
      addObservedDataSource(project, entry = ospsuite::DataSet$new(name = "Scratch measurement"))
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Pilot measurement"),
      id = "pilot")

# an id you give warns once when it is canonicalized

    Code
      addObservedDataSource(project, list(type = "pkml", file = "laskin_iv.pkml"),
      id = "Laskin IV")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin IV" -> "laskin_iv"
    Code
      addObservedDataSource(project, entry = list(id = "Laskin PO", type = "pkml",
        file = "laskin_po.pkml"))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin PO" -> "laskin_po"

# addObservedDataSource rejects an id that is not a single non-empty string

    Code
      addObservedDataSource(project, laskin, id = "")
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedDataSource(project, laskin, id = NA_character_)
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedDataSource(project, laskin, id = 2024)
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedDataSource(project, laskin, id = c("laskin_iv", "laskin_po"))
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty string
    Code
      addObservedDataSource(project, scratch, id = "")
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedDataSource(project, scratch, id = NA_character_)
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedDataSource(project, scratch, id = 2024)
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedDataSource(project, scratch, id = c("laskin_iv", "laskin_po"))
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty string
    Code
      addObservedDataSource(project, entry = list(id = 2024, type = "pkml", file = "a.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty character vector with no NA or empty element.

# addObservedDataSource aborts when a source has nothing to take an id from

    Code
      addObservedDataSource(project, entry = list(type = "pkml", file = 2024))
    Condition
      Error in `addObservedDataSource()`:
      x Cannot take an id from this observed-data source.
      i Give it an `id`, or a file or <DataSet> name to take the id from.

# a DataSet clashes with the id of another source

    Code
      addObservedDataSource(project, entry = ospsuite::DataSet$new(name = "Cohort B"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "cohort_b" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedDataSource(project, entry = ospsuite::DataSet$new(name = "cohort b"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "cohort_b" already exists.
      i Pass `overwrite = TRUE` to replace it.

# removeObservedDataSource warns and skips a not-found id in the batch

    Code
      removeObservedDataSource(project, c("one", "ghost"))
    Condition
      Warning:
      Observed-data source "ghost" not found; no-op.
    Message
      ! Could not read the data of removed observed-data source "one", so it was not checked whether a dataCombined entry or a parameter identification task still uses it.
      i `validateProject()` reports a parameter identification task that uses a DataSet no longer in the project, and `createDataCombined()` such a dataCombined entry.

# removeObservedDataSource warns about the DataCombined and PI task using a removed Excel source

    Code
      removeObservedDataSource(project, "aciclovir_timevaluesdata")
    Condition
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observed-data source "aciclovir_timevaluesdata" is still referenced by 1 dataCombined entry:
      * aciclovir_individual
      i Update or remove this dataCombined entry.
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observed-data source "aciclovir_timevaluesdata" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.

# removeObservedDataSource names only the DataSets of a removed source that are still used

    Code
      removeObservedDataSource(project, "aciclovir_timevaluesdata")
    Condition
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observed-data source "aciclovir_timevaluesdata" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.

# removeObservedDataSource warns about a PI task fitting an unsaved DataSet

    Code
      removeObservedDataSource(project, "aciclovir_plasma")
    Condition
      Warning:
      DataSet "Aciclovir plasma" of removed observed-data source "aciclovir_plasma" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.

# removeObservedDataSource says it could not check a source whose file is missing

    Code
      removeObservedDataSource(project, "aciclovir_plasma")
    Message
      ! Could not read the data of removed observed-data source "aciclovir_plasma", so it was not checked whether a dataCombined entry or a parameter identification task still uses it.
      i `validateProject()` reports a parameter identification task that uses a DataSet no longer in the project, and `createDataCombined()` such a dataCombined entry.

# removeObservedDataSource reports each removed source of a batch in the order given

    Code
      removeObservedDataSource(project, ids)
    Condition
      Warning:
      DataSet "Aciclovir plasma" of removed observed-data source "aciclovir_plasma" is still referenced by 1 dataCombined entry:
      * aciclovir_plasma
      i Update or remove this dataCombined entry.
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observed-data source "aciclovir_timevaluesdata" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.
    Message
      ! Could not read the data of removed observed-data source "aciclovir_urine", so it was not checked whether a dataCombined entry or a parameter identification task still uses it.
      i `validateProject()` reports a parameter identification task that uses a DataSet no longer in the project, and `createDataCombined()` such a dataCombined entry.

# the removeObservedDataSource warnings agree in number with the DataSets they name

    Code
      cli::cli_warn(messages$observedDataRemovedUsedByDataCombined("cohorts.xlsx", c(
        "Cohort A", "Cohort B"), c("dc_a", "dc_b")))
    Condition
      Warning:
      DataSets "Cohort A" and "Cohort B" of removed observed-data source "cohorts.xlsx" are still referenced by 2 dataCombined entries:
      * dc_a and dc_b
      i Update or remove these dataCombined entries.
    Code
      cli::cli_warn(messages$observedDataRemovedUsedByPITasks("cohorts.xlsx", c(
        "Cohort A", "Cohort B"), c("fit_a", "fit_b")))
    Condition
      Warning:
      DataSets "Cohort A" and "Cohort B" of removed observed-data source "cohorts.xlsx" are still referenced by 2 parameter identification tasks:
      * fit_a and fit_b
      i Update the output mappings of these tasks.

# removeObservedDataSource canonicalizes the id it is given

    Code
      removeObservedDataSource(project, "Scratch measurement")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Scratch measurement" -> "scratch_measurement"

# removing a saved DataSet source warns about a dataCombined that names it

    Code
      removeObservedDataSource(reloaded, "pilot")
    Condition
      Warning:
      DataSet "MyObs" of removed observed-data source "pilot" is still referenced by 1 dataCombined entry:
      * dc1
      i Update or remove this dataCombined entry.

# only the source holding the named data set warns on removal

    Code
      removeObservedDataSource(project, "lab")
    Condition
      Warning:
      DataSet "Cohort B" of removed observed-data source "lab" is still referenced by 1 dataCombined entry:
      * cohort_b_plot
      i Update or remove this dataCombined entry.

# removing an Excel source warns once about every dataCombined naming its data sets

    Code
      removeObservedDataSource(project, "aciclovir_timevaluesdata")
    Condition
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observed-data source "aciclovir_timevaluesdata" is still referenced by 2 dataCombined entries:
      * laskin_iv and laskin_iv_log
      i Update or remove these dataCombined entries.
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observed-data source "aciclovir_timevaluesdata" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.

# a source that cannot be read is removed with a message that its uses were not checked

    Code
      removeObservedDataSource(project, "cohort_b")
    Message
      ! Could not read the data of removed observed-data source "cohort_b", so it was not checked whether a dataCombined entry or a parameter identification task still uses it.
      i `validateProject()` reports a parameter identification task that uses a DataSet no longer in the project, and `createDataCombined()` such a dataCombined entry.

# a DataSet renamed after the add is matched by the name it was added with

    Code
      removeObservedDataSource(project, "pilot")
    Condition
      Warning:
      DataSet "MyObs" of removed observed-data source "pilot" is still referenced by 1 dataCombined entry:
      * dc1
      i Update or remove this dataCombined entry.

# removing two referenced sources in one call warns once per source

    Code
      removeObservedDataSource(project, c("pilot", "main"))
    Condition
      Warning:
      DataSet "MyObs" of removed observed-data source "pilot" is still referenced by 1 dataCombined entry:
      * dc1
      i Update or remove this dataCombined entry.
      Warning:
      DataSet "Main study" of removed observed-data source "main" is still referenced by 1 dataCombined entry:
      * dc2
      i Update or remove this dataCombined entry.

# an observed-data record without an id in a project file aborts the load

    Code
      loadProject(tmp)
    Condition
      Error in `.keyedTreeRecordId()`:
      ! A definition file for kind observedDataSources has no usable id.
      x id must be a single non-empty string (it names the definition and its file).

---

    Code
      loadProject(tmp)
    Condition
      Error in `.keyedTreeRecordId()`:
      ! A definition file for kind observedDataSources has no usable id.
      x id must be a single non-empty string (it names the definition and its file).

# two observed-data records with one id in a project file abort the load

    Code
      loadProject(tmp)
    Condition
      Error in `.parseObservedDataTree()`:
      x More than one observed-data source in the project file has the id "laskin_iv".
      i Each source needs its own id. Change the id of all but one of them.

# a DataSet is refused when the data folder holds its file unread

    Code
      addObservedDataSource(project, scratch)
    Condition
      Error in `addObservedDataSource()`:
      x The data folder already holds 'cohort_b.pkml', which no observed-data source of the project reads. Saving the <DataSet> would overwrite it.
      i Pass another `id`, or move or delete the file.
      i To replace the data of a source, add the new <DataSet> with `overwrite = TRUE` while the source is still in the project: removing a source leaves its file in the data folder.
    Code
      addObservedDataSource(project, cohortC)
    Condition
      Error in `addObservedDataSource()`:
      x The data folder already holds 'Cohort_C.pkml', which no observed-data source of the project reads. Saving the <DataSet> to 'cohort_c.pkml' would overwrite it on Windows and macOS, which do not tell file names apart by case.
      i Pass another `id`, or move or delete the file.
      i To replace the data of a source, add the new <DataSet> with `overwrite = TRUE` while the source is still in the project: removing a source leaves its file in the data folder.

# a DataSet is refused when another project's file is in a shared data folder

    Code
      addObservedDataSource(project, rerun)
    Condition
      Error in `addObservedDataSource()`:
      x The data folder already holds 'phase_1_trial.pkml', which no observed-data source of the project reads. Saving the <DataSet> would overwrite it.
      i Pass another `id`, or move or delete the file.
      i To replace the data of a source, add the new <DataSet> with `overwrite = TRUE` while the source is still in the project: removing a source leaves its file in the data folder.

# a removed DataSet source cannot be added again while its file is there

    Code
      addObservedDataSource(project, replacement, id = "trial")
    Condition
      Error in `addObservedDataSource()`:
      x The data folder already holds 'trial.pkml', which no observed-data source of the project reads. Saving the <DataSet> would overwrite it.
      i Pass another `id`, or move or delete the file.
      i To replace the data of a source, add the new <DataSet> with `overwrite = TRUE` while the source is still in the project: removing a source leaves its file in the data folder.

# a refused DataSet overwrite leaves the unsaved DataSet in place

    Code
      addObservedDataSource(project, corrected, id = "trial", overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The data folder already holds 'trial.pkml', which no observed-data source of the project reads. Saving the <DataSet> would overwrite it.
      i Pass another `id`, or move or delete the file.

# a DataSet is refused when the file of the source it replaces differs in case

    Code
      addObservedDataSource(project, corrected, id = "trial", overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The data folder holds 'Trial.pkml', whose name differs only in case from 'trial.pkml', the file the source reads. Windows and macOS treat such names as one file, so saving the <DataSet> there would overwrite it.
      i If it holds the data of this source, rename it to 'trial.pkml'. Otherwise move or delete it.

# saveProject refuses a DataSet whose data folder changed to one holding its file

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x Saving the <DataSet> of source "trial" would overwrite a file in the data folder.
      * The data folder already holds 'trial.pkml', which no observed-data source of the project reads. Saving the <DataSet> would overwrite it.
      i Move or delete the file, or remove the source and add its <DataSet> again under another `id`.

# saveProject writes nothing when a DataSet's file appears after the add

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x Saving the <DataSet> of source "trial" would overwrite a file in the data folder.
      * The data folder already holds 'Trial.pkml', which no observed-data source of the project reads. Saving the <DataSet> to 'trial.pkml' would overwrite it on Windows and macOS, which do not tell file names apart by case.
      i Move or delete the file, or remove the source and add its <DataSet> again under another `id`.

# a DataSet overwrite is refused when another source provides its name

    Code
      addObservedDataSource(project, entry = lower, overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x Another observed-data source already provides a data set named "cohort b".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedDataSource()`.

# a DataSet overwrite is refused when another source reads its PKML file

    Code
      addObservedDataSource(project, entry = lower, overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The <DataSet> would be saved to 'cohort_b.pkml', the data file of source "cohort_b_lab".
      i Pass another `id`. Removing that source with `removeObservedDataSource()` leaves 'cohort_b.pkml' in the data folder, so it must also be moved or deleted before a <DataSet> can be saved there.

# a DataSet replacing an Excel source is refused while the data folder holds its file

    Code
      addObservedDataSource(project, remeasured, id = sourceId, overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The data folder already holds 'aciclovir_timevaluesdata.pkml', which no observed-data source of the project reads. Saving the <DataSet> would overwrite it.
      i Pass another `id`, or move or delete the file.

# a DataSet is refused when the replaced source reads its file under another case

    Code
      addObservedDataSource(project, corrected, id = "trial", overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The data folder holds 'Trial.pkml', the file the replaced source reads. Saving the <DataSet> to 'trial.pkml' would overwrite it on Windows and macOS, which do not tell file names apart by case, but the file would keep the name 'Trial.pkml'. The project would then name 'trial.pkml', a file Linux cannot find.
      i Pass another `id`, or move or delete the file.

# a DataSet is refused with the general message when its file is also there under its own name

    Code
      addObservedDataSource(project, corrected, id = "trial", overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The data folder already holds 'trial.pkml', which no observed-data source of the project reads. Saving the <DataSet> would overwrite it.
      i Pass another `id`, or move or delete the file.

# print.ObservedDataSource renders the source

    Code
      print(project$definitions$observedDataSources[[1]])
    Output
      <ObservedDataSource>
        * Id: aciclovir_timevaluesdata
        * Type: excel
        * File: Aciclovir_TimeValuesData.xlsx
        * Importer Configuration: esqlabs_dataImporter_configuration.xml
        * Sheets: Laskin 1982.Group A

# print.ObservedDataSource says an excel source without sheets loads all sheets

    Code
      print(project$definitions$observedDataSources[[1]])
    Output
      <ObservedDataSource>
        * Id: aciclovir_timevaluesdata
        * Type: excel
        * File: Aciclovir_TimeValuesData.xlsx
        * Importer Configuration: esqlabs_dataImporter_configuration.xml
        * Sheets: all sheets

# printing the observedDataSources section lists the source ids

    Code
      print(project$definitions$observedDataSources)
    Output
      <DefinitionList>
      observedDataSources (2 definitions):
        * aciclovir_timevaluesdata
        * simulated_plasma

