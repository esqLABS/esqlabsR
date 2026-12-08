# an excel source without sheets names itself when a sheet does not fit

    Code
      cat(rlang::cnd_message(cnd, inherit = FALSE))
    Output
      Could not load observed-data source "aciclovir_notes" from 'aciclovir_notes.xlsx'.
      i The source lists no sheets, so every sheet of the workbook is imported, and each sheet must fit the importer configuration.
      i If a sheet does not fit, such as a sheet of notes, list only the sheets to import in the source's sheets field.

# loadObservedData errors when an entry has invalid type

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      x Invalid type "invalid_type" in `observedData` entry.
      i Must be one of: "excel", "pkml", or "programmatic".

# loadObservedData warns on orphan programmatic sentinels (no in-memory DataSet)

    Code
      writeLines(conditionMessage(warning))
    Output
      ! No data found for observed-data source "x", so it is skipped.
      i A source of type `programmatic` is a <DataSet> added in R. Its data exists only in the R session that added it, until `saveProject()` saves it to a PKML file. This R session does not have it.
      i Add the <DataSet> again with `addObservedData()`, then save the project with `saveProject()` to keep its data in a PKML file.
      This warning is displayed once per session.

# loadObservedData gives one plural warning for several sources with no data

    Code
      writeLines(warnings)
    Output
      ! No data found for observed-data sources "pilot" and "trial", so they are skipped.
      i A source of type `programmatic` is a <DataSet> added in R. Its data exists only in the R session that added it, until `saveProject()` saves it to a PKML file. This R session does not have it.
      i Add the <DataSet>s again with `addObservedData()`, then save the project with `saveProject()` to keep their data in a PKML file.
      This warning is displayed once per session.

# loadObservedData errors when excel entry is missing required fields

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      ! `observedData` entry 1 (type "excel") is missing required field importerConfiguration.

# addObservedData rejects an entry that is neither a DataSet nor a list with a type

    Code
      addObservedData(project, entry = 42)
    Condition
      Error in `addObservedData()`:
      ! observedData entry must be a <DataSet> or a configuration list
    Code
      addObservedData(project, entry = list(file = "a.pkml"))
    Condition
      Error in `addObservedData()`:
      ! observedData entry must include a type field

# addObservedData asks for `id =` when the id comes before the source

    Code
      addObservedData(project, "scratch", scratch)
    Condition
      Error in `addObservedData()`:
      ! `entry` must be a <DataSet> or a list, not a string.
      i The source comes before the id. Pass the id by name: `addObservedData(project, entry, id = ...)`.
    Code
      addObservedData(project, "laskin_iv", list(type = "pkml", file = "laskin_iv.pkml"))
    Condition
      Error in `addObservedData()`:
      ! `entry` must be a <DataSet> or a list, not a string.
      i The source comes before the id. Pass the id by name: `addObservedData(project, entry, id = ...)`.

# addObservedData rejects a script entry

    Code
      addObservedData(project, entry = list(type = "script", file = "make_dataset.R"))
    Condition
      Error in `addObservedData()`:
      x Invalid type "script" in `observedData` entry.
      i Must be one of: "excel" or "pkml".

# loadObservedData errors when dataFolder is not declared

    Code
      loadObservedData(project)
    Condition
      Error in `.resolveDataPath()`:
      ! dataFolder is not declared in `filePaths`; cannot resolve 'x.pkml'.

# addObservedData rejects an under-specified config entry, naming every gap at once

    Code
      addObservedData(project, entry = list(type = "excel", file = "x.xlsx"))
    Condition
      Error in `addObservedData()`:
      ! `observedData` entry 2 (type "excel") is missing required field importerConfiguration.

---

    Code
      addObservedData(project, entry = list(type = "excel"))
    Condition
      Error in `addObservedData()`:
      ! `observedData` entry 2 (type "excel") is missing required fields file and importerConfiguration.

# a DataSet whose id is taken aborts, and overwrite replaces it under the same name

    Code
      addObservedData(project, entry = ds2)
    Condition
      Error in `addObservedData()`:
      ! observed-data source "prog_ds" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addObservedData checks a DataSet name against the names already loaded

    Code
      addObservedData(project, ospsuite::DataSet$new(name = "Digitized plasma"), id = "digitized_plasma_rerun")
    Condition
      Error in `addObservedData()`:
      x Another observed-data source already provides a data set named "Digitized plasma".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedData()`.

# a DataSet name known under another id aborts, also with overwrite

    Code
      addObservedData(project, rerun, id = "main")
    Condition
      Error in `addObservedData()`:
      x Another observed-data source already provides a data set named "Plasma cohort A".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedData()`.
    Code
      addObservedData(project, rerun, id = "main", overwrite = TRUE)
    Condition
      Error in `addObservedData()`:
      x Another observed-data source already provides a data set named "Plasma cohort A".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedData()`.

# addObservedData refuses a DataSet saved earlier under its id

    Code
      addObservedData(project, entry = scratch)
    Condition
      Error in `addObservedData()`:
      ! observed-data source "scratch_measurement" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedData(project, entry = scratch, overwrite = TRUE)
    Condition
      Error in `addObservedData()`:
      x The observed-data source "scratch_measurement" reads its data from a file, so a <DataSet> cannot replace it.
      i Remove it first with `removeObservedData()`, or add the <DataSet> under another `id`.

# addObservedData refuses a DataSet whose PKML file another source reads

    Code
      addObservedData(project, entry = ospsuite::DataSet$new(name = "Cohort B"))
    Condition
      Error in `addObservedData()`:
      x The <DataSet> would be saved to 'cohort_b.pkml', the data file of source "cohort_b_lab".
      i Pass another `id`, or remove that source with `removeObservedData()`.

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

# loadObservedData canonicalizes a source id as removeObservedData does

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

# loadObservedData warns only about a selected programmatic source with no data

    Code
      result <- loadObservedData(project, sources = "lost_cohort")
    Condition
      Warning:
      ! No data found for observed-data source "lost_cohort", so it is skipped.
      i A source of type `programmatic` is a <DataSet> added in R. Its data exists only in the R session that added it, until `saveProject()` saves it to a PKML file. This R session does not have it.
      i Add the <DataSet> again with `addObservedData()`, then save the project with `saveProject()` to keep its data in a PKML file.
      This warning is displayed once per session.

# a warning about selected sources leaves the warning of a full load

    Code
      selected <- loadObservedData(project, sources = "lost_cohort_a")
    Condition
      Warning:
      ! No data found for observed-data source "lost_cohort_a", so it is skipped.
      i A source of type `programmatic` is a <DataSet> added in R. Its data exists only in the R session that added it, until `saveProject()` saves it to a PKML file. This R session does not have it.
      i Add the <DataSet> again with `addObservedData()`, then save the project with `saveProject()` to keep its data in a PKML file.
      This warning is displayed once per session.
    Code
      full <- loadObservedData(project)
    Condition
      Warning:
      ! No data found for observed-data sources "lost_cohort_a" and "lost_cohort_b", so they are skipped.
      i A source of type `programmatic` is a <DataSet> added in R. Its data exists only in the R session that added it, until `saveProject()` saves it to a PKML file. This R session does not have it.
      i Add the <DataSet>s again with `addObservedData()`, then save the project with `saveProject()` to keep their data in a PKML file.
      This warning is displayed once per session.

# sources whose files share a name take one id, and the second add aborts

    Code
      addObservedData(project, entry = list(type = "pkml", file = "dirB/obs.pkml"))
    Condition
      Error in `addObservedData()`:
      ! observed-data source "obs" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedData(project, entry = list(type = "pkml", file = "data.pkml"))
    Condition
      Error in `addObservedData()`:
      ! observed-data source "data" already exists.
      i Pass `overwrite = TRUE` to replace it.

# saveProject aborts on a programmatic-to-PKML file collision

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x Saving a <DataSet> added in this session would overwrite the data file of another source: 'collide.pkml'.
      i The <DataSet> would be written to '<id>.pkml' in the data folder, a file another source already reads.
      i Remove the <DataSet>'s source with `removeObservedData()` and add it again under another `id`.

# saveProject aborts persisting a programmatic DataSet with no dataFolder

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x Cannot save the <DataSet> of observed-data source "nofolderset" added in this session: dataFolder is not declared in `filePaths`.
      i A <DataSet> added with `addObservedData()` is written to a PKML file under dataFolder on save. Declare dataFolder, then save again.

# addObservedData rejects a duplicate declared id

    Code
      addObservedData(project, entry = list(id = "obs", type = "pkml", file = "b.pkml"))
    Condition
      Error in `addObservedData()`:
      ! observed-data source "obs" already exists.
      i Pass `overwrite = TRUE` to replace it.

# the id argument wins over the entry's id, which wins over the source

    Code
      addObservedData(project, list(id = "laskin_entry", type = "pkml", file = "Laskin IV.pkml"),
      id = "laskin_argument")
      addObservedData(project, entry = list(id = "laskin_entry", type = "pkml", file = "Laskin IV.pkml"))
      addObservedData(project, entry = list(type = "pkml", file = "sub/Cohort B.pkml"))
      addObservedData(project, c(list(id = "group_b_entry"), groupB), id = "group_b_argument")
      addObservedData(project, entry = c(list(id = "group_b_entry"), groupB))
      addObservedData(project, entry = groupB)
      addObservedData(project, entry = ospsuite::DataSet$new(name = "Scratch measurement"))
      addObservedData(project, ospsuite::DataSet$new(name = "Pilot measurement"), id = "pilot")

# an id you give warns once when it is canonicalized

    Code
      addObservedData(project, list(type = "pkml", file = "laskin_iv.pkml"), id = "Laskin IV")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin IV" -> "laskin_iv"
    Code
      addObservedData(project, entry = list(id = "Laskin PO", type = "pkml", file = "laskin_po.pkml"))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin PO" -> "laskin_po"

# addObservedData rejects an id that is not a single non-empty string

    Code
      addObservedData(project, laskin, id = "")
    Condition
      Error in `addObservedData()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedData(project, laskin, id = NA_character_)
    Condition
      Error in `addObservedData()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedData(project, laskin, id = 2024)
    Condition
      Error in `addObservedData()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedData(project, laskin, id = c("laskin_iv", "laskin_po"))
    Condition
      Error in `addObservedData()`:
      ! `id` must be a non-empty string
    Code
      addObservedData(project, scratch, id = "")
    Condition
      Error in `addObservedData()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedData(project, scratch, id = NA_character_)
    Condition
      Error in `addObservedData()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedData(project, scratch, id = 2024)
    Condition
      Error in `addObservedData()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedData(project, scratch, id = c("laskin_iv", "laskin_po"))
    Condition
      Error in `addObservedData()`:
      ! `id` must be a non-empty string
    Code
      addObservedData(project, entry = list(id = 2024, type = "pkml", file = "a.pkml"))
    Condition
      Error in `addObservedData()`:
      ! `id` must be a non-empty character vector with no NA or empty element.

# addObservedData aborts when a source has nothing to take an id from

    Code
      addObservedData(project, entry = list(type = "pkml", file = 2024))
    Condition
      Error in `addObservedData()`:
      x Cannot take an id from this observed-data source.
      i Give it an `id`, or a file or <DataSet> name to take the id from.

# a config entry cannot overwrite a live programmatic source

    Code
      addObservedData(project, entry = list(id = "prog_src", type = "pkml", file = "x.pkml"),
      overwrite = TRUE)
    Condition
      Error in `addObservedData()`:
      ! observedData entry with id "prog_src" stands for a <DataSet> added in this session, so it cannot be overwritten with a configuration entry.
      i Remove it first with `removeObservedData()`, then add the configuration entry.

# a DataSet clashes with the id of another source

    Code
      addObservedData(project, entry = ospsuite::DataSet$new(name = "Cohort B"))
    Condition
      Error in `addObservedData()`:
      ! observed-data source "cohort_b" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedData(project, entry = ospsuite::DataSet$new(name = "cohort b"))
    Condition
      Error in `addObservedData()`:
      ! observed-data source "cohort_b" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedData(project, entry = ospsuite::DataSet$new(name = "Cohort B"),
      overwrite = TRUE)
    Condition
      Error in `addObservedData()`:
      x The observed-data source "cohort_b" reads its data from a file, so a <DataSet> cannot replace it.
      i Remove it first with `removeObservedData()`, or add the <DataSet> under another `id`.

# removeObservedData warns about the DataCombined and PI task using a removed Excel source

    Code
      removeObservedData(project, "aciclovir_timevaluesdata")
    Condition
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observedData "aciclovir_timevaluesdata" is still referenced by 1 dataCombined entry:
      * aciclovir_individual
      i Update or remove this dataCombined entry.
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observedData "aciclovir_timevaluesdata" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.

# removeObservedData names only the DataSets of a removed source that are still used

    Code
      removeObservedData(project, "aciclovir_timevaluesdata")
    Condition
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observedData "aciclovir_timevaluesdata" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.

# removeObservedData warns about a PI task fitting an unsaved programmatic DataSet

    Code
      removeObservedData(project, "aciclovir_plasma")
    Condition
      Warning:
      DataSet "Aciclovir plasma" of removed observedData "aciclovir_plasma" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.

# removeObservedData says it could not check a source whose file is missing

    Code
      removeObservedData(project, "aciclovir_plasma")
    Message
      ! Could not read the data of removed observedData "aciclovir_plasma", so it was not checked whether a dataCombined entry or a parameter identification task still uses it.
      i `validateProject()` reports a parameter identification task that uses a DataSet no longer in the project, and `createDataCombined()` such a dataCombined entry.

# removeObservedData reports each removed source of a batch in the order given

    Code
      removeObservedData(project, ids)
    Condition
      Warning:
      DataSet "Aciclovir plasma" of removed observedData "aciclovir_plasma" is still referenced by 1 dataCombined entry:
      * aciclovir_plasma
      i Update or remove this dataCombined entry.
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observedData "aciclovir_timevaluesdata" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.
    Message
      ! Could not read the data of removed observedData "aciclovir_urine", so it was not checked whether a dataCombined entry or a parameter identification task still uses it.
      i `validateProject()` reports a parameter identification task that uses a DataSet no longer in the project, and `createDataCombined()` such a dataCombined entry.

# the removeObservedData warnings agree in number with the DataSets they name

    Code
      cli::cli_warn(messages$observedDataRemovedUsedByDataCombined("cohorts.xlsx", c(
        "Cohort A", "Cohort B"), c("dc_a", "dc_b")))
    Condition
      Warning:
      DataSets "Cohort A" and "Cohort B" of removed observedData "cohorts.xlsx" are still referenced by 2 dataCombined entries:
      * dc_a and dc_b
      i Update or remove these dataCombined entries.
    Code
      cli::cli_warn(messages$observedDataRemovedUsedByPITasks("cohorts.xlsx", c(
        "Cohort A", "Cohort B"), c("fit_a", "fit_b")))
    Condition
      Warning:
      DataSets "Cohort A" and "Cohort B" of removed observedData "cohorts.xlsx" are still referenced by 2 parameter identification tasks:
      * fit_a and fit_b
      i Update the output mappings of these tasks.

# removeObservedData canonicalizes the id it is given

    Code
      removeObservedData(project, "Scratch measurement")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Scratch measurement" -> "scratch_measurement"

# removing a saved DataSet source warns about a dataCombined that names it

    Code
      removeObservedData(reloaded, "pilot")
    Condition
      Warning:
      DataSet "MyObs" of removed observedData "pilot" is still referenced by 1 dataCombined entry:
      * dc1
      i Update or remove this dataCombined entry.

# only the source holding the named data set warns on removal

    Code
      removeObservedData(project, "lab")
    Condition
      Warning:
      DataSet "Cohort B" of removed observedData "lab" is still referenced by 1 dataCombined entry:
      * cohort_b_plot
      i Update or remove this dataCombined entry.

# removing an Excel source warns once about every dataCombined naming its data sets

    Code
      removeObservedData(project, "aciclovir_timevaluesdata")
    Condition
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observedData "aciclovir_timevaluesdata" is still referenced by 2 dataCombined entries:
      * laskin_iv and laskin_iv_log
      i Update or remove these dataCombined entries.
      Warning:
      DataSet "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" of removed observedData "aciclovir_timevaluesdata" is still referenced by 1 parameter identification task:
      * aciclovirsimple
      i Update the output mappings of this task.

# a source that cannot be read is removed with a message that its uses were not checked

    Code
      removeObservedData(project, "cohort_b")
    Message
      ! Could not read the data of removed observedData "cohort_b", so it was not checked whether a dataCombined entry or a parameter identification task still uses it.
      i `validateProject()` reports a parameter identification task that uses a DataSet no longer in the project, and `createDataCombined()` such a dataCombined entry.

# a DataSet renamed after the add is matched by its current name

    Code
      removeObservedData(project, "pilot")
    Condition
      Warning:
      DataSet "Renamed" of removed observedData "pilot" is still referenced by 1 dataCombined entry:
      * dc1
      i Update or remove this dataCombined entry.

# removing two referenced sources in one call warns once per source

    Code
      removeObservedData(project, c("pilot", "main"))
    Condition
      Warning:
      DataSet "MyObs" of removed observedData "pilot" is still referenced by 1 dataCombined entry:
      * dc1
      i Update or remove this dataCombined entry.
      Warning:
      DataSet "Main study" of removed observedData "main" is still referenced by 1 dataCombined entry:
      * dc2
      i Update or remove this dataCombined entry.

# a programmatic source without its DataSet is removed with a message that its uses were not checked

    Code
      removeObservedData(project, "scratch_measurement")
    Message
      ! Could not read the data of removed observedData "scratch_measurement", so it was not checked whether a dataCombined entry or a parameter identification task still uses it.
      i `validateProject()` reports a parameter identification task that uses a DataSet no longer in the project, and `createDataCombined()` such a dataCombined entry.

# an observed-data record without an id in a project file aborts the load

    Code
      loadProject(tmp)
    Condition
      Error in `.keyedTreeRecordId()`:
      ! A definition file for kind observedData has no usable id.
      x id must be a single non-empty string (it names the definition and its file).

---

    Code
      loadProject(tmp)
    Condition
      Error in `.keyedTreeRecordId()`:
      ! A definition file for kind observedData has no usable id.
      x id must be a single non-empty string (it names the definition and its file).

# two observed-data records with one id in a project file abort the load

    Code
      loadProject(tmp)
    Condition
      Error in `.parseObservedDataTree()`:
      x More than one observed-data source in the project file has the id "laskin_iv".
      i Each source needs its own id. Change the id of all but one of them.

# a DataSet replaces a programmatic source with no data only with overwrite

    Code
      addObservedData(project, entry = scratch)
    Condition
      Error in `addObservedData()`:
      ! observed-data source "scratch_measurement" already exists.
      i Pass `overwrite = TRUE` to replace it.

# a DataSet overwrite is refused when another source provides its name

    Code
      addObservedData(project, entry = lower, overwrite = TRUE)
    Condition
      Error in `addObservedData()`:
      x Another observed-data source already provides a data set named "cohort b".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedData()`.

# a DataSet overwrite is refused when another source reads its PKML file

    Code
      addObservedData(project, entry = lower, overwrite = TRUE)
    Condition
      Error in `addObservedData()`:
      x The <DataSet> would be saved to 'cohort_b.pkml', the data file of source "cohort_b_lab".
      i Pass another `id`, or remove that source with `removeObservedData()`.

# print.ObservedDataSource renders the source declaration

    Code
      print(project$definitions$observedData[[1]])
    Output
      <ObservedDataSource>
        * Id: aciclovir_timevaluesdata
        * Type: excel
        * File: Aciclovir_TimeValuesData.xlsx
        * Importer Configuration: esqlabs_dataImporter_configuration.xml
        * Sheets: Laskin 1982.Group A

# print.ObservedDataSource says an excel source without sheets loads all sheets

    Code
      print(project$definitions$observedData[[1]])
    Output
      <ObservedDataSource>
        * Id: aciclovir_timevaluesdata
        * Type: excel
        * File: Aciclovir_TimeValuesData.xlsx
        * Importer Configuration: esqlabs_dataImporter_configuration.xml
        * Sheets: all sheets

# printing the observedData section lists the declaration ids

    Code
      print(project$definitions$observedData)
    Output
      <DefinitionList>
      observedData (2 definitions):
        * aciclovir_timevaluesdata
        * simulated_plasma

