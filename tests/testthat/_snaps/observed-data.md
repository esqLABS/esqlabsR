# loadObservedData errors when an entry has invalid type

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      x Invalid type "invalid_type" in an observed-data source.
      i Must be one of: "excel", "pkml", or "programmatic".

# loadObservedData warns on orphan programmatic sentinels (no in-memory DataSet)

    Code
      writeLines(conditionMessage(warning))
    Output
      ! No data found for observed-data source "x", so it is skipped.
      i A source of type `programmatic` is a <DataSet> added in R. Its data exists only in the R session that added it, until `saveProject()` saves it to a PKML file. This R session does not have it.
      i Add the <DataSet> again with `addObservedDataSource()`, then save the project with `saveProject()` to keep its data in a PKML file.
      This warning is displayed once per session.

# the warning for sources with no data uses the plural for several

    Code
      cli::cli_warn(messages$observedDataProgrammaticUnresolved(c("pilot", "trial")))
    Condition
      Warning:
      ! No data found for observed-data sources "pilot" and "trial", so they are skipped.
      i A source of type `programmatic` is a <DataSet> added in R. Its data exists only in the R session that added it, until `saveProject()` saves it to a PKML file. This R session does not have it.
      i Add the <DataSet>s again with `addObservedDataSource()`, then save the project with `saveProject()` to keep their data in a PKML file.

# loadObservedData errors when excel entry is missing required fields

    Code
      loadObservedData(project)
    Condition
      Error in `loadObservedData()`:
      ! Observed-data source 1 (type "excel") is missing required fields importerConfiguration and sheets.

# addObservedDataSource rejects an entry that is neither a DataSet nor a list with a type

    Code
      addObservedDataSource(project, 42)
    Condition
      Error in `addObservedDataSource()`:
      ! An observed-data source must be a <DataSet> or a configuration list
    Code
      addObservedDataSource(project, list(file = "a.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! An observed-data source must include a type field

# addObservedDataSource rejects a script entry

    Code
      addObservedDataSource(project, list(type = "script", file = "make_dataset.R"))
    Condition
      Error in `addObservedDataSource()`:
      x Invalid type "script" in an observed-data source.
      i Must be one of: "excel" or "pkml".

# loadObservedData errors when dataFolder is not declared

    Code
      loadObservedData(project)
    Condition
      Error in `.resolveDataPath()`:
      ! dataFolder is not declared in `filePaths`; cannot resolve 'x.pkml'.

# addObservedDataSource rejects an under-specified config entry, naming every gap at once

    Code
      addObservedDataSource(project, list(type = "excel", file = "x.xlsx"))
    Condition
      Error in `addObservedDataSource()`:
      ! Observed-data source 2 (type "excel") is missing required fields importerConfiguration and sheets.

---

    Code
      addObservedDataSource(project, list(type = "excel"))
    Condition
      Error in `addObservedDataSource()`:
      ! Observed-data source 2 (type "excel") is missing required fields file, importerConfiguration, and sheets.

# addObservedDataSource rejects a duplicate config entry file

    Code
      addObservedDataSource(project, list(type = "excel", file = "Aciclovir_TimeValuesData.xlsx",
        importerConfiguration = "esqlabs_dataImporter_configuration.xml", sheets = list(
          "Laskin 1982.Group A")))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "aciclovir_timevaluesdata" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addObservedDataSource aborts on a duplicate DataSet name, replaces with overwrite

    Code
      addObservedDataSource(project, ds2)
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "prog_ds" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addObservedDataSource with a DataSet reads no other source's file

    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Scratch measurement"))
    Message
      i Added the <DataSet> "Scratch measurement" as observed-data source "scratch_measurement". It lives in this session until you save.
      i Declare a dataFolder in `filePaths` before saving: `saveProject()` writes it to a PKML file there so it survives a reload, and aborts if no data folder is declared.

# addObservedDataSource checks a DataSet name against the names already loaded

    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Digitized plasma"),
      id = "digitized_plasma_rerun")
    Condition
      Error in `addObservedDataSource()`:
      x Another observed-data source already provides a data set named "Digitized plasma".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedDataSource()`.

# addObservedDataSource aborts on the name of a DataSet added in this session

    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Scratch measurement"),
      id = "scratch_rerun")
    Condition
      Error in `addObservedDataSource()`:
      x Another observed-data source already provides a data set named "Scratch measurement".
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

# addObservedDataSource refuses a DataSet saved earlier under its id

    Code
      addObservedDataSource(project, scratch)
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "scratch_measurement" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedDataSource(project, scratch, overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The observed-data source "scratch_measurement" reads its data from a file, so a <DataSet> cannot replace it.
      i Remove it first with `removeObservedDataSource()`, or add the <DataSet> under another `id`.

# addObservedDataSource refuses a DataSet whose PKML file another source reads

    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Cohort B"))
    Condition
      Error in `addObservedDataSource()`:
      x The <DataSet> would be saved to 'cohort_b.pkml', the data file of another source.
      i Pass another `id`.
    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Cohort B"),
      overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The <DataSet> would be saved to 'cohort_b.pkml', the data file of another source.
      i Pass another `id`.

# a DataSet name inside a PKML source not loaded yet aborts the next load

    Code
      suppressWarnings(suppressMessages(loadObservedData(project)))
    Condition
      Error in `loadObservedData()`:
      x Duplicate observed-data set name across sources: "Digitized plasma".
      i Each loaded <DataSet> must have a unique name; rename the source or the data set.

# loadObservedData aborts on an unknown source id, listing the ids

    Code
      loadObservedData(project, sources = c("aciclovir_timevaluesdata", "laskin_po"))
    Condition
      Error in `loadObservedData()`:
      ! Unknown `sources`: "laskin_po". Available: "aciclovir_timevaluesdata", "digitized_plasma", "cohort_b_export", and "digitized_plasma_session".

---

    Code
      emptyProject$loadObservedData(sources = "laskin_po")
    Condition
      Error:
      ! Unknown `sources`: "laskin_po". The project has no observed-data sources.

# loadObservedData rejects sources that are not source ids

    Code
      loadObservedData(project, sources = NA_character_)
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

# loadObservedData warns only about a selected programmatic source with no data

    Code
      result <- loadObservedData(project, sources = "lost_cohort")
    Condition
      Warning:
      ! No data found for observed-data source "lost_cohort", so it is skipped.
      i A source of type `programmatic` is a <DataSet> added in R. Its data exists only in the R session that added it, until `saveProject()` saves it to a PKML file. This R session does not have it.
      i Add the <DataSet> again with `addObservedDataSource()`, then save the project with `saveProject()` to keep its data in a PKML file.
      This warning is displayed once per session.

# a warning about selected sources leaves the warning of a full load

    Code
      result <- loadObservedData(project)
    Condition
      Warning:
      ! No data found for observed-data sources "lost_cohort_a" and "lost_cohort_b", so they are skipped.
      i A source of type `programmatic` is a <DataSet> added in R. Its data exists only in the R session that added it, until `saveProject()` saves it to a PKML file. This R session does not have it.
      i Add the <DataSet>s again with `addObservedDataSource()`, then save the project with `saveProject()` to keep their data in a PKML file.
      This warning is displayed once per session.

# sources whose files share a name take one id, and the second add aborts

    Code
      addObservedDataSource(project, list(type = "pkml", file = "dirB/obs.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "obs" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedDataSource(project, list(type = "pkml", file = "data.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "data" already exists.
      i Pass `overwrite = TRUE` to replace it.

# saveProject aborts on a programmatic-to-PKML file collision

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x Saving a <DataSet> added in this session would overwrite the data file of another source: 'collide.pkml'.
      i The <DataSet> would be written to '<id>.pkml' in the data folder, a file another source already reads.
      i Remove the <DataSet>'s source with `removeObservedDataSource()` and add it again under another `id`.

# saveProject keeps the data file of a source filed under another id

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x Saving a <DataSet> added in this session would overwrite the data file of another source: 'cohort_b.pkml'.
      i The <DataSet> would be written to '<id>.pkml' in the data folder, a file another source already reads.
      i Remove the <DataSet>'s source with `removeObservedDataSource()` and add it again under another `id`.

# saveProject aborts persisting a programmatic DataSet with no dataFolder

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x Cannot save the <DataSet> of observed-data source "nofolderset" added in this session: dataFolder is not declared in `filePaths`.
      i A <DataSet> added with `addObservedDataSource()` is written to a PKML file under dataFolder on save. Declare dataFolder, then save again.

# saveProject refuses a DataSet that shares its id with another source before writing it

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      x Two observed-data sources would be saved to the same definition file 'cohort_b.json'.
      i Each source is saved to a file named after its id. Give the sources distinct ids, or remove one with `removeObservedDataSource()`.

# addObservedDataSource rejects a duplicate declared id

    Code
      addObservedDataSource(project, list(id = "obs", type = "pkml", file = "b.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "obs" already exists.
      i Pass `overwrite = TRUE` to replace it.

# the id argument wins over the entry's id, which wins over the source

    Code
      addObservedDataSource(project, list(id = "laskin_entry", type = "pkml", file = "Laskin IV.pkml"),
      id = "laskin_argument")
      addObservedDataSource(project, list(id = "laskin_entry", type = "pkml", file = "Laskin IV.pkml"))
      addObservedDataSource(project, list(type = "pkml", file = "sub/Cohort B.pkml"))
      addObservedDataSource(project, c(list(id = "group_b_entry"), groupB), id = "group_b_argument")
      addObservedDataSource(project, c(list(id = "group_b_entry"), groupB))
      addObservedDataSource(project, groupB)
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Scratch measurement"))
    Message
      i Added the <DataSet> "Scratch measurement" as observed-data source "scratch_measurement". It lives in this session until you save.
      i On `saveProject()` it is written to 'scratch_measurement.pkml' under the data folder, so it survives a reload.
    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Pilot measurement"),
      id = "pilot")
    Message
      i Added the <DataSet> "Pilot measurement" as observed-data source "pilot". It lives in this session until you save.
      i On `saveProject()` it is written to 'pilot.pkml' under the data folder, so it survives a reload.

# an id you give warns once when it is canonicalized, a taken one never

    Code
      addObservedDataSource(project, list(type = "pkml", file = "laskin_iv.pkml"),
      id = "Laskin IV")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin IV" -> "laskin_iv"
    Code
      addObservedDataSource(project, list(id = "Laskin PO", type = "pkml", file = "laskin_po.pkml"))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Laskin PO" -> "laskin_po"

# addObservedDataSource rejects an id that is not a single non-empty string

    Code
      addObservedDataSource(project, list(id = 2024, type = "pkml", file = "a.pkml"))
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty character vector with no NA or empty element.
    Code
      addObservedDataSource(project, list(type = "pkml", file = "a.pkml"), id = c(
        "laskin_iv", "laskin_po"))
    Condition
      Error in `addObservedDataSource()`:
      ! `id` must be a non-empty string
    Code
      addObservedDataSource(project, list(type = "pkml", file = 2024))
    Condition
      Error in `addObservedDataSource()`:
      x Cannot take an id from this observed-data source.
      i Give it an `id`, or a file or <DataSet> name to take the id from.

# a config entry cannot overwrite a live programmatic source

    Code
      addObservedDataSource(project, list(id = "prog_src", type = "pkml", file = "x.pkml"),
      overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      ! Observed-data source with id "prog_src" stands for a <DataSet> added in this session, so it cannot be overwritten with a configuration entry.
      i Remove it first with `removeObservedDataSource()`, then add the configuration entry.

# a DataSet clashes with the id of another source

    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Cohort B"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "cohort_b" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "cohort b"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "cohort_b" already exists.
      i Pass `overwrite = TRUE` to replace it.
    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "Cohort B"),
      overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The observed-data source "cohort_b" reads its data from a file, so a <DataSet> cannot replace it.
      i Remove it first with `removeObservedDataSource()`, or add the <DataSet> under another `id`.

# removeObservedDataSource finds a source by the DataSet name its id was taken from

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
      Removed observed-data source "pilot" is still referenced by 1 dataCombined entry:
      * dc1
      i These dataCombined entries now have a dangling reference. Update or remove them.

# only the source holding the named data set warns on removal

    Code
      removeObservedDataSource(project, "lab")
    Condition
      Warning:
      Removed observed-data source "lab" is still referenced by 1 dataCombined entry:
      * cohort_b_plot
      i These dataCombined entries now have a dangling reference. Update or remove them.

# removing an Excel source warns once about every dataCombined naming its data sets

    Code
      removeObservedDataSource(project, "aciclovir_timevaluesdata")
    Condition
      Warning:
      Removed observed-data source "aciclovir_timevaluesdata" is still referenced by 2 dataCombined entries:
      * laskin_iv and laskin_iv_log
      i These dataCombined entries now have a dangling reference. Update or remove them.

# a DataSet renamed after the add is matched by its current name

    Code
      removeObservedDataSource(project, "pilot")
    Condition
      Warning:
      Removed observed-data source "pilot" is still referenced by 1 dataCombined entry:
      * dc1
      i These dataCombined entries now have a dangling reference. Update or remove them.

# removing two referenced sources in one call warns once per source

    Code
      removeObservedDataSource(project, c("pilot", "main"))
    Condition
      Warning:
      Removed observed-data source "pilot" is still referenced by 1 dataCombined entry:
      * dc1
      i These dataCombined entries now have a dangling reference. Update or remove them.
      Warning:
      Removed observed-data source "main" is still referenced by 1 dataCombined entry:
      * dc2
      i These dataCombined entries now have a dangling reference. Update or remove them.

# removeObservedDataSource mutates memory only; a surviving collision aborts saveProject()

    Code
      saveProject(project)
    Condition
      Error in `.serializeObservedDataSet()`:
      x Two observed-data sources would be saved to the same definition file 'obs.json'.
      i Each source is saved to a file named after its id. Give the sources distinct ids, or remove one with `removeObservedDataSource()`.

# every observed-data source stores its id first and the section is keyed by it

    Code
      project$definitions$observedDataSources[["cohort_b"]]$file <- "other.pkml"
    Condition
      Error in `[[<-`:
      ! observedDataSources is read-only and cannot be assigned into.
      i To change a definition, edit its '.json' file or use an authoring function (e.g. `addScenario()` / `setScenario()` / `removeScenario()` and their per-section siblings).
      i To edit one record, read it, change the copy, then re-submit it with an authoring function: `sc <- project$definitions$scenarios[["id"]]; sc$field <- value; setScenario(project, "id", ...)`.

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

# a DataSet replaces a programmatic source with no data only with overwrite

    Code
      addObservedDataSource(project, scratch)
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "scratch_measurement" already exists.
      i Pass `overwrite = TRUE` to replace it.

# a DataSet whose name gives the id of another DataSet aborts

    Code
      addObservedDataSource(project, ospsuite::DataSet$new(name = "cohort"))
    Condition
      Error in `addObservedDataSource()`:
      ! observed-data source "cohort" already exists.
      i Pass `overwrite = TRUE` to replace it.

# a DataSet overwrite is refused when another source provides its name

    Code
      addObservedDataSource(project, lower, overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x Another observed-data source already provides a data set named "cohort b".
      i Each data set needs a unique name. Rename the <DataSet>, or remove the other source with `removeObservedDataSource()`.

# a DataSet overwrite is refused when another source reads its PKML file

    Code
      addObservedDataSource(project, lower, overwrite = TRUE)
    Condition
      Error in `addObservedDataSource()`:
      x The <DataSet> would be saved to 'cohort_b.pkml', the data file of another source.
      i Pass another `id`.

# print.ObservedDataSource renders the source declaration

    Code
      print(project$definitions$observedDataSources[[1]])
    Output
      <ObservedDataSource>
        * Id: aciclovir_timevaluesdata
        * Type: excel
        * File: Aciclovir_TimeValuesData.xlsx
        * Importer Configuration: esqlabs_dataImporter_configuration.xml
        * Sheets: Laskin 1982.Group A

# printing the observedDataSources section lists the declaration ids

    Code
      print(project$definitions$observedDataSources)
    Output
      <DefinitionList>
      observedDataSources (2 definitions):
        * aciclovir_timevaluesdata
        * simulated_plasma

# loading a project that keeps its sources in the earlier folder aborts

    Code
      loadProject(file.path(dir, "Project.json"))
    Condition
      Error:
      ! 'Project.json' was saved by an earlier development version of esqlabsR, which used other names for observed-data sources.
      x The project's 'definitions' folder has the subfolder 'observed-data'.
      i Rename the subfolder to 'observed-data-sources'.

# loading a Project.json with the earlier observed-data key aborts

    Code
      loadProject(path)
    Condition
      Error:
      ! 'Project.json' was saved by an earlier development version of esqlabsR, which used other names for observed-data sources.
      x The file uses the key observedData.
      i Rename the key to observedDataSources.

# loading a project with the earlier folder and key aborts naming both

    Code
      loadProject(path)
    Condition
      Error:
      ! 'Project.json' was saved by an earlier development version of esqlabsR, which used other names for observed-data sources.
      x The file uses the key observedData.
      i Rename the key to observedDataSources.
      x The project's 'definitions' folder has the subfolder 'observed-data'.
      i Rename the subfolder to 'observed-data-sources'.

# loading a project with both the earlier and the current names aborts

    Code
      loadProject(path)
    Condition
      Error:
      ! 'Project.json' was saved by an earlier development version of esqlabsR, which used other names for observed-data sources.
      x The file uses both the key observedData and the key observedDataSources.
      i Move the sources listed under observedData to observedDataSources, then delete the key observedData.
      x The project's 'definitions' folder has both the subfolder 'observed-data' and the subfolder 'observed-data-sources'.
      i Move the definition files from 'observed-data' to 'observed-data-sources', then delete 'observed-data'.

# loading a project whose earlier key lists sources next to the current folder aborts

    Code
      loadProject(path)
    Condition
      Error:
      ! 'Project.json' was saved by an earlier development version of esqlabsR, which used other names for observed-data sources.
      x The file lists sources under the key observedData, but the project's 'definitions' folder already has the subfolder 'observed-data-sources', which is read instead.
      i Save each source listed under observedData as its own definition file '<id>.json' in 'observed-data-sources', then delete the key observedData.

# loading an inline project file with the earlier observed-data key aborts

    Code
      loadProject(path)
    Condition
      Error:
      ! 'Project.json' was saved by an earlier development version of esqlabsR, which used other names for observed-data sources.
      x The file uses the key observedData.
      i Rename the key to observedDataSources.

