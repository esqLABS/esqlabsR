# Project R6 class ----

# The container path fields that belong to the Excel import/export bridge
# (the `excel` block), as opposed to the live working folders
# (`simulationsFolder`, `dataFolder`, `outputFolder`, `populationsFolder`) that
# the runtime reads
# (the `filePaths` block). A legacy `Project.json` carries both sets in one
# flat `filePaths` block; this fixed mapping is what splits them on read and
# routes each to its own container block on write.
.excelFilePathFields <- c(
  "configurationsFolder",
  "modelParamsFile",
  "individualsFile",
  "populationsFile",
  "scenariosFile",
  "applicationsFile",
  "plotsFile",
  "parameterIdentificationFile",
  "initialConditionsFile"
)

#' @title Project
#' @docType class
#' @description An R6 class representing an esqlabsR project.
#'
#'   Changes you make to a loaded project — with `addScenario()`,
#'   `setIndividual()`, `removeParameterSet()`, and the other add/set/remove
#'   functions — live only in your R session until you write them to the project
#'   files with [saveProject()]. This makes a loaded project a safe place to
#'   experiment: discard unsaved changes by loading the project again with
#'   [loadProject()].
#'
#'   A `Project` cannot be copied with `$clone()` — because nothing is written
#'   to disk until you save, there is no need for a working copy: the loaded
#'   project itself is one. Reading a definition (for example
#'   `sc <- project$definitions$scenarios[["my_scenario"]]`) hands you an
#'   independent copy, so changing `sc` does not change the project until you
#'   re-submit it with the matching set function.
#'
#'   The public authoring methods (`project$addScenario(...)`,
#'   `project$addOutputPath(...)`, the whole `add*` / `set*` / `remove*` family)
#'   mirror the exported free functions of the same name; the free function is
#'   the primary entry point, carries the full per-argument documentation, and
#'   forwards to the method. The method arguments are summarised once below
#'   (roxygen2 documents R6 method arguments in the class topic); for the
#'   authoritative, per-function argument descriptions see the linked free
#'   function, e.g. [addScenario()], [setScenario()], [addOutputPath()],
#'   [addParameterEntry()], [addPITask()], [createScenariosFromPKML()].
#'
#' @param id Character id (name) of the definition to add, modify, or remove.
#' @param modelFile Character name of the `.pkml` model file. See
#'   [addScenario()].
#' @param individual,population,application Character id (or `NULL`) of the
#'   individual / population / application a scenario references. See
#'   [addScenario()].
#' @param parameterSets,initialConditions,outputPaths Character vectors (or
#'   `NULL`) of definition ids a scenario references, or the target of an
#'   `add*`/`set*`/`remove*` call. See [addScenario()].
#' @param simulationTime,simulationTimeUnit Simulation time specification and
#'   its unit. See [addScenario()].
#' @param steadyState,steadyStateTime,steadyStateTimeUnit Steady-state flag,
#'   time, and unit. See [addScenario()].
#' @param overwriteFormulasInSS Logical scenario option. See [addScenario()].
#' @param newId Character new id for [renameScenario()] / [duplicateScenario()].
#' @param path Character path: an output-path string ([addOutputPath()]) or a
#'   parameter/initial-condition path ([addParameterEntry()] /
#'   [addInitialConditionEntry()]).
#' @param containerPath,parameterName,value,units,unit Parameter- and
#'   initial-condition entry fields. See [addParameterEntry()] /
#'   [addInitialConditionEntry()].
#' @param entry An observed-data source: a `DataSet` or a configuration list.
#'   See [addObservedDataSource()].
#' @param sources Character ids of the observed-data sources to load or list, or
#'   `NULL` for all of them. See [loadObservedData()] and
#'   [getObservedDataNames()].
#' @param simulated,observed Simulated / observed inputs to a `DataCombined`.
#'   See [addDataCombined()].
#' @param task Character id of the parameter-identification task a sub-item
#'   belongs to. See [addPIParameter()].
#' @param scenarios,parameters,outputMappings,configuration
#'   Parameter-identification task components. See [addPITask()].
#' @param minValue,maxValue,startValue Numeric bounds and start value of a PI
#'   parameter. See [addPIParameter()].
#' @param outputPath,observedData,scaling,xOffset,yOffset,xFactor,yFactor,weight
#'   Fields of a PI output mapping. See [addPIOutputMapping()].
#' @param pkmlFilePaths Character vector of `.pkml` file paths. See
#'   [createScenariosFromPKML()].
#' @param overwrite Logical scalar controlling duplicate-collision behaviour of
#'   the `add*` authoring methods. See [addParameterEntry()], [addPITask()].
#' @param ... Passed to the matching authoring free function (e.g. the
#'   partial-update fields of [setScenario()] / [setIndividual()], or the
#'   remaining arguments of [createScenariosFromPKML()]).
#' @format NULL
#' @import fs
#' @export
Project <- R6::R6Class(
  "Project",
  cloneable = FALSE,
  active = list(
    #' @field info Project identity and metadata, as a writable field group.
    #'   Read a field with `project$info$name`; write one with
    #'   `project$info$name <- "..."`. Writable fields: `name` (human-readable
    #'   project name), `description` (free-text description). Read-only fields:
    #'   `schemaVersion` (schema version declared in the JSON, always `"2.0"`
    #'   for projects this package loads), `esqlabsRVersion` (informational
    #'   version string from the JSON), `projectFilePath` (absolute path to the
    #'   JSON file the project was loaded from, `NULL` for an in-memory
    #'   project), and `projectDirPath` (the directory containing that file, the
    #'   base for resolving relative paths). Assigning a writable field sets the
    #'   dirty bit; assigning a read-only field aborts. The two version fields
    #'   are managed by the load/save machinery, not by users.
    info = function(value) {
      if (!missing(value)) {
        return(private$.acceptGroupWriteback(value, "info"))
      }
      private$.infoGroup()
    },

    #' @field paths The project's working-folder paths, as a writable field
    #'   group: `simulationsFolder` (pkml simulation files, `Models/Simulations`,
    #'   sitting under `Models/` alongside the `Snapshots` folder for PK-Sim /
    #'   MoBi snapshots), `dataFolder` (experimental data), `outputFolder`
    #'   (results), `populationsFolder` (population CSVs loaded by
    #'   [runScenarios()]), and `definitionsFolder` (a single folder name
    #'   directly under the project folder holding the definition files, default
    #'   `"definitions"`).
    #'   Read a field with `project$paths$simulationsFolder`: that returns the
    #'   **absolute** path, already resolved against `projectDirPath`, so it is
    #'   ready to use as-is and must not be joined onto `projectDirPath` again
    #'   (`project$print()` shows these folders relative to the project folder,
    #'   which is a display choice, not the field's value). An empty value (`""`)
    #'   means the project folder itself, except for `definitionsFolder`, which
    #'   needs a name. Write one with
    #'   `project$paths$simulationsFolder <- "Models"` (stored verbatim, and
    #'   relative to the project folder, resolved on the next read). Assigning any
    #'   field sets the dirty bit. Changing
    #'   `definitionsFolder` redirects where the next [saveProject()] writes the
    #'   definition files; nothing moves on disk until that save. The
    #'   Excel-bridge sheet-name fields live in the separate `excel` group.
    paths = function(value) {
      if (!missing(value)) {
        return(private$.acceptGroupWriteback(value, "paths"))
      }
      private$.pathsGroup()
    },

    #' @field excel The Excel import/export bridge sheet-name fields, as a
    #'   writable field group: `configurationsFolder`, `modelParamsFile`,
    #'   `individualsFile`, `populationsFile`, `scenariosFile`,
    #'   `applicationsFile`, `plotsFile`, `parameterIdentificationFile`,
    #'   `initialConditionsFile`. Read a field with
    #'   `project$excel$modelParamsFile` (returned resolved against
    #'   `configurationsFolder`, itself resolved against `projectDirPath`).
    #'   While `configurationsFolder` is not set, an Excel file name reads as
    #'   `NULL`, unless it is an absolute path. Write a field with
    #'   `project$excel$modelParamsFile <- "P.xlsx"` (stored verbatim). Assigning
    #'   any field sets the dirty bit. Empty for a project created directly in the
    #'   JSON format, without Excel files.
    excel = function(value) {
      if (!missing(value)) {
        return(private$.acceptGroupWriteback(value, "excel"))
      }
      private$.excelGroup()
    },

    #' @field defaultSolverSettings How the solver behaves, as a named list of
    #'   [SolverSettings](https://www.open-systems-pharmacology.org/OSPSuite-R/reference/SolverSettings.html)
    #'   values: any of `absTol`, `relTol`, `h0`, `hMin`, `hMax`, `mxStep`,
    #'   `useJacobian` and `checkForNegativeValues`, for example
    #'   `list(relTol = 1e-6)`.
    #'   This is the `defaultSolverSettings` field of `Project.json`, and
    #'   `NULL` when the project declares none.
    #'
    #'   It applies to every scenario in the project, and is the least specific
    #'   place a setting can be given. A scenario's own `solverSettings` wins
    #'   over it, and the `solverSettings` argument of [runScenarios()] or
    #'   [buildSimulations()] wins over both. A setting nobody gives a value
    #'   keeps the value stored in the model file.
    #'
    #'   How the run itself is executed is not project data. Pass
    #'   `numberOfCores` and `showProgress` to [runScenarios()] or
    #'   [buildSimulations()] as their `simulationRunOptions` argument, a
    #'   [SimulationRunOptions](https://www.open-systems-pharmacology.org/OSPSuite-R/reference/SimulationRunOptions.html)
    #'   object.
    defaultSolverSettings = function(value) {
      if (!missing(value)) {
        # The other door into this field. Without the check an unknown setting
        # or a wrong type would sit in memory, save to the project file, and be
        # dropped in silence by every run that read it.
        problems <- .checkSolverSettings(value, label = "defaultSolverSettings")
        if (length(problems) > 0L) {
          msg <- messages$invalidDefaultSolverSettings(problems)
          cli::cli_abort(msg$bullets, .envir = msg$envir)
        }
        private$.defaultSolverSettings <- value
        private$.invalidateContainer()
        return(invisible(value))
      }
      private$.defaultSolverSettings
    },

    #' @field definitions The project's definition sections, as a read-only
    #'   field group. Each section is one field: `outputPaths`, `scenarios`,
    #'   `parameterSets`, `individualParameterSets`, `applicationParameterSets`,
    #'   `initialConditions`, `individuals`, `populations`, `applications`,
    #'   `observedDataSources`, `dataCombined`, `plots`, `plotGrids`,
    #'   `parameterIdentification`. Read a section with
    #'   `project$definitions$scenarios` (returned as a printable, read-only
    #'   named list keyed by id).
    #'   The group is read-only from the handle: every assignment form aborts.
    #'   The only sanctioned way to change a section is
    #'   an authoring function ([addScenario()] / [setScenario()] /
    #'   [removeScenario()] and their per-section siblings) or editing the
    #'   definition's JSON file; those route through the internal write seam,
    #'   which updates the in-memory backing field, sets the dirty bit, and
    #'   clears the validation-cache flag so the next run/plot re-validates.
    #'   Nothing touches the `definitions/<kind>/` tree until [saveProject()]
    #'   reconciles it to memory.
    definitions = function(value) {
      if (!missing(value)) {
        return(private$.acceptGroupWriteback(value, "definitions"))
      }
      private$.definitionsGroup()
    },

    #' @field asList Returns the current project as a list matching the JSON
    #'   schema. Reflects any in-memory modifications. Read-only.
    asList = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field asList} is readonly")
      }
      .projectToJson(self)
    },

    #' @field status Read-only sync report as a structured list:
    #'   `tree_in_sync` (`FALSE` when the project carries unsaved changes),
    #'   `excel_in_sync` (`TRUE`/`FALSE`, or `NA` when the
    #'   project has no Excel file or it cannot be read), and `details` (the
    #'   differences, empty when everything is in sync). The same information
    #'   [projectStatus()] prints. Read-only; assignment aborts.
    status = function(value) {
      if (!missing(value)) {
        cli::cli_abort("{.field status} is readonly")
      }
      .projectSyncStatus(self, silent = TRUE)
    }
  ),
  public = list(
    #' @description Construct a `Project` from a JSON file path. A project
    #'   always lives in a folder on disk: to start a new one, create the folder
    #'   with [initProject()] and open it with [loadProject()].
    #'
    #' @param projectFilePath A string representing the path to the project
    #'   JSON file, or to the folder holding it (see [loadProject()] for how a
    #'   folder is resolved).
    #' @param sections Internal. An already-parsed section list to commit
    #'   instead of reading one, as `.loadProjectTree()` returns. The Excel
    #'   bridge parses a container it built in memory and needs the resulting
    #'   object without a folder on disk; `projectFilePath` is ignored when this
    #'   is given.
    initialize = function(projectFilePath, sections = NULL) {
      private$.validatedSinceMutation <- FALSE
      # Committing a parsed section list is the load path's own step, so it is
      # reached by handing the list to the constructor rather than by a caller
      # poking at the private seam.
      if (!is.null(sections)) {
        private$.applyLoadedSections(sections)
        return(invisible(self))
      }
      if (missing(projectFilePath)) {
        cli::cli_abort(messages$projectFilePathRequired())
      }
      # A bad `projectFilePath` is a property of this call, not of a file
      # (none has been touched yet), so it aborts here, attributed to this
      # method, rather than inside `.loadProjectTree()` (whose own aborts are
      # genuinely about the file and carry no such attribution).
      if (
        !is.character(projectFilePath) ||
          length(projectFilePath) != 1L ||
          is.na(projectFilePath) ||
          !nzchar(projectFilePath)
      ) {
        cli::cli_abort(messages$invalidPathArgument())
      }
      private$.applyLoadedSections(.loadProjectTree(projectFilePath))
      invisible(self)
    },

    # Public authoring methods ----
    #
    # One method per exported authoring free function. Each is a thin forwarder
    # to an `_impl()` free function in the relevant domain file, handing that
    # impl its own `self` / `private` so the logic can touch the private state
    # seam directly (the `_impl` functions are not attached to the object, so a
    # user cannot call them or reach `private` through them). The exported free
    # functions (`addScenario()` etc.) forward here and remain the primary,
    # documented entry point. Each method's parameters are documented once, on
    # that free function, and pulled in here with `@inheritParams` so no
    # `@param` block is ever duplicated between a method and its free function.

    #' @description Add a scenario. See [addScenario()], the primary entry point,
    #'   for the fields a scenario carries and their defaults.
    addScenario = function(...) {
      private$.impl(.addScenario_impl, ...)
    },

    #' @description Remove scenarios. See [removeScenario()].
    removeScenario = function(id) {
      private$.impl(.removeScenario_impl, id)
    },

    #' @description Change fields of a scenario. See [setScenario()].
    #'   The `...` carries only the fields to change (partial update); a field
    #'   passed as `NULL` is cleared, an omitted field is left untouched.
    setScenario = function(id, ...) {
      private$.impl(.setScenario_impl, id, ...)
    },

    #' @description Rename a scenario. See [renameScenario()].
    renameScenario = function(id, newId) {
      private$.impl(.renameScenario_impl, id, newId)
    },

    #' @description Duplicate a scenario. See [duplicateScenario()].
    duplicateScenario = function(id, newId) {
      private$.impl(.duplicateScenario_impl, id, newId)
    },

    #' @description Create scenarios from PKML model files. See
    #'   [createScenariosFromPKML()].
    createScenariosFromPKML = function(pkmlFilePaths, ...) {
      private$.impl(.createScenariosFromPKML_impl, pkmlFilePaths, ...)
    },

    #' @description Add an individual. See [addIndividual()].
    addIndividual = function(...) {
      private$.impl(.addIndividual_impl, ...)
    },

    #' @description Remove individuals. See [removeIndividual()].
    removeIndividual = function(id) {
      private$.impl(.removeIndividual_impl, id)
    },

    #' @description Change an individual. See [setIndividual()].
    setIndividual = function(...) {
      private$.impl(.setIndividual_impl, ...)
    },

    #' @description Add a population. See [addPopulation()].
    addPopulation = function(...) {
      private$.impl(.addPopulation_impl, ...)
    },

    #' @description Add a population from an `ospsuite::Population` object.
    #'   See [addPopulationObject()].
    #' @param population The `ospsuite::Population` object to add.
    addPopulationObject = function(id, population, overwrite = FALSE) {
      private$.impl(.addPopulationObject_impl, id, population, overwrite)
    },

    #' @description Add a population read from a CSV file. See
    #'   [addPopulationFromCSV()].
    #' @param file Character name of the CSV file in the populations folder.
    addPopulationFromCSV = function(id, file, overwrite = FALSE) {
      private$.impl(.addPopulationFromCSV_impl, id, file, overwrite)
    },

    #' @description Remove populations. See [removePopulation()].
    removePopulation = function(id) {
      private$.impl(.removePopulation_impl, id)
    },

    #' @description Change a population. See [setPopulation()].
    setPopulation = function(...) {
      private$.impl(.setPopulation_impl, ...)
    },

    #' @description Internal: the temporary CSV file that holds a population
    #'   added with [addPopulationObject()] and not saved yet, or `NULL` for any
    #'   other population. A scenario run reads it instead of the file in the
    #'   populations folder.
    #' @param id Population id.
    #' @keywords internal
    getPendingPopulationPath = function(id) {
      private$.pendingPopulations[[id]]
    },

    #' @description Internal: write the population objects that are not saved
    #'   yet to CSV files for [exportProjectToExcel()], and stop before writing
    #'   anything when one of the files must not be written. The population
    #'   objects stay unsaved.
    #' @param outputDir Folder the project is exported to.
    #' @param overwrite Whether the export may replace existing files.
    #' @keywords internal
    exportPopulationObjects = function(outputDir, overwrite) {
      private$.impl(.exportPopulationObjects, outputDir, overwrite)
    },

    #' @description Add an application. See [addApplication()].
    addApplication = function(id, parameterSets = NULL, overwrite = FALSE) {
      private$.impl(.addApplication_impl, id, parameterSets, overwrite)
    },

    #' @description Remove applications. See [removeApplication()].
    removeApplication = function(id) {
      private$.impl(.removeApplication_impl, id)
    },

    #' @description Change the parameter sets of an application. See
    #'   [setApplicationParameterSets()].
    setApplicationParameterSets = function(id, parameterSets) {
      private$.impl(.setApplicationParameterSets_impl, id, parameterSets)
    },

    #' @description Add an output path. See [addOutputPath()].
    addOutputPath = function(id, path, overwrite = FALSE) {
      private$.impl(.addOutputPath_impl, id, path, overwrite)
    },

    #' @description Remove output paths. See [removeOutputPath()].
    removeOutputPath = function(id) {
      private$.impl(.removeOutputPath_impl, id)
    },

    #' @description Change an output path. See [setOutputPath()].
    setOutputPath = function(id, path) {
      private$.impl(.setOutputPath_impl, id, path)
    },

    #' @description Add a parameter set. See [addParameterSet()].
    addParameterSet = function(id, overwrite = FALSE) {
      private$.impl(.addParameterSet_impl, id, overwrite)
    },

    #' @description Add an individual parameter set. See
    #'   [addIndividualParameterSet()].
    addIndividualParameterSet = function(id, overwrite = FALSE) {
      private$.impl(
        .addParameterSet_impl,
        id,
        overwrite,
        "individualParameterSets"
      )
    },

    #' @description Add an application parameter set. See
    #'   [addApplicationParameterSet()].
    addApplicationParameterSet = function(id, overwrite = FALSE) {
      private$.impl(
        .addParameterSet_impl,
        id,
        overwrite,
        "applicationParameterSets"
      )
    },

    #' @description Remove parameter sets. See [removeParameterSet()].
    removeParameterSet = function(id) {
      private$.impl(.removeParameterSet_impl, id)
    },

    #' @description Add entries to a parameter set. See [addParameterEntry()].
    addParameterEntry = function(
      id,
      containerPath,
      parameterName,
      value,
      units = NULL,
      overwrite = FALSE
    ) {
      private$.impl(
        .addParameterEntry_impl,
        id,
        containerPath,
        parameterName,
        value,
        units,
        overwrite
      )
    },

    #' @description Remove entries from a parameter set. See
    #'   [removeParameterEntry()].
    removeParameterEntry = function(id, containerPath, parameterName) {
      private$.impl(
        .removeParameterEntry_impl,
        id,
        containerPath,
        parameterName
      )
    },

    #' @description Add an initial-condition set. See [addInitialConditions()].
    addInitialConditions = function(id, overwrite = FALSE) {
      private$.impl(.addInitialConditions_impl, id, overwrite)
    },

    #' @description Remove initial-condition sets. See
    #'   [removeInitialConditions()].
    removeInitialConditions = function(id) {
      private$.impl(.removeInitialConditions_impl, id)
    },

    #' @description Add entries to an initial-condition set. See
    #'   [addInitialConditionEntry()].
    addInitialConditionEntry = function(
      id,
      path,
      value,
      unit,
      overwrite = FALSE
    ) {
      private$.impl(
        .addInitialConditionEntry_impl,
        id,
        path,
        value,
        unit,
        overwrite
      )
    },

    #' @description Remove entries from an initial-condition set. See
    #'   [removeInitialConditionEntry()].
    removeInitialConditionEntry = function(id, path) {
      private$.impl(.removeInitialConditionEntry_impl, id, path)
    },

    #' @description Add a plot. See [addPlot()].
    addPlot = function(...) {
      private$.impl(.addPlot_impl, ...)
    },

    #' @description Remove plots. See [removePlot()].
    removePlot = function(id) {
      private$.impl(.removePlot_impl, id)
    },

    #' @description Add a plot grid. See [addPlotGrid()].
    addPlotGrid = function(...) {
      private$.impl(.addPlotGrid_impl, ...)
    },

    #' @description Remove plot grids. See [removePlotGrid()].
    removePlotGrid = function(id) {
      private$.impl(.removePlotGrid_impl, id)
    },

    #' @description Add a data-combined entry. See [addDataCombined()].
    addDataCombined = function(
      id,
      simulated = list(),
      observed = list(),
      overwrite = FALSE
    ) {
      private$.impl(.addDataCombined_impl, id, simulated, observed, overwrite)
    },

    #' @description Remove data-combined entries. See [removeDataCombined()].
    removeDataCombined = function(id) {
      private$.impl(.removeDataCombined_impl, id)
    },

    #' @description Add an observed-data source. See [addObservedDataSource()].
    #' @param id Character scalar, the id of the new source, or `NULL` to take
    #'   it from the entry or the source. See [addObservedDataSource()].
    addObservedDataSource = function(entry, id = NULL, overwrite = FALSE) {
      private$.impl(.addObservedDataSource_impl, entry, id, overwrite)
    },

    #' @description Remove observed-data sources. See
    #'   [removeObservedDataSource()].
    removeObservedDataSource = function(id) {
      private$.impl(.removeObservedDataSource_impl, id)
    },

    #' @description Load the project's observed data. See [loadObservedData()].
    loadObservedData = function(sources = NULL) {
      private$.impl(.loadObservedData_impl, sources)
    },

    #' @description Names of the project's observed data. See
    #'   [getObservedDataNames()].
    getObservedDataNames = function(sources = NULL) {
      private$.impl(.getObservedDataNames_impl, sources)
    },

    #' @description Add a parameter-identification task. See [addPITask()].
    addPITask = function(
      id,
      scenarios = character(0),
      parameters = list(),
      outputMappings = list(),
      configuration = list(),
      overwrite = FALSE
    ) {
      private$.impl(
        .addPITask_impl,
        id,
        scenarios,
        parameters,
        outputMappings,
        configuration,
        overwrite
      )
    },

    #' @description Change the task-level fields of a parameter-identification task.
    #'   See [setPITask()], the primary entry point.
    #' @param ... The supplied task-level fields, forwarded by [setPITask()].
    setPITask = function(id, ...) {
      private$.impl(.setPITask_impl, id, ...)
    },

    #' @description Remove parameter-identification tasks. See [removePITask()].
    removePITask = function(id) {
      private$.impl(.removePITask_impl, id)
    },

    #' @description Add a parameter to a PI task. See [addPIParameter()].
    addPIParameter = function(
      task,
      path,
      scenarios,
      minValue,
      maxValue,
      startValue,
      units = NULL,
      id = NULL,
      overwrite = FALSE
    ) {
      private$.impl(
        .addPIParameter_impl,
        task,
        path,
        scenarios,
        minValue,
        maxValue,
        startValue,
        units,
        id,
        overwrite
      )
    },

    #' @description Remove parameters from a PI task. See
    #'   [removePIParameter()].
    removePIParameter = function(task, id) {
      private$.impl(.removePIParameter_impl, task, id)
    },

    #' @description Add an output mapping to a PI task. See
    #'   [addPIOutputMapping()].
    addPIOutputMapping = function(
      task,
      outputPath,
      observedData,
      scenarios,
      scaling = NULL,
      xOffset = 0,
      yOffset = 0,
      xFactor = 1,
      yFactor = 1,
      weight = NULL,
      id = NULL,
      overwrite = FALSE
    ) {
      private$.impl(
        .addPIOutputMapping_impl,
        task,
        outputPath,
        observedData,
        scenarios,
        scaling,
        xOffset,
        yOffset,
        xFactor,
        yFactor,
        weight,
        id,
        overwrite
      )
    },

    #' @description Remove output mappings from a PI task. See
    #'   [removePIOutputMapping()].
    removePIOutputMapping = function(task, id) {
      private$.impl(.removePIOutputMapping_impl, task, id)
    },

    #' @description Save the project's in-memory edits to its on-disk tree. See
    #'   [saveProject()].
    save = function() {
      private$.impl(.saveProject_impl)
    },

    #' @description Validate the project. See [validateProject()].
    validate = function() {
      private$.impl(.validateProject_impl)
    },

    #' @description Package-internal pre-op validation gate. Runs targeted
    #'   validation for the `sections` an operation depends on and aborts with a
    #'   formatted multi-error message on any critical errors, short-circuiting
    #'   when the project is already validated. Called by the run/plot/parameter-
    #'   identification entry points; not intended for end users.
    #' @param sections Non-empty character vector of section names the calling
    #'   operation requires.
    #' @param opName Short label used in the abort message (e.g.
    #'   `"runScenarios"`).
    #' @param used Optional named list of the definitions the operation uses,
    #'   keyed by section (e.g. `list(scenarios = "iv", individuals = "adult")`).
    #'   Only critical errors that belong to one of them, or to no definition,
    #'   count. `NULL` (default) counts every critical error.
    #' @param stopOnError If `TRUE` (default), counted critical errors abort.
    #'   If `FALSE`, they are returned so the operation can leave out what uses
    #'   them, except an error that belongs to no definition, which still
    #'   aborts.
    #' @param call The frame the abort is attributed to. The default, the
    #'   caller, names the public function that set it as its error call.
    #' @returns Invisibly, `NULL` when no critical error counts, otherwise
    #'   `list(broken, lines, otherCount)`: the definitions with counted
    #'   errors, one line per counted error, and the number of errors that
    #'   were not counted.
    #' @keywords internal
    ensureValid = function(
      sections,
      opName,
      used = NULL,
      stopOnError = TRUE,
      call = rlang::caller_env()
    ) {
      private$.ensureValid(sections, opName, used, stopOnError, call)
    },

    #' @description Package-internal reader for the raw `filePaths` block: a
    #'   named list of `list(value, description)` records for the four live
    #'   working folders. Unlike `project$paths$...` (which returns resolved
    #'   values), this keeps the per-folder descriptions the Excel bridge
    #'   round-trips. Consumed by the JSON writer and the Excel exporter; not
    #'   intended for end users.
    #' @keywords internal
    rawFilePaths = function() {
      private$.filePathsData
    },

    #' @description Package-internal reader for the raw `excel` block: a named
    #'   list of `list(value, description)` records for the Excel-bridge
    #'   sheet-name fields. Unlike `project$excel$...` (which returns resolved
    #'   values), this keeps the descriptions. Empty when the project has no
    #'   Excel side-car. Consumed by the JSON writer and the Excel exporter; not
    #'   intended for end users.
    #' @keywords internal
    rawExcel = function() {
      private$.excelData
    },

    #' @description Package-internal reader for the in-memory dirty bit: `TRUE`
    #'   when the project carries edits not yet reconciled to the on-disk
    #'   `definitions/` tree. The same signal `projectStatus()` reports on its
    #'   memory-vs-tree axis. Not intended for end users; users read the sync
    #'   state through `project$status` or [projectStatus()].
    #' @keywords internal
    isModified = function() {
      private$.isModified()
    },

    #' @description Package-internal loader of the observed data sets named
    #'   `dataSetNames`, reading only the observed-data sources that can provide
    #'   them. A source whose data is not named cannot stop the load. Used by
    #'   [createDataCombined()] and [runPI()]; not intended for end users, who
    #'   load observed data with [loadObservedData()].
    #' @param dataSetNames Character vector of observed data set names. `NA`
    #'   values are ignored.
    #' @returns A named list of the `DataSet` objects found, in the order the
    #'   project declares their sources. A name no source provides is left out.
    #' @keywords internal
    loadObservedDataSets = function(dataSetNames) {
      private$.impl(.loadObservedDataSets_impl, dataSetNames)
    },

    #' @description Internal: the ids of the observed-data sources added as a
    #'   `DataSet` with [addObservedDataSource()] and not saved yet. Checking the
    #'   project reads them, so that such a source is not reported as one with a
    #'   missing file.
    #' @returns A character vector of source ids.
    #' @keywords internal
    getPendingObservedDataIds = function() {
      names(private$.pendingObservedData) %||% character()
    },

    #' @description Package-internal reader of the observed data set names known
    #'   without reading a file: those of the sources read so far, and those of
    #'   the `DataSet`s added in this session. Used for the hint of an error
    #'   about a missing data set; not intended for end users, who list the
    #'   names with [getObservedDataNames()].
    #' @keywords internal
    knownObservedDataNames = function() {
      unique(unlist(
        lapply(private$.observedDataNamesCache, `[[`, "names"),
        use.names = FALSE
      ))
    },

    #' @description Print a summary of the Project. Each section is rendered by
    #'   the same per-group block method the field groups (`project$info`,
    #'   `project$paths`, `project$definitions`, `project$excel`) print, so the
    #'   project summary and a group's own print never drift.
    #' @param ... Unused; present for S3 method consistency.
    print = function(...) {
      ospsuite.utils::ospPrintClass(self)

      # Passive dirty-state cue: mark the class line when there are unsaved
      # in-memory edits. `ospPrintClass()` prints the `<Project 'name'>` line
      # itself and takes no suffix, so the marker is printed immediately after
      # so the rendered first line reads `<Project 'name'> [unsaved changes]`.
      if (isTRUE(private$.modified)) {
        cli::cli_text("{.emph [unsaved changes]}")
      }

      private$.printInfoBlock()
      private$.printPathsBlock()
      private$.printDefinitionsBlock()
      private$.printExcelBlock()

      invisible(self)
    }
  ),
  private = list(
    .projectFilePath = NULL,
    .projectDirPath = NULL,
    .validatedSinceMutation = FALSE,
    # In-memory dirty bit: TRUE when the in-memory project has edits that have
    # not yet been reconciled to the on-disk `definitions/` tree. Set by
    # `.setSection()`, the container-metadata setters, and `.markModified()`;
    # cleared on load / a successful `saveProject()`. It feeds the
    # `print()` marker, the clean-save short-circuit, and the memory-vs-tree
    # axis of `projectStatus()`. A private field with no active binding keeps it
    # off the public surface. A freshly constructed in-memory project starts
    # clean (FALSE).
    .modified = FALSE,
    # Working-folder paths (the `filePaths` block): the four live folders the
    # runtime reads (`simulationsFolder`, `dataFolder`, `outputFolder`,
    # `populationsFolder`).
    .filePathsData = list(),
    # Excel import/export bridge sheet names (the `excel` block): the
    # vestigial fields only the Excel bridge reads. Empty for a from-scratch
    # JSON project with no Excel side-car, in which case no `excel` block is
    # written to `Project.json`.
    .excelData = list(),
    # Pending observed-data sources: the staged PKML copy of each `DataSet`
    # added with `addObservedDataSource()` and not saved yet, keyed by source id
    # (see the header of R/observed-data.R).
    .pendingObservedData = list(),
    # The data file each pending observed-data source may overwrite on save,
    # keyed by source id: the file the source it replaced read (see the header
    # of R/observed-data.R). Only entries of pending sources are ever read, so
    # dropping an entry with its staged copy only keeps the map tidy.
    .pendingObservedDataOwnedFiles = list(),
    # Data-set names of the observed-data sources read so far, named by source
    # id, each with the checksums of the files they were read from (see
    # `.observedDataNamesRecord()` in R/observed-data.R).
    .observedDataNamesCache = list(),
    # Pending populations: the staged CSV copy of each `Population` object added
    # with `addPopulationObject()` and not saved yet, keyed by population id (see
    # the header of R/populations.R).
    .pendingPopulations = list(),
    # The files each pending population may overwrite on save, keyed by
    # population id.
    .pendingPopulationsOwnedFiles = list(),

    # Backing stores for the container metadata + the section-data active
    # bindings. The parser writes these directly so loading does not invalidate
    # the validation cache.
    .schemaVersion = NULL,
    .esqlabsRVersion = NULL,
    .name = NULL,
    .description = NULL,
    .definitionsFolder = NULL,
    .defaultSolverSettings = NULL,
    .outputPaths = NULL,
    .scenarios = NULL,
    .parameterSets = NULL,
    .individualParameterSets = NULL,
    .applicationParameterSets = NULL,
    .initialConditions = NULL,
    .individuals = NULL,
    .populations = NULL,
    .applications = NULL,
    .observedDataSources = NULL,
    .dataCombined = NULL,
    .plots = NULL,
    .plotGrids = NULL,
    .parameterIdentification = NULL,

    # Resolve a section kind to its private backing-field name (`.<kind>`),
    # aborting on an unknown kind. Each section maps one-to-one onto a private
    # backing field named `.<kind>` and onto its `definitions/<kind>/` tree. The
    # set of valid kinds is the single source of truth `.definitionKindNames()`
    # (derived from the definition-tree specs), so a typo cannot silently create a
    # stray `private$.<typo>` field and the kind list is not duplicated here.
    .sectionField = function(kind) {
      if (
        !is.character(kind) ||
          length(kind) != 1L ||
          !(kind %in% .definitionKindNames())
      ) {
        cli::cli_abort("Unknown project section {.val {kind}}.")
      }
      paste0(".", kind)
    },

    # Invalidate the validation cache. Any mutation clears the flag so the next
    # `runScenarios()` / `createPlots()` re-validates the new shape.
    .invalidate = function() {
      private$.validatedSinceMutation <- FALSE
      invisible(self)
    },

    # Container-metadata edit (name, description, definitionsFolder, folders,
    # ...): invalidate the validation cache and set the in-memory dirty bit.
    # It does not touch disk; the metadata is persisted only when
    # `saveProject()` reconciles the container `Project.json` to memory.
    .invalidateContainer = function() {
      private$.invalidate()
      private$.modified <- TRUE
      invisible(self)
    },

    # Field-group proxy builders ----
    #
    # Each builds a `.projectFieldGroup()` proxy for one surface group
    # (`project$info`, `project$paths`, `project$excel`, `project$definitions`).
    # The proxy's per-field getter/setter closures are created here, inside a
    # method, so they capture the live `self`/`private` of this instance and can
    # read and write the backing state directly. External code holds only the
    # proxy, never `private`; the closures are the only bridge back. A fresh
    # proxy is built on each group access (the proxy carries no state beyond its
    # closures, and the closures re-read the live backing fields every call).

    # Handle an assignment into a group active binding (`project$info <- ...`).
    # A nested field write (`project$info$name <- "x"`) mutates the proxy
    # environment in place through the field's active binding, then R re-assigns
    # the (same) proxy back into the group binding; that write-back must be
    # accepted as a no-op. Any other value is a genuine attempt to replace the
    # whole group, which is not allowed: the group is a live view, not a slot.
    .acceptGroupWriteback = function(value, group) {
      # A genuine write-back is *this* instance's own proxy for the same group:
      # the `owner` attribute must be identical to this instance's `private`
      # (an environment, compared by reference). A proxy from another `Project`
      # is not a write-back and must be rejected, not silently swallowed.
      isWriteback <- inherits(value, "ProjectFieldGroup") &&
        identical(attr(value, "group"), group) &&
        identical(attr(value, "owner"), private)
      if (!isWriteback) {
        # `call = NULL`: the abort fires from inside the group active-binding
        # setter, whose frame is this internal helper, not a user function.
        cli::cli_abort(
          c(
            "{.field {group}} is a field group and cannot be replaced.",
            "i" = "Assign an individual field instead, e.g. \\
            {.code project${group}$<field> <- value}."
          ),
          call = NULL
        )
      }
      invisible(value)
    },

    # `project$info`: identity + metadata. `name`/`description` are writable
    # (each write sets the dirty bit via `.invalidateContainer()`);
    # `schemaVersion`/`esqlabsRVersion` are machine-managed and
    # `projectFilePath`/`projectDirPath` are derived, so all four are read-only.
    .infoGroup = function() {
      .projectFieldGroup(
        list(
          name = list(
            get = function() private$.name,
            set = function(value) {
              private$.name <- value
              private$.invalidateContainer()
            }
          ),
          description = list(
            get = function() private$.description,
            set = function(value) {
              private$.description <- value
              private$.invalidateContainer()
            }
          ),
          schemaVersion = list(
            get = function() private$.schemaVersion,
            set = NULL
          ),
          esqlabsRVersion = list(
            get = function() private$.esqlabsRVersion,
            set = NULL
          ),
          projectFilePath = list(
            get = function() private$.projectFilePath,
            set = NULL
          ),
          projectDirPath = list(
            get = function() private$.projectDirPath,
            set = NULL
          )
        ),
        group = "info",
        printer = function() private$.printInfoBlock(),
        owner = private
      )
    },

    # Build one writable get/set spec for a `{value, description}` record field
    # stored under `private[[store]][[name]]`. The getter resolves the raw value
    # against `parentFn()` (a resolver returning the base path) via
    # `.cleanPath()`, so a folder/file field reads resolved and writes verbatim;
    # the setter stores the raw value and invalidates the container. Shared by
    # the `paths` and `excel` groups, which differ only in `store` and `parentFn`.
    .recordFieldSpec = function(store, name, parentFn) {
      force(store)
      force(name)
      force(parentFn)
      list(
        get = function() {
          private$.cleanPath(private[[store]][[name]]$value, parentFn())
        },
        set = function(value) {
          private[[store]][[name]]$value <- value
          private$.invalidateContainer()
        }
      )
    },

    # `project$paths`: the working-folder paths. Each folder is writable;
    # reading resolves the stored value against `projectDirPath` (raw on write,
    # resolved on read), exactly as the former flat getters did. Every write
    # sets the dirty bit. `definitionsFolder` is stored separately (it is not a
    # `filePaths` record) and defaults to `"definitions"`.
    .pathsGroup = function() {
      # Working folders resolve through `.resolveWorkingFolder()` (not the
      # plain `.recordFieldSpec` resolver) so a folder value read from an
      # untrusted `Project.json` is contained under the project directory,
      # unless it opts out with an explicit `${VAR}`. The setter is the same
      # raw-store-and-invalidate as any record field.
      folderField <- function(name) {
        force(name)
        list(
          get = function() private$.resolveWorkingFolder(name),
          set = function(value) {
            private$.filePathsData[[name]]$value <- value
            # Observed-data file paths resolve against the data folder, so the
            # data-set names read from them are no longer known.
            if (identical(name, "dataFolder")) {
              private$.observedDataNamesCache <- list()
            }
            private$.invalidateContainer()
          }
        )
      }
      .projectFieldGroup(
        list(
          simulationsFolder = folderField("simulationsFolder"),
          dataFolder = folderField("dataFolder"),
          outputFolder = folderField("outputFolder"),
          populationsFolder = folderField("populationsFolder"),
          definitionsFolder = list(
            get = function() private$.definitionsFolder %||% "definitions",
            set = function(value) {
              # Unlike its four siblings, this folder is one plain segment under
              # the project directory, so it is guarded on write rather than
              # contained on read; see `.validateDefinitionsFolder()`.
              .validateDefinitionsFolder(value)
              private$.definitionsFolder <- value
              private$.invalidateContainer()
            }
          )
        ),
        group = "paths",
        printer = function() private$.printPathsBlock(),
        owner = private
      )
    },

    # `project$excel`: the Excel-bridge sheet-name fields. `configurationsFolder`
    # resolves against `projectDirPath`; every other field resolves against the
    # (resolved) `configurationsFolder`, as the former flat getters did. All are
    # writable (raw on write, resolved on read); every write sets the dirty bit.
    .excelGroup = function() {
      configResolved <- function() {
        private$.cleanPath(
          private$.excelData$configurationsFolder$value,
          private$.projectDirPath
        )
      }
      fileField <- function(name) {
        private$.recordFieldSpec(".excelData", name, configResolved)
      }
      .projectFieldGroup(
        list(
          configurationsFolder = list(
            get = configResolved,
            set = function(value) {
              private$.excelData$configurationsFolder$value <- value
              private$.invalidateContainer()
            }
          ),
          modelParamsFile = fileField("modelParamsFile"),
          individualsFile = fileField("individualsFile"),
          populationsFile = fileField("populationsFile"),
          scenariosFile = fileField("scenariosFile"),
          applicationsFile = fileField("applicationsFile"),
          plotsFile = fileField("plotsFile"),
          parameterIdentificationFile = fileField(
            "parameterIdentificationFile"
          ),
          initialConditionsFile = fileField("initialConditionsFile")
        ),
        group = "excel",
        printer = function() private$.printExcelBlock(),
        owner = private
      )
    },

    # `project$definitions`: the definition sections. Read-only from the handle;
    # each field returns the section wrapped in a printable, read-only
    # `DefinitionList` (so `project$definitions$scenarios[["id"]]` reads and any
    # nested assignment still aborts). The field set is the single source of
    # truth `.definitionKindNames()`, so the group always matches the actual
    # sections. Assignment routes through `.definitionListReadOnlyError()`, whose
    # message points at the authoring functions.
    .definitionsGroup = function() {
      kinds <- .definitionKindNames()
      spec <- lapply(kinds, function(kind) {
        force(kind)
        list(
          get = function() {
            section <- private$.getSection(kind)
            # A stored scenario holds only its output-path ids; each read fills
            # in the paths the `outputPaths` section holds now.
            if (identical(kind, "scenarios")) {
              section <- .fillScenarioOutputPaths(
                section,
                private$.outputPaths
              )
            }
            .asDefinitionList(section, kind)
          },
          set = NULL
        )
      })
      names(spec) <- kinds
      .projectFieldGroup(
        spec,
        group = "definitions",
        onReadOnly = function(field) {
          # The abort fires from inside an active-binding setter, whose call
          # frame is the internal accessor closure; `call = NULL` keeps that
          # internal frame out of the message (the `DefinitionList` `[[<-` /
          # `$<-` methods, which have a real user frame, keep the default).
          .definitionListReadOnlyError(field, call = NULL)
        },
        printer = function() private$.printDefinitionsBlock(),
        owner = private
      )
    },

    # Per-group print blocks ----
    #
    # One method per surface group. Each renders that group's section exactly as
    # it appears in `Project$print()`. Both the whole-project print and the
    # group's own `print.ProjectFieldGroup` call these, so the rendering is
    # defined once and the two prints never drift.

    # `project$info`: the metadata bullets. `print_empty = FALSE` drops the
    # NULL/empty entries (e.g. the JSON file for an in-memory project). The JSON
    # file is shown as its basename, not the machine-specific absolute path.
    .printInfoBlock = function() {
      ospsuite.utils::ospPrintItems(
        list(
          "Name" = private$.name,
          "Description" = private$.description,
          "Schema Version" = private$.schemaVersion,
          "esqlabsR Version" = private$.esqlabsRVersion,
          "JSON File" = if (!is.null(private$.projectFilePath)) {
            fs::path_file(private$.projectFilePath)
          }
        )
      )
      invisible(self)
    },

    # `project$paths`: the working folders, shown relative to the project
    # directory. The absolute prefix is machine-specific (and, for a project
    # loaded from a temp copy, varies in length by OS), so printing it is both
    # noisy and non-reproducible. Without a project directory, an absolute folder
    # is shown resolved, and a relative one, which resolves to `NULL`, as the
    # stored value. `configurationsFolder` and the workbook file fields belong to
    # the Excel block, not here. Unset (NULL) folders are dropped and the header
    # is omitted when none is set.
    .printPathsBlock = function() {
      relToProject <- function(path) {
        dir <- private$.projectDirPath
        if (is.null(path) || is.null(dir)) {
          return(path)
        }
        as.character(fs::path_rel(path, start = dir))
      }
      # Printing reads no files, so it is not the place to enforce containment.
      # A folder the loader refuses (an out-of-project literal, which a project
      # whose data sits on a synced drive really does carry) is shown as the
      # project spells it, so the project stays inspectable; reaching the folder
      # through `project$paths` is what still aborts. An unset `${VAR}` needs no
      # special case: it survives expansion untouched, so the variable is what
      # gets printed.
      displayFolder <- function(name) {
        resolved <- tryCatch(
          private$.resolveWorkingFolder(name),
          error = function(e) NULL
        )
        if (is.null(resolved)) {
          return(private$.filePathsData[[name]]$value)
        }
        relToProject(resolved)
      }
      items <- Filter(
        Negate(is.null),
        list(
          "Simulations Folder" = displayFolder("simulationsFolder"),
          "Data Folder" = displayFolder("dataFolder"),
          "Populations Folder" = displayFolder("populationsFolder"),
          "Output Folder" = displayFolder("outputFolder"),
          "Definitions Folder" = self$paths$definitionsFolder
        )
      )
      if (length(items) > 0L) {
        # Say that the values are shown relative. Reading a folder through
        # `project$paths` gives the absolute path, so without the label the print
        # reads as the field's value and invites joining it onto
        # `projectDirPath` a second time.
        ospsuite.utils::ospPrintHeader("Paths (relative to the project folder)")
        ospsuite.utils::ospPrintItems(items)
      }
      invisible(self)
    },

    # `project$definitions`: the per-section entry counts. `ospPrintItems()`
    # prints an integer `0`, so zero-count sections are dropped explicitly (not
    # via `print_empty`). The header is always printed: a project holding nothing
    # says so, rather than leaving the reader to tell an empty project apart from
    # a section accessor that returned nothing.
    .printDefinitionsBlock = function() {
      # The parameter-set sections are counted one line each, together, in the
      # order and with the labels `.parameterSetSections` gives them.
      parameterSetCounts <- lapply(
        .parameterSetSectionNames(),
        \(section) length(private$.getSection(section))
      )
      names(parameterSetCounts) <- vapply(
        .parameterSetSections,
        \(entry) entry$printLabel,
        character(1),
        USE.NAMES = FALSE
      )
      counts <- c(
        list(
          "Scenarios" = length(private$.scenarios),
          "Individuals" = length(private$.individuals),
          "Populations" = length(private$.populations)
        ),
        parameterSetCounts,
        list(
          "Initial Conditions" = length(private$.initialConditions),
          "Applications" = length(private$.applications),
          "Output Paths" = length(private$.outputPaths),
          "Observed Data Sources" = length(private$.observedDataSources),
          "Data Combined" = length(private$.dataCombined),
          "Plots" = length(private$.plots),
          "Plot Grids" = length(private$.plotGrids),
          "Parameter Identification" = length(private$.parameterIdentification)
        )
      )
      counts <- Filter(function(n) n > 0L, counts)
      # A DataSet added with `addObservedDataSource()`, or a population added
      # with `addPopulationObject()`, and not saved yet is counted as unsaved, so
      # the user sees that only the session has it.
      unsaved <- c(
        "Populations" = length(private$.pendingPopulations),
        "Observed Data Sources" = length(private$.pendingObservedData)
      )
      for (section in names(unsaved)[unsaved > 0L]) {
        counts[[section]] <- paste0(
          counts[[section]],
          " (",
          unsaved[[section]],
          " unsaved)"
        )
      }
      ospsuite.utils::ospPrintHeader("Definitions")
      if (length(counts) > 0L) {
        ospsuite.utils::ospPrintItems(counts)
      } else {
        # An unnamed one-element list renders as a bullet with no label, so the
        # line sits at the same indent as a count.
        ospsuite.utils::ospPrintItems(list("No definitions yet."))
      }
      invisible(self)
    },

    # `project$excel`: the Excel side-car sheet names, shown only when the
    # project has one. The raw field names are relabeled to friendly labels,
    # falling back to the raw name so a future field is never silently dropped.
    # The stored (raw) sheet-name values are shown, not the resolved paths.
    .printExcelBlock = function() {
      excel <- lapply(private$.excelData, function(entry) entry$value)
      if (length(excel) == 0L) {
        return(invisible(self))
      }
      labels <- c(
        "configurationsFolder" = "Configurations Folder",
        "modelParamsFile" = "Model Parameters File",
        "individualsFile" = "Individuals File",
        "populationsFile" = "Populations File",
        "scenariosFile" = "Scenarios File",
        "applicationsFile" = "Applications File",
        "plotsFile" = "Plots File",
        "parameterIdentificationFile" = "Parameter Identification File",
        "initialConditionsFile" = "Initial Conditions File"
      )
      names(excel) <- vapply(
        names(excel),
        function(field) labels[[field]] %||% field,
        character(1L)
      )
      ospsuite.utils::ospPrintHeader("Excel")
      ospsuite.utils::ospPrintItems(excel)
      invisible(self)
    },

    # Package-internal read/write seam ----
    #
    # These private methods are the single sanctioned way to read and write a
    # project's in-memory state. They carry no `#'` roxygen and are dot-prefixed
    # private members, so they never appear on the public surface: a modeler
    # cannot call `project$.setSection(...)`. The public authoring methods
    # (`addScenario()`, `setParameter()`, the whole `add*`/`set*`/`remove*`
    # family) route every state change through them; the authoring logic lives
    # in `_impl()` free functions in the domain files, which receive `private`
    # from the calling method and reach the seam through it.

    # Dispatch to a domain `_impl()`, resolving the error-attribution call once.
    # Every public authoring method forwards here rather than calling its
    # `_impl()` directly: `private$.impl(.addScenario_impl, id, modelFile, ...)`.
    # This hands the impl its own `self` / `private`, plus the call env `.call`
    # that any abort in the impl should be attributed to. `caller_env(2)` is
    # read from this method's frame: one frame up is the public method that
    # called `.impl()`, two frames up is the exported free function the user
    # actually called (`addScenario()` etc.), so an abort reads
    # `Error in \`addScenario()\`:`, never the internal `_impl`. The impl only
    # installs the value it is handed (`rlang::local_error_call(.call)`); the
    # depth arithmetic lives here, in one place, instead of being copied into
    # every `_impl`. An impl that calls a sibling impl directly (the reentrant
    # PKML and observed-data paths) does not route through `.impl()`; it threads
    # its own `.call` on, so its attribution is unchanged.
    #
    # `.call` is a reserved formal on every `_impl`: an authoring method that
    # forwards a user-facing `...` must not let `.call` reach `...` (no public
    # argument is named `.call`, so this only happens on misuse, e.g.
    # `do.call(addIndividual, list(.call = x))`); it would match `.call` twice
    # and R aborts with "matched by multiple actual arguments".
    .impl = function(fn, ...) {
      # Resolve the attribution call as its own statement, before the collector
      # wraps the dispatch: `caller_env(2)` is read from this method's frame
      # either way, and naming it here keeps that independent of when the wrapped
      # expression is forced.
      call <- rlang::caller_env(2)
      # One canonicalization collector per authoring call, so a call over
      # non-canonical ids reports the definition's own id and every reference it
      # names in a single warning instead of one per id.
      .collectCanonicalizedRefs(fn(self, private, ..., .call = call))
    },

    # Read one definition section. Returns the plain backing list (NOT wrapped
    # in the read-only `DefinitionList` the public `project$<section>` getter
    # returns), so an authoring impl may bind it to a local copy and
    # subscript-assign that copy before re-submitting it via `.setSection()`.
    # Resolves `kind` through `.sectionField()`, which aborts on an unknown kind.
    .getSection = function(kind) {
      private[[private$.sectionField(kind)]]
    },

    # Write one definition section. The only sanctioned way to change a section:
    # it stores the new list in the private backing field, sets the in-memory
    # dirty bit, and invalidates the validation cache. It does not touch disk;
    # nothing persists until `saveProject()` reconciles the tree to memory.
    # Accepts a plain list; a `DefinitionList` is unwrapped defensively.
    .setSection = function(kind, value) {
      field <- private$.sectionField(kind)
      value <- .unwrapDefinitionList(value)
      # Scenarios are stored with their output-path ids only, so a record read
      # through the accessor (paths filled in) does not store a copy of a path
      # that `setOutputPath()` could later leave behind.
      if (identical(kind, "scenarios")) {
        value <- .storeScenarioOutputPathIds(value)
      }
      # Observed-data declarations are stored with their id and named by it.
      if (identical(kind, "observedDataSources")) {
        value <- .observedDataSectionById(value)
      }
      private[[field]] <- value
      # Writing observed data empties the cached observed-data names.
      if (identical(kind, "observedDataSources")) {
        private$.observedDataNamesCache <- list()
      }
      private$.modified <- TRUE
      private$.invalidate()
      invisible(value)
    },

    # Record that a full project validation has succeeded with no critical
    # errors. Sets the validation-cache flag.
    .markValidated = function() {
      private$.validatedSinceMutation <- TRUE
      invisible(self)
    },

    # Read the validation-cache flag: `TRUE` when a full validation has
    # succeeded since the last mutation or load, so the pre-op validation gate
    # (`.ensureValid()`) can skip a redundant re-run. The mirror of
    # `.isModified()` for the validation axis; a genuinely-private method with
    # no public binding, so the flag never appears on the object surface.
    .isValidated = function() {
      private$.validatedSinceMutation
    },

    # Pre-op validation gate. Runs targeted validation for the sections an
    # operation depends on and aborts with a formatted multi-error message if
    # any critical errors are found in the definitions in `used` (or returns
    # them when `stopOnError` is `FALSE`, so the operation can leave out what
    # uses them), short-circuiting when the project has been
    # fully validated since its last mutation (`.isValidated()`). Does not flip
    # the cache flag itself, because it only runs a subset of validators; only a
    # full `validateProject()` marks the project validated. Lives on the class
    # (not as a free function) so it can read the private validation-cache flag
    # without a public binding; the run/plot/PI entry points reach it through
    # the `ensureValid()` public forwarder.
    .ensureValid = function(
      sections,
      opName,
      used = NULL,
      stopOnError = TRUE,
      call = rlang::caller_env()
    ) {
      if (isTRUE(private$.isValidated())) {
        return(invisible(NULL))
      }
      results <- .runProjectValidation(self, sections = sections)
      errors <- .criticalErrorEntries(results)
      counted <- vapply(
        errors,
        function(e) {
          is.null(used) ||
            is.null(e$definitions) ||
            .definitionsOverlap(e$definitions, used)
        },
        logical(1)
      )
      otherCount <- sum(!counted)
      errors <- errors[counted]
      if (length(errors) == 0L) {
        if (otherCount > 0L) {
          cli::cli_inform(messages$otherValidationErrors(otherCount))
        }
        return(invisible(NULL))
      }
      lines <- vapply(errors, function(e) e$line, character(1))
      unowned <- any(vapply(
        errors,
        function(e) is.null(e$definitions),
        logical(1)
      ))
      if (isTRUE(stopOnError) || unowned) {
        .abortValidationErrors(
          results,
          opName,
          lines = lines,
          otherCount = otherCount,
          call = call
        )
      }
      invisible(list(
        broken = .mergeDefinitions(lapply(errors, function(e) e$definitions)),
        lines = lines,
        otherCount = otherCount
      ))
    },

    # Delete the staged copy of the pending observed-data source `id` and forget
    # the file it may overwrite, once it is saved, replaced or removed. Does
    # nothing for any other id.
    .dropPendingObservedData = function(id) {
      unlink(private$.pendingObservedData[[id]])
      private$.pendingObservedData[[id]] <- NULL
      private$.pendingObservedDataOwnedFiles[[id]] <- NULL
    },

    # Delete the staged copy of the pending population `id` and forget the files
    # it may overwrite, once it is saved, replaced or removed. Does nothing for
    # any other id.
    .dropPendingPopulation = function(id) {
      unlink(private$.pendingPopulations[[id]])
      private$.pendingPopulations[[id]] <- NULL
      private$.pendingPopulationsOwnedFiles[[id]] <- NULL
    },

    # Invoked by mutators after a successful programmatic change. Sets the
    # in-memory dirty bit and clears the validation-cache flag (via
    # `.invalidate()`) so the next `runScenarios()` / `createPlots()`
    # re-validates the project. Does not touch disk.
    .markModified = function() {
      private$.modified <- TRUE
      private$.invalidate()
      invisible(self)
    },

    # Read the in-memory dirty bit: `TRUE` when there are edits not yet
    # reconciled to the on-disk tree.
    .isModified = function() {
      private$.modified
    },

    # Clear the in-memory dirty bit, marking memory as in sync with the on-disk
    # tree. Called after a successful `saveProject()`.
    .clearModified = function() {
      private$.modified <- FALSE
      invisible(self)
    },

    # Resolve the raw value of a path field against `parent` with
    # `.resolvePathValue()`, as the `fs_path` that the fields of
    # `project$paths` and `project$excel` return.
    .cleanPath = function(path, parent) {
      resolved <- .resolvePathValue(path, parent)
      if (is.null(resolved)) NULL else fs::path(resolved)
    },

    # Resolve one working-folder value (`filePaths`) against `projectDirPath`
    # and require the result to stay under the project directory, so an
    # untrusted `Project.json` cannot point a working folder at an arbitrary
    # location (`"dataFolder": "/etc"`, or a `../`-escaping relative folder)
    # and then reference a plainly-"contained" file inside it. This is the
    # root-level companion to `.resolveProjectPath()`, which contains the leaf
    # paths joined onto these folders.
    #
    # The `${VAR}` environment-variable form is the sanctioned way to place a
    # folder outside the project tree (e.g. shared-drive data), so a raw value
    # that carries a `${VAR}` is exempt from the containment check; only a bare
    # absolute or `../`-escaping literal is rejected. Containment is judged on
    # the raw stored value (pre-expansion) for that reason.
    .resolveWorkingFolder = function(name) {
      raw <- private$.filePathsData[[name]]$value
      projectDir <- private$.projectDirPath
      resolved <- private$.cleanPath(raw, projectDir)
      if (is.null(resolved)) {
        return(NULL)
      }
      # The resolved folder is already absolute; `.pathEscapesRoot()` compares
      # an absolute path to the root directly, so this rejects a folder value
      # that resolves outside the project directory. An explicit `${VAR}` opts
      # into an out-of-project location and is exempt. A project without a
      # directory has no root to contain the folder against, and
      # `.pathEscapesRoot()` reports nothing as escaping then.
      if (
        !.declaresEnvVarPath(raw) &&
          .pathEscapesRoot(as.character(resolved), projectDir)
      ) {
        cli::cli_abort(messages$projectPathEscapesRoot(
          name,
          raw,
          private$.projectDirPath
        ))
      }
      resolved
    },

    # Commit a `.loadProjectTree()` snapshot to `private` in one
    # unconditional pass: every field the parse produced is assigned, and the
    # dirty and validation flags are set for a project that equals its tree.
    # Called only by `initialize()`, so it always runs on a new object.
    .applyLoadedSections = function(sections) {
      private$.projectFilePath <- sections$projectFilePath
      private$.projectDirPath <- sections$projectDirPath
      private$.schemaVersion <- sections$schemaVersion
      private$.esqlabsRVersion <- sections$esqlabsRVersion
      private$.name <- sections$name
      private$.description <- sections$description
      private$.definitionsFolder <- sections$definitionsFolder
      private$.defaultSolverSettings <- sections$defaultSolverSettings
      private$.filePathsData <- sections$filePathsData
      private$.excelData <- sections$excelData

      # The tree-owned sections are assigned by iterating the kind registry
      # rather than named one by one, so a kind added to
      # `.definitionTreeSpecs()` is committed here without a second edit. The
      # container fields above are not sections and stay explicit.
      for (kind in .definitionKindNames()) {
        private[[private$.sectionField(kind)]] <- sections[[kind]]
      }

      private$.validatedSinceMutation <- FALSE
      # A freshly loaded project has no unsaved changes: memory equals the tree.
      private$.modified <- FALSE
      invisible(self)
    }
  )
)

#' @rdname Project
#' @usage NULL
#' @export
ProjectConfiguration <- function(
  projectConfigurationFilePath = character(),
  ...
) {
  lifecycle::deprecate_warn("6.0.0", "ProjectConfiguration()", "Project$new()")
  Project$new(projectFilePath = projectConfigurationFilePath)
}
