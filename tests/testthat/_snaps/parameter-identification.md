# PIParameter() errors on inverted bounds

    Code
      PIParameter(id = "x", scenarios = "S1", path = "Organism|x|y", minValue = 5,
        maxValue = 1, startValue = 3)
    Condition
      Error in `PIParameter()`:
      ! Parameter "Organism|x|y" has invalid bounds: Min=5, Start=3, Max=1. Expected: Min <= Start <= Max

# PIParameter() errors when start is outside [min, max]

    Code
      PIParameter(id = "x", scenarios = "S1", path = "Organism|x|y", minValue = 0,
        maxValue = 1, startValue = 10)
    Condition
      Error in `PIParameter()`:
      ! Parameter "Organism|x|y" has invalid bounds: Min=0, Start=10, Max=1. Expected: Min <= Start <= Max

# PIParameter() errors on empty scenarios

    Code
      PIParameter(id = "x", scenarios = character(0), path = "Organism|x|y",
      minValue = 0, maxValue = 1, startValue = 0.5)
    Condition
      Error in `PIParameter()`:
      ! Field `scenarios` on PIParameter "x" must be a non-empty character vector.

# PIParameter() errors on NA units

    Code
      PIParameter(id = "x", scenarios = "S1", path = "Organism|x|y", units = NA_character_,
        minValue = 0, maxValue = 1, startValue = 0.5)
    Condition
      Error in `PIParameter()`:
      ! Required field "units" is missing or empty on PIParameter "x".

# PIParameter() errors on non-scalar units

    Code
      PIParameter(id = "x", scenarios = "S1", path = "Organism|x|y", units = c("l",
        "ml"), minValue = 0, maxValue = 1, startValue = 0.5)
    Condition
      Error in `PIParameter()`:
      ! Required field "units" is missing or empty on PIParameter "x".

# PIOutputMapping() errors on missing required fields

    Code
      PIOutputMapping(id = "x", scenarios = "S1", outputPath = "", observedData = "Laskin")
    Condition
      Error in `PIOutputMapping()`:
      ! Required field "outputPath" is missing or empty on PIOutputMapping "x".

# PITask() errors when parameters or outputMappings is not a list

    Code
      PITask(id = "x", scenarios = "S1", parameters = "nope", outputMappings = list())
    Condition
      Error in `PITask()`:
      ! Field "parameters" on PITask "x" must be a list.

---

    Code
      PITask(id = "x", scenarios = "S1", parameters = list(), outputMappings = "nope")
    Condition
      Error in `PITask()`:
      ! Field "outputMappings" on PITask "x" must be a list.

# PITask() errors on a malformed scenarios entry

    Code
      PITask(id = "x", scenarios = c("S1", NA))
    Condition
      Error in `PITask()`:
      ! Field `scenarios` on PITask "x" must be a character vector of scenario ids with no NA or empty entries, or empty for none.

---

    Code
      PITask(id = "x", scenarios = "")
    Condition
      Error in `PITask()`:
      ! Field `scenarios` on PITask "x" must be a character vector of scenario ids with no NA or empty entries, or empty for none.

---

    Code
      PITask(id = "x", scenarios = 1)
    Condition
      Error in `PITask()`:
      ! Field `scenarios` on PITask "x" must be a character vector of scenario ids with no NA or empty entries, or empty for none.

# PITask() errors when parameters contains non-PIParameter elements

    Code
      PITask(id = "x", scenarios = "S1", parameters = list("not a record"),
      outputMappings = list(PIOutputMapping(id = "m", scenarios = "S1", outputPath = "PVB",
        observedData = "Laskin")))
    Condition
      Error in `PITask()`:
      ! Element parameters[[1]] on PITask "x" must be a PIParameter.

# PITask() errors when outputMappings contains non-PIOutputMapping elements

    Code
      PITask(id = "x", scenarios = "S1", parameters = list(PIParameter(id = "k",
        scenarios = "S1", path = "x|y", minValue = 0, maxValue = 1, startValue = 0.5)),
      outputMappings = list(42))
    Condition
      Error in `PITask()`:
      ! Element outputMappings[[1]] on PITask "x" must be a PIOutputMapping.

# print(PIParameter) renders a compact summary

    Code
      print(p)
    Output
      <PIParameter>
        * Id: k_liver
        * Scenarios: S1, S2
        * Path: Organism|Liver|Volume
        * Units: l
        * Min / Start / Max: 0.5 / 1 / 2

# print(PIOutputMapping) renders a compact summary

    Code
      print(m)
    Output
      <PIOutputMapping>
        * Id: PVB_obs
        * Scenarios: S1
        * Output Path Id: aciclovir_pvb
        * Observed Data Id: Laskin_GroupA
        * Scaling: lin
        * Weight: 1, 2, 3

# print(PITask) renders header, scenarios, parameter count, mapping count, algorithm

    Code
      print(t)
    Output
      <PITask>
        * Id: aciclovirsimple
        * Scenarios: S1, S2
        * Number of Parameters: 1
        * Number of Output Mappings: 1
        * Algorithm: Monte-Carlo
        * CI Method: hessian

# runPI(project) refuses to run when validation has critical errors

    Code
      runPI(project)
    Condition
      Error in `runPI()`:
      ! Cannot runPI: project has 4 critical validation errors.
      x [crossReferences] PI task 't' references undefined scenarios: DoesNotExist
      x [crossReferences] PI task 't', parameter 'p' references undefined scenarios: DoesNotExist
      x [crossReferences] PI task 't', outputMapping 'm' references undefined scenarios: DoesNotExist
      x [crossReferences] PI task 't', outputMapping 'm' references undefined observed data 'Laskin'
      i Run `validateProject(project)` for a full report.

# .warnUnquantifiedUncertainty fires once per NA-uncertainty parameter

    Code
      .warnUnquantifiedUncertainty("myTask", fakeResult)
    Condition
      Warning:
      Parameter identification task "myTask": uncertainty could not be quantified for parameter "k_clear" (standard deviation, CV, and confidence interval are all "NA").
      i The reported estimate has no usable uncertainty even though convergence is reported. Likely causes: a singular or ill-conditioned Hessian, the estimate sitting at a parameter bound, or the objective being insensitive to this parameter.

# createPITasks() is defunct and aborts

    Code
      createPITasks()
    Condition
      Error:
      ! `createPITasks()` was deprecated in esqlabsR 6.0.0 and is now defunct.
      i Please use the `project` argument of `runPI()` instead.
      i createPITasks() is removed. runPI(project) builds and runs PI tasks in one step.

# runPI() with the legacy first-arg shape (non-Project) emits a soft-deprecation warning

    Code
      runPI(list(SomeTask = "fake"))
    Condition
      Warning:
      The `piTasks` argument of `runPI()` is deprecated as of esqlabsR 6.0.0.
      i Please use the `project` argument instead.
      i Pass a Project object loaded with loadProject() instead of a pre-built list of ParameterIdentification objects.
      Error in `runPI()`:
      ! `runPI()` now requires a <Project> object as its first argument. Migrate via `loadProject()` and a parameterIdentification section in your Project.json.

# setPITask() errors on an unknown task, an unknown scenario, and a field it cannot set

    Code
      setPITask(project, "ghost", scenarios = "x")
    Condition
      Error in `setPITask()`:
      ! PI task "ghost" is not in the project.
      i Add it first with `addPITask()`.

---

    Code
      setPITask(project, "cfg", scenarios = "ghost")
    Condition
      Error in `setPITask()`:
      ! Scenario "ghost" is not in the project.
      i Add it first with `addScenario()`.

---

    Code
      project$setPITask("cfg", parameters = list())
    Condition
      Error:
      ! Cannot change PI task "cfg":
      x Unknown field: "parameters".
      i Allowed fields: "scenarios" and "configuration".
      i Use `addPIParameter()` / `addPIOutputMapping()` for a task's parameters and output mappings.

# addPITask() errors on unknown scenario id

    Code
      addPITask(project, id = "Bad", scenarios = "Ghost", parameters = list(
        PIParameter(id = "k", scenarios = "Ghost", path = "x|y", minValue = 0,
          maxValue = 1, startValue = 0.5)), outputMappings = list(PIOutputMapping(id = "m",
        scenarios = "Ghost", outputPath = "aciclovir_pvb", observedData = "Laskin")))
    Condition
      Warning:
      Canonicalized 2 ids to a safe form:
      * "Bad" -> "bad"
      * "Ghost" -> "ghost"
      Error in `addPITask()`:
      ! Cannot add PI task "bad":
      x scenarios not found in project$definitions$scenarios: ghost

# addPITask() errors on unknown outputPath

    Code
      addPITask(project, id = "Bad", scenarios = "testscenario", parameters = list(
        PIParameter(id = "k", scenarios = "testscenario", path = "x|y", minValue = 0,
          maxValue = 1, startValue = 0.5)), outputMappings = list(PIOutputMapping(id = "m",
        scenarios = "testscenario", outputPath = "DoesNotExist", observedData = "Laskin")))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Bad" -> "bad"
      Error in `addPITask()`:
      ! Cannot add PI task "bad":
      x outputPath 'DoesNotExist' is neither a defined output-path id nor the model path of one. Pass an output-path id (a key in project$definitions$outputPaths) or the literal model path of a defined output path; define new ones with addOutputPath().

# addPITask() errors on duplicate id

    Code
      do.call(addPITask, c(list(project = project), args))
    Condition
      Error:
      ! Cannot add PI task "dup":
      x PI task 'dup' already exists; pass overwrite = TRUE to replace it

# removePITask() warns and no-ops on missing id

    Code
      removePITask(project, "NotThere")
    Condition
      Warning:
      Skipped "notthere": no PI task with this id in the project.
      Warning:
      Canonicalized 1 id to a safe form:
      * "NotThere" -> "notthere"

# addPIParameter() errors on unknown task

    Code
      addPIParameter(project, task = "Ghost", id = "p", scenarios = "testscenario",
        path = "x|y", minValue = 0, maxValue = 1, startValue = 0.5)
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `addPIParameter()`:
      ! PI task "ghost" is not in the project.
      i Add it first with `addPITask()`.

# addPIParameter() errors on unknown scenario id

    Code
      addPIParameter(project, task = "t", id = "ghost-param", scenarios = "Ghost",
        path = "a|b", minValue = 0, maxValue = 1, startValue = 0.5)
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `addPIParameter()`:
      ! scenarios not found: "ghost"

# removePIParameter() warns and no-ops on missing id

    Code
      removePIParameter(project, task = "t", id = "ghost")
    Condition
      Warning:
      Skipped "ghost": no parameter with this id in PI task "t".

# removePIParameter() and removePIOutputMapping() remove several ids in one call

    Code
      removePIOutputMapping(project, task = "aciclovir_fit", id = c("plasma_late",
        "plasma_early", "plasma{2}"))
    Condition
      Warning:
      Skipped "plasma_early" and "plasma{2}": no output mapping with these ids in PI task "aciclovir_fit".

# addPIOutputMapping() errors on unknown outputPath

    Code
      addPIOutputMapping(project, task = "t", id = "m2", scenarios = "testscenario",
        outputPath = "DoesNotExist", observedData = "L")
    Condition
      Error in `addPIOutputMapping()`:
      x outputPath "DoesNotExist" is neither a defined output-path id nor the model path of one.
      i Pass an output-path id (a key in `project$definitions$outputPaths`) or the literal model path of a defined output path; define new ones with `addOutputPath()`.

# addPIParameter() errors on an explicit duplicate id

    Code
      addPIParameter(project, task = "t", id = "dup", path = "a|b", scenarios = "testscenario",
        minValue = 0, maxValue = 1, startValue = 0.5)
    Condition
      Error in `addPIParameter()`:
      ! Parameter "dup" already exists in task "t".
      i Pass `overwrite = TRUE` to replace it.

# PIOutputMapping() validates scaling and the offset / factor / weight fields

    Code
      PIOutputMapping(id = "m", scenarios = "S1", outputPath = "P", observedData = "D",
        xOffset = "not a number")
    Condition
      Error in `PIOutputMapping()`:
      ! Field `xOffset` on PIOutputMapping "m" is invalid: "not a number". Expected a finite numeric value.

---

    Code
      PIOutputMapping(id = "m", scenarios = "S1", outputPath = "P", observedData = "D",
        weight = "heavy")
    Condition
      Error in `PIOutputMapping()`:
      ! Field `weight` on PIOutputMapping "m" is invalid: "heavy". Expected a finite numeric value.

---

    Code
      PIOutputMapping(id = "m", scenarios = "S1", outputPath = "P", observedData = "D",
        scaling = "")
    Condition
      Error in `PIOutputMapping()`:
      ! Field `scaling` on PIOutputMapping "m" is invalid: "". Expected a non-empty string.

# addPITask() rejects malformed outputMappings with a typed error

    Code
      addPITask(project, id = "t", scenarios = "testscenario", parameters = list(
        PIParameter(id = "k", scenarios = "testscenario", path = "x|y", minValue = 0,
          maxValue = 1, startValue = 0.5)), outputMappings = list("not a mapping"))
    Condition
      Error in `PITask()`:
      ! Element outputMappings[[1]] on PITask "t" must be a PIOutputMapping.

# runPI(tasks = ) aborts on an unknown task name

    Code
      runPI(project, tasks = "Ghost")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `runPI()`:
      ! Unknown `tasks`: "ghost". Available: "aciclovirsimple".

# .parsePIOutputMappings loads a mapping the constructor would reject

    Code
      PIOutputMapping(id = "m1", scenarios = "s1", observedData = "d1")
    Condition
      Error in `PIOutputMapping()`:
      ! argument "outputPath" is missing, with no default

# .parsePIParameters loads a parameter the constructor would reject

    Code
      PIParameter(id = "p1", scenarios = "s1", path = "Aciclovir|Lipophilicity",
        maxValue = 2, startValue = 0)
    Condition
      Error in `PIParameter()`:
      ! argument "minValue" is missing, with no default

# runPI aborts on a mapped data set not found while a source cannot be read

    Code
      runPI(project, tasks = "cohort_b_fit")
    Condition
      Error in `runPI()`:
      x Observed data set "Cohort B plasma" not found.
      ! Observed-data source "cohort_b_export" could not be read, and this data set may be in it.
      Caused by error in `runPI()`:
      ! Observed-data source file not found: '<data>/cohort_b_export.pkml'.

# runPI lists the known data sets when a mapped data set is not found

    Code
      suppressMessages(runPI(project, tasks = "cohort_b_fit"))
    Condition
      Error in `.createSinglePITask()`:
      x Dataset "Cohort B plasma" not found
      i Available datasets: "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_" and "Digitized plasma"

# runPI(project) refuses an individual whose seed is not a whole number

    Code
      runPI(project)
    Condition
      Error in `runPI()`:
      ! Cannot runPI: project has 1 critical validation error.
      x [individuals] Field 'seed' in individual 'indiv1' must be a whole number
      i Run `validateProject(project)` for a full report.

# runPI(observedData = ) lists the listed and the known data sets when a data set is in neither

    Code
      suppressMessages(runPI(project, tasks = "cohort_b_fit", observedData = list(
        `Cohort B Plasma` = cohortBPlasmaDataSet())))
    Condition
      Error in `.createSinglePITask()`:
      x Dataset "Cohort B plasma" not found
      i Available datasets: "Cohort B Plasma" and "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_"

# runPI(observedData = ) aborts on a value that is not a named list of DataSet objects

    Code
      runPI(project, observedData = cohortB)
    Condition
      Error in `runPI()`:
      ! `observedData` must be `NULL` or a named list of <DataSet> objects.
      x It is a <DataSet>, not a list.

---

    Code
      runPI(project, observedData = cohortBTable)
    Condition
      Error in `runPI()`:
      ! `observedData` must be `NULL` or a named list of <DataSet> objects.
      x It is a <data.frame>, not a list.

---

    Code
      runPI(project, observedData = list(cohortB))
    Condition
      Error in `runPI()`:
      ! `observedData` must be `NULL` or a named list of <DataSet> objects.
      x Entry 1 has no name.
      i Name each entry by the name the project uses for it, as in `list("<name>" = <object>)`.

---

    Code
      runPI(project, observedData = stats::setNames(list(cohortB, cohortB, cohortB),
      c("Cohort B plasma", NA, "")))
    Condition
      Error in `runPI()`:
      ! `observedData` must be `NULL` or a named list of <DataSet> objects.
      x Entries 2 and 3 have no name.
      i Name each entry by the name the project uses for it, as in `list("<name>" = <object>)`.

---

    Code
      runPI(project, observedData = list(`Cohort B plasma` = cohortB,
        `Cohort B plasma` = cohortB))
    Condition
      Error in `runPI()`:
      ! `observedData` must be `NULL` or a named list of <DataSet> objects.
      x Entry name "Cohort B plasma" is used more than once.
      i Give each name once; an entry replaces the project's entry of that name.

---

    Code
      runPI(project, observedData = list(`Cohort B plasma` = list(`Cohort B plasma` = cohortB),
      `Cohort C plasma` = cohortBTable, `Cohort D plasma` = cohortBTable))
    Condition
      Error in `runPI()`:
      ! `observedData` must be `NULL` or a named list of <DataSet> objects.
      x Entry "Cohort B plasma" is a <list>, not a <DataSet>.
      x Entries "Cohort C plasma" and "Cohort D plasma" are <data.frame> objects, not <DataSet> objects.
      i Pass the list `loadObservedData()` returns as it is, not inside another list.

---

    Code
      runPI(project, observedData = list(`Cohort A plasma` = cohortB,
        `Cohort B plasma` = numeric(0), `Cohort C plasma` = character(0)))
    Condition
      Error in `runPI()`:
      ! `observedData` must be `NULL` or a named list of <DataSet> objects.
      x Entry "Cohort B plasma" is a <numeric>, not a <DataSet>.
      x Entry "Cohort C plasma" is a <character>, not a <DataSet>.

