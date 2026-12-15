# validateProject() rejects non-Project inputs

    Code
      validateProject("not a project")
    Condition
      Error in `validateProject()`:
      ! `project` must be a <Project> object; got <character>.

# .validateObservedData flags unknown type and missing required fields

    Code
      msgs
    Output
      [1] "Observed-data source 1 has invalid type 'weird'. Must be one of: \"excel\" or \"pkml\""
      [2] "Observed-data source 2 (excel) is missing required field 'file'"                       
      [3] "Observed-data source 2 (excel) is missing required field 'importerConfiguration'"      
      [4] "Observed-data source 3 is missing required field 'type'"                               

# .validatePlots warns on plotType-irrelevant fields (non-blocking)

    Code
      cat(sort(msgs), sep = "\n")
    Output
      Plot 'p_ind' of plotType 'individual' sets 'quantiles', which only applies to plotType 'population' and is ignored.
      Plot 'p_pop' of plotType 'population' sets 'foldDistance', which only applies to plotType 'observedVsSimulated' and is ignored.

# .validateCrossReferences suggests a near match for an individual's parameterSets

    Code
      cat(msgs[grepl("Individual", msgs)], sep = "\n")
    Output
      Individual 'I1' references undefined parameterSets: PresysSet2 (did you mean 'PresysSet1'?)

# .validateCrossReferences suggests a near match for an application's parameterSets

    Code
      cat(msgs[grepl("Application", msgs)], sep = "\n")
    Output
      Application 'A1' references undefined parameterSets: PresysSet2 (did you mean 'PresysSet1'?)

# ensureValid() aborts with a formatted summary on critical errors

    Code
      project$ensureValid(sections = c("scenarios"), opName = "runScenarios")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot runScenarios: project has 1 critical validation error.
      x [scenarios] Scenario 's1' has no modelFile
      i Run `validateProject(project)` for a full report.

# ensureValid(stopOnError = FALSE) warns with the summary and goes on

    Code
      project$ensureValid(sections = c("scenarios"), opName = "runScenarios",
      stopOnError = FALSE, argName = "stopIfFails")
    Condition
      Warning:
      ! `runScenarios()` goes on although the project has 1 critical validation error:
      x [scenarios] Scenario 's1' has no modelFile
      i What cannot be resolved is skipped with a warning where possible, so the results can be incomplete.
      i Set `stopIfFails = TRUE` to stop on these errors instead, or run `validateProject(project)` for a full report.

# the run gate validates the initial conditions a scenario build applies

    Code
      buildSimulations(project)
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot buildSimulations: project has 1 critical validation error.
      x [initialConditions] Set 'presysset' in initialConditions contains entries without a unit
      i Run `validateProject(project)` for a full report.

# createPlots() aborts on a clearly broken project

    Code
      createPlots(project)
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createPlots: project has 1 critical validation error.
      x [plots] plotConfiguration references unknown dataCombined: Ghost
      i Run `validateProject(project)` for a full report.

# buildSimulations() aborts on a critical error in the parts it uses

    Code
      buildSimulations(project)
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot buildSimulations: project has 1 critical validation error.
      x [crossReferences] Scenario 's1' references undefined individual 'ghost_individual'
      i Run `validateProject(project)` for a full report.

# .abortValidationErrors escapes glue metacharacters in messages

    Code
      .abortValidationErrors(results, "runScenarios")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot runScenarios: project has 2 critical validation errors.
      x [scenarios] Scenario "Dose {mg}" is broken
      x [scenarios] Scenario S{1} also broken
      i Run `validateProject(project)` for a full report.

# print.ValidationResults renders a grouped summary with glyphs

    Code
      print(.fakeValidationResults())
    Output
      Validation report: 2 critical errors, 2 warnings.
      scenarios
        x [Invalid Reference] Scenario 'S1' references undefined individual 'ghost'
        ! [Data] Scenario 'S1' modelFile not found on disk
      parameterSets
        ! [Data] No parameter sets defined
      crossReferences
        x [Invalid Reference] dataCombined references undefined scenarios: ghost
      1 section OK.

# print.ValidationResults renders an all-OK line for a clean result

    Code
      print(clean)
    Output
      Validation report: 0 critical errors, 0 warnings.
      v No issues found.

