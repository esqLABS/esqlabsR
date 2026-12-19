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

# ensureValid() counts only the errors of the definitions in use

    Code
      problems <- project$ensureValid(sections = "scenarios", opName = "runScenarios",
        used = list(scenarios = "s2"))
    Message
      `validateProject(project)` reports 1 more critical error in definitions this call does not use.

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
      x [plots] Plot 'p1' draws from a DataCombined the project does not define: Ghost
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

# .validatePlots flags an unknown plotType from JSON, once per plot

    Code
      lapply(result$critical_errors, function(e) {
        list(message = e$message, definitions = e$definitions)
      })
    Output
      [[1]]
      [[1]]$message
      [1] "Plot 'p_spaghetti' has an unknown plotType: spaghetti. Must be one of: individual, population, observedVsSimulated, residualsVsSimulated, residualsVsTime"
      
      [[1]]$definitions
      [[1]]$definitions$plots
      [1] "p_spaghetti"
      
      
      
      [[2]]
      [[2]]$message
      [1] "Plot 'p_box' has an unknown plotType: boxWhisker. Must be one of: individual, population, observedVsSimulated, residualsVsSimulated, residualsVsTime"
      
      [[2]]$definitions
      [[2]]$definitions$plots
      [1] "p_box"
      
      
      

# validateProject() flags a dataCombined naming an undefined observed data set

    Code
      validateProject(project)
    Output
      Validation report: 2 critical errors, 0 warnings.
      crossReferences
        x [Invalid Reference] DataCombined 'profile' references undefined data set 'Laskin 1983.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_' (did you mean 'Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_'?)
        x [Invalid Reference] DataCombined 'profile' references undefined data set 'laskin 1982.group a_aciclovir_1_human_male_peripheralvenousblood_plasma_2.5 mg/kg_iv_' (did you mean 'Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_'?)
      13 sections OK.

# a missing observed-data file leaves dataCombined data sets unchecked

    Code
      validateProject(project)
    Output
      Validation report: 0 critical errors, 1 warning.
      observedDataSources
        ! [File Not Found] Observed-data source 1 references non-existent file: Aciclovir_TimeValuesData.xlsx
      13 sections OK.

# a data set name in two sources leaves dataCombined data sets unchecked

    Code
      validateProject(project)
    Output
      Validation report: 0 critical errors, 1 warning.
      crossReferences
        ! [Unchecked Reference] The observed data could not be loaded, so the observed data sets named by dataCombined entries and PI output mappings were not checked; run loadObservedData(project) to see the error
      13 sections OK.

# an unchecked-data warning leaves out a source the section reports

    Code
      validateProject(project)
    Output
      Validation report: 0 critical errors, 2 warnings.
      observedDataSources
        ! [File Not Found] Observed-data source 2 references non-existent file: cohort_b.pkml
      crossReferences
        ! [Unchecked Reference] Observed-data source 'aciclovir_timevaluesdata' could not be loaded, so the observed data sets named by dataCombined entries and PI output mappings were not checked; run loadObservedData(project) to see the error
      12 sections OK.

# an added DataSet whose temporary copy is gone leaves data sets unchecked

    Code
      validateProject(project)
    Output
      Validation report: 0 critical errors, 1 warning.
      crossReferences
        ! [Unchecked Reference] Observed-data source 'trial' could not be loaded, so the observed data sets named by dataCombined entries and PI output mappings were not checked; run loadObservedData(project) to see the error
      13 sections OK.

# createPlots() stops at validation on an undefined observed data set

    Code
      createPlots(project, plots = "profile_plot")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot createPlots: project has 1 critical validation error.
      x [crossReferences] DataCombined 'profile' references undefined data set 'Laskin 1982'
      i Run `validateProject(project)` for a full report.

# validateProject() flags a PI outputMapping naming a data set in another letter case

    Code
      validateProject(project)
    Output
      Validation report: 1 critical error, 0 warnings.
      crossReferences
        x [Invalid Reference] PI task 'aciclovirsimple', outputMapping 'pvb' references undefined observed data 'laskin 1982.group a_aciclovir_1_human_male_peripheralvenousblood_plasma_2.5 mg/kg_iv_' (did you mean 'Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_'?)
      13 sections OK.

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

# the run gate validates the application parameter sets a scenario applies

    Code
      buildSimulations(project)
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot buildSimulations: project has 1 critical validation error.
      x [applicationParameterSets] Set 'iv_250mg_default' in applicationParameterSets contains empty parameter paths
      i Run `validateProject(project)` for a full report.

# the run gate validates the individual parameter sets a scenario applies

    Code
      buildSimulations(project)
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot buildSimulations: project has 1 critical validation error.
      x [individualParameterSets] Set 'adult_male_default' in individualParameterSets contains empty parameter paths
      i Run `validateProject(project)` for a full report.

