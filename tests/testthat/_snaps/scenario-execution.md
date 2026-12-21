# runScenarios rejects a simulationRunOptions that is not the class

    Code
      runScenarios(project, scenarios = "testscenario", simulationRunOptions = 4)
    Condition
      Error in `runScenarios()`:
      ! `simulationRunOptions` must be an <ospsuite::SimulationRunOptions>, not a number.
      i Build one with `ospsuite::SimulationRunOptions$new(numberOfCores = 4)`.
      i To change how the solver behaves, pass `solverSettings` instead, as `list(relTol = 1e-6)`.

---

    Code
      buildSimulations(project, scenarios = "testscenario", simulationRunOptions = list(
        relTol = 1e-06))
    Condition
      Error in `buildSimulations()`:
      ! `simulationRunOptions` must be an <ospsuite::SimulationRunOptions>, not a list.
      i Build one with `ospsuite::SimulationRunOptions$new(numberOfCores = 4)`.
      i To change how the solver behaves, pass `solverSettings` instead, as `list(relTol = 1e-6)`.

# buildSimulations reports an unsound solverSettings argument

    Code
      buildSimulations(project, scenarios = "testscenario", solverSettings = list(
        reltol = 1e-04, mxStep = 1.5))
    Condition
      Error in `buildSimulations()`:
      ! Invalid `solverSettings`:
      x solverSettings has unknown setting 'reltol'; the settings are absTol, checkForNegativeValues, h0, hMax, hMin, mxStep, relTol, useJacobian
      x solverSettings$mxStep must be a single whole number between 1 and 2147483647

# runScenarios stops on a requested scenario's undefined individual

    Code
      runScenarios(project, scenarios = "populationscenario")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot runScenarios: project has 1 critical validation error.
      x [crossReferences] Scenario 'populationscenario' references undefined individual 'indiv_1' (did you mean 'indiv1'?)
      i Run `validateProject(project)` for a full report.

# buildSimulations(stopIfFails = FALSE) leaves out a scenario with an undefined individual

    Code
      built <- buildSimulations(project, scenarios = c("testscenario",
        "populationscenario"), stopIfFails = FALSE)
    Condition
      Warning:
      ! `buildSimulations()` leaves out 1 scenario that uses a definition with a critical error: "populationscenario".
      x [crossReferences] Scenario 'populationscenario' references undefined individual 'indiv_1' (did you mean 'indiv1'?)
      i The other scenarios are built. Fix the definitions above, or set `stopIfFails = TRUE` to stop on these errors instead.

# runScenarios() stops on a requested scenario the project does not define

    Code
      runScenarios(project, scenarios = c("testscenario", "testscenari"))
    Condition
      Error in `runScenarios()`:
      ! Unknown scenario names: "testscenari".

# buildSimulations(stopIfFails = FALSE) skips a requested scenario the project does not define

    Code
      built <- buildSimulations(project, scenarios = c("testscenario", "testscenari"),
      stopIfFails = FALSE)
    Condition
      Warning:
      Skipping requested scenario the project does not define: "testscenari".

# a parameter-set and an initial-condition path the model lacks are named

    Code
      runScenarios(project, scenarios = "testscenario")
    Condition
      Error in `runScenarios()`:
      ! Could not build scenario "testscenario".
      i Pass `stopIfFails = FALSE` to skip it and build the other scenarios.
      Caused by error in `initializeSimulation()`:
      ! The model of simulation "testscenario" has no parameter or molecule at these paths: "Organism|Liverr|Volume" and "Organism|VenousBlood|Plasma|Aciclovirr".
      i Pass `stopIfParameterNotFound = FALSE` to skip them.

# customParams values of another length stop with the field named

    Code
      buildSimulations(project, scenarios = "testscenario", customParams = list(
        paths = c("Organism|Liver|Volume", "Organism|Kidney|Volume",
          "Organism|Brain|Volume"), values = c(0.5, 0.6), units = "l"))
    Condition
      Error in `buildSimulations()`:
      ! `customParams$values` has length 2, but it must have length 1 or 3, one element per path.

# a modelFile that is still a Git LFS pointer is named as one

    Code
      runScenarios(project, scenarios = "testscenario")
    Condition
      Error in `runScenarios()`:
      ! Could not build scenario "testscenario".
      i Pass `stopIfFails = FALSE` to skip it and build the other scenarios.
      Caused by error in `.prepareScenario()`:
      x '<project>/Models/Simulations/pointer.pkml' is a Git LFS pointer file, not the file it stands for.
      i Fetch the real file with `git lfs pull`, then try again.

# a user parameter path the model lacks still stops the build

    Code
      buildSimulations(project, scenarios = "testscenario", customParams = list(
        paths = "Organism|NoSuchContainer|NoSuchParameter", values = 1, units = ""))
    Condition
      Error in `buildSimulations()`:
      ! Could not build scenario "testscenario".
      i Pass `stopIfFails = FALSE` to skip it and build the other scenarios.
      Caused by error in `initializeSimulation()`:
      ! The model of simulation "testscenario" has no parameter or molecule at this path: "Organism|NoSuchContainer|NoSuchParameter".
      i Pass `stopIfParameterNotFound = FALSE` to skip it.

# .resolveScenarioPopulation aborts on an unresolved programmatic entry

    Code
      .resolveScenarioPopulation(scenario, project, cache)
    Condition
      Error in `.resolveScenarioPopulation()`:
      x Population "testpopulation" referenced by scenario "populationscenario" was injected in a previous session and holds no data now.
      i A programmatic population holds its <Population> only in the session that added it.
      i Re-add it with `addPopulationObject()` in this session, or run `saveProject()` once to freeze it to a CSV file that survives a reload.

# .resolveScenarioPopulation warns when one id resolves two ways in a run

    Code
      invisible(.resolveScenarioPopulation(project$definitions$scenarios[[
        "populationscenariofromcsv"]], project, cache))
    Condition
      Warning:
      ! Population "testpopulation" resolves to more than one population in this run.
      i Scenario "populationscenariofromcsv" resolves it as "csv", another scenario in the same run resolves it differently.
      i Each scenario gets the population it asks for. Check readPopulationFromCSV on the scenarios sharing this population.

# a relative modelFile with NULL simulationsFolder aborts with a clear message

    Code
      runScenarios(project, scenarios = "testscenario")
    Condition
      Error in `runScenarios()`:
      ! Could not build scenario "testscenario".
      i Pass `stopIfFails = FALSE` to skip it and build the other scenarios.
      Caused by error in `.prepareScenario()`:
      x Cannot resolve the model file for scenario "testscenario".
      i modelFile "Aciclovir.pkml" is relative but the project has no simulationsFolder to resolve it against.

# a relative modelFile that escapes the simulations folder is rejected

    Code
      runScenarios(project, scenarios = "testscenario")
    Condition
      Error in `.abortValidationErrors()`:
      ! Cannot runScenarios: project has 1 critical validation error.
      x [scenarios] Scenario 'testscenario' references a modelFile outside the project folder: ../../../../etc/passwd
      i Run `validateProject(project)` for a full report.

# a CSV-population scenario names the missing csv file rather than failing in the backend

    Code
      runScenarios(project, scenarios = "populationscenariofromcsv")
    Condition
      Error in `runScenarios()`:
      ! Could not build scenario "populationscenariofromcsv".
      i Pass `stopIfFails = FALSE` to skip it and build the other scenarios.
      Caused by error in `.resolveCsvPopulation()`:
      x Cannot read population "testpopulation" for scenario "populationscenariofromcsv": 'testpopulation.csv' is not in the populations folder.
      i Expected it under '<project>/Populations'.
      i Place the csv file there, or point populationsFolder at the folder that holds it.

# a population added with addPopulationFromCSV names its missing file when the scenario runs

    Code
      runScenarios(project, scenarios = "populationscenario")
    Condition
      Error in `runScenarios()`:
      ! Could not build scenario "populationscenario".
      i Pass `stopIfFails = FALSE` to skip it and build the other scenarios.
      Caused by error in `.resolveCsvPopulation()`:
      x Cannot read population "pksim_adults" for scenario "populationscenario": 'Adults_PK-Sim.csv' is not in the populations folder.
      i Expected it under '<project>/Populations'.
      i Place the csv file there, or point populationsFolder at the folder that holds it.

# a CSV-population scenario with NULL populationsFolder aborts with a clear message

    Code
      runScenarios(project, scenarios = "populationscenariofromcsv")
    Condition
      Error in `runScenarios()`:
      ! Could not build scenario "populationscenariofromcsv".
      i Pass `stopIfFails = FALSE` to skip it and build the other scenarios.
      Caused by error in `.resolveCsvPopulation()`:
      x Cannot resolve the population csv for scenario "populationscenariofromcsv".
      i population "testpopulation" is read from a csv but the project has no populationsFolder to resolve it against.

