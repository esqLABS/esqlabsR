# createScenariosFromPKML adds scenarios in place and returns the project invisibly

    Code
      result <- createScenariosFromPKML(pkmlInProject(project), project = project,
      scenarios = "seeded")
    Message
      Added 1 scenario: "seeded"

# user alias ignored in favour of registered id emits an inform

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "seeded",
      outputPaths = stats::setNames(existingPath, "myAlias"))
    Message
      Output path alias "myAlias" ignored: path "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" is already registered as "aciclovir_pvb".
      Added 1 scenario: "seeded"

# named outputPaths colliding with an existing id mapped to a different path abort and leave the project unchanged

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "seeded",
      outputPaths = c(aciclovir_pvb = "Organism|Some|Other|Path"))
    Condition
      Error in `.resolveScenarioOutputPaths()`:
      x Output path id "aciclovir_pvb" already maps to a different path.
      i Existing: "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
      i Requested: "Organism|Some|Other|Path"

# new outputPaths names that convert to existing ids abort naming every one and leave the project unchanged

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "seeded",
      outputPaths = c(Aciclovir_PVB = "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container",
        Aciclovir_Fat_Cell = "Organism|Kidney|Intracellular|Aciclovir|Concentration in container"))
    Condition
      Warning:
      Canonicalized 2 ids to a safe form:
      * "Aciclovir_PVB" -> "aciclovir_pvb"
      * "Aciclovir_Fat_Cell" -> "aciclovir_fat_cell"
      Error in `project$createScenariosFromPKML()`:
      ! Output paths "aciclovir_pvb" and "aciclovir_fat_cell" already exist.
      i Choose names that the project does not use yet.

# one new outputPaths name that converts to an existing id aborts and leaves the project unchanged

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "seeded",
      outputPaths = c(Aciclovir_PVB = "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container"))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Aciclovir_PVB" -> "aciclovir_pvb"
      Error in `project$createScenariosFromPKML()`:
      ! Output path "aciclovir_pvb" already exists.
      i Choose a name that the project does not use yet.

# two new outputPaths names that differ only by letter case abort and leave the project unchanged

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "seeded",
      outputPaths = c(Liver = "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container",
        liver = "Organism|Liver|Pericentral|Intracellular|Aciclovir|Concentration in container"))
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Liver" -> "liver"
      Error in `project$createScenariosFromPKML()`:
      ! Ids collide after canonicalization:
      x "Liver" and "liver" -> "liver"
      i Two distinct ids that canonicalize to the same id are ambiguous; rename so they differ by more than case or forbidden characters.

# unknown parameterSets abort and leave the project unchanged

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "seeded",
      parameterSets = "DoesNotExist")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "DoesNotExist" -> "doesnotexist"
      Error in `project$createScenariosFromPKML()`:
      ! Cannot add scenario "seeded":
      x parameterSets not found in the project's parameter sets: doesnotexist

# an unknown application aborts

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "seeded",
      application = "NoSuchProtocol")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "NoSuchProtocol" -> "nosuchprotocol"
      Error in `project$createScenariosFromPKML()`:
      ! Cannot add scenario "seeded":
      x application 'nosuchprotocol' not found in applications

# duplicate scenario names are expanded with numeric suffixes

    Code
      createScenariosFromPKML(c(pkmlFixture, pkmlFixture), project = project,
      scenarios = c("s", "s"))
    Condition
      Warning:
      Duplicate scenario names found and made unique by adding indices:
      i Duplicated names: "s", renamed to "s_2"
    Message
      Added 2 scenarios: "s" and "s_2"

# a typed scenario name that is canonicalized warns as addScenario() does

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "My PKML Scenario")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "My PKML Scenario" -> "my_pkml_scenario"
    Message
      Added 1 scenario: "my_pkml_scenario"

# a typed name matching a project scenario but for case is reported before its suffix

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "TestScenario",
      parameterSets = "Global")
    Condition
      Warning:
      Canonicalized 2 ids to a safe form:
      * "TestScenario" -> "testscenario"
      * "Global" -> "global"
      Warning:
      Duplicate scenario names found and made unique by adding indices:
      i Duplicated names: "testscenario", renamed to "testscenario_2"
    Message
      Added 1 scenario: "testscenario_2"

# scenario names containing braces are reported verbatim

    Code
      createScenariosFromPKML(c(pkmlFixture, pkmlFixture), project = project,
      scenarios = "s{x}")
    Condition
      Warning:
      Duplicate scenario names found and made unique by adding indices:
      i Duplicated names: "s{x}", renamed to "s{x}_2"
    Message
      Added 2 scenarios: "s{x}" and "s{x}_2"

# createScenariosFromPKML names the per-scenario form of an invalid simulation time

    Code
      createScenariosFromPKML(pkml, project = project, scenarios = "aciclovir_24h",
        simulationTime = c(0, 24))
    Condition
      Error in `createScenariosFromPKML()`:
      ! `simulationTime` must be a length-3 numeric vector `c(start, end, resolution)`, or the same grid as a string "0, 42, 48" (several intervals separated by ";"). To give each scenario its own grid, pass a list with one grid per scenario.

---

    Code
      createScenariosFromPKML(c(pkml, pkml), project = project, scenarios = c(
        "aciclovir_24h", "aciclovir_48h"), simulationTime = list(c(0, 24, 1), c(0, 48)))
    Condition
      Error in `createScenariosFromPKML()`:
      ! `simulationTime` must be a length-3 numeric vector `c(start, end, resolution)`, or the same grid as a string "0, 42, 48" (several intervals separated by ";"). To give each scenario its own grid, pass a list with one grid per scenario.

# createScenariosFromPKML stops on a simulation unit that is not a time unit and adds nothing

    Code
      createScenariosFromPKML(pkml, project = project, scenarios = c("hours",
        "no_unit"), simulationTimeUnit = c("h", NA))
    Condition
      Error in `project$createScenariosFromPKML()`:
      ! Cannot add scenario "no_unit":
      x simulationTimeUnit must be a time unit such as "min", "h" or "day(s)", not NA

# createScenariosFromPKML stops on a steady-state unit that is not a time unit and adds nothing

    Code
      createScenariosFromPKML(pkmlInProject(project), project = project, scenarios = "ss",
      steadyState = TRUE, steadyStateTime = 10, steadyStateTimeUnit = "hours")
    Condition
      Error in `project$createScenariosFromPKML()`:
      ! Cannot add scenario "ss":
      x steadyStateTimeUnit must be a time unit such as "min", "h" or "day(s)", not "hours"

# NULL simulationsFolder falls back to the absolute pkml path with a warning

    Code
      suppressMessages(createScenariosFromPKML(pkmlFixture, project = project,
        scenarios = "seeded"))
    Condition
      Warning:
      ! The project has no simulationsFolder; storing an absolute model file path.
      i Set a simulationsFolder on the project so the scenario stores a portable relative path ('<tmp-path>').

# inconsistent vector argument lengths abort

    Code
      createScenariosFromPKML(rep(pkmlInProject(project), 2), project = project,
      scenarios = c("A", "B", "C"))
    Condition
      Error in `.getScenarioCount()`:
      ! Inconsistent vector argument lengths:
      x All vector arguments with length > 1 must have the same length
      i Found lengths: 2 and 3

