# Scenario requires an id

    Code
      Scenario()
    Condition
      Error in `Scenario()`:
      ! `id` must be a single non-empty string.

---

    Code
      Scenario(id = NA_character_)
    Condition
      Error in `Scenario()`:
      ! `id` must be a single non-empty string.

# addScenario aborts when a referenced individual is unknown

    Code
      addScenario(project, id = "bad", modelFile = "Aciclovir.pkml", individual = "Ghost")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `addScenario()`:
      ! Cannot add scenario "bad":
      x individual 'ghost' not found in individuals

# addScenario suggests the closest existing id for a dangling reference

    Code
      addScenario(project, id = "bad", modelFile = "Aciclovir.pkml", individual = "indiv2")
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "bad":
      x individual 'indiv2' not found in individuals (did you mean 'indiv1'?)

---

    Code
      addScenario(project, id = "bad", modelFile = "Aciclovir.pkml", outputPaths = "aciclovir_pv")
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "bad":
      x outputPaths not found in outputPaths: aciclovir_pv (did you mean 'aciclovir_pvb'?)

# addScenario leaves the reference error bare when no id is close

    Code
      addScenario(project, id = "bad", modelFile = "Aciclovir.pkml", outputPaths = "somethingentirelyunrelated")
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "bad":
      x outputPaths not found in outputPaths: somethingentirelyunrelated

# addScenario aborts eagerly on a dangling initialConditions ref

    Code
      addScenario(project, id = "bad", modelFile = "Aciclovir.pkml",
        initialConditions = "ghostset")
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "bad":
      x initialConditions not found in project$definitions$initialConditions: ghostset

# addScenario names both simulation-time forms on a bad value

    Code
      addScenario(project, id = "bad", modelFile = "Aciclovir.pkml", simulationTime = c(
        0, 42))
    Condition
      Error in `addScenario()`:
      ! `simulationTime` must be a length-3 numeric vector `c(start, end, resolution)`, or the same grid as a string "0, 42, 48" (several intervals separated by ";"). Several intervals can also be given as a list of length-3 numeric vectors.

# setScenario aborts eagerly on a dangling initialConditions ref

    Code
      setScenario(project, "sc", initialConditions = "ghostset")
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "sc":
      x initialConditions not found in project$definitions$initialConditions: ghostset

# addScenario rejects NA-valued FK args

    Code
      addScenario(project, id = "S", modelFile = "Aciclovir.pkml", individual = NA_character_)
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "S" -> "s"
      Error in `addScenario()`:
      ! Cannot add scenario "s":
      x individual must be a non-empty string or NULL

---

    Code
      addScenario(project, id = "S", modelFile = "Aciclovir.pkml", outputPaths = c(
        "Output1", NA_character_))
    Condition
      Warning:
      Canonicalized 2 ids to a safe form:
      * "S" -> "s"
      * "Output1" -> "output1"
      Error in `addScenario()`:
      ! Cannot add scenario "s":
      x outputPaths must be a character vector or a list of ids, with no NA or empty id

# addScenario keeps rejecting a reference list holding a non-string

    Code
      addScenario(project, id = "badlist", modelFile = "Aciclovir.pkml", outputPaths = list(
        "aciclovir_pvb", 1))
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "badlist":
      x outputPaths must be a character vector or a list of ids, with no NA or empty id

# removeScenario skips an id holding braces with a warning

    Code
      removeScenario(project, "ghost{x}")
    Condition
      Warning:
      Skipped "ghost{x}": no scenario with this id in the project.

# addScenario aborts on an existing id, replaces it with overwrite

    Code
      addScenario(project, id = existing, modelFile = "Aciclovir.pkml")
    Condition
      Error in `addScenario()`:
      ! Scenario "populationscenario" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addScenario stops on time units and steady-state values a scenario cannot be simulated with and adds nothing

    Code
      addScenario(project, "aciclovir_steady", modelFile = "Aciclovir.pkml",
        individual = "indiv1", simulationTimeUnit = "mg", steadyState = NA,
        steadyStateTime = "abc", steadyStateTimeUnit = "banana",
        overwriteFormulasInSS = NA)
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "aciclovir_steady":
      x simulationTimeUnit must be a time unit such as "min", "h" or "day(s)", not "mg"
      x steadyState must be a single `TRUE` or `FALSE`
      x steadyStateTime must be a single finite number
      x steadyStateTimeUnit must be a time unit such as "min", "h" or "day(s)", not "banana"
      x overwriteFormulasInSS must be a single `TRUE` or `FALSE`

---

    Code
      addScenario(project, "aciclovir_steady", modelFile = "Aciclovir.pkml",
        individual = "indiv1", steadyStateTimeUnit = "")
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "aciclovir_steady":
      x steadyStateTimeUnit must be a time unit such as "min", "h" or "day(s)", not ""

---

    Code
      addScenario(project, "aciclovir_steady", modelFile = "Aciclovir.pkml",
        individual = "indiv1", steadyStateTimeUnit = NA_character_)
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "aciclovir_steady":
      x steadyStateTimeUnit must be a time unit such as "min", "h" or "day(s)", not NA

# setScenario rejects `overwrite` instead of quietly setting a different field

    Code
      setScenario(project, "testscenario", overwrite = TRUE)
    Condition
      Error in `setScenario()`:
      ! `setScenario()` has no `overwrite` argument.
      i It always updates the scenario named by `id`; `addScenario()` is the one with `overwrite`.
      i For the steady-state model option, pass `overwriteFormulasInSS` in full.

# setScenario names a field it cannot set rather than dropping it

    Code
      project$setScenario("testscenario", simulationType = "Population")
    Condition
      Error:
      ! Cannot change scenario "testscenario":
      x Unknown field: "simulationType".
      i Allowed fields: "modelFile", "label", "individual", "population", "application", "parameterSets", "initialConditions", "outputPaths", "simulationTime", "simulationTimeUnit", "steadyState", "steadyStateTime", "steadyStateTimeUnit", "overwriteFormulasInSS", and "solverSettings".

# setScenario requires its fields to be named

    Code
      setScenario(project, "testscenario", "Aciclovir.pkml")
    Condition
      Error in `setScenario()`:
      ! Every field must be named.
      x No name on field 1.
      i Pass each field as `name = value`.

# addScenario rejects an unsound solverSettings block

    Code
      addScenario(project, "stiff", modelFile = "Aciclovir.pkml", solverSettings = list(
        reltol = 1e-06, mxStep = 1.5))
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "stiff":
      x solverSettings has unknown setting 'reltol'; the settings are absTol, checkForNegativeValues, h0, hMax, hMin, mxStep, relTol, useJacobian
      x solverSettings$mxStep must be a single whole number between 1 and 2147483647

# setScenario rejects an unsound solverSettings block

    Code
      setScenario(project, "testscenario", solverSettings = list(hMax = "big"))
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x solverSettings$hMax must be a single non-negative number

# addScenario(), setScenario() and duplicateScenario() stop when given a Scenario record as id

    Code
      addScenario(project, sc)
    Condition
      Error in `addScenario()`:
      ! `id` must be the id of a scenario, not a <Scenario> record.
      i Pass the id (for a record `sc`, that is `sc$id`) and give each field as its own argument.
      i To copy a scenario, use `duplicateScenario()`.

---

    Code
      addScenario(project, sc, overwrite = TRUE)
    Condition
      Error in `addScenario()`:
      ! `id` must be the id of a scenario, not a <Scenario> record.
      i Pass the id (for a record `sc`, that is `sc$id`) and give each field as its own argument.
      i To copy a scenario, use `duplicateScenario()`.

---

    Code
      setScenario(project, sc)
    Condition
      Error in `setScenario()`:
      ! `id` must be the id of a scenario, not a <Scenario> record.
      i Pass the id (for a record `sc`, that is `sc$id`) and give each field as its own argument.
      i To copy a scenario, use `duplicateScenario()`.

---

    Code
      project$setScenario(sc)
    Condition
      Error:
      ! `id` must be the id of a scenario, not a <Scenario> record.
      i Pass the id (for a record `sc`, that is `sc$id`) and give each field as its own argument.
      i To copy a scenario, use `duplicateScenario()`.

---

    Code
      duplicateScenario(project, sc, "copied")
    Condition
      Error in `duplicateScenario()`:
      ! `id` must be the id of a scenario, not a <Scenario> record.
      i Pass the id; for a record `sc`, that is `sc$id`.

# addScenario() refuses a one-element list for a single-value field

    Code
      addScenario(project, "aciclovir_iv", modelFile = list("Aciclovir.pkml"))
    Condition
      Error in `addScenario()`:
      ! `modelFile` must be a single value.
      x It is a list.

# addScenario() refuses a reference list wrapped in a list

    Code
      addScenario(project, "aciclovir_iv", modelFile = "Aciclovir.pkml",
        parameterSets = list(c("global", "aciclovir")))
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "aciclovir_iv":
      x parameterSets must be a character vector or a list of ids, with no NA or empty id

---

    Code
      addScenario(project, "aciclovir_iv", modelFile = "Aciclovir.pkml", outputPaths = list(
        c("aciclovir_pvb", "aciclovir_fat_cell")))
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "aciclovir_iv":
      x outputPaths must be a character vector or a list of ids, with no NA or empty id

---

    Code
      addScenario(project, "aciclovir_iv", modelFile = "Aciclovir.pkml",
        initialConditions = list(c("testinitialset", "testinitialset")))
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "aciclovir_iv":
      x initialConditions must be a character vector or a list of ids, with no NA or empty id

# addScenario() stops when given several ids and adds nothing

    Code
      addScenario(project, c("aciclovir_iv", "aciclovir_po"), modelFile = "Aciclovir.pkml")
    Condition
      Error in `addScenario()`:
      ! `id` must be a single id, but 2 were given.
      i `addScenario()` adds one scenario per call. Call it once for each scenario.

# addScenario() stops when given a list of several scenario records

    Code
      addScenario(project, records, overwrite = TRUE)
    Condition
      Error in `addScenario()`:
      ! `id` must be a single id, but 2 were given.
      i `addScenario()` adds one scenario per call. Call it once for each scenario.

# setScenario aborts on a non-existent scenario

    Code
      setScenario(project, "Ghost", simulationTimeUnit = "min")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `setScenario()`:
      ! Scenario "ghost" is not in the project.
      i Add it first with `addScenario()`.

# setScenario refuses to clear the required modelFile

    Code
      setScenario(project, "testscenario", modelFile = NULL)
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x modelFile is required and cannot be cleared; give the name of a '.pkml' file

---

    Code
      setScenario(project, "testscenario", modelFile = NA)
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x modelFile is required and cannot be cleared; give the name of a '.pkml' file

---

    Code
      setScenario(project, "testscenario", modelFile = "")
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x modelFile is required and cannot be cleared; give the name of a '.pkml' file

# setScenario names a scenario whose id holds braces when a change is refused

    Code
      setScenario(project, "aciclovir{iv}", individual = "Ghost")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `setScenario()`:
      ! Cannot change scenario "aciclovir{iv}":
      x individual 'ghost' not found in individuals

# setScenario stops on time units and steady-state values a scenario cannot be simulated with and changes nothing

    Code
      setScenario(project, "testscenario", simulationTimeUnit = "mg", steadyState = NA,
        steadyStateTime = "abc", steadyStateTimeUnit = "banana",
        overwriteFormulasInSS = NA)
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x simulationTimeUnit must be a time unit such as "min", "h" or "day(s)", not "mg"
      x steadyState must be a single `TRUE` or `FALSE`
      x steadyStateTime must be a single finite number
      x steadyStateTimeUnit must be a time unit such as "min", "h" or "day(s)", not "banana"
      x overwriteFormulasInSS must be a single `TRUE` or `FALSE`

# setScenario() stops when given several ids and changes nothing

    Code
      setScenario(project, c("testscenario", "populationscenario"),
      simulationTimeUnit = "min")
    Condition
      Error in `setScenario()`:
      ! `id` must be a single id, but 2 were given.
      i `setScenario()` changes one scenario per call. Call it once for each scenario.

# setScenario() stops when given a list of several scenario records

    Code
      setScenario(project, records)
    Condition
      Error in `setScenario()`:
      ! `id` must be a single id, but 2 were given.
      i `setScenario()` changes one scenario per call. Call it once for each scenario.

# setScenario() stops when a field holds several values

    Code
      setScenario(project, "testscenario", simulationTimeUnit = c("h", "min"))
    Condition
      Error in `setScenario()`:
      ! `simulationTimeUnit` must be a single value.
      x It has 2 values.

---

    Code
      setScenario(project, "testscenario", modelFile = list("Aciclovir.pkml"))
    Condition
      Error in `setScenario()`:
      ! `modelFile` must be a single value.
      x It is a list.

---

    Code
      setScenario(project, "testscenario", individual = list("indiv1"))
    Condition
      Error in `setScenario()`:
      ! `individual` must be a single value.
      x It is a list.

# setScenario() refuses a reference list wrapped in a list

    Code
      setScenario(project, "testscenario", parameterSets = list(c("global",
        "aciclovir")))
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x parameterSets must be a character vector or a list of ids, with no NA or empty id

---

    Code
      setScenario(project, "testscenario", outputPaths = list(c("aciclovir_pvb",
        "aciclovir_fat_cell")))
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x outputPaths must be a character vector or a list of ids, with no NA or empty id

---

    Code
      setScenario(project, "testscenario", initialConditions = list(c(
        "testinitialset", "testinitialset")))
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x initialConditions must be a character vector or a list of ids, with no NA or empty id

# renameScenario errors clearly on a non-existent id

    Code
      renameScenario(project, "Ghost", "renamed")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `renameScenario()`:
      ! Cannot rename scenario "ghost": it does not exist.
      i Available scenarios: "populationscenario", "populationscenariofromcsv", "testscenario", and "testscenario_steadystate"

# renameScenario errors when the target id already exists

    Code
      renameScenario(project, "testscenario", "populationscenario")
    Condition
      Error in `renameScenario()`:
      ! Cannot use "populationscenario": a scenario with that id already exists.

# renameScenario canonicalizes newId, warning and landing on the canonical form

    Code
      renameScenario(project, "testscenario", "New Name")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "New Name" -> "new_name"

# renameScenario warns when a dataCombined still references it

    Code
      renameScenario(project, "testscenario", "renamed")
    Condition
      Warning:
      Removed scenario "testscenario" is still referenced by 1 dataCombined definition:
      * dc_ref
      i Update or remove this dataCombined definition.

# duplicateScenario errors on a non-existent source id

    Code
      duplicateScenario(project, "Ghost", "copy")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "ghost": it does not exist.
      i Available scenarios: "populationscenario", "populationscenariofromcsv", "testscenario", and "testscenario_steadystate"

# duplicateScenario errors when the target id already exists

    Code
      duplicateScenario(project, "testscenario", "populationscenario")
    Condition
      Error in `duplicateScenario()`:
      ! Cannot use "populationscenario": a scenario with that id already exists.

# duplicateScenario stops on a field it does not know or that has no name

    Code
      duplicateScenario(project, "testscenario", "testscenario_v2", modelfile = "Aciclovir_v2.pkml")
    Condition
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "testscenario" as "testscenario_v2":
      x Unknown field: "modelfile".
      i Allowed fields: "modelFile", "label", "individual", "population", "application", "parameterSets", "initialConditions", "outputPaths", "simulationTime", "simulationTimeUnit", "steadyState", "steadyStateTime", "steadyStateTimeUnit", "overwriteFormulasInSS", and "solverSettings".

---

    Code
      duplicateScenario(project, "testscenario", "testscenario_v2", overwrite = TRUE)
    Condition
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "testscenario" as "testscenario_v2":
      x Unknown field: "overwrite".
      i Allowed fields: "modelFile", "label", "individual", "population", "application", "parameterSets", "initialConditions", "outputPaths", "simulationTime", "simulationTimeUnit", "steadyState", "steadyStateTime", "steadyStateTimeUnit", "overwriteFormulasInSS", and "solverSettings".

---

    Code
      duplicateScenario(project, "testscenario", "testscenario_v2",
        "Aciclovir_v2.pkml")
    Condition
      Error in `duplicateScenario()`:
      ! Every field must be named.
      x No name on field 1.
      i Pass each field as `name = value`.

# duplicateScenario stops on a reference that does not exist and changes nothing

    Code
      duplicateScenario(project, "testscenario", "testscenario_female", individual = "adult_female")
    Condition
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "testscenario" as "testscenario_female":
      x individual 'adult_female' not found in individuals

# duplicateScenario stops on a reference copied from a scenario whose definition was removed

    Code
      duplicateScenario(project, "testscenario", "testscenario_v2")
    Condition
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "testscenario" as "testscenario_v2":
      x outputPaths not found in outputPaths: aciclovir_pvb
      i This value is copied from scenario "testscenario". Pass the field to `duplicateScenario()` to give the copy another value, or `NULL` to leave an optional field empty.

# duplicateScenario stops on time units and steady-state values a scenario cannot be simulated with and adds nothing

    Code
      duplicateScenario(project, "testscenario", "testscenario_copy",
        simulationTimeUnit = "mg", steadyState = NA, steadyStateTime = "abc",
        steadyStateTimeUnit = "banana", overwriteFormulasInSS = NA)
    Condition
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "testscenario" as "testscenario_copy":
      x simulationTimeUnit must be a time unit such as "min", "h" or "day(s)", not "mg"
      x steadyState must be a single `TRUE` or `FALSE`
      x steadyStateTime must be a single finite number
      x steadyStateTimeUnit must be a time unit such as "min", "h" or "day(s)", not "banana"
      x overwriteFormulasInSS must be a single `TRUE` or `FALSE`

# duplicateScenario stops on a steady-state value copied from the original

    Code
      duplicateScenario(project, "testscenario", "testscenario_copy")
    Condition
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "testscenario" as "testscenario_copy":
      x overwriteFormulasInSS must be a single `TRUE` or `FALSE`
      i This value is copied from scenario "testscenario". Pass the field to `duplicateScenario()` to give the copy another value, or `NULL` to leave an optional field empty.

# duplicateScenario refuses to leave the copy without a model file

    Code
      duplicateScenario(project, "testscenario", "testscenario_v2", modelFile = NULL)
    Condition
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "testscenario" as "testscenario_v2":
      x modelFile is required and cannot be cleared; give the name of a '.pkml' file

# a scenario with steady state on needs a steady-state time greater than 0

    Code
      addScenario(project, "negative", modelFile = "Aciclovir.pkml", steadyStateTime = -
        5)
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "negative":
      x steadyStateTime must not be negative

---

    Code
      addScenario(project, "zero", modelFile = "Aciclovir.pkml", steadyState = TRUE,
        steadyStateTime = 0)
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "zero":
      x steadyStateTime must be greater than 0 when steadyState is `TRUE`

---

    Code
      addScenario(project, "negative_on", modelFile = "Aciclovir.pkml", steadyState = TRUE,
        steadyStateTime = -5)
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "negative_on":
      x steadyStateTime must be greater than 0 when steadyState is `TRUE`

---

    Code
      setScenario(project, "testscenario_steadystate", steadyStateTime = 0)
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario_steadystate":
      x steadyStateTime must be greater than 0 when steadyState is `TRUE`

---

    Code
      setScenario(project, "zero_off", steadyState = TRUE)
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "zero_off":
      x steadyStateTime must be greater than 0 when steadyState is `TRUE`

---

    Code
      duplicateScenario(project, "zero_off", "zero_on", steadyState = TRUE)
    Condition
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "zero_off" as "zero_on":
      x steadyStateTime must be greater than 0 when steadyState is `TRUE`

---

    Code
      setScenario(project, "testscenario", steadyState = TRUE, steadyStateTime = "abc")
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x steadyStateTime must be a single finite number

# setScenario checks a time together with the unit and flag the scenario already has

    Code
      setScenario(project, "testscenario_steadystate", simulationTime = c(0, 24, 10))
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario_steadystate":
      x simulationTimeUnit must be a time unit such as "min", "h" or "day(s)", not "banana"

---

    Code
      setScenario(project, "testscenario_steadystate", steadyStateTimeUnit = "h")
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario_steadystate":
      x steadyStateTime must be greater than 0 when steadyState is `TRUE`

# duplicateScenario stops on a time unit or steady-state time copied from a definition file

    Code
      duplicateScenario(project, "testscenario_steadystate", "steady_copy")
    Condition
      Error in `duplicateScenario()`:
      ! Cannot duplicate scenario "testscenario_steadystate" as "steady_copy":
      x simulationTimeUnit must be a time unit such as "min", "h" or "day(s)", not "banana"
      x steadyStateTime must be greater than 0 when steadyState is `TRUE`
      i These values are copied from scenario "testscenario_steadystate". Pass the field to `duplicateScenario()` to give the copy another value, or `NULL` to leave an optional field empty.

# removeScenario warns when a dataCombined still references it

    Code
      removeScenario(project, "testscenario")
    Condition
      Warning:
      Removed scenario "testscenario" is still referenced by 1 dataCombined definition:
      * dc_ref
      i Update or remove this dataCombined definition.

# addScenario() stops when a field holds several values

    Code
      addScenario(project, "s1", modelFile = c("A.pkml", "B.pkml"))
    Condition
      Error in `addScenario()`:
      ! `modelFile` must be a single value.
      x It has 2 values.

---

    Code
      addScenario(project, "s1", modelFile = "Aciclovir.pkml", simulationTime = c(
        "0, 24, 60", "24, 48, 1"))
    Condition
      Error in `addScenario()`:
      ! `simulationTime` must be a single value.
      x It has 2 values.

# print.Scenario renders the configured fields

    Code
      print(project$definitions$scenarios[["testscenario"]])
    Output
      <Scenario>
        * Id: testscenario
        * Model: Aciclovir.pkml
        * Type: Individual
        * Individual: indiv1
        * Population: <empty string>
        * Administration Protocol: aciclovir_iv_250mg
        * Parameter Sets: global
        * Parameter Sets (individual): indiv1_default
        * Parameter Sets (application): aciclovir_iv_250mg_default
        * Initial Conditions: testinitialset
        * Steady State: FALSE
        * Solver Settings: <empty string>
        * Output Paths:
          * Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)

# print.Scenario lists output paths, flagging unresolved ids

    Code
      print(scenario)
    Output
      <Scenario>
        * Id: outputs
        * Model: Aciclovir.pkml
        * Type: Individual
        * Individual: <empty string>
        * Population: <empty string>
        * Administration Protocol: <empty string>
        * Parameter Sets: <empty string>
        * Initial Conditions: <empty string>
        * Steady State: FALSE
        * Solver Settings: <empty string>
        * Output Paths:
          * Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)
          * kidney_urine (unknown output path)

# print.Scenario shows an empty output-path block when there are none

    Code
      print(scenario)
    Output
      <Scenario>
        * Id: nooutputs
        * Model: Aciclovir.pkml
        * Type: Individual
        * Individual: <empty string>
        * Population: <empty string>
        * Administration Protocol: <empty string>
        * Parameter Sets: <empty string>
        * Initial Conditions: <empty string>
        * Steady State: FALSE
        * Solver Settings: <empty string>
        * Output Paths:
          * <empty vector>

# addScenario stops on an empty modelFile and adds nothing

    Code
      addScenario(project, "aciclovir_no_model", modelFile = "")
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "aciclovir_no_model":
      x modelFile must be a non-empty string

# addScenario and setScenario refuse a label that is not one non-empty string

    Code
      addScenario(project, "numbered", modelFile = "Aciclovir.pkml", label = 1)
    Condition
      Error in `addScenario()`:
      ! Cannot add scenario "numbered":
      x label must be a single non-empty string or `NULL`; set it to `NULL` to remove it

---

    Code
      setScenario(project, "testscenario", label = NA)
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x label must be a single non-empty string or `NULL`; set it to `NULL` to remove it

---

    Code
      setScenario(project, "testscenario", label = "")
    Condition
      Error in `setScenario()`:
      ! Cannot change scenario "testscenario":
      x label must be a single non-empty string or `NULL`; set it to `NULL` to remove it

# print shows a scenario's label after its id, and the section lists it

    Code
      print(project$definitions$scenarios[["testscenario"]])
    Output
      <Scenario>
        * Id: testscenario
        * Label: Aciclovir IV 250 mg
        * Model: Aciclovir.pkml
        * Type: Individual
        * Individual: indiv1
        * Population: <empty string>
        * Administration Protocol: aciclovir_iv_250mg
        * Parameter Sets: global
        * Parameter Sets (individual): indiv1_default
        * Parameter Sets (application): aciclovir_iv_250mg_default
        * Initial Conditions: testinitialset
        * Steady State: FALSE
        * Solver Settings: <empty string>
        * Output Paths:
          * Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)
    Code
      print(project$definitions$scenarios)
    Output
      <DefinitionList>
      scenarios (4 definitions):
        * populationscenario
        * populationscenariofromcsv
        * testscenario (Aciclovir IV 250 mg)
        * testscenario_steadystate

