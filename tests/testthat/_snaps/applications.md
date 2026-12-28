# removeApplication warns on missing key and is a no-op

    Code
      removeApplication(project, "ghost")
    Condition
      Warning:
      Skipped "ghost": no application with this id in the project.

# removeApplication warns when still referenced by a scenario, removes anyway

    Code
      removeApplication(project, "aciclovir_iv_250mg")
    Condition
      Warning:
      Removed application "aciclovir_iv_250mg" is still referenced by 4 scenarios:
      * populationscenario, populationscenariofromcsv, testscenario, and testscenario_steadystate
      i Update these scenarios.

# setApplicationParameterSets aborts on an undefined parameter set

    Code
      setApplicationParameterSets(project, "aciclovir_iv_250mg", "Ghost")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `setApplicationParameterSets()`:
      ! Parameter set "ghost" is not in the project.
      i Add it first with `addParameterSet()`.

# setApplicationParameterSets stops on several ids and changes nothing

    Code
      setApplicationParameterSets(project, c("aciclovir_iv_250mg",
        "aciclovir_po_400mg"), "global")
    Condition
      Error in `setApplicationParameterSets()`:
      ! `id` must be a single id, but 2 were given.
      i `setApplicationParameterSets()` changes one application per call. Call it once for each application.

# setApplicationParameterSets stores a list of set ids as that application's sets

    Code
      setApplicationParameterSets(project, "aciclovir_iv_250mg", list(c("global",
        "aciclovir")))
    Condition
      Error in `setApplicationParameterSets()`:
      ! `parameterSets` must be a character vector of set ids

# setApplicationParameterSets names a converted id and its converted sets in one warning

    Code
      setApplicationParameterSets(project, "Aciclovir_IV_250mg", c("Global",
        "Aciclovir"))
    Condition
      Warning:
      Canonicalized 3 ids to a safe form:
      * "Aciclovir_IV_250mg" -> "aciclovir_iv_250mg"
      * "Global" -> "global"
      * "Aciclovir" -> "aciclovir"

# setApplicationParameterSets stops on a missing application and changes nothing

    Code
      setApplicationParameterSets(project, "ghostapp", "global")
    Condition
      Error in `setApplicationParameterSets()`:
      ! Application "ghostapp" is not in the project.
      i Add it first with `addApplication()`.

# addApplication and setApplicationParameterSets reject a non-character parameterSets with the same message

    Code
      addApplication(project, "p", parameterSets = 1)
    Condition
      Error in `addApplication()`:
      ! `parameterSets` must be a character vector of set ids

---

    Code
      setApplicationParameterSets(project, "aciclovir_iv_250mg", 1)
    Condition
      Error in `setApplicationParameterSets()`:
      ! `parameterSets` must be a character vector of set ids

# addApplication aborts on an existing id, replaces it with overwrite

    Code
      addApplication(project, "aciclovir_iv_250mg")
    Condition
      Error in `addApplication()`:
      ! Application "aciclovir_iv_250mg" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addApplication stops when several ids are given

    Code
      addApplication(project, c("aciclovir_iv_500mg", "aciclovir_po_400mg"),
      parameterSets = "global")
    Condition
      Error in `addApplication()`:
      ! `id` must be a single id, but 2 were given.
      i `addApplication()` adds one application per call. Call it once for each application.

# addApplication stores a list of parameter-set ids as that protocol's sets

    Code
      addApplication(project, "aciclovir_po_400mg", parameterSets = list(c("global",
        "aciclovir")))
    Condition
      Error in `addApplication()`:
      ! `parameterSets` must be a character vector of set ids

# addApplication stops on an unknown parameter set and adds nothing

    Code
      addApplication(project, "aciclovir_iv_500mg", parameterSets = "ghost")
    Condition
      Error in `addApplication()`:
      ! Parameter set "ghost" is not in the project.
      i Add it first with `addParameterSet()`.

# addApplication names a converted id and its converted sets in one warning

    Code
      addApplication(project, "Aciclovir IV 500mg", parameterSets = c("Global",
        "Aciclovir"))
    Condition
      Warning:
      Canonicalized 3 ids to a safe form:
      * "Aciclovir IV 500mg" -> "aciclovir_iv_500mg"
      * "Global" -> "global"
      * "Aciclovir" -> "aciclovir"

# print.Application renders its parameter-set references

    Code
      print(project$definitions$applications[["aciclovir_iv_250mg"]])
    Output
      <Application>
        * Parameter Sets: aciclovir_iv_250mg_default

# print.Application renders an empty protocol

    Code
      print(project$definitions$applications[["empty"]])
    Output
      <Application>
        * Parameter Sets: <empty string>

