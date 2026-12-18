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
      ! `parameterSets` references undefined parameter sets:
      x "ghost"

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
      ! application "aciclovir_iv_250mg" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addApplication stops when several ids are given

    Code
      addApplication(project, c("aciclovir_iv_500mg", "aciclovir_po_400mg"),
      parameterSets = "global")
    Condition
      Error in `addApplication()`:
      ! `id` must be a single id, but 2 were given.
      i `addApplication()` adds one application per call. Call it once for each application.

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

