# addOutputPath aborts on a duplicate id

    Code
      addOutputPath(project, existing, "Organism|other|Concentration in container")
    Condition
      Error in `addOutputPath()`:
      ! outputPath "aciclovir_fat_cell" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addOutputPath() stops on several ids and leaves the project unchanged

    Code
      addOutputPath(project, c("liver_conc", "kidney_conc"),
      "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container")
    Condition
      Error in `addOutputPath()`:
      ! `id` must be a single id, but 2 were given.
      i `addOutputPath()` adds one output path per call. Call it once for each output path.

# addOutputPath() stops when `path` holds several paths

    Code
      addOutputPath(project, "liver_conc", c(
        "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container",
        "Organism|Kidney|Intracellular|Aciclovir|Concentration in container"))
    Condition
      Error in `addOutputPath()`:
      ! `path` must be a single value.
      x It has 2 values.

# setOutputPath aborts on a non-existent id

    Code
      setOutputPath(project, "Ghost", "Organism|A|Concentration in container")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `setOutputPath()`:
      ! Cannot modify output path "ghost": it does not exist.
      i Use `addOutputPath()` to create it first.

# setOutputPath rejects an empty path

    Code
      setOutputPath(project, id, "")
    Condition
      Error in `setOutputPath()`:
      ! `path` must contain non-empty strings

# setOutputPath() changes one output path per call and stops on several ids

    Code
      setOutputPath(project, c("aciclovir_pvb", "aciclovir_fat_cell"),
      "Organism|Kidney|Urine|Aciclovir|Concentration")
    Condition
      Error in `setOutputPath()`:
      ! `id` must be a single id, but 2 were given.
      i `setOutputPath()` changes one output path per call. Call it once for each output path.

# setOutputPath() stops when `path` holds several paths

    Code
      setOutputPath(project, "aciclovir_pvb", c(
        "Organism|Kidney|Urine|Aciclovir|Concentration",
        "Organism|Liver|Periportal|Intracellular|Aciclovir|Concentration in container"))
    Condition
      Error in `setOutputPath()`:
      ! `path` must be a single value.
      x It has 2 values.

