# addOutputPath aborts on a duplicate id

    Code
      addOutputPath(project, existing, "Organism|other|Concentration in container")
    Condition
      Error in `addOutputPath()`:
      ! outputPath "aciclovir_fat_cell" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addOutputPath aborts on a duplicate id in the batch

    Code
      addOutputPath(project, c("a", "a"), "Organism|other|Concentration in container")
    Condition
      Error in `addOutputPath()`:
      ! duplicate outputPath id in the batch: "a"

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

# addOutputPath aborts on a path length that is neither 1 nor N

    Code
      addOutputPath(project, c("a", "b", "c"), c("X", "Y"))
    Condition
      Error in `addOutputPath()`:
      ! Cannot add outputPath:
      x path must be a character vector of length 1 or the same length as id

