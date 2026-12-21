# a field with no setter is read-only and names itself when assigned

    Code
      group$schemaVersion <- "3.0"
    Condition
      Error:
      ! info$schemaVersion is read-only and cannot be assigned into.

# a group can supply its own read-only handler

    Code
      group$scenarios <- list()
    Condition
      Error in `onReadOnly()`:
      ! scenarios is read-only and cannot be assigned into.
      i To change a definition, pass its id and the new values to its set function, such as `setScenario(project, "id", modelFile = "new.pkml")`; add or remove one with `addScenario()` / `removeScenario()` and their per-section siblings, or edit its '.json' file.

# .projectFieldReadOnlyError names the field and its group

    Code
      .projectFieldReadOnlyError("name", "info")
    Condition
      Error:
      ! info$name is read-only and cannot be assigned into.

