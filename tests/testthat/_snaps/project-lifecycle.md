# loadProject() refuses the esqlabsR 5 snapshot JSON as not an esqlabsR 6 project

    Code
      loadProject(snapshot)
    Condition
      Error:
      x '<tmp-path>' is not an esqlabsR 6 project.
      i Convert an esqlabsR 5 project with `convertProjectToV6()`.

# loadProject() refuses a Project.json that is not a JSON object

    Code
      loadProject(path)
    Condition
      Error:
      x '<tmp-path>' is not an esqlabsR 6 project.
      i Convert an esqlabsR 5 project with `convertProjectToV6()`.

# loadProject() refuses a Project.json with a key esqlabsR 6 does not write

    Code
      loadProject(path)
    Condition
      Error:
      x '<tmp-path>' is not an esqlabsR 6 project.
      i Convert an esqlabsR 5 project with `convertProjectToV6()`.

# loadProject() refuses modelFolder or a field of the excel block in filePaths

    Code
      loadProject(modelFolderPath)
    Condition
      Error:
      x '<tmp-path>' is not an esqlabsR 6 project.
      i Convert an esqlabsR 5 project with `convertProjectToV6()`.
    Code
      loadProject(workbookPath)
    Condition
      Error:
      x '<tmp-path>' is not an esqlabsR 6 project.
      i Convert an esqlabsR 5 project with `convertProjectToV6()`.

# a clean saveProject() is a no-op with the up-to-date message

    Code
      saveProject(project)
    Message
      Project is already up to date; nothing to save.

# saveProject() on an unbound in-memory project aborts

    Code
      saveProject(project)
    Condition
      Error in `saveProject()`:
      ! This project does not have a project folder on disk yet, so it cannot be saved.
      i Create a project folder with `initProject()` and load it with `loadProject()`.

# initProject() rejects a name that is not a single string

    Code
      initProject(destination, createExcel = FALSE, name = c("a", "b"))
    Condition
      Error in `initProject()`:
      ! `name` must be a single non-NA string.

---

    Code
      initProject(destination, createExcel = FALSE, name = NA_character_)
    Condition
      Error in `initProject()`:
      ! `name` must be a single non-NA string.

# initProject does not scaffold over an unmigrated legacy Excel project

    Code
      initProject(destination = dir, type = "minimal", createExcel = FALSE)
    Condition
      Error in `initProject()`:
      ! The destination folder already contains an esqlabsR project. R is not running interactively, so esqlabsR cannot ask for confirmation; pass `overwrite = TRUE` to overwrite it.

# initProject aborts non-interactively when a project exists and overwrite = FALSE

    Code
      initProject(destination = dir, type = "minimal", createExcel = FALSE)
    Condition
      Error in `initProject()`:
      ! The destination folder already contains an esqlabsR project. R is not running interactively, so esqlabsR cannot ask for confirmation; pass `overwrite = TRUE` to overwrite it.

# initProject aborts when the user declines the overwrite prompt

    Code
      initProject(destination = dir, type = "minimal", createExcel = FALSE)
    Condition
      Error in `initProject()`:
      ! Aborted by user.

