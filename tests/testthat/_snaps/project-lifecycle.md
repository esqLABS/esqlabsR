# loadProject() refuses the esqlabsR 5 snapshot JSON as not an esqlabsR 6 project

    Code
      loadProject(snapshot)
    Condition
      Error:
      x '<tmp-path>' is not an esqlabsR 6 project.
      i Convert an esqlabsR 5 project with `convertProjectToV6()`.

# opening an esqlabsR 5 project folder or snapshot JSON names convertProjectToV6()

    Code
      loadProject(projectDir)
    Condition
      Error:
      x No esqlabsR project found in the folder '<tmp-path>'.
      i A project is a JSON container file (usually 'Project.json') with a 'definitions/' folder beside it.
      i Convert an esqlabsR 5 project into one with `convertProjectToV6()`, import Excel workbooks in the workbook layout of esqlabsR 6 with `importProjectFromExcel()`, or create a new project with `initProject()`.
    Code
      Project$new(projectDir)
    Condition
      Error:
      x No esqlabsR project found in the folder '<tmp-path>'.
      i A project is a JSON container file (usually 'Project.json') with a 'definitions/' folder beside it.
      i Convert an esqlabsR 5 project into one with `convertProjectToV6()`, import Excel workbooks in the workbook layout of esqlabsR 6 with `importProjectFromExcel()`, or create a new project with `initProject()`.
    Code
      Project$new(snapshot)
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

