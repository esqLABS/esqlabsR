# Generator for the v6 Excel test fixtures
# =============================================================================
#
# Rebuilds `tests/testthat/data/TestProjectExcelV6/` and
# `tests/testthat/data/TestProjectExcelLegacyV6/`, the v6-layout twins of the
# two esqlabsR 5 fixtures `TestProjectExcel/` and `TestProjectExcelLegacy/`.
# Run it from the package root:
#
#   Rscript data-raw/TestProjectExcelV6.R
#
# `importProjectFromExcel()` reads only the v6 workbook layout, so the tests of
# the import read these twins, while the esqlabsR 5 fixtures stay for the tests
# of `convertProjectToV6()`. Each twin is what `convertProjectToV6()` makes of
# its esqlabsR 5 fixture, so the two describe the same project and the twins
# keep every trait of the originals that the v6 layout still has (quoted
# multi-value cells, a blank `SimulationTimeUnit`, no `OverwriteFormulasInSS`
# column, numbers stored as text, a mixed-case population CSV file).
#
# The conversion runs on a temporary copy of each fixture, never on the
# committed one, and the twin keeps only the v6 workbooks and the asset folders:
#
#   - `esqlabsR5/` (the moved esqlabsR 5 workbooks), `Project.json` and
#     `definitions/` (the import the conversion ran) are dropped, since the tests
#     import the workbooks themselves.
#   - `Project.xlsx` is renamed `ProjectConfiguration.xlsx`, the name the
#     esqlabsR 5 fixtures and the tests written against them use.
#     `importProjectFromExcel()` reads the top-level workbook under any name.
#   - `Models/Simulations/Aciclovir.pkml` (7 MB) is not committed a second time:
#     the test helpers copy it from `TestProjectExcel/` into each throwaway copy
#     of a twin.

pkgload::load_all(".", quiet = TRUE)

dataDir <- file.path("tests", "testthat", "data")

buildTwin <- function(source, twin) {
  work <- tempfile("twin")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  stopifnot(all(file.copy(
    list.files(file.path(dataDir, source), full.names = TRUE),
    work,
    recursive = TRUE
  )))

  warnings <- character()
  withCallingHandlers(
    convertProjectToV6(
      file.path(work, "ProjectConfiguration.xlsx"),
      silent = TRUE
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (length(warnings) > 0L) {
    cat("Conversion warnings for ", source, ":\n", sep = "")
    cat(warnings, sep = "\n")
  }

  unlink(
    file.path(work, c("esqlabsR5", "definitions", "Project.json")),
    recursive = TRUE
  )
  unlink(file.path(work, "Models", "Simulations", "Aciclovir.pkml"))
  stopifnot(file.rename(
    file.path(work, "Project.xlsx"),
    file.path(work, "ProjectConfiguration.xlsx")
  ))

  target <- file.path(dataDir, twin)
  unlink(target, recursive = TRUE)
  dir.create(target)
  stopifnot(all(file.copy(
    list.files(work, full.names = TRUE),
    target,
    recursive = TRUE
  )))
  invisible(target)
}

buildTwin("TestProjectExcel", "TestProjectExcelV6")
buildTwin("TestProjectExcelLegacy", "TestProjectExcelLegacyV6")
