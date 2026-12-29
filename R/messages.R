messages <- ospsuite.utils::messages

# `messages$` is the central catalog for this package's user-facing error,
# warning, and message text: each entry is a builder returning a formatted
# string (or a `cli`-tagged character vector). Sites raise a catalog entry
# through the `cli` wrappers `cli::cli_abort()` (errors) and `cli::cli_warn()`
# (warnings); `cli::cli_inform()` surfaces informational text. New user-facing
# text belongs here as a catalog entry routed through those wrappers, not as a
# base `stop()`/`warning()`/`message()` on an inline literal string.
#
# An entry is built one of two ways, and the choice is capability, not taste.
# Either way the entry interpolates its own arguments: the raising call only
# lays the text out.
#
#   * `cliFormat()` by default, for a single-line message. It is
#     `cli::format_inline(paste(..., sep = "\n"))`, so it formats one inline
#     string: interpolation, the inline classes (`{.file}`, `{.fn}`, `{.val}`,
#     ...), pluralization (`{?s}`, `{cli::qty()}`) and collapsing (`{.or}`) all
#     work. A long template still wraps across physical lines with a trailing
#     `\\`; `cliFormat()` leaves that continuation in the string it returns, and
#     the raising `cli_abort()` / `cli_warn()` resolves it on its own pass.
#   * `cliBullets()` when the message carries `"i"` / `"x"` / `"!"` / `"*"`
#     bullets, or when a value interpolated into it may itself contain `{` or
#     `}`. It formats each element like `cliFormat()` but keeps the names, so
#     the raising call puts every bullet on its own line, and it escapes the
#     braces of the formatted text, so the raising call's own glue pass prints
#     a value such as a scenario name `Fit {old}` as it is instead of
#     evaluating it. `cliFormat()` does neither: it drops the names of a `cli`
#     vector and glues the elements into one run-on line, and it leaves a
#     value's braces for the raising call to evaluate.
#
# Do not build an entry with `cli::format_message()`: it returns one string,
# which the raising call wraps again as a single paragraph, so the bullets run
# into the text. Nor return a bare template for the raising call to glue: that
# call interpolates it from its own frame, where a name such as
# `scenarioNames` may hold another value than the entry's argument.
#
# Some import and export entries return `list(bullets =, envir =)` instead:
# templates still unglued plus an environment that binds their variables,
# raised with `.envir = msg$envir` (`.warnFormatted()` and `.informFormatted()`
# in `R/project-excel.R`). `.canonicalizedIdBullets()` in `R/definition-id.R`
# builds the same shape. A value is reached only through a variable there, so
# its braces are safe too.
#
# One known exception: the project validation framework (`R/validation.R` and
# the per-section validators in `R/scenarios.R`, `R/individuals.R`,
# `R/populations.R`, `R/output-paths.R`, `R/plots.R`,
# `R/parameter-identification.R`) builds most of its `validationResult`
# messages inline with `paste0()` rather than through this catalog. The
# observed-data validator (`R/observed-data.R`) is routed through the catalog;
# the remaining validators are not yet migrated, so not all validation wording
# lives here.

#' Format a catalog message that has bullets
#'
#' Formats each element of `...` with `cli::format_inline()` in `.envir`, keeps
#' the names (`"i"`, `"x"`, `"!"`, `"*"`), and doubles every `{` and `}` in the
#' result so the raising `cli_abort()` / `cli_warn()` / `cli_inform()` prints
#' them as they are.
#'
#' @param ... Character templates, named by their bullet type.
#' @param .envir Environment to interpolate the templates in.
#' @returns A named character vector to pass to `cli_abort()`, `cli_warn()` or
#'   `cli_inform()`.
#' @keywords internal
#' @noRd
cliBullets <- function(..., .envir = parent.frame()) {
  templates <- c(...)
  formatted <- vapply(
    templates,
    cli::format_inline,
    character(1),
    .envir = .envir,
    USE.NAMES = FALSE
  )
  formatted <- gsub("{", "{{", formatted, fixed = TRUE)
  formatted <- gsub("}", "}}", formatted, fixed = TRUE)
  names(formatted) <- names(templates)
  formatted
}

# Parameters structure####
messages$wrongXLSStructure <- function(
  filePath,
  expectedColNames,
  optionalMessage = ""
) {
  ospsuite.utils::cliFormat(
    "Loading from XLS failed, the file {.file {filePath}} has wrong structure!
    The file should contain columns {.val {cli::cli_vec(expectedColNames, list('vec-trunc' = Inf))}}. {optionalMessage}"
  )
}

messages$wrongParametersStructure <- function(argumentName) {
  ospsuite.utils::cliFormat(
    "Argument {.arg {argumentName}} has wrong structure. Expected is a named list with three vectors `paths`
    representing full parameter paths, `values` with numerical values of the parameters,
    and `units` representing the units the values are in."
  )
}

# A field of length 1 is used for every path, so with one path the only
# accepted length is 1.
messages$parametersStructureLengthMismatch <- function(
  argumentName,
  field,
  fieldLength,
  pathCount
) {
  allowedLengths <- sort(unique(c(1L, pathCount)))
  ospsuite.utils::cliFormat(
    "{.code {argumentName}${field}} has length {fieldLength}, but it must \\
    have length {.or {allowedLengths}}, one element per path."
  )
}

messages$missingValuesInParameters <- function(
  filePath,
  parameterPaths
) {
  ospsuite.utils::cliFormat(
    "Missing or non-numeric values in parameters file {.file {filePath}} for parameter(s): {.val {cli::cli_vec(parameterPaths, list('vec-trunc' = Inf))}}. A numeric value must be specified for all parameters."
  )
}

messages$duplicateParameters <- function(
  filePath,
  parameterPaths
) {
  ospsuite.utils::cliFormat(
    "Duplicate parameter path(s) in parameters file {.file {filePath}}: {.val {cli::cli_vec(parameterPaths, list('vec-trunc' = Inf))}}. Only the last value defined for each path is used."
  )
}

messages$missingUnitsInInitialConditions <- function(
  filePath,
  moleculePaths
) {
  ospsuite.utils::cliFormat(
    "Missing units in initial values file {.file {filePath}} for molecule(s): {.val {cli::cli_vec(moleculePaths, list('vec-trunc' = Inf))}}. Units must be specified for all molecule initial values."
  )
}

messages$missingValuesInInitialConditions <- function(
  filePath,
  moleculePaths
) {
  ospsuite.utils::cliFormat(
    "Missing or non-numeric values in initial values file {.file {filePath}} for molecule(s): {.val {cli::cli_vec(moleculePaths, list('vec-trunc' = Inf))}}. A numeric value must be specified for all present molecules."
  )
}

messages$invalidIsPresentInInitialConditions <- function(
  filePath,
  moleculePaths
) {
  ospsuite.utils::cliFormat(
    "Invalid 'Is Present' values in initial values file {.file {filePath}} for molecule(s): {.val {cli::cli_vec(moleculePaths, list('vec-trunc' = Inf))}}. 'Is Present' must be a logical value (TRUE/FALSE), numeric 1/0 (present/not present), or empty."
  )
}

messages$missingPathInInitialConditions <- function(
  filePath,
  sheet,
  rows
) {
  ospsuite.utils::cliFormat(
    "Missing {.field Container Path} or {.field Molecule Name} in initial values file {.file {filePath}}, sheet {.val {sheet}}, data row(s): {.val {cli::cli_vec(rows, list('vec-trunc' = Inf))}}."
  )
}

messages$duplicateInitialConditions <- function(
  filePath,
  moleculePaths
) {
  ospsuite.utils::cliFormat(
    "Duplicate molecule path(s) in initial values file {.file {filePath}}: {.val {cli::cli_vec(moleculePaths, list('vec-trunc' = Inf))}}. Only the last value defined for each path is used."
  )
}

# Raised from `applyIndividualParameters()` when a human individual is applied
# to a simulation built for another species. `species` is the species stored in
# the simulation, or `NA` when the file predates OSP version 12 and only its
# parameters tell that it is not a human model.
messages$humanIndividualForNonHumanModel <- function(simulationName, species) {
  cliBullets(
    if (is.na(species)) {
      "The simulation {.val {simulationName}} was not built for a human individual."
    } else {
      "The simulation {.val {simulationName}} was built for a {.val {species}} individual."
    },
    "x" = "Scaling it to a human individual is not supported: a human model needs \\
    age- and height-dependent parameters that a non-human model does not have.",
    "i" = "Load a simulation exported for a human individual instead."
  )
}

# Enum####
messages$enumPutListMultipleKeys <- function() {
  ospsuite.utils::cliFormat(
    "Trying to put multiple keys, but only one key is allowed!"
  )
}

# populations ####
messages$distributionNotSupported <- function(string) {
  ospsuite.utils::cliFormat(
    "The distribution {.val {string}} is not supported. Supported distributions are listed in {.var Distributions}."
  )
}

messages$wrongOntogenyStructure <- function(entry) {
  ospsuite.utils::cliFormat(
    "Wrong structure provided for the protein ontogeny specification.
    Expected is a pair of {.cls ProteinName:Ontogeny}, but the entry is: {.val {entry}}"
  )
}

# Raised when an authoring call is handed something other than the accepted
# `proteinOntogenies` shape. It names the accepted shape and what was given
# instead, so the message points to the fix.
messages$invalidProteinOntogenies <- function(given) {
  cliBullets(
    "{.arg proteinOntogenies} must be a character vector of {.val Protein:Ontogeny} entries.",
    "x" = "It is {given}.",
    "i" = "One entry per ontogeny, e.g. {.code c(\"CYP3A4:CYP3A4\", \"CYP2D6:CYP2C8\")}, or the same pairs as one comma-joined string."
  )
}

# Warned from the Excel import when a sheet declares protein ontogenies that
# cannot be read as protein/ontogeny pairs. The legacy two-column spelling pairs
# the two cells positionally, so an unmatched count means one of the two values
# would be dropped; saying so is the difference between a reported gap and
# ontogenies vanishing from the imported project.
messages$excelOntogeniesNotReadable <- function(
  recordType,
  recordId,
  proteins,
  ontogenies
) {
  cliBullets(
    "!" = "The protein ontogenies of {recordType} {.val {recordId}} are not imported: the {.field Protein} and {.field Ontogeny} columns cannot be paired.",
    "i" = "{length(proteins)} protein{?s} against {length(ontogenies)} ontogen{?y/ies}; each protein needs exactly one ontogeny.",
    "i" = "Fix the workbook, or write the pairs into a single {.field Protein Ontogenies} cell as {.val Protein:Ontogeny,Protein:Ontogeny}."
  )
}

# utilities####
messages$fileNotFound <- function(filePath) {
  ospsuite.utils::cliFormat("File not found: {.file {filePath}}")
}

# Raised from `.assertNotLfsPointer()`.
messages$gitLfsPointerFile <- function(path) {
  cliBullets(
    "x" = "{.file {path}} is a Git LFS pointer file, not the file it stands \\
    for.",
    "i" = "Fetch the real file with {.code git lfs pull}, then try again."
  )
}

# Raised from `.loadProjectTree()`. Built with `cliBullets()` although it has no
# bullet: a hand-edited `schemaVersion` may contain `{` or `}`.
messages$unsupportedSchemaVersion <- function(version) {
  cliBullets(
    "Unsupported schemaVersion: {.val {version}}. Expected {.val 2.0}."
  )
}

messages$invalidPathArgument <- function() {
  ospsuite.utils::cliFormat(
    "{.arg path} must be a single non-empty, non-NA string."
  )
}

# Empty is allowed and is the default: it is the "leave whatever name the
# template carries" sentinel, so the message asks only for a scalar.
messages$invalidInitProjectName <- function() {
  ospsuite.utils::cliFormat("{.arg name} must be a single non-NA string.")
}

messages$projectFilePathRequired <- function() {
  cliBullets(
    "{.code Project$new()} needs the path to a project file or folder.",
    "i" = "Create a project folder with {.fn initProject} and load it with {.fn loadProject}."
  )
}

messages$projectAlreadyUpToDate <- function() {
  "Project is already up to date; nothing to save."
}

# The `{name}` placeholder is the validated value. `given` is
# `.validateFilenameSegment()`'s description of a value that is no name at all
# (and `NULL` for a well-formed name that would escape the directory), because
# quoting an empty string, an `NA` or a number as if it "contained a path
# separator" says something untrue about it.
messages$invalidProjectFileName <- function(name, given) {
  cliBullets(
    "{.arg projectFileName} must be a single filename without path separators.",
    "x" = if (is.null(given)) {
      "The name {.val {name}} contains a path separator or is {.val .} / \\
      {.val ..}, so it could write outside {.arg outputDir}."
    } else {
      "It is {given}, not a single non-empty string."
    },
    "i" = "Pass a single filename segment, for example {.val Project.json} \\
    (the default) or {.val MyStudy}; a {.field .json} extension is appended \\
    when the name does not already end in one."
  )
}

# `definitionsFolder` names one folder directly under the project directory, and
# it drives the two paths that delete files (`.writeDefinitionTree()` owns its
# `<kind>/` subfolders, `.clearProjectArtifacts()` unlinks it recursively), so a
# separator or `..` in it would point both outside the project. Same two-argument
# contract as `invalidProjectFileName` above.
messages$invalidDefinitionsFolder <- function(name, given) {
  cliBullets(
    "{.field definitionsFolder} must be a single folder name directly under \\
    the project folder.",
    "x" = if (is.null(given)) {
      "The name {.val {name}} contains a path separator or is {.val .} / \\
      {.val ..}, so it could point outside the project folder."
    } else {
      "It is {given}, not a single non-empty string."
    },
    "i" = "Pass a plain folder name, for example {.val definitions} (the \\
    default) or {.val defs}."
  )
}

messages$importWouldOverwriteProject <- function(outputDir) {
  cliBullets(
    "A JSON project already exists in {.path {outputDir}}.",
    "x" = "Re-importing replaces it with the Excel project and deletes any \\
    definitions that exist only on the JSON side.",
    "i" = "Pass {.code overwrite = TRUE} to replace the existing JSON project \\
    with the Excel state, or import into a different {.arg outputDir}."
  )
}

# Raised from `importProjectFromExcel()` for a path that is not a file `readxl`
# recognizes as Excel.
messages$importNotExcelFile <- function(path) {
  cliBullets(
    "x" = "{.file {path}} is not an Excel file. \\
    {.fn importProjectFromExcel} reads the {.file Project.xlsx} or \\
    {.file ProjectConfiguration.xlsx} workbook of a project."
  )
}

messages$importUncopiedAssetFolders <- function(folders) {
  ospsuite.utils::cliFormat(
    "{length(folders)} folder{?s} named by the project configuration {cli::qty(length(folders))}{?was/were} not copied: {.file {folders}}.",
    "{cli::qty(length(folders))}{?It is/Each is} absent from the Excel project, points outside it, or already holds files in the new project (pass {.code overwrite = TRUE} to replace {?it/those}).",
    "{cli::qty(length(folders))}A definition pointing into {?it/one of them} will not resolve until you place {?it/that folder} in the new project."
  )
}

# Files from a data folder that is the project folder, kept because the new
# project already holds a file of the same name.
messages$importUncopiedAssetFiles <- function(files) {
  ospsuite.utils::cliFormat(
    "{length(files)} observed-data file{?s} {cli::qty(length(files))}{?was/were} not copied: {.file {files}}.",
    "The new project already holds a file of {cli::qty(length(files))}{?that/each} name and reads {?it/those} instead (pass {.code overwrite = TRUE} to replace {?it/them})."
  )
}

# Raised by `.appendParameterSets()` when a workbook's sheet reuses a
# parameter-set id already taken, whether by an earlier workbook or by another
# sheet of the same workbook, so the wording names neither. `bullets` are the
# pre-bound `old -> new` templates from `.canonicalizedIdBullets()`; the caller
# binds `sourceLabel` and `renamedCount` into the same environment and passes it
# as `.envir`, so the whole message is glue-parsed exactly once and a sheet name
# containing `{` is never evaluated.
#
# `cli::qty()` re-arms the plural quantity after each interpolation: cli binds a
# `{?}` marker to the nearest preceding substitution, so the length-1
# `{.file {sourceLabel}}` would otherwise force every later marker in its bullet
# to the singular no matter how many sets were renamed.
messages$importRenamedDuplicateParameterSets <- function(bullets) {
  c(
    "!" = "{renamedCount} parameter set{?s} from {.file {sourceLabel}} \\
    {cli::qty(renamedCount)}{?was/were} renamed, because \\
    {?its id is/their ids are} already used by another set:",
    bullets,
    "i" = "In the project, everything from {.file {sourceLabel}} that used \\
    {cli::qty(renamedCount)}{?this set/these sets} now uses the new \\
    id{?s}. The Excel file is not changed.",
    "i" = "To choose the id{cli::qty(renamedCount)}{?s} yourself, rename the \\
    sheet{?s} in Excel and import again."
  )
}

messages$importSkippedObservedData <- function(dataFile) {
  cliBullets(
    "!" = "The configured data file {.file {dataFile}} was not found, so no \\
    observed data was imported.",
    "i" = "Any plot or parameter-identification mapping that references \\
    observed data will not resolve, and {.fn validateProject} will report it, \\
    until the data file is present."
  )
}

messages$importIncompleteObservedCurves <- function(dataCombinedIds) {
  # Unglued, like the sheet-skip warnings below: a definition id is free text.
  envir <- new.env(parent = parent.frame())
  assign("ids", dataCombinedIds, envir = envir)
  assign("n", length(dataCombinedIds), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{n} imported data {?combination/combinations} \\
      {?has/have} an observed curve that names no data set: {.val {ids}}.",
      "i" = "The {.field DataCombined} sheet marked the row {.val observed} but \\
      left its {.field dataSet} cell empty, so there is nothing to resolve \\
      against. The row is kept as it was authored, not dropped.",
      "i" = "{.fn validateProject} reports each one as a critical error until \\
      the cell is filled in Excel and the project imported again, or the curve \\
      is completed with {.fn addDataCombined}."
    ),
    envir = envir
  )
}

# The two boundaries are different sizes and take different remedies, so each
# gets its own message rather than one wording stretched over both: a `dataFile`
# that escapes `dataFolder` is very often still inside the project, where
# "outside the project folder" would be plainly untrue and "copy it under the
# project folder" would describe a state that already holds. Neither message
# names the offending path: it is absolute in the `dataFolder` case, so quoting
# it would put the user's account name in the output.

messages$importSkippedOutOfProjectDataFolder <- function() {
  cliBullets(
    "!" = "{.field dataFolder} points outside the project folder, so no \\
    observed data was imported.",
    "i" = "Data kept outside the project (a synced drive shared between \\
    projects) is named with a {.code ${{VAR}}} environment variable, which \\
    resolves from wherever the project is opened. Set one, or copy the data \\
    under the project folder, then import again.",
    "i" = "Any plot or parameter-identification mapping that references \\
    observed data will not resolve, and {.fn validateProject} will report it, \\
    until then."
  )
}

messages$importSkippedOutOfProjectDataFile <- function() {
  cliBullets(
    "!" = "{.field dataFile} points outside {.field dataFolder}, so no \\
    observed data was imported.",
    "i" = "The loader resolves {.field dataFile} under {.field dataFolder}. \\
    Move the file under that folder, or point {.field dataFolder} at the \\
    folder that holds it, then import again.",
    "i" = "Any plot or parameter-identification mapping that references \\
    observed data will not resolve, and {.fn validateProject} will report it, \\
    until then."
  )
}

messages$importIncompletePIOutputMappings <- function(taskId, scenarios) {
  # Unglued, like the two below: a task id and a scenario name are both free text.
  envir <- new.env(parent = parent.frame())
  assign("taskId", taskId, envir = envir)
  assign("scenarios", scenarios, envir = envir)
  assign("n", length(scenarios), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{n} output {?mapping/mappings} of \\
      parameter-identification task {.val {taskId}} {?has/have} no output path.",
      stats::setNames(
        sprintf(
          "Scenarios cell {.val {scenarios[[%1$d]]}}.",
          seq_along(scenarios)
        ),
        rep("x", length(scenarios))
      ),
      "i" = "This {.field PIOutputMappings} sheet has no {.field OutputPath} \\
      column, so each mapping takes its outputs from the {.field OutputPathsIds} \\
      of the scenarios it names. Give those scenarios an output path, or add an \\
      {.field OutputPath} column, then import again.",
      "i" = "The mappings are kept as they were authored, so {.fn validateProject} \\
      reports each one until then; {.fn addPIOutputMapping} with \\
      {.code overwrite = TRUE} completes one in place."
    ),
    envir = envir
  )
}

messages$importUnmergedPIParameterGroups <- function(taskId, paths) {
  # Unglued, like the entry above: a task id and a parameter path are free text.
  envir <- new.env(parent = parent.frame())
  assign("taskId", taskId, envir = envir)
  assign("paths", paths, envir = envir)
  assign("n", length(paths), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{n} {.field Group}{?s} of parameter-identification \\
      task {.val {taskId}} {?does/do} not agree on the bounds, so {?its/their} \\
      rows were imported as one parameter each: {.val {paths}}.",
      "i" = "The rows of one {.field Group} are one parameter estimated across \\
      the scenarios they name, so they share one {.field MinValue}, \\
      {.field MaxValue} and {.field StartValue}. Make them agree in Excel and \\
      import again to estimate them together.",
      "i" = "As imported, each row is estimated independently, which is not what \\
      the group asked for."
    ),
    envir = envir
  )
}

messages$importMissingWorkbooks <- function(files) {
  # Unglued: a workbook filename comes from the property sheet, so it is free text.
  envir <- new.env(parent = parent.frame())
  assign("files", files, envir = envir)
  assign("n", length(files), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{n} workbook{?s} named by the project configuration \\
      {?is/are} not in the configurations folder, so {?its/their} section{?s} \\
      {?was/were} imported as empty: {.file {files}}.",
      "i" = "{cli::qty(n)}Place the workbook{?s} beside the others and import \\
      again, or clear the property row{?s} if the section is deliberately empty."
    ),
    envir = envir
  )
}

messages$importUnconsumedWorkbooks <- function(files) {
  # Unglued: a workbook filename found on disk is free text.
  envir <- new.env(parent = parent.frame())
  assign("files", files, envir = envir)
  assign("n", length(files), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{n} workbook{?s} in the configurations folder \\
      {?was/were} not read: {.file {files}}.",
      "i" = "Only the workbooks the project configuration names are imported, \\
      whatever else the folder holds, so nothing in {cli::qty(n)}{?it/them} is \\
      in the project.",
      "i" = "Point the matching property row at one to import it, or leave it \\
      where it is if it is a spare copy."
    ),
    envir = envir
  )
}

messages$importEmptySections <- function(sections) {
  ospsuite.utils::cliFormat(
    "{length(sections)} section{?s} imported no definitions: {.field {sections}}."
  )
}

messages$importUndeclaredWorkbooks <- function(files) {
  # Unglued: a workbook filename is free text.
  envir <- new.env(parent = parent.frame())
  assign("files", files, envir = envir)
  assign("n", length(files), envir = envir)
  list(
    bullets = c(
      "i" = "{cli::qty(n)}{n} workbook{?s} {?was/were} read under {?its/their} \\
      conventional name, which the project configuration does not name: \\
      {.file {files}}.",
      "i" = "Rename or remove {cli::qty(n)}{?it/them} to keep \\
      {cli::qty(n)}{?it/them} out of the project."
    ),
    envir = envir
  )
}

messages$importUnparametrizedIndividuals <- function(filePath, ids, sheets) {
  # Unglued, like its neighbours: an individual id and a sheet name are free text.
  envir <- new.env(parent = parent.frame())
  assign("filePath", filePath, envir = envir)
  assign("ids", ids, envir = envir)
  assign("sheets", sheets, envir = envir)
  assign("n", length(ids), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{n} individual{?s} in {.file {filePath}} {?is/are} \\
      imported without the parameter set {?it/they} declare{?s/}, because the \\
      sheet did not parse as a parameter sheet:",
      stats::setNames(
        sprintf(
          "Individual {.val {ids[[%1$d]]}}: sheet {.val {sheets[[%1$d]]}}.",
          seq_along(ids)
        ),
        rep("x", length(ids))
      ),
      "i" = "Nothing else reports this: the individual imports without the \\
      parametrization and the project still validates, so every scenario using \\
      it runs on the unmodified model. Fix the sheet's columns in Excel and \\
      import again."
    ),
    envir = envir
  )
}

messages$importUndefinedIndividualSheets <- function(filePath, sheets) {
  # Unglued, like its neighbours: a sheet name is free text.
  envir <- new.env(parent = parent.frame())
  assign("filePath", filePath, envir = envir)
  assign("sheets", sheets, envir = envir)
  assign("n", length(sheets), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{n} parameter {?sheet/sheets} of {.file {filePath}} \\
      {?names/name} an individual that {.field IndividualBiometrics} does not \\
      define, so that individual is not imported: {.val {sheets}}.",
      "i" = "An individual comes from its {.field IndividualBiometrics} row, so \\
      the sheet is imported as a parameter set that no individual uses, and the \\
      {cli::qty(n)}scenario{?s} naming the individual {?has/have} nothing to \\
      resolve to.",
      "i" = "Add a biometrics row for it in Excel and import again."
    ),
    envir = envir
  )
}

messages$importUnimportedPIObservedDataSheets <- function(sheets) {
  # Unglued: a sheet name is free text.
  envir <- new.env(parent = parent.frame())
  assign("sheets", sheets, envir = envir)
  assign("n", length(sheets), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{n} {.field ObservedDataSheet} {?sheet/sheets} named \\
      by the {.field PIOutputMappings} sheet {?is/are} not among the imported \\
      observed data: {.val {sheets}}.",
      "i" = "Observed data is imported from the project's data file, one \\
      definition listing that workbook's sheets, so a sheet that is not in it \\
      holds no data set the project can resolve; the mapping's \\
      {.field DataSet} will not resolve either, and {.fn validateProject} \\
      reports it.",
      "i" = "Point {.field dataFile} at the workbook that holds \\
      {cli::qty(n)}{?it/them} and import again."
    ),
    envir = envir
  )
}

messages$importSkippedPlotExportConfiguration <- function(
  filePath,
  rows,
  grids
) {
  # Unglued: a grid name is free text.
  envir <- new.env(parent = parent.frame())
  assign("filePath", filePath, envir = envir)
  assign("rows", rows, envir = envir)
  assign("grids", grids, envir = envir)
  assign("n", length(grids), envir = envir)
  list(
    bullets = c(
      "!" = "The {.field exportConfiguration} sheet of {.file {filePath}} is \\
      not imported: {cli::qty(rows)}{rows} {?row/rows} describing where a plot \\
      grid's figure is written and at what size.",
      if (length(grids) > 0L) {
        c("x" = "{cli::qty(n)}Plot grid{?s} {.val {grids}}.")
      },
      "i" = "A project has no field for a figure's filename, width or height: \\
      {.fn createPlots} returns the plot objects and the caller saves them, for \\
      example with {.fn ospsuite.plots::exportPlot}, so the settings are not \\
      imported and an export does not write them back."
    ),
    envir = envir
  )
}

messages$importDuplicatePlotIds <- function(sheet, ids) {
  # Unglued, like its neighbours: a plot id is free text.
  envir <- new.env(parent = parent.frame())
  assign("sheet", sheet, envir = envir)
  assign("ids", ids, envir = envir)
  assign("n", length(ids), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{n} id{?s} {?is/are} used by more than \\
      one row of the {.field {sheet}} sheet: {.val {ids}}.",
      "i" = "Each id is one definition, built from the last row that carries it, \\
      so the earlier {cli::qty(n)}row{?s} {?is/are} not imported.",
      "i" = "Give every row its own id in Excel and import again to keep them all."
    ),
    envir = envir
  )
}

messages$importConflictingPlotIdColumns <- function(sheet, columns, pairs) {
  # Unglued, like its neighbours: a plot id is free text.
  envir <- new.env(parent = parent.frame())
  assign("sheet", sheet, envir = envir)
  assign("used", columns[[1]], envir = envir)
  assign("other", columns[[2]], envir = envir)
  assign("pairs", pairs, envir = envir)
  assign("n", length(pairs), envir = envir)
  list(
    bullets = c(
      "!" = "The {.field {sheet}} sheet has both a {.field {used}} and a \\
      {.field {other}} column, and they hold different ids in {n} \\
      row{?s} ({.field {used}} / {.field {other}}): {.val {pairs}}.",
      "i" = "The id is taken from {.field {used}}. Keep one id column in \\
      Excel and import again to use the other."
    ),
    envir = envir
  )
}

messages$importSkippedNonNumericRows <- function(
  filePath,
  sheets,
  rows,
  values
) {
  # Same unglued `bullets`/`envir` contract, and for the same reason, as
  # `importSkippedNonParameterSheets()` below: a sheet name and a cell's own
  # text are both free text that can contain `{`/`}`.
  envir <- new.env(parent = parent.frame())
  assign("filePath", filePath, envir = envir)
  assign("sheets", sheets, envir = envir)
  assign("rows", rows, envir = envir)
  assign("values", values, envir = envir)
  assign("n", length(rows), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}Skipped {n} {?row/rows} in {.file {filePath}}: \\
      the {.field Value} cell is not a number.",
      # One bullet per skipped row rather than one summary line: a row has to be
      # findable in the workbook to be fixed. Each bullet indexes the vectors in
      # `envir` rather than embedding the cell's text, the same way
      # `.canonicalizedIdBullets()` keeps user text behind a variable.
      stats::setNames(
        sprintf(
          "Sheet {.val {sheets[[%1$d]]}}, row {rows[[%1$d]]}: \\
          {.val {values[[%1$d]]}}.",
          seq_along(rows)
        ),
        rep("x", length(rows))
      ),
      "i" = "A blank cell is allowed; a non-blank cell must be numeric \\
      (use {.val .} as the decimal separator)."
    ),
    envir = envir
  )
}

messages$importSkippedNonParameterSheets <- function(
  filePath,
  sheets,
  columns
) {
  # A sheet name is free text, so it can contain `{`/`}` (`Fit {old}`, `PK
  # {2019}`). Returns the templates still unglued together with an environment
  # binding their variables, the shape `.canonicalizedIdBullets()` uses and for
  # the same reason: the caller hands both to one `cli_warn()`, so each template
  # is glue-parsed exactly once and a value is only ever reached through a
  # variable, never parsed. Pre-rendering with `cli::format_inline()` instead
  # would leave the value's braces in the rendered text for the emitting
  # `cli_warn()` to evaluate.
  envir <- new.env(parent = parent.frame())
  assign("filePath", filePath, envir = envir)
  assign("sheets", sheets, envir = envir)
  assign("columns", columns, envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(length(sheets))}Skipped {?sheet/sheets} {.val {sheets}} \\
      in {.file {filePath}}: {cli::qty(length(sheets))}not \\
      {?a parameter sheet/parameter sheets}.",
      "i" = "A parameter sheet carries the columns {.field {columns}}."
    ),
    envir = envir
  )
}

# Raised from `.loadProjectTree()`, whose schema-version check fails on every
# file `.isLegacySnapshot()` recognizes (the JSON file
# `snapshotProjectConfiguration()` saved in esqlabsR 5 carries no
# `schemaVersion` at all), and from `.resolveProjectContainerPath()` for a
# folder that holds such a file and no project.
#
# `restoreProjectConfiguration()` writes the property-sheet workbook beside the
# JSON file, named after it with a lowercase `.json` swapped for `.xlsx`. When
# that workbook is already there, the project still has its Excel files, and
# restoring them first would replace any edit made to them since the JSON was
# saved, so the advice is to import them and to restore only if they are older.
# Only esqlabsR 5.7.0 restores the parameter-identification workbook, so an
# earlier esqlabsR 5 is not offered.
messages$legacySnapshotNotLoadable <- function(jsonPath) {
  workbook <- sub("\\.json$", ".xlsx", basename(jsonPath))
  steps <- if (fs::file_exists(file.path(dirname(jsonPath), workbook))) {
    c(
      "i" = "Import the {.file {workbook}} beside it with \\
      {.fn importProjectFromExcel}.",
      "i" = "If those Excel files are older than the JSON file, restore them \\
      from it first with {.fn restoreProjectConfiguration} in esqlabsR 5.7.0."
    )
  } else {
    c(
      "i" = "In esqlabsR 5.7.0, the last esqlabsR 5 release, restore the \\
      project's Excel files from it with {.fn restoreProjectConfiguration}.",
      "i" = "Then, in this version, import the restored {.file {workbook}}, \\
      written beside the JSON file, with {.fn importProjectFromExcel}."
    )
  }
  cliBullets(
    "x" = "{.file {jsonPath}} is the JSON file that \\
    {.fn snapshotProjectConfiguration} saved in esqlabsR 5, not a project of \\
    the current format.",
    steps
  )
}

# Raised from `.resolveProjectContainerPath()` when it is handed a folder
# that holds no project container. Naming the mistake is the point: a folder
# is the natural second guess after a file, and letting it through produced a
# raw JSON parse error about the folder itself.
messages$noProjectContainerInFolder <- function(folder) {
  cliBullets(
    "x" = "No esqlabsR project found in the folder {.file {folder}}.",
    "i" = "A project is a JSON container file (usually {.file Project.json}) \\
    with a {.file definitions/} folder beside it.",
    "i" = "Turn a pre-6.0.0 Excel project into one with \\
    {.fn importProjectFromExcel}, or create a new project with \\
    {.fn initProject}."
  )
}

# Raised from `.resolveProjectContainerPath()` when a folder holds several
# project containers, so there is no single project to open.
messages$multipleProjectContainersInFolder <- function(folder, names) {
  cliBullets(
    "x" = "The folder {.file {folder}} holds {length(names)} project files: \\
    {.file {names}}.",
    "i" = "Name the one to open, for example \\
    {.code loadProject(file.path(folder, \"{names[[1]]}\"))}."
  )
}

# Raised from `.requireExcelColumns()`.
messages$excelSheetMissingRequiredColumns <- function(sheet, columns) {
  cliBullets(
    "x" = "The {.val {sheet}} sheet is missing \\
    {cli::qty(columns)}{?a required column/required columns}: \\
    {.field {columns}}.",
    "i" = "Add {cli::qty(columns)}{?it/them} to the workbook, or re-export the \\
    project with {.fn exportProjectToExcel} to get a sheet with the columns \\
    this version reads."
  )
}

# Raised from `.parseExcelPopulationsWorkbook()`.
messages$excelPopulationsSheetMissing <- function(fileName, sheet, columns) {
  cliBullets(
    "x" = "{.file {fileName}} has no {.val {sheet}} sheet.",
    "i" = "Add the sheet with the columns {.field {columns}}. Leave it without \\
    rows when the project has no population of this kind."
  )
}

# Raised from `.parseExcelCsvPopulations()`.
messages$excelCsvPopulationWithoutFile <- function(ids) {
  cliBullets(
    "x" = "The {.val CSVPopulations} sheet names no CSV file for \\
    {cli::qty(ids)}population{?s} {.val {ids}}.",
    "i" = "Enter the name of the CSV file in the {.field file} column, relative \\
    to the populations folder, for example {.file Adults.csv}."
  )
}

# Raised from `.parseExcelCsvPopulations()` with the reason as its `parent`.
messages$excelCsvPopulationFileRefused <- function(id) {
  cliBullets(
    "x" = "Cannot read population {.val {id}} from the file given in the \\
    {.val CSVPopulations} sheet."
  )
}

# Raised from `.parseExcelPopulationsWorkbook()`.
messages$excelPopulationInBothSheets <- function(ids) {
  cliBullets(
    "x" = "{cli::qty(ids)}Population{?s} {.val {ids}} {?is/are} in both the \\
    {.val Demographics} sheet and the {.val CSVPopulations} sheet.",
    "i" = "Enter another {.field PopulationName} in the {.val CSVPopulations} \\
    sheet, and use it as {.field PopulationId} of the scenarios that read the \\
    CSV file."
  )
}

# Raised from `.parseExcelPopulationsWorkbook()`.
messages$excelCsvPopulationRepeated <- function(ids) {
  cliBullets(
    "x" = "The {.val CSVPopulations} sheet lists {cli::qty(ids)}population{?s} \\
    {.val {ids}} more than once.",
    "i" = "Give each row its own {.field PopulationName}."
  )
}

# Raised from `.excelToProjectJson()`. `.projectSyncStatus()` attaches this
# error as the `parent` of its own warning.
messages$excelProjectFileUnreadable <- function(projectConfigPath) {
  cliBullets(
    "{.path {projectConfigPath}} is not a readable Excel project file.",
    "i" = "It must be a valid {.field .xlsx} workbook (the project's \\
    {.file Project.xlsx})."
  )
}

# Raised from `.excelToProjectJson()`.
messages$excelConfigurationsFolderWrong <- function(projectConfigPath) {
  cliFormat(
    "Cannot import the project: the {.field configurationsFolder} in \\
    {.file {basename(projectConfigPath)}} is missing or does not exist."
  )
}

# `files` are the files of the export that already exist: Excel workbooks, or
# CSV files of populations added with `addPopulationObject()`.
messages$exportWouldOverwriteFiles <- function(files) {
  cliBullets(
    "{cli::qty(files)}The export would replace {?a file that already \\
    exists/files that already exist}.",
    "x" = "{.file {files}}. Changes made in {?this file/these files} would be \\
    lost.",
    "i" = "{cli::qty(files)}Pass {.code overwrite = TRUE} to replace \\
    {?it/them}, or export into a different {.arg outputDir}."
  )
}

# Raised by `.excelExportFiles()`.
messages$exportFolderVariableNotSet <- function(folder, variables) {
  cliBullets(
    "Cannot export the Excel workbooks to {.val {folder}}.",
    "x" = "{cli::qty(variables)}The environment variable{?s} \\
    {.envvar {variables}} {?is/are} not set.",
    "i" = "{cli::qty(variables)}Set {?it/them}, for example with \\
    {.fn Sys.setenv}, or change {.field configurationsFolder} in the \\
    {.field excel} settings of the project file."
  )
}

# Raised by `.excelExportFiles()`. `fields` are the properties of the `excel`
# block that give the `names`.
messages$exportWorkbookNotXlsx <- function(fields, names) {
  cliBullets(
    "The export writes only {.file .xlsx} workbooks.",
    stats::setNames(
      sprintf(
        "{.field {fields[[%1$d]]}} names {.file {names[[%1$d]]}}.",
        seq_along(names)
      ),
      rep("x", length(names))
    ),
    "i" = "In the {.field excel} settings of the project file, give each \\
    workbook a name that ends in {.file .xlsx}."
  )
}

# Raised by `.excelExportFiles()`. Each element of `clashes` holds the names
# that lead to one file, each named by the property of the `excel` block that
# gives it.
messages$exportWorkbooksShareFile <- function(clashes) {
  cliBullets(
    "Cannot export two Excel workbooks to the same file.",
    stats::setNames(
      sprintf(
        "{.field {names(clashes[[%1$d]])}}: {.file {unique(clashes[[%1$d]])}}.",
        seq_along(clashes)
      ),
      rep("x", length(clashes))
    ),
    "i" = "In the {.field excel} settings of the project file, give each \\
    workbook its own name. Names that differ only in upper and lower case \\
    count as one name."
  )
}

messages$exportedPopulationFiles <- function(fileNames, folder) {
  cliBullets(
    "i" = "{cli::qty(fileNames)}Wrote the population{?s} added with \\
    {.fn addPopulationObject} to {.file {fileNames}} in {.path {folder}}.",
    "i" = "{cli::qty(fileNames)}The project itself is not saved. Use \\
    {.fn saveProject} to keep the population{?s} in it."
  )
}

messages$exportUndeclaredObservedData <- function(ids) {
  # Unglued: an observed-data id is canonical, but canonicalization keeps `{`
  # and `}`, so it is free text.
  envir <- new.env(parent = parent.frame())
  assign("ids", ids, envir = envir)
  assign("n", length(ids), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}The Excel project configuration can name a single \\
      experimental-data workbook, so {n} observed-data source{?s} \\
      {?was/were} not written: {.val {ids}}.",
      "i" = "{cli::qty(n)}Anything that reads {?it/them} resolves only in the \\
      JSON project, not in a project re-imported from these workbooks."
    ),
    envir = envir
  )
}

messages$invalidDefaultSolverSettings <- function(
  problems,
  file = NULL,
  sheet = NULL
) {
  # Unglued: the problems name settings read from a hand-editable JSON file or
  # spreadsheet.
  envir <- new.env(parent = parent.frame())
  assign("problems", problems, envir = envir)
  assign("file", file, envir = envir)
  assign("sheet", sheet, envir = envir)
  where <- if (is.null(file)) {
    character()
  } else if (is.null(sheet)) {
    c("i" = "Check {.file {file}}.")
  } else {
    c("i" = "Check the {.val {sheet}} sheet of {.file {file}}.")
  }
  list(
    bullets = c(
      "{.field defaultSolverSettings} is not valid.",
      stats::setNames(
        # One bullet per problem, each interpolating only its own element: a
        # setting name read from the file may itself contain braces, so the
        # template is what reaches the raising call, not the glued text.
        paste0("{problems[[", seq_along(problems), "]]}"),
        rep("x", length(problems))
      ),
      where
    ),
    envir = envir
  )
}

messages$runOptionsInProjectFile <- function(fields) {
  # Unglued: the field names come from a hand-editable JSON file.
  envir <- new.env(parent = parent.frame())
  assign("fields", fields, envir = envir)
  assign("n", length(fields), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}{.file Project.json} sets {n} run option{?s} that a \\
      project file does not carry: {.field {fields}}.",
      "i" = "A project file holds solver settings. Pass run options to \\
      {.fn runScenarios} or {.fn buildSimulations} instead, as \\
      {.code simulationRunOptions = ospsuite::SimulationRunOptions$new(...)}; \\
      a parameter identification reads them from its own task.",
      "i" = "{cli::qty(n)}The setting{?s} {?is/are} ignored and dropped on the \\
      next {.fn saveProject}."
    ),
    envir = envir
  )
}

messages$exportScenarioSolverSettings <- function(ids) {
  # Unglued: a scenario id is a user-chosen name, so it is free text.
  envir <- new.env(parent = parent.frame())
  assign("ids", ids, envir = envir)
  assign("n", length(ids), envir = envir)
  list(
    bullets = c(
      "!" = "{cli::qty(n)}The Excel scenario sheet has no solver-settings \\
      columns, so the {.field solverSettings} block{?s} of {n} \\
      scenario{?s} {?was/were} not written: {.val {ids}}.",
      "i" = "{cli::qty(n)}Keep the JSON project as the source of truth for \\
      {?this scenario/these scenarios}. A project re-imported from these \\
      workbooks solves {?it/them} with the project's \\
      {.field defaultSolverSettings}, which the workbooks do carry, and in a \\
      parameter identification with the task's own \\
      {.field simulationRunOptions} on top. A setting none of these gives \\
      keeps the value stored in the model file."
    ),
    envir = envir
  )
}

messages$failedToRemoveStaleDefinitionFiles <- function(paths) {
  n <- length(paths)
  # Interpolate eagerly here, where `n` and `paths` are in scope: the
  # `cli::cli_abort()` call site does not carry these names, so a lazily
  # interpolated glue vector would fail to evaluate `{n}` / `{paths}` there.
  cliBullets(
    "Failed to delete {n} outdated definition file{?s} from the {.file definitions} folder.",
    "x" = "{.file {paths}}",
    "i" = "A file that cannot be deleted comes back as a definition the next time you {.fn loadProject}; check the file permissions and delete it manually."
  )
}

messages$overwriteDestination <- function(path) {
  ospsuite.utils::cliFormat(
    "Overwriting existing esqlabsR project in {.path {path}} "
  )
}

messages$failedToClearProjectArtifacts <- function(path) {
  # Interpolate eagerly here where `path` is in scope; the `cli::cli_abort()`
  # call site passes a local whose name is not `path`.
  cliBullets(
    "Failed to remove a file or folder of the existing project before overwriting.",
    "x" = "{.path {path}}",
    "i" = "Overwriting first removes the old project's {.file definitions} folder and {.file Project.json}; check the permissions and remove it manually."
  )
}

messages$inconsistentArgumentLengths <- function(vectorLengths) {
  cliBullets(
    "Inconsistent vector argument lengths:",
    "x" = "All vector arguments with length > 1 must have the same length",
    "i" = "Found lengths: {.val {unique(vectorLengths)}}"
  )
}

# Raised by `.warnSuffixedScenarioNames()`, once per suffixed name.
# Canonicalization keeps `{` and `}`, so a scenario name may contain them.
messages$autocorrectDuplicateScenarioNames <- function(original, candidate) {
  cliBullets(
    "Duplicate scenario names found and made unique by adding indices:",
    "i" = "Duplicated names: {.val {original}}, renamed to {.val {candidate}}"
  )
}

# Raised by `createScenariosFromPKML()`. Built with `cliBullets()` although it
# has no bullet, for the same reason as `autocorrectDuplicateScenarioNames()`.
messages$scenariosAddedToProject <- function(addedNames) {
  cliBullets("Added {length(addedNames)} scenario{?s}: {.val {addedNames}}")
}

messages$noSimulationsFolderUsingAbsolutePath <- function(pkmlPath) {
  cliBullets(
    "!" = "The project has no {.field simulationsFolder}; storing an absolute \\
    model file path.",
    "i" = "Set a {.field simulationsFolder} on the project so the scenario \\
    stores a portable relative path ({.file {pkmlPath}})."
  )
}

messages$outputPathIdCollision <- function(id, existingPath, newPath) {
  cliBullets(
    "x" = "Output path id {.val {id}} already maps to a different path.",
    "i" = "Existing: {.val {existingPath}}",
    "i" = "Requested: {.val {newPath}}"
  )
}

messages$outputPathAliasIgnored <- function(userAlias, registeredId, path) {
  ospsuite.utils::cliFormat(
    "Output path alias {.val {userAlias}} ignored: \\
    path {.val {path}} is already registered as {.val {registeredId}}."
  )
}

messages$noSimulationsFolderForRelativeModelFile <- function(
  scenarioName,
  modelFile
) {
  cliBullets(
    "x" = "Cannot resolve the model file for scenario {.val {scenarioName}}.",
    "i" = "{.field modelFile} {.val {modelFile}} is relative but the project \\
    has no {.field simulationsFolder} to resolve it against."
  )
}

messages$noPopulationsFolderForCSVPopulation <- function(
  scenarioName,
  populationId
) {
  cliBullets(
    "x" = "Cannot resolve the population csv for scenario {.val {scenarioName}}.",
    "i" = "{.field population} {.val {populationId}} is read from a csv but \\
    the project has no {.field populationsFolder} to resolve it against."
  )
}

messages$populationCsvNotFound <- function(
  scenarioName,
  populationId,
  fileName,
  populationsFolder
) {
  cliBullets(
    "x" = "Cannot read population {.val {populationId}} for scenario \\
    {.val {scenarioName}}: {.file {fileName}} is not in the populations folder.",
    "i" = "Expected it under {.path {populationsFolder}}.",
    "i" = "Place the csv file there, or point {.field populationsFolder} at the \\
    folder that holds it."
  )
}

# Raised by `addPopulationFromCSV()` for a `file` that is not a file in the
# populations folder: one outside the folder, or the folder itself.
messages$populationCsvFileNotInFolder <- function(file, populationsFolder) {
  cliBullets(
    "{.arg file} must name a file in the populations folder or one of its \\
    subfolders.",
    "x" = "{.file {file}} is not a file in {.path {populationsFolder}}."
  )
}

messages$importedProject <- function(inputFile, outputFile) {
  ospsuite.utils::cliFormat(
    "Imported {.file {inputFile}} into the JSON project {.file {outputFile}}."
  )
}

messages$restoredProjectConfiguration <- function(inputFile, outputFile) {
  ospsuite.utils::cliFormat(
    "Project configuration from {.file {inputFile}} restored at {.file {outputFile}}"
  )
}

# The Excel axis of `projectStatus()`: with no Excel side-car there is nothing
# to compare the in-memory project against. The side-car is derived from the
# project file's name, so name the file that was looked for; a project with no
# folder on disk has no name to derive one from, hence the pathless variant.
messages$syncNoExcel <- function(excelPath = NULL) {
  if (is.null(excelPath)) {
    return(cli::format_inline(
      "No Excel configuration file found; nothing to compare."
    ))
  }
  cli::format_inline(
    "No Excel configuration file ({.file {fs::path_file(excelPath)}}) found \\
    next to the project; nothing to compare. Write one with \\
    {.fn exportProjectToExcel}."
  )
}

# The tree axis of `projectStatus()`: whether in-memory edits diverge from the
# on-disk `definitions/` tree (the dirty bit).
messages$syncTreeDirty <- function() {
  cli::format_inline(
    "Unsaved changes: the project has changes that are not saved to disk yet."
  )
}

messages$syncTreeClean <- function() {
  cli::format_inline(
    "No unsaved changes: the project matches the files on disk."
  )
}

messages$invalidArgumentLength <- function(noOfOutpaths, noOfScenarios) {
  cliBullets(
    "Invalid argument length:",
    "x" = "outputPaths must have length 1 or same length as pkmlFilePaths",
    "i" = "outputPaths has length {.val {noOfOutpaths}}, pkmlFilePaths has length {.val {noOfScenarios}}"
  )
}

messages$valueWithinThresholdNotExisting <- function(
  value,
  threshold,
  optionalMessage = ""
) {
  ospsuite.utils::cliFormat(
    "value {.val {value}} not found in the array within the absolute threshold of {.val {threshold}}. {optionalMessage}"
  )
}

# data-utils ####
messages$invalidMeanMethod <- function() {
  ospsuite.utils::cliFormat(
    "Invalid value for argument {.arg method}, supported values are {.val arithmetic} or {.val geometric}"
  )
}

messages$outputMolWeightNeeded <- function() {
  ospsuite.utils::cliFormat(
    "{.arg outputMolWeight} can not be {.val NULL} when data sets have different molWeights"
  )
}

messages$offsetUnitsNotDefined <- function(rows) {
  ospsuite.utils::cliFormat(
    "Error in DataCombined {.arg {rows}}: If x/yOffsets is set, then x/yOffsetsUnits must be defined as well. "
  )
}

# plots ####
messages$nrOfColorsShouldBePositive <- function(nrOfColors) {
  ospsuite.utils::cliFormat(
    "nrOfColors must be positive, value {.val {nrOfColors}} is not valid!"
  )
}

messages$unknownPlotConfigurationNames <- function(names) {
  ospsuite.utils::cliFormat(paste(
    "{.arg defaultPlotConfiguration} has unknown name{?s} {.field {names}}.",
    "See {.code vignette(\"reference-definition-fields\")} for the plot",
    "configuration fields."
  ))
}

messages$plotConfigurationNotNamedList <- function(type) {
  ospsuite.utils::cliFormat(
    "{.arg defaultPlotConfiguration} must be a named list, as returned by \\
    {.fn createEsqlabsPlotConfiguration}, not {.cls {type}}."
  )
}

# scenario####
messages$applicationProtocolNotFound <- function(
  scenarioName,
  applicationProtocol
) {
  ospsuite.utils::cliFormat(
    "Application protocol {.var {applicationProtocol}} defined in scenario {.var {scenarioName}} not found
    in the excel file {.file ApplicationProtocols.xlsx}"
  )
}
messages$invalidArgumentLengthScenarios <- function(
  argName,
  arg,
  noOfScenarios
) {
  cliBullets(
    "Invalid argument length:",
    "x" = "{.arg {argName}} must have length 1 or same length as pkmlFilePaths",
    "i" = "{.arg {argName}} has length {.val {length(arg)}}, pkmlFilePaths has length {.val {noOfScenarios}}"
  )
}

messages$noIndividualCharacteristics <- function(
  scenarioName,
  individualId
) {
  ospsuite.utils::cliFormat(
    "Scenario {.val {scenarioName}}: No individual characteristics for individual id {.val {individualId}} found."
  )
}

messages$noPopulationIdForPopulationScenario <- function(scenarioName) {
  ospsuite.utils::cliFormat(
    "Simulation type of the scenario with scenario name {.val {scenarioName}} is set to {.val Population},
    but the field {.field population} is not set! Every population simulation scenario must have a population id defined"
  )
}

messages$populationNotFoundForScenario <- function(populationId, scenarioName) {
  ospsuite.utils::cliFormat(
    "Population {.val {populationId}} referenced by scenario {.val {scenarioName}} not found in project."
  )
}

messages$unknownScenarioNames <- function(unknownNames) {
  ospsuite.utils::cliFormat(
    "Unknown scenario names: {.val {unknownNames}}."
  )
}

# Warned by `runScenarios()` and `buildSimulations()` under
# `stopIfFails = FALSE` for requested scenario names the project does not
# define.
messages$unknownScenarioNamesSkipped <- function(unknownNames) {
  ospsuite.utils::cliFormat(
    "Skipping requested scenario{?s} the project does not define: \\
    {.val {unknownNames}}."
  )
}

# Raised when `addScenario()`, `setScenario()` or `duplicateScenario()` get a
# `Scenario` record where the id of a scenario goes. With `duplicating = TRUE`,
# for `duplicateScenario()`, the hint names only the id: a copy takes every
# field from it, and the caller already uses the function that copies.
messages$scenarioRecordAsId <- function(duplicating = FALSE) {
  hints <- if (duplicating) {
    c("i" = "Pass the id; for a record {.code sc}, that is {.code sc$id}.")
  } else {
    c(
      "i" = "Pass the id (for a record {.code sc}, that is {.code sc$id}) and \\
      give each field as its own argument.",
      "i" = "To copy a scenario, use {.fn duplicateScenario}."
    )
  }
  cliBullets(
    "{.arg id} must be the id of a scenario, not a {.cls Scenario} record.",
    hints
  )
}

# `setScenario()` intercepts `overwrite` rather than letting it reach the impl's
# generic unknown-field message, because the name is a habit picked up from
# `addScenario()` and the scenario carries a second argument that starts the
# same way.
messages$setScenarioNoOverwrite <- function() {
  cliBullets(
    "{.fn setScenario} has no {.arg overwrite} argument.",
    "i" = "It always updates the scenario named by {.arg id}; \\
    {.fn addScenario} is the one with {.arg overwrite}.",
    "i" = "For the steady-state model option, pass \\
    {.arg overwriteFormulasInSS} in full."
  )
}

# Raised by `.assertAuthoringFieldsNamed()` for an authoring field without a
# name. Every field is looked up by name, so an unnamed one would be dropped in
# silence; the usual way to produce one is passing a `set*()` field positionally.
# The hint names no function and no field: `setScenario()`, `setIndividual()` and
# `setPopulation()` all raise this, they share no field, and the abort header
# already names the one the caller used.
messages$unnamedAuthoringFields <- function(positions) {
  # `cli::qty()` pluralizes on how many positions there are, not on the position
  # numbers themselves: a lone field at position 2 is still one field. It has to
  # sit before every plural marker, since interpolating `positions` resets the
  # quantity cli pluralizes on, which is why the sentence keeps them together.
  cliBullets(
    "Every field must be named.",
    "x" = "{cli::qty(length(positions))}No name on field{?s} {positions}.",
    "i" = "Pass each field as {.code name = value}."
  )
}

# Raised by `.assertSingleId()` when an `add*()` / `set*()` function that takes
# one definition per call is given several ids. `fn` is the function's name as
# a string, `definition` the singular label of what it adds or changes, and `n`
# the number of ids given (always more than one).
messages$singleDefinitionPerCall <- function(fn, definition, n) {
  verb <- if (startsWith(fn, "add")) "adds" else "changes"
  cliBullets(
    "{.arg id} must be a single id, but {n} were given.",
    "i" = "{.fn {fn}} {verb} one {definition} per call. Call it once for each {definition}."
  )
}

# Raised by `.assertSingleValueFields()` for a field that has to hold one value.
# The problem line says what was given instead: how many values for an atomic
# vector (zero included), that it is a list, or what other kind of object it is
# (a data.frame is a list too, but is described as a data frame).
messages$authoringFieldNotSingleValue <- function(field, value) {
  problem <- if (is.list(value) && !is.object(value)) {
    "It is a list."
  } else if (is.atomic(value)) {
    "It has {length(value)} value{?s}."
  } else {
    "It is {.obj_type_friendly {value}}."
  }
  cliBullets(
    "{.arg {field}} must be a single value.",
    "x" = problem
  )
}

# One problem line of the `addScenario()` / `duplicateScenario()` abort, for a
# scenario without a model file.
messages$scenarioModelFileMissing <- function() {
  ospsuite.utils::cliFormat("modelFile must be a non-empty string")
}

# One problem line of the `setScenario()` abort, for a `modelFile` passed as
# `NULL`, `NA` or `""`. The model file is the one required scenario field, so
# unlike the optional ones it cannot be cleared.
messages$scenarioModelFileRequired <- function() {
  ospsuite.utils::cliFormat(
    "{.field modelFile} is required and cannot be cleared; give the name \\
    of a {.file .pkml} file"
  )
}

# One problem line of the `addScenario()` / `setScenario()` /
# `duplicateScenario()` abort, for a steady-state flag (`field`) that is not
# `TRUE` or `FALSE`.
messages$scenarioFieldNotFlag <- function(field) {
  ospsuite.utils::cliFormat(
    "{.field {field}} must be a single {.code TRUE} or {.code FALSE}"
  )
}

# One problem line of the `addScenario()` / `setScenario()` /
# `duplicateScenario()` abort, for a `steadyStateTime` that is not one finite
# number.
messages$scenarioSteadyStateTimeNotNumber <- function() {
  ospsuite.utils::cliFormat(
    "{.field steadyStateTime} must be a single finite number"
  )
}

# One problem line of the `addScenario()` / `setScenario()` /
# `duplicateScenario()` abort, for a `steadyStateTime` below 0 with steady state
# off, where 0 is accepted.
messages$scenarioSteadyStateTimeNegative <- function() {
  ospsuite.utils::cliFormat("{.field steadyStateTime} must not be negative")
}

# One problem line of the `addScenario()` / `setScenario()` /
# `duplicateScenario()` abort, for a `steadyStateTime` of 0 or below with steady
# state on. It names both fields, since the call may have changed only one of
# them.
messages$scenarioSteadyStateTimeNotPositive <- function() {
  ospsuite.utils::cliFormat(
    "{.field steadyStateTime} must be greater than 0 when \\
    {.field steadyState} is {.code TRUE}"
  )
}

# One problem line of the `addScenario()` / `setScenario()` /
# `duplicateScenario()` abort, for a unit (`field`: `simulationTimeUnit` or
# `steadyStateTimeUnit`) that is not a time unit. Built with `cliBullets()`
# because the value is the user's and may hold `{` or `}`.
messages$scenarioTimeUnitUnknown <- function(field, unit) {
  cliBullets(
    "{.field {field}} must be a time unit such as {.val min}, {.val h} or \\
    {.val day(s)}, not {.val {unit}}"
  )
}

# Raised by `Scenario()` when it gets no id: a scenario is stored under its id.
messages$scenarioIdRequired <- function() {
  ospsuite.utils::cliFormat("{.arg id} must be a single non-empty string.")
}

# One problem line of the `addScenario()` / `setScenario()` /
# `duplicateScenario()` abort, for a `label` that is not one non-empty string.
# It names `NULL` as the way to remove the label.
messages$scenarioLabelNotString <- function() {
  ospsuite.utils::cliFormat(
    "{.field label} must be a single non-empty string or {.code NULL}; \\
    set it to {.code NULL} to remove it"
  )
}

# Raised when `simulationRunOptions` is not an `ospsuite::SimulationRunOptions`.
# The hint names `solverSettings` because reaching for this argument to set a
# tolerance is the likely mistake: the two used to travel in one list.
messages$invalidSimulationRunOptions <- function(value) {
  cliBullets(
    "{.arg simulationRunOptions} must be an \\
    {.cls ospsuite::SimulationRunOptions}, not {.obj_type_friendly {value}}.",
    "i" = "Build one with \\
    {.code ospsuite::SimulationRunOptions$new(numberOfCores = 4)}.",
    "i" = "To change how the solver behaves, pass {.arg solverSettings} \\
    instead, as {.code list(relTol = 1e-6)}."
  )
}

# Raised for a `simulationTime` value that is not a time grid.
# `perScenario` is `TRUE` for `createScenariosFromPKML()`, which creates several
# scenarios and reads a list as one grid per scenario; `addScenario()` and
# `setScenario()` read a list as the intervals of their one scenario.
messages$invalidSimulationTimeArgument <- function(perScenario = FALSE) {
  listForm <- if (perScenario) {
    "To give each scenario its own grid, pass a list with one grid per scenario."
  } else {
    "Several intervals can also be given as a list of length-3 numeric vectors."
  }
  ospsuite.utils::cliFormat(
    "{.arg simulationTime} must be a length-3 numeric vector \\
    {.code c(start, end, resolution)}, or the same grid as a string \\
    {.val 0, 42, 48} (several intervals separated by {.val ;}). {listForm}"
  )
}

messages$wrongTimeIntervalString <- function(timeIntervalString) {
  ospsuite.utils::cliFormat(
    "The time interval string {.val {timeIntervalString}} is not valid! Please 
    check the format of the string. Following criteria must be 
    met: 1) Each time interval must contain three numbers separated by a ',', 2) all 
    numbers must be positive, 3) The first number (start time) must be smaller than 
    the second number (end time), 4) The third number (resolution) must 
    be greater than zero. Time intervals must be separated by a ';'."
  )
}

messages$missingResultsForScenario <- function(scenarioName) {
  ospsuite.utils::cliFormat(
    "No simulation results could be computed for the scenario {.val {scenarioName}}."
  )
}

# The caller attaches the underlying error as the warning's `parent`, so cli
# prints it below this line with its own bullets.
messages$scenarioBuildFailed <- function(scenarioName) {
  cliBullets(
    "x" = "Could not build scenario {.val {scenarioName}}; skipping it."
  )
}

# The `stopIfFails = TRUE` counterpart of `scenarioBuildFailed()`, with the
# underlying error attached the same way.
messages$scenarioBuildFailedAbort <- function(scenarioName) {
  cliBullets(
    "Could not build scenario {.val {scenarioName}}.",
    "i" = "Pass {.code stopIfFails = FALSE} to skip it and build the other \\
    scenarios."
  )
}

# The paths come from the user's parameter sets and may contain any character.
# `cli_vec()` lifts cli's limit of 20 values, so a long list is still named in full.
messages$quantityPathsNotFound <- function(simulationName, missingPaths) {
  cliBullets(
    "The model of simulation {.val {simulationName}} has no parameter or \\
    molecule at {cli::qty(missingPaths)}{?this path/these paths}: \\
    {.val {cli::cli_vec(missingPaths, list('vec-trunc' = Inf))}}.",
    "i" = "Pass {.code stopIfParameterNotFound = FALSE} to skip \\
    {cli::qty(missingPaths)}{?it/them}."
  )
}

# Raised at the end of a `stopIfFails = FALSE` run, listing every scenario that
# produced no results. The per-scenario warnings scroll away in a batch of
# eighty, and the returned list gives every scenario an entry whatever happened
# to it, so this is what tells the caller which ones to leave out.
messages$scenariosSkipped <- function(scenarioNames) {
  cliBullets(
    "!" = "{length(scenarioNames)} of the scenarios produced no results: \\
    {.val {scenarioNames}}.",
    "i" = "Their entries carry {.code results = NULL}; select the ones that ran \\
    with {.code Filter(\\(x) !is.null(x$results), results)}."
  )
}

# The caller attaches the underlying error as the warning's `parent`, as for
# `scenarioBuildFailed()`.
messages$savingScenarioResult <- function(scenarioName) {
  cliBullets(
    "x" = "Failed to save results for scenario {.val {scenarioName}}."
  )
}

# `{.val}` escapes a backslash the way R prints a string, so it gets the
# one-character string, not a literal backslash in the template.
messages$scenarioResultNameCollision <- function(colliding) {
  separators <- c("/", "\\")
  cliBullets(
    "x" = "Scenario names collide once {.val {separators}} are replaced with {.val _} for file names:",
    "*" = "{.val {colliding}}",
    "i" = "Rename the scenarios so their file-safe names differ before saving."
  )
}

messages$scenarioResultsFolderNotFound <- function(resultsFolder) {
  cliBullets(
    "x" = "Cannot load scenario results: the folder {.path {resultsFolder}} \\
    does not exist.",
    "i" = "Pass the folder that {.fn saveScenarioResults} returned."
  )
}

messages$scenarioResultFilesNotFound <- function(
  scenarioName,
  missingFiles,
  resultsFolder
) {
  cliBullets(
    "x" = "Cannot load results for scenario {.val {scenarioName}}: \\
    {.file {missingFiles}} {?is/are} not in the results folder.",
    "i" = "Looked in {.path {resultsFolder}}.",
    "i" = "Check the scenario name and the folder. {.fn saveScenarioResults} \\
    writes the {.file .pkml} file only when {.arg saveSimulationsToPKML} is \\
    {.code TRUE}."
  )
}
# sensitivity-calculation####
messages$noPKDataToWrite <- function(saOutputFilePath) {
  ospsuite.utils::cliFormat(
    "{.arg saOutputFilePath} ({.path {saOutputFilePath}}) is specified, but there is no PK parameters data to write to spreadsheets."
  )
}

# sensitivity analysis plotting
messages$noParameterFactor <- function(data, parameterFactor) {
  ospsuite.utils::cliFormat(
    "{.arg parameterFactor} values of {parameterFactor} and {1 / parameterFactor} are not included in the sensitivity analysis results. Current values: {.val {sort(unique(data$ParameterFactor))}}. Please rerun the sensitivity analysis with the required values."
  )
}

# quantities ####
messages$cannotGetMoleculeFromQuantity <- function(
  quantityPath,
  optionalMessage = ""
) {
  ospsuite.utils::cliFormat(
    "Could not retrieve molecule name for the quantity with the path {.file {quantityPath}}. {optionalMessage}"
  )
}

# data sets
messages$combineInvalidDataSetName <- function(dataSetNames) {
  ospsuite.utils::cliFormat(
    "The following data sets are not present in {.var observedData}:
    {.val {cli::cli_vec(dataSetNames, list('vec-trunc' = Inf))}}. Data can not be added to {.var DataCombined} object."
  )
}

# Plots.xlsx####
messages$logScaleWithZeroLimit <- function(
  plotID,
  axisLimitsField,
  axis
) {
  ospsuite.utils::cliFormat(
    "Column {.field {axisLimitsField}} in plot {.val {plotID}} contains zero, but the {.val {axis}}-axis scale is set to {.val log}.
    Logarithmic scale cannot display zero values. This may result in empty or unexpected plots."
  )
}

# The plot-field entries below also feed `validationResult` messages, which
# are not passed through `cli` again, so they are built without a trailing `\\`
# line continuation.
messages$unknownPlotFields <- function(plotId, fields) {
  ospsuite.utils::cliFormat(paste(
    "Plot {.val {plotId}} has unknown field{?s} {.field {fields}}.",
    "See {.code vignette(\"reference-definition-fields\")} for the plot fields."
  ))
}

messages$invalidPlotFieldValue <- function(plotId, field, value, rule) {
  ospsuite.utils::cliFormat(paste(
    "Plot {.val {plotId}} has {.field {field}} {.val {value}}.",
    "Expected: {rule}."
  ))
}

messages$invalidPlotAxisScale <- function(plotId, field, value, allowedValues) {
  ospsuite.utils::cliFormat(paste(
    "Plot {.val {plotId}} has {.field {field}} {.val {value}}.",
    "Allowed values: {.val {allowedValues}}.",
    if (identical(value, "lin")) "Use {.val linear} instead of {.val lin}."
  ))
}

messages$conflictingPlotAxisScales <- function(plotId, xAxisScale, yAxisScale) {
  ospsuite.utils::cliFormat(paste(
    "Plot {.val {plotId}} is an {.val observedVsSimulated} plot with",
    "{.field xAxisScale} {.val {xAxisScale}} and {.field yAxisScale}",
    "{.val {yAxisScale}}. Both axes of this plot type use one scale:",
    "set both fields to the same value, or set only one of them."
  ))
}

messages$invalidLloqDirection <- function(
  plotId,
  plotType,
  direction,
  allowedDirections
) {
  ospsuite.utils::cliFormat(paste(
    "Plot {.val {plotId}} has {.field lloqDirection} {.val {direction}},",
    "which a plot of type {.val {plotType}} cannot draw.",
    "Allowed: {.val {allowedDirections}}."
  ))
}

messages$conflictingLloqSettings <- function(plotId, direction, onBothAxes) {
  ospsuite.utils::cliFormat(paste(
    "Plot {.val {plotId}} has {.field lloqDirection} {.val {direction}} and",
    "{.field lloqOnBothAxes} {.val {onBothAxes}}, which disagree.",
    "{.val both} draws the LLOQ on both axes, {.val vertical} only on the",
    "observed axis: set one of the two fields."
  ))
}

messages$tickLabelsWithoutTicks <- function(
  plotId,
  labelsField,
  ticksField,
  count
) {
  ospsuite.utils::cliFormat(paste(
    "Plot {.val {plotId}} has {count} tick label{?s} in {.field {labelsField}}",
    "but not the same number of ticks in {.field {ticksField}}.",
    "Label texts need one tick each."
  ))
}

messages$invalidDataCombinedName <- function(dataCombinedNames) {
  cliBullets(
    "The requested plots draw from DataCombined {.val {cli::cli_vec(dataCombinedNames, list('vec-trunc' = Inf))}}, but {?it is/they are} not in {.arg dataCombinedList}. Include every DataCombined these plots use, or leave {.arg dataCombinedList} as {.code NULL} to build them from the project."
  )
}

messages$dataCombinedNamesNotFound <- function(dataCombinedNames) {
  ospsuite.utils::cliFormat(
    "The following DataCombined ids are not defined in the project:
    {.val {cli::cli_vec(dataCombinedNames, list('vec-trunc' = Inf))}}"
  )
}

messages$ambiguousOutputPathRef <- function(path, ids) {
  ospsuite.utils::cliFormat(
    "The output path reference {.val {path}} matches several output path ids:
    {.val {cli::cli_vec(ids, list('vec-trunc' = Inf))}}.
    Rename one of them, or write the model path in the entry instead."
  )
}

messages$dataCombinedEntryMissingField <- function(
  dataCombinedName,
  dataType,
  field
) {
  ospsuite.utils::cliFormat(
    "The DataCombined {.val {dataCombinedName}} has an entry in {.arg {dataType}}
    without {.field {field}}. Give every entry in {.arg {dataType}} a
    {.field {field}}."
  )
}

messages$duplicateDataCombinedLabels <- function(dataCombinedName, labels) {
  ospsuite.utils::cliFormat(
    "The DataCombined {.val {dataCombinedName}} has several curves with the label
    {.val {labels}}. Curve labels must be unique within one
    DataCombined; give each curve its own {.field label}."
  )
}

# `outputPathId` is the value the entry wrote when it named its output by id,
# and `NULL` when it wrote a model path; in the latter case the message reads
# exactly as it does for a hand-written model path.
messages$wrongOutputPath <- function(
  dataCombinedName,
  scenarioName,
  path,
  outputPathId = NULL
) {
  named <- if (is.null(outputPathId)) {
    ospsuite.utils::cliFormat("Output path {.path {path}}")
  } else {
    ospsuite.utils::cliFormat(
      "Output path {.val {outputPathId}} ({.path {path}})"
    )
  }
  ospsuite.utils::cliFormat(
    "{named} is defined in the DataCombined {.val {dataCombinedName}}
    for scenario {.cls {scenarioName}} but has not been simulated.
    Please check that the output path is specified for this scenario."
  )
}

messages$scenarioRunFailed <- function(
  dataCombinedName,
  scenarioName,
  path
) {
  ospsuite.utils::cliFormat(
    "The DataCombined {.val {dataCombinedName}} references the output path
    {.path {path}} of scenario {.cls {scenarioName}}, but that scenario produced no results.
    Re-run the scenario and check that it completed successfully."
  )
}

messages$scenarioNotInResults <- function(
  dataCombinedName,
  scenarioName
) {
  ospsuite.utils::cliFormat(
    "The DataCombined {.val {dataCombinedName}} references scenario
    {.cls {scenarioName}}, but that scenario is not present in {.arg scenarioResults}.
    Check the scenario name and that it was included in the {.fn runScenarios} call."
  )
}

messages$plotGridNamesNotFound <- function(plotGridNames) {
  ospsuite.utils::cliFormat(
    "The following plot grids are not defined in the project:
    {.val {cli::cli_vec(plotGridNames, list('vec-trunc' = Inf))}}"
  )
}

# One bullet per requested plot grid that names plots the project does not
# define, then one per plot that draws from DataCombined it does not define,
# worded like the `plots` validator lines. `undefinedPlots` and
# `undefinedDataCombined` are named lists: grid or plot id -> the ids it names
# that are not defined. Raised by `createDataCombined()` as an error that ends
# with what to correct, or as a warning with `skipped = TRUE`
# (`stopIfNotFound = FALSE`). The ids are interpolated by index, so a brace in
# an id is printed as it is.
messages$plotReferencesNotFound <- function(
  undefinedPlots,
  undefinedDataCombined,
  skipped = FALSE
) {
  gridIds <- names(undefinedPlots)
  plotIds <- names(undefinedDataCombined)
  gridBullets <- vapply(
    seq_along(gridIds),
    function(i) {
      sprintf(
        "Plot grid {.val {gridIds[[%d]]}} names %s the project does not define: {.val {cli::cli_vec(undefinedPlots[[%d]], list('vec-trunc' = Inf))}}.",
        i,
        if (length(undefinedPlots[[i]]) == 1L) "a plot" else "plots",
        i
      )
    },
    character(1)
  )
  plotBullets <- vapply(
    seq_along(plotIds),
    function(i) {
      sprintf(
        "Plot {.val {plotIds[[%d]]}} draws from %s the project does not define: {.val {cli::cli_vec(undefinedDataCombined[[%d]], list('vec-trunc' = Inf))}}.",
        i,
        if (length(undefinedDataCombined[[i]]) == 1L) {
          "a DataCombined"
        } else {
          "DataCombined"
        },
        i
      )
    },
    character(1)
  )
  bullets <- c(gridBullets, plotBullets)
  names(bullets) <- rep("x", length(bullets))
  if (skipped) {
    return(cliBullets(c(
      "!" = "Skipping references the project does not define.",
      bullets
    )))
  }
  gridFix <- paste(
    if (length(gridIds) == 1L) "the grid's" else "the grids'",
    "{.field plots}"
  )
  plotFix <- paste(
    if (length(plotIds) == 1L) "the plot's" else "the plots'",
    "{.field dataCombined}"
  )
  hint <- if (length(plotIds) == 0L) {
    paste0(
      "Correct ",
      gridFix,
      ", or add the missing plots with {.fn addPlot}."
    )
  } else if (length(gridIds) == 0L) {
    paste0(
      "Correct ",
      plotFix,
      ", or add the missing DataCombined with {.fn addDataCombined}."
    )
  } else {
    paste0(
      "Correct ",
      gridFix,
      " and ",
      plotFix,
      ", or add the missing definitions."
    )
  }
  cliBullets(c(bullets, "i" = hint))
}

messages$plotIdsNotFound <- function(plotIds) {
  ospsuite.utils::cliFormat(
    "The following plots are not defined in the project:
    {.val {cli::cli_vec(plotIds, list('vec-trunc' = Inf))}}"
  )
}

messages$invalidDataSetName <- function(dataSetNames) {
  ospsuite.utils::cliFormat(
    "The following data sets are not present in {.var observedData}: {.val {cli::cli_vec(dataSetNames, list('vec-trunc' = Inf))}}"
  )
}

messages$invalidConfigurationPropertyFromExcel <- function(
  propertyName,
  configurationType
) {
  ospsuite.utils::cliFormat(
    "Trying to apply property {.arg {propertyName}} that is not supported by 
    the configuration {.var {configurationType}}! Check column names in the 
    excel file defining plot configurations."
  )
}

messages$invalidSimulationResultNames <- function(
  simulationResultNames,
  parameterPaths
) {
  ospsuite.utils::cliFormat(
    "The names of the simulationResults and parameterPaths must be the same.
    SimulationResults names:
    {.val {cli::cli_vec(simulationResultNames, list('vec-trunc' = Inf))}},
    ParameterPaths names:
    {.val {cli::cli_vec(parameterPaths, list('vec-trunc' = Inf))}}"
  )
}

# Sensitivity calculation####
messages$nonStandardPKParametersNotCalculated <- function(pkParameterNames) {
  cliBullets(
    "i" = "The following PK parameters are specified but were not calculated:",
    "*" = "{.val {pkParameterNames}}"
  )
}

messages$sensitivityAnalysisSimulationFailure <- function(
  parameterPath,
  parameterFactor
) {
  ospsuite.utils::cliFormat(
    "Simulation for {.var {parameterPath}} with variation factor {.val {parameterFactor}} failed!
    The results will not be included in the sensitivity calculation."
  )
}

messages$absoluteVariationZeroInitialValue <- function(parameterPaths) {
  ospsuite.utils::cliFormat(
    "{.code variationType = \"absolute\"} requires a non-zero initial value for every parameter, but the following parameter(s) have an initial value of 0: {.val {cli::cli_vec(parameterPaths, list('vec-trunc' = Inf))}}. Use {.code variationType = \"relative\"} or provide parameters with non-zero initial values."
  )
}

messages$sensitivityAllRunsFailed <- function(parameterPath) {
  ospsuite.utils::cliFormat(
    "All simulation runs failed for {.var {parameterPath}}.
    No PK parameters could be calculated for this parameter and it will not be included in the sensitivity calculation."
  )
}

messages$invalidCustomFunctionParameters <- function(providedParams) {
  ospsuite.utils::cliFormat(
    "The user-defined function must have either {.var x}, {.var y}, or both {.var x} and {.var y} as parameters.
    Provided parameters are: {.val {providedParams}}"
  )
}

messages$notNamedList <- function(objectName, optionalMessage = "") {
  ospsuite.utils::cliFormat(
    "Argument {.arg {objectName}} is not a named list! {optionalMessage}"
  )
}

messages$invalidVariationRangeLength <- function() {
  ospsuite.utils::cliFormat(
    "{.var variationRange} must be either a vector or a list equal to the length of {.var parameterPaths}."
  )
}

messages$sensitivityCalculationNotFound <- function(path) {
  ospsuite.utils::cliFormat(
    "Sensitivity calculation not found at path {.file {path}}."
  )
}

messages$noRetainedSimulationResults <- function() {
  ospsuite.utils::cliFormat(
    "The sensitivity calculation contains no simulation results to save.",
    "All simulation runs appear to have failed."
  )
}

messages$outputDirExists <- function(outputDir) {
  ospsuite.utils::cliFormat(
    "Directory {.file {outputDir}} already exists.",
    "Set {.code overwrite = TRUE} to replace it."
  )
}

messages$failedToLoadSimulation <- function(path, message) {
  ospsuite.utils::cliFormat(
    "Failed to load simulation from saved path {.file {path}}.",
    "Please provide the {.cls Simulation} object explicitly.",
    paste0("Error: ", message)
  )
}

messages$corruptSensitivityCalculation <- function(path) {
  ospsuite.utils::cliFormat(
    "Failed to load sensitivity calculation from {.file {path}}.",
    "The saved files appear to be incomplete or corrupted."
  )
}

messages$promptDeleteOutputDir <- function(outputDir) {
  ospsuite.utils::cliFormat(
    "Directory {.file {outputDir}} already exists. Do you want to delete it?"
  )
}

messages$sensitivityPKParameterNotCalculated <- function(
  parameterPath,
  pkParameter
) {
  ospsuite.utils::cliFormat(
    "SensitivityPKParameter could not be calculated for",
    "ParameterPath {.envvar {parameterPath}} and PKParameter {.envvar {pkParameter}}.",
    "Possible reason: baseline simulation failure (ParameterFactor = 1.0)."
  )
}

messages$excelNoDataRows <- function() {
  cliBullets(
    "x" = "The specified excel sheet does not contain any rows with data.",
    "*" = "Please check the excel sheet name and content and try again."
  )
}

messages$excelUncompleteRows <- function() {
  cliBullets(
    "x" = "The specified excel sheet contains uncomplete row(s)",
    "i" = "Using only complete rows to define population parameters"
  )
}

messages$excelNoCompleteRows <- function() {
  cliBullets(
    "x" = "The specified excel sheet does not contain any complete row",
    "*" = "Please fill all the columns and try again."
  )
}


messages$excelNotInSync <- function(message = "") {
  ospsuite.utils::cliFormat(
    "The Excel configuration files do not match the project. {message}"
  )
}

messages$excelInSync <- function() {
  ospsuite.utils::cliFormat(
    "The Excel configuration files match the project."
  )
}

messages$abortedByUser <- function() {
  ospsuite.utils::cliFormat(
    "Aborted by user."
  )
}

messages$cannotPromptNonInteractive <- function() {
  ospsuite.utils::cliFormat(
    "The destination folder already contains an esqlabsR project. R is not \\
    running interactively, so esqlabsR cannot ask for confirmation; pass \\
    {.code overwrite = TRUE} to overwrite it."
  )
}

messages$failedToCopyTemplate <- function(paths) {
  ospsuite.utils::cliFormat(
    "Failed to copy {length(paths)} template file{?s} to the destination: \\
    {.file {paths}}."
  )
}

messages$PIDatasetNotFound <- function(datasetName, availableDatasets) {
  cliBullets(
    "x" = "Dataset {.val {datasetName}} not found",
    "i" = "Available datasets: {.val {cli::cli_vec(availableDatasets, list('vec-trunc' = Inf))}}"
  )
}

messages$PIInvalidBounds <- function(paramPath, min, start, max) {
  ospsuite.utils::cliFormat(
    "Parameter {.val {paramPath}} has invalid bounds: Min={.val {min}}, Start={.val {start}}, Max={.val {max}}.
    Expected: Min <= Start <= Max"
  )
}

messages$PIRequiredField <- function(field, recordType, recordId) {
  ospsuite.utils::cliFormat(
    "Required field {.val {field}} is missing or empty on {recordType} {.val {recordId}}."
  )
}

messages$PIMustBeList <- function(field, taskId) {
  ospsuite.utils::cliFormat(
    "Field {.val {field}} on PITask {.val {taskId}} must be a list."
  )
}

messages$PIEmptyList <- function(field, taskId) {
  ospsuite.utils::cliFormat(
    "Field {.val {field}} on PITask {.val {taskId}} must contain at least one entry."
  )
}

messages$PIScenariosEmpty <- function(recordType, recordId) {
  ospsuite.utils::cliFormat(
    "Field {.code scenarios} on {recordType} {.val {recordId}} must be a non-empty character vector."
  )
}

# A PITask's `scenarios`, unlike a PIParameter's or a PIOutputMapping's, may be
# empty: it is a reference list, and an empty reference list means "there are
# none", so the message describes the shape rather than demanding a value.
messages$PITaskScenariosInvalid <- function(recordId) {
  ospsuite.utils::cliFormat(
    "Field {.code scenarios} on PITask {.val {recordId}} must be a character \\
    vector of scenario ids with no NA or empty entries, or empty for none."
  )
}

messages$PIInvalidNumericField <- function(field, recordId, value) {
  ospsuite.utils::cliFormat(
    "Field {.code {field}} on PIOutputMapping {.val {recordId}} is invalid: \\
    {.val {value}}. Expected a finite numeric value."
  )
}

messages$PIInvalidScaling <- function(recordId, value) {
  ospsuite.utils::cliFormat(
    "Field {.code scaling} on PIOutputMapping {.val {recordId}} is invalid: \\
    {.val {value}}. Expected a non-empty string."
  )
}

messages$PIWrongElementType <- function(
  field,
  index,
  taskId,
  expectedClass
) {
  ospsuite.utils::cliFormat(
    "Element {field}[[{index}]] on PITask {.val {taskId}} must be a {expectedClass}."
  )
}

messages$outputPathRefNotFound <- function(value, outputPathIds) {
  hint <- .suggestSuffix(value, outputPathIds)
  cliBullets(
    "x" = "outputPath {.val {value}} is neither a defined output-path id nor \\
    the model path of one.",
    "i" = "Pass an output-path id (a key in \\
    {.code project$definitions$outputPaths}) or the literal model path of a \\
    defined output path; define new ones with {.fn addOutputPath}.{hint}"
  )
}

messages$PIOutputQuantityNotFound <- function(path, simulationName) {
  ospsuite.utils::cliFormat(
    "Output quantity {.path {path}} not found in simulation {.val {simulationName}}.
    Check that the output path exists in the simulation."
  )
}

messages$PIParameterNotFound <- function(path, simulationName) {
  ospsuite.utils::cliFormat(
    "Parameter {.path {path}} not found in simulation {.val {simulationName}}.
    Check that the parameter path is correct and exists in the simulation."
  )
}

# Warned when a PI parameter declares a display unit that belongs to another
# dimension. Not an abort: a legacy 5.x sheet's `Units` cell was never applied by
# the version that wrote it, so such a cell is normal in a workbook that ran, and
# the identification is still well defined without it.
messages$PIParameterUnitNotApplied <- function(id, unit, dimension) {
  cliBullets(
    "!" = "The unit {.val {unit}} of PI parameter {.val {id}} is not applied: it is not a unit of the parameter's dimension {.val {dimension}}.",
    "i" = "Its {.field minValue}, {.field maxValue} and {.field startValue} are read in the parameter's own unit instead.",
    "i" = "A legacy 5.x {.field PIParameters} sheet carries a {.field Units} column that esqlabsR 5.x never applied, which is where such a unit usually comes from; set the field with {.fn PIParameter} to fit in a different unit."
  )
}

messages$PIScenarioNotFound <- function(scenarioName, availableScenarios) {
  cliBullets(
    "x" = "Scenario {.val {scenarioName}} referenced in PI task configuration not found",
    "i" = "Available scenarios: {.val {cli::cli_vec(availableScenarios, list('vec-trunc' = Inf))}}"
  )
}

# Warned by a `remove*()` function for the ids it does not find; those ids are
# skipped. `definition` is the singular label of what is removed (e.g. "output
# path"). By default the ids name definitions of the project. For what lives
# inside one definition, `container` and `containerId` name it:
# `removePIParameter()` / `removePIOutputMapping()` pass "PI task" and the task
# id, `removeParameterEntry()` / `removeInitialConditionEntry()` the set's label
# and id. `key` is what identifies the removed item, "id" or, for the entries of
# a set, "path".
messages$removedIdsNotFound <- function(
  definition,
  ids,
  container = NULL,
  containerId = NULL,
  key = "id"
) {
  thisKey <- if (length(ids) == 1L) {
    paste("this", key)
  } else {
    paste0("these ", key, "s")
  }
  where <- if (is.null(container)) {
    "the project"
  } else {
    "{container} {.val {containerId}}"
  }
  # `cliBullets()`: an id or a path may hold `{` or `}`.
  cliBullets(
    paste0(
      "Skipped {.val {ids}}: no {definition} with {thisKey} in ",
      where,
      "."
    )
  )
}

# Shared by every remove*() whose definition a PI task references by its id
# (`removeOutputPath()`), so the wording cannot drift. `removeObservedDataSource()`
# has its own entry, `observedDataRemovedUsedByPITasks`, because a PI task
# references a DataSet of the source, not the source itself.
messages$removedStillReferencedByPITasks <- function(kind, id, taskIds) {
  cliBullets(
    "Removed {kind} {.val {id}} is still referenced by {length(taskIds)} \\
    parameter identification task{?s}:",
    "*" = "{cli::cli_vec(taskIds, list('vec-trunc' = Inf))}",
    "i" = "Update the output mappings of \\
    {cli::qty(length(taskIds))}{?this/these} task{?s}."
  )
}

# Shared by every remove*() whose definition a scenario can reference
# (`removeIndividual()`, `removePopulation()`, `removeApplication()`,
# `removeOutputPath()`, `removeInitialConditions()`).
messages$removedStillReferencedByScenarios <- function(kind, id, scenarioIds) {
  cliBullets(
    "Removed {kind} {.val {id}} is still referenced by \\
    {length(scenarioIds)} scenario{?s}:",
    "*" = "{scenarioIds}",
    "i" = "Update {cli::qty(length(scenarioIds))}{?this/these} scenario{?s}."
  )
}

# Raised by `add*ParameterSet()` when the id is already a set of another
# parameter-set section; `label` names that section's kind ("general parameter
# set", "individual parameter set", "application parameter set"). All sections
# share one set of ids, so the set cannot be replaced from here, `overwrite` or
# not. Built with `cliBullets()`, since an id may hold `{` or `}`.
messages$parameterSetExistsInOtherSection <- function(id, label) {
  article <- if (grepl("^[aeiou]", label)) "an" else "a"
  cliBullets(
    "Parameter set {.val {id}} already exists as {article} {label}.",
    "i" = "Choose another id."
  )
}

# Raised by the project load when one set id is found in two parameter-set
# sections. `folders` names the folders of the two sections, e.g.
# "parameter-sets" and "application-parameter-sets".
messages$parameterSetIdInTwoFolders <- function(id, folders) {
  cliBullets(
    "Parameter set {.val {id}} is defined in two folders: {.val {folders}}.",
    "i" = "All parameter sets share one list of ids, so each id can be used \\
    only once.",
    "i" = "Delete one of the two files, or give one set a new id: change its \\
    file name and the {.field id} in the file.",
    "i" = "After changing an id, also change it wherever that set is used."
  )
}

# `holders` are already labeled by kind (`scenario 'a'`, `individual 'b'`),
# since a parameter set can be referenced by scenarios, individuals and
# applications alike.
messages$parameterSetRemovedStillReferenced <- function(id, holders) {
  cliBullets(
    "Removed parameterSet {.val {id}} is still referenced by \\
    {length(holders)} definition{?s}:",
    "*" = "{holders}",
    "i" = "Update {cli::qty(length(holders))}{?this/these} definition{?s}."
  )
}

messages$scenarioRemovedUsedByDataCombined <- function(id, dataCombinedIds) {
  cliBullets(
    "Removed scenario {.val {id}} is still referenced by \\
    {length(dataCombinedIds)} dataCombined definition{?s}:",
    "*" = "{dataCombinedIds}",
    "i" = "Update or remove {cli::qty(length(dataCombinedIds))}{?this/these} \\
    dataCombined definition{?s}."
  )
}

# The leading `cli::qty()` gives the first `{?s}` its quantity: the line holds
# two (the plots and the grid count), so cli cannot infer it.
messages$plotRemovedStillListedInPlotGrids <- function(plotIds, gridIds) {
  cliBullets(
    "Removed {cli::qty(length(plotIds))}plot{?s} {.val {plotIds}} \\
    {?is/are} still listed in {length(gridIds)} plot grid{?s}:",
    "*" = "{cli::cli_vec(gridIds, list('vec-trunc' = Inf))}",
    "i" = "Update or remove {cli::qty(length(gridIds))}{?this/these} \\
    plot grid{?s}."
  )
}

messages$buildingPITask <- function(piTaskName) {
  ospsuite.utils::cliFormat("Building PI task: {.val {piTaskName}}")
}

messages$runningPITask <- function(piTaskName) {
  ospsuite.utils::cliFormat("Running PI task: {.val {piTaskName}}")
}

# Observed data (Chapter 5) ####
messages$observedDataInvalidEntryType <- function(badType, validTypes) {
  cliBullets(
    "x" = "Invalid {.field type} {.val {badType}} in an observed-data source.",
    "i" = "Must be one of: {.or {.val {validTypes}}}."
  )
}

# Every missing field at once: the required set for each type is fixed, so
# reporting one field per call made an under-specified entry take as many calls
# to fix as it had gaps.
messages$observedDataMissingFields <- function(entryIndex, type, fields) {
  ospsuite.utils::cliFormat(
    "Observed-data source {entryIndex} (type {.val {type}}) is missing \\
    {cli::qty(length(fields))}required field{?s} {.field {fields}}."
  )
}

messages$observedDataFileNotFound <- function(filePath) {
  ospsuite.utils::cliFormat(
    "Observed-data source file not found: {.path {filePath}}."
  )
}

# A DataCombined or a PI output mapping references a DataSet by its name, not
# the source's id, so both warnings name the DataSets of the removed source
# that are still in use. The explicit `qty()` before `{?is/are}` is needed
# because the `{.val {id}}` substitution before it resets the quantity to 1.
messages$observedDataRemovedUsedByDataCombined <- function(
  id,
  dataSetNames,
  dataCombinedIds
) {
  cliBullets(
    "{cli::qty(length(dataSetNames))}DataSet{?s} \\
    {.val {cli::cli_vec(dataSetNames, list('vec-trunc' = Inf))}} of removed \\
    observed-data source {.val {id}} {cli::qty(length(dataSetNames))}{?is/are} still \\
    referenced by {length(dataCombinedIds)} dataCombined entr{?y/ies}:",
    "*" = "{cli::cli_vec(dataCombinedIds, list('vec-trunc' = Inf))}",
    "i" = "Update or remove \\
    {cli::qty(length(dataCombinedIds))}{?this/these} dataCombined entr{?y/ies}."
  )
}

messages$observedDataRemovedUsedByPITasks <- function(
  id,
  dataSetNames,
  taskIds
) {
  cliBullets(
    "{cli::qty(length(dataSetNames))}DataSet{?s} \\
    {.val {cli::cli_vec(dataSetNames, list('vec-trunc' = Inf))}} of removed \\
    observed-data source {.val {id}} {cli::qty(length(dataSetNames))}{?is/are} still \\
    referenced by {length(taskIds)} parameter identification task{?s}:",
    "*" = "{cli::cli_vec(taskIds, list('vec-trunc' = Inf))}",
    "i" = "Update the output mappings of \\
    {cli::qty(length(taskIds))}{?this/these} task{?s}."
  )
}

# A removed source whose data sets could not be learned is removed without the
# reference check, so the message says where each kind of use shows up later.
messages$observedDataRemovedNotChecked <- function(id) {
  cliBullets(
    "!" = "Could not read the data of removed observed-data source {.val {id}}, so it \\
    was not checked whether a dataCombined entry or a parameter \\
    identification task still uses it.",
    "i" = "{.fn validateProject} reports a dataCombined entry or a parameter \\
    identification task that uses a DataSet no longer in the project."
  )
}

messages$observedDataExcelAllSheetsNotLoaded <- function(id, file) {
  cliBullets(
    "Could not load observed-data source {.val {id}} from {.file {file}}.",
    "i" = "The source lists no {.field sheets}, so every sheet of the workbook is imported, and each sheet must fit the importer configuration.",
    "i" = "If a sheet does not fit, such as a sheet of notes, list only the sheets to import in the source's {.field sheets} field."
  )
}

messages$observedDataEntryNotDataSetOrList <- function() {
  ospsuite.utils::cliFormat(
    "An observed-data source must be a {.cls DataSet} or a configuration list"
  )
}

messages$observedDataIdPassedAsEntry <- function() {
  cliBullets(
    "{.arg entry} must be a {.cls DataSet} or a list, not a string.",
    "i" = "The source comes before the id. Pass the id by name: {.code addObservedDataSource(project, entry, id = ...)}."
  )
}

messages$observedDataEntryMissingType <- function() {
  ospsuite.utils::cliFormat(
    "An observed-data source must include a {.field type} field"
  )
}

messages$observedDataDataFolderNotDeclared <- function(file) {
  ospsuite.utils::cliFormat(
    "{.field dataFolder} is not declared in {.code filePaths}; cannot resolve {.path {file}}."
  )
}

# Raised by `addObservedDataSource()`, `addPopulationObject()` and
# `saveProject()`, and by `exportProjectToExcel()` for a population, when the
# project names no folder to write the unsaved data to. `kind` names the
# definition ("observed-data source", "population") and decides the file type
# and the folder.
messages$unsavedDataNoFolder <- function(kind, ids) {
  isPopulation <- identical(kind, "population")
  fileType <- if (isPopulation) "CSV" else "PKML"
  folder <- if (isPopulation) "populations" else "data"
  example <- if (isPopulation) "Populations" else "Data"
  cliBullets(
    "x" = "Cannot write {kind}{cli::qty(ids)}{?s} {.val {ids}} to {?a /}{fileType} {cli::qty(ids)}file{?s}: the project names no {folder} folder.",
    "i" = "Set the folder with {.code project$paths${folder}Folder <- \"{example}\"}, then try again."
  )
}

# Raised when the temporary file of an unsaved observed-data source or
# population was deleted. `kind` names the definition ("observed-data source",
# "population") and decides the class and the function the hint names.
messages$unsavedDataStagedCopyMissing <- function(kind, id) {
  isPopulation <- identical(kind, "population")
  objectClass <- if (isPopulation) "Population" else "DataSet"
  addFunction <- if (isPopulation) {
    "addPopulationObject"
  } else {
    "addObservedDataSource"
  }
  cliBullets(
    "x" = "The unsaved data of {kind} {.val {id}} is gone.",
    "i" = "The project kept it in a temporary file, which was deleted. Add the {.cls {objectClass}} again with {.fn {addFunction}} and {.code overwrite = TRUE}, then save the project."
  )
}

# Raised by `saveProject()` when the data file of an unsaved observed-data
# source or population cannot be written, and by `exportProjectToExcel()` for a
# population. `kind` names the definition ("observed-data source",
# "population").
messages$unsavedDataWriteFailed <- function(kind, id, file) {
  cliBullets(
    "x" = "Cannot write the data of {kind} {.val {id}} to {.file {file}}.",
    "i" = "Check that the folder can be written to, then try again. The data stays in the project until a save succeeds."
  )
}

messages$observedDataSetNameExists <- function(name) {
  cliBullets(
    "x" = "Another observed-data source already provides a data set named {.val {name}}.",
    "i" = "Each data set needs a unique name. Rename the {.cls DataSet}, or remove the other source with {.fn removeObservedDataSource}."
  )
}

messages$observedDataNotReplaceableByDataSet <- function(id) {
  cliBullets(
    "x" = "The observed-data source {.val {id}} reads its data from a file that saving a {.cls DataSet} would not replace, so a {.cls DataSet} cannot replace it.",
    "i" = "A {.cls DataSet} can replace only a source that a {.cls DataSet} was added to.",
    "i" = "Remove it first with {.fn removeObservedDataSource}, or add the {.cls DataSet} under another {.arg id}."
  )
}

messages$observedDataNoIdSource <- function() {
  cliBullets(
    "x" = "Cannot take an id from this observed-data source.",
    "i" = "Give it an {.arg id}, or a {.field file} or {.cls DataSet} name to take the id from."
  )
}

messages$observedDataDuplicateIds <- function(ids) {
  cliBullets(
    "x" = "More than one observed-data source in the project file has the {cli::qty(ids)}id{?s} {.val {ids}}.",
    "i" = "Each source needs its own {.field id}. Change the {.field id} of all but one of them."
  )
}

messages$observedDataPersistFileCollision <- function(files) {
  cliBullets(
    "x" = "Saving a {.cls DataSet} added in this session would overwrite the data file of another source: {.file {files}}.",
    "i" = "The {.cls DataSet} would be written to {.file <id>.pkml} in the data folder, a file another source already reads.",
    "i" = "Remove the {.cls DataSet}'s source with {.fn removeObservedDataSource} and add it again under another {.arg id}."
  )
}

messages$observedDataEntryFileCollision <- function(file, sourceIds) {
  cliBullets(
    "x" = "Saving the project writes the {.cls DataSet} of {cli::qty(sourceIds)}source{?s} {.val {sourceIds}} to {.file {file}}, the file this entry reads.",
    "i" = "Use another file, or remove {cli::qty(sourceIds)}{?that source/those sources} with {.fn removeObservedDataSource}."
  )
}

messages$observedDataAddFileCollision <- function(file, sourceIds) {
  cliBullets(
    "x" = "The {.cls DataSet} would be saved to {.file {file}}, the data file of {cli::qty(sourceIds)}source{?s} {.val {sourceIds}}.",
    "i" = "Pass another {.arg id}. Removing {cli::qty(sourceIds)}{?that source/those sources} with {.fn removeObservedDataSource} leaves {.file {file}} in the data folder, so it must also be moved or deleted before a {.cls DataSet} can be saved there."
  )
}

# Why a file on disk stops a `DataSet` from being saved to `savedFile`, as a
# template that interpolates `files` (the names on disk, which may differ from
# `savedFile` only in case) and `savedFile`. `readByReplaced`: the source the
# `DataSet` replaces reads `savedFile`, so each file differs from it in case.
#
# @keywords internal
# @noRd
.observedDataFileExistsProblem <- function(files, savedFile, readByReplaced) {
  if (readByReplaced) {
    return(
      "The data folder holds {.file {files}}, whose name differs only in case from {.file {savedFile}}, the file the source reads. Windows and macOS treat such names as one file, so saving the {.cls DataSet} there would overwrite {cli::qty(files)}{?it/them}."
    )
  }
  if (identical(files, savedFile)) {
    return(
      "The data folder already holds {.file {files}}, which no observed-data source of the project reads. Saving the {.cls DataSet} would overwrite it."
    )
  }
  if (savedFile %in% files) {
    return(
      "The data folder already holds {.file {files}}, which no observed-data source of the project reads. Saving the {.cls DataSet} would overwrite {.file {savedFile}}."
    )
  }
  "The data folder already holds {.file {files}}, which no observed-data source of the project reads. Saving the {.cls DataSet} to {.file {savedFile}} would overwrite {cli::qty(files)}{?it/them} on Windows and macOS, which do not tell file names apart by case."
}

# What to do about the files of `.observedDataFileExistsProblem()`, as templates
# that interpolate `files`, so the add and the save give the same advice in the
# same order. `unreadFile`: some file is read by no source; `newId` says how the
# user gives the `DataSet` another id from where they are. `caseOfOwnFile`: some
# file differs only in case from the file its source reads; `renameTo` names
# that file.
#
# @keywords internal
# @noRd
.observedDataFileExistsAdvice <- function(
  unreadFile,
  caseOfOwnFile,
  newId,
  renameTo
) {
  c(
    "i" = if (unreadFile) {
      paste0(
        "Move or delete {cli::qty(files)}{?the file/the files}, or ",
        newId,
        "."
      )
    },
    "i" = if (caseOfOwnFile) {
      paste0(
        "If {cli::qty(files)}{?the file holds/a file holds} the data of its source, rename it to ",
        renameTo,
        ". Otherwise move or delete it."
      )
    }
  )
}

# `replacing`: the add replaces a source, so the advice to replace instead of
# removing is left out. The save gives no such advice: a file found then came
# after the add, so adding again with `overwrite = TRUE` would be refused too.
messages$observedDataAddFileExists <- function(
  files,
  savedFile,
  readByReplaced,
  replacing
) {
  cliBullets(
    "x" = .observedDataFileExistsProblem(files, savedFile, readByReplaced),
    .observedDataFileExistsAdvice(
      unreadFile = !readByReplaced,
      caseOfOwnFile = readByReplaced,
      newId = "pass another {.arg id}",
      renameTo = "{.file {savedFile}}"
    ),
    "i" = if (!replacing) {
      "To replace the data of a source, add the new {.cls DataSet} with {.code overwrite = TRUE} while the source is still in the project: removing a source leaves its file in the data folder."
    }
  )
}

# `existing` is named by source id; each element holds the `files`, the
# `savedFile` and `readByReplaced` of `.observedDataFileExistsProblem()`.
messages$observedDataPersistFileExists <- function(existing) {
  sourceIds <- names(existing)
  problems <- character(0)
  for (id in sourceIds) {
    problems <- c(
      problems,
      local({
        files <- existing[[id]]$files
        savedFile <- existing[[id]]$savedFile
        cliBullets(
          "*" = paste0(
            if (length(sourceIds) > 1L) "{.val {id}}: ",
            .observedDataFileExistsProblem(
              files,
              savedFile,
              existing[[id]]$readByReplaced
            )
          )
        )
      })
    )
  }
  files <- unlist(lapply(existing, `[[`, "files"), use.names = FALSE)
  caseOfOwnFile <- vapply(existing, `[[`, TRUE, "readByReplaced")
  c(
    cliBullets(
      "x" = "Saving the {.cls DataSet} of {cli::qty(sourceIds)}source{?s} {.val {sourceIds}} would overwrite a file in the data folder."
    ),
    problems,
    cliBullets(
      .observedDataFileExistsAdvice(
        unreadFile = any(!caseOfOwnFile),
        caseOfOwnFile = any(caseOfOwnFile),
        newId = "remove the source and add its {.cls DataSet} again under another {.arg id}",
        renameTo = "the file name the source reads"
      )
    )
  )
}

messages$populationObjectNotPopulation <- function() {
  cliBullets(
    "{.arg population} must be an {.cls ospsuite::Population} object.",
    "i" = "Create one with {.fn ospsuite::createPopulation} or {.fn ospsuite::loadPopulation}. A population definition taken from {.code project$definitions}, or a list of objects, is not accepted."
  )
}

# Raised by `addPopulationObject()` and `saveProject()` when the populations
# folder already holds `existing`, a file with the name the object would be saved
# to (ignoring case). `atSave` is `TRUE` when the save raises it: the population
# is in the project already, so another `id` needs a remove first.
messages$populationObjectFileExists <- function(id, file, existing, atSave) {
  cliBullets(
    "x" = "Population {.val {id}} would be saved to {.file {file}}, but the populations folder already holds {.file {existing}}.",
    "i" = if (atSave) {
      "Move or delete the existing file if no scenario needs it, or remove the population with {.fn removePopulation} and add the {.cls Population} object again under another {.arg id}."
    } else {
      "Add the {.cls Population} object under another {.arg id}, or move or delete the existing file if no scenario needs it."
    }
  )
}

# Raised by `addPopulationObject()` and `saveProject()` when the file the object
# would be saved to is read by the populations `readers`, whose individuals would
# change with it. `atSave` as for `populationObjectFileExists()`.
messages$populationObjectFileShared <- function(id, file, readers, atSave) {
  cliBullets(
    "x" = "Population {.val {id}} would be saved to {.file {file}}, but {cli::qty(readers)}population{?s} {.val {readers}} read{?s/} that file, so {?its/their} individuals would change.",
    "i" = if (atSave) {
      "Remove population {.val {id}} with {.fn removePopulation} and add the {.cls Population} object again under another {.arg id}."
    } else {
      "Add the {.cls Population} object under another {.arg id}."
    }
  )
}

# Raised by `setPopulation()` on a population that is not a demographics
# definition. `type` is the entry's `type`; `file` is the file a `csv` entry
# reads; `isObject` is `TRUE` for a population object that is not saved yet.
messages$populationNotDemographics <- function(id, type, file, isObject) {
  header <- "Cannot change population {.val {id}}: {.fn setPopulation} only changes a population defined by its demographics."
  if (isObject) {
    return(cliBullets(
      header,
      "x" = "This population was added as a {.cls Population} object.",
      "i" = "To replace it, change the object in R and add it again with {.code addPopulationObject(project, id, population, overwrite = TRUE)}."
    ))
  }
  if (identical(type, "csv")) {
    return(cliBullets(
      header,
      "x" = "This population is read from the file {.file {file}}.",
      "i" = "To use another population, change the file, or replace the population with {.fn addPopulationFromCSV}, {.fn addPopulationObject}, or {.fn addPopulation} and {.code overwrite = TRUE}."
    ))
  }
  cliBullets(
    header,
    "x" = "Its {.field type} is {.val {type}}."
  )
}

messages$projectPathEscapesRoot <- function(fieldName, path, root) {
  cliBullets(
    "x" = "{.field {fieldName}} {.val {path}} resolves outside the project \\
    folder.",
    "i" = "It must stay under {.path {root}}. A project file cannot reference \\
    a path outside the project."
  )
}

messages$pkmlOutsideSimulationsFolder <- function(pkmlPath, modelFile) {
  cliBullets(
    "!" = "PKML {.file {pkmlPath}} is outside the project's \\
    {.field simulationsFolder}; storing an escaping relative path \\
    {.val {modelFile}}.",
    "i" = "This scenario will fail at run time because the model file \\
    resolves outside the project. Move the PKML under the simulations folder, \\
    or set a {.field simulationsFolder} that contains it."
  )
}

messages$duplicateSimulationsFolderKey <- function() {
  cliBullets(
    "!" = "{.code filePaths} carries both the legacy {.field modelFolder} and \\
    the current {.field simulationsFolder}; using {.field simulationsFolder}.",
    "i" = "Remove the legacy {.field modelFolder} key to silence this warning."
  )
}

messages$observedDataUnknownSources <- function(unknown, available) {
  if (length(available) == 0L) {
    return(cliBullets(
      "Unknown {.arg sources}: {.val {unknown}}. The project has no observed-data sources specified."
    ))
  }
  cliBullets(
    "Unknown {.arg sources}: {.val {unknown}}. Available: {.val {cli::cli_vec(available, list('vec-trunc' = Inf))}}."
  )
}

messages$observedDataNameCollision <- function(duplicates) {
  cliBullets(
    "x" = "Duplicate observed-data set name{?s} across sources: {.val {duplicates}}.",
    "i" = "Each loaded {.cls DataSet} must have a unique name; rename the source or the data set."
  )
}

# The read error of the first unreadable source is attached as the parent
# condition, which rlang prints below the message; with several such sources,
# the message says which one it is from.
messages$observedDataSetsInUnreadableSources <- function(
  dataSetNames,
  sourceIds
) {
  bullets <- c(
    "x" = "{cli::qty(dataSetNames)}Observed data set{?s} {.val {dataSetNames}} not found.",
    "!" = "{cli::qty(sourceIds)}Observed-data source{?s} {.val {sourceIds}} could not be read, and {cli::qty(dataSetNames)}{?this data set/these data sets} may be in {cli::qty(sourceIds)}{?it/them}."
  )
  if (length(sourceIds) > 1L) {
    firstId <- sourceIds[[1]]
    bullets <- c(bullets, "i" = "The error below is from {.val {firstId}}.")
  }
  cliBullets(bullets)
}

# Observed-data messages surfaced by the project validator (`validateProject()`)
# rather than by the load/add path. These are stored verbatim as the `message`
# of a `validationResult` entry (a plain string, not a `cli`-tagged vector), so
# they interpolate the ids as plain text (single-quoted to match the rest of the
# validator's wording) instead of styling them with `cli` `{.val}` markup.
messages$observedDataMissingType <- function(entryLabel) {
  ospsuite.utils::cliFormat("{entryLabel} is missing required field 'type'")
}

messages$observedDataInvalidType <- function(
  entryLabel,
  type,
  validTypes
) {
  ospsuite.utils::cliFormat(
    "{entryLabel} has invalid type '{type}'. Must be one of: {.or {.val {validTypes}}}"
  )
}

messages$validatorObservedDataMissingField <- function(
  entryLabel,
  type,
  field
) {
  ospsuite.utils::cliFormat(
    "{entryLabel} ({type}) is missing required field '{field}'"
  )
}

messages$validatorObservedDataFileNotFound <- function(entryLabel, file) {
  ospsuite.utils::cliFormat("{entryLabel} references non-existent file: {file}")
}

messages$observedDataImporterNotFound <- function(
  entryLabel,
  importerConfiguration
) {
  ospsuite.utils::cliFormat(
    "{entryLabel} references non-existent importer config: {importerConfiguration}"
  )
}

messages$observedDataPathEscapes <- function(entryLabel, path) {
  ospsuite.utils::cliFormat(
    "{entryLabel} references a file outside the project folder: {path}"
  )
}

# Abort shared by every `add*` authoring function when `overwrite` is not a
# single `TRUE` or `FALSE`.
messages$invalidOverwriteFlag <- function() {
  ospsuite.utils::cliFormat(
    "{.arg overwrite} must be a single {.code TRUE} or {.code FALSE}."
  )
}

# Duplicate-collision abort shared by every `add*` authoring function: adding a
# definition whose id already exists aborts with this two-line message unless
# the caller passes `overwrite = TRUE`. `definition` is the singular label of
# the kind (e.g. "scenario", "output path"), `ids` the ids that exist already.
# `createScenariosFromPKML()` has no `overwrite`, so it passes
# `canOverwrite = FALSE` and the hint says to choose other names instead.
messages$definitionAlreadyExists <- function(
  definition,
  ids,
  canOverwrite = TRUE
) {
  n <- length(ids)
  hint <- if (canOverwrite) {
    "Pass {.code overwrite = TRUE} to replace {cli::qty(n)}{?it/them}."
  } else {
    "Choose {cli::qty(n)}{?a name/names} that the project does not use yet."
  }
  label <- .definitionLabel(definition, n)
  cliBullets(
    "{label} {.val {ids}} already exist{?s/}.",
    "i" = hint
  )
}

# The label of `n` definitions at the start of a sentence: plural for several,
# with the first letter in upper case. Built here because interpolating
# `definition` into a template would reset the quantity cli pluralizes on.
#
# @keywords internal
# @noRd
.definitionLabel <- function(definition, n) {
  label <- if (n == 1L) definition else paste0(definition, "s")
  paste0(toupper(substr(label, 1L, 1L)), substring(label, 2L))
}

# Raised when a function is given ids of definitions that are not in the
# project: a `set*()` function for the definition it is asked to change,
# `addPlot()` for its `dataCombined`, `addPlotGrid()` for its `plots`,
# `setPITask()` for its `scenarios`, the application and individual functions
# for their `parameterSets`, and the functions that add or remove the parameters
# and output mappings of a PI task for that task. `definition` is the singular
# label of the kind (e.g. "plot"), `ids` the ids the project does not have, and
# `addFn` the function that adds such a definition.
messages$definitionsNotInProject <- function(definition, ids, addFn) {
  n <- length(ids)
  label <- .definitionLabel(definition, n)
  cliBullets(
    "{label} {.val {ids}} {?is/are} not in the project.",
    "i" = "Add {cli::qty(n)}{?it/them} first with {.fn {addFn}}."
  )
}

# Raised by `setScenario()`, `setIndividual()`, `setPopulation()` and
# `setPITask()` for a field name that the definition does not have. Without the
# check the value would be dropped in silence, since nothing applies it. A PI
# task gets one more line, naming the functions that change what `setPITask()`
# does not. `duplicateScenario()` gives its own `header`, a built catalog entry.
messages$unknownFieldsToChange <- function(
  definition,
  id,
  unknown,
  allowed,
  header = cliBullets("Cannot change {definition} {.val {id}}:")
) {
  hint <- if (definition == "PI task") {
    c(
      "i" = "Use {.fn addPIParameter} / {.fn addPIOutputMapping} for a \\
      task's parameters and output mappings."
    )
  }
  c(
    header,
    cliBullets(
      "x" = "{cli::qty(length(unknown))}Unknown field{?s}: {.val {unknown}}.",
      "i" = "Allowed fields: {.val {allowed}}.",
      hint
    )
  )
}

# The header of the `setScenario()` abort that lists every problem of the
# change, one `x` line each. Built with `cliBullets()` because a scenario id may
# hold `{` or `}`.
messages$scenarioChangeProblems <- function(id) {
  cliBullets("Cannot change scenario {.val {id}}:")
}

# The header of the `duplicateScenario()` abort that lists every problem of the
# copy, one `x` line each. Built with `cliBullets()` because a scenario id may
# hold `{` or `}`.
messages$scenarioDuplicateProblems <- function(id, newId) {
  cliBullets("Cannot duplicate scenario {.val {id}} as {.val {newId}}:")
}

# The closing hint of the `duplicateScenario()` abort when the `n` problems come
# from values the copy took over from scenario `id` rather than from the fields
# passed to the call.
messages$scenarioDuplicateInheritedHint <- function(id, n) {
  cliBullets(
    "i" = "{cli::qty(n)}{?This value is/These values are} copied from \\
    scenario {.val {id}}. Pass the field to {.fn duplicateScenario} to give \\
    the copy another value, or {.code NULL} to leave an optional field \\
    empty."
  )
}

# Raised by `addOutputPath()` / `setOutputPath()` for a `path` that is not one
# non-empty string.
messages$outputPathNotString <- function() {
  ospsuite.utils::cliFormat(
    "{.arg path} must be a non-empty string, the full model path of the output."
  )
}

# One problem line of the `addScenario()` / `setScenario()` abort, for a
# reference list (`parameterSets`, `initialConditions`, `outputPaths`) that is
# not a set of ids.
messages$scenarioReferenceListInvalid <- function(field) {
  ospsuite.utils::cliFormat(
    "{.field {field}} must be a character vector or a list of ids, with no NA \\
    or empty id"
  )
}

# Raised by `.assertIdVector()` for an id argument that is not a character
# vector of ids. `allowEmpty` is `TRUE` for an argument where selecting no id
# is a valid choice.
messages$idVectorInvalid <- function(arg, allowEmpty = FALSE) {
  ospsuite.utils::cliFormat(paste0(
    "{.arg {arg}} must be a ",
    if (!allowEmpty) "non-empty ",
    "character vector with no NA or empty element."
  ))
}

# Raised by `addPlotGrid()` for `plots` that are not plot ids.
messages$plotGridPlotsInvalid <- function() {
  ospsuite.utils::cliFormat(
    "{.arg plots} must list at least one plot id, as a character vector or a \\
    list of ids."
  )
}

# Raised by `addDataCombined()` when it gets neither a simulated nor an
# observed entry.
messages$dataCombinedWithoutEntries <- function() {
  ospsuite.utils::cliFormat(
    "A DataCombined needs at least one {.arg simulated} or {.arg observed} \\
    entry."
  )
}

# Raised by `addPlot()` for a `plotType` it does not support.
messages$invalidPlotType <- function(plotType, validTypes) {
  cliBullets(
    "{.arg plotType} must be one of {.or {.val {validTypes}}}.",
    "x" = "It is {.val {plotType}}."
  )
}

# Warned by `.warnDroppedDefinitions()` when a run or plot function goes on
# past the critical errors of its pre-run check because the user set `argName`
# (`stopIfNotFound` or `stopIfFails`) to `FALSE`. `lines` holds one
# "[section] message" line per error, `dropped` the requested definitions (of
# the kind `droppedKind`) left out because they use a broken definition, and
# `otherCount` the errors in definitions the call does not use.
messages$validationErrorsDropped <- function(
  opName,
  argName,
  lines,
  droppedKind,
  dropped,
  otherCount = 0L
) {
  errorBullets <- stats::setNames(
    sprintf("{lines[[%d]]}", seq_along(lines)),
    rep("x", length(lines))
  )
  cliBullets(
    "!" = "{.fn {opName}} leaves out {length(dropped)} \\
    {droppedKind}{cli::qty(length(dropped))}{?s} that use{?s/} a definition \\
    with a critical error: {.val {dropped}}.",
    errorBullets,
    "i" = if (otherCount > 0L) messages$otherValidationErrors(otherCount),
    "i" = "The other {droppedKind}s are built. Fix the definitions above, or \\
    set {.code {argName} = TRUE} to stop on these errors instead."
  )
}

# Added to the pre-run check's error or warning when definitions the call does
# not use have critical errors too.
messages$otherValidationErrors <- function(otherCount) {
  ospsuite.utils::cliFormat(
    "{.code validateProject(project)} reports {otherCount} more critical \\
    error{?s} in definitions this call does not use."
  )
}

# Warned by `createPlots(stopIfNotFound = FALSE)` and
# `createDataCombined(stopIfNotFound = FALSE)` for requested plot grid, plot
# and DataCombined ids the project does not define.
messages$requestedIdsSkipped <- function(
  gridIds = NULL,
  plotIds = NULL,
  dataCombinedIds = NULL
) {
  cliBullets(
    "!" = "Skipping requested ids the project does not define.",
    "x" = if (length(gridIds) > 0L) "Plot grid{?s}: {.val {gridIds}}.",
    "x" = if (length(plotIds) > 0L) "Plot{?s}: {.val {plotIds}}.",
    "x" = if (length(dataCombinedIds) > 0L) {
      "DataCombined: {.val {dataCombinedIds}}."
    }
  )
}
