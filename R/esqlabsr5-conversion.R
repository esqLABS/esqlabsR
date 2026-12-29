# Converting an esqlabsR 5 project ----
#
# `convertProjectToV6()` is the only part of the package that reads the esqlabsR
# 5 workbook layout. It reads the esqlabsR 5 sheets into the fields a v6 project
# has and writes that project. It never writes a workbook: the v6 workbook
# layout is known to `exportProjectToExcel()` and `importProjectFromExcel()`
# only. Everything the conversion needs lives in this file, including copies
# (prefixed `.v5`) of the helpers that read the esqlabsR 5 layout, so removing
# it later touches nothing else.

# The subfolder of the project the esqlabsR 5 workbooks move to.
.esqlabsR5Folder <- "esqlabsR5"

# The converter's user-facing text, built the way the entries of `messages` in
# `R/messages.R` are (see the header there). It is kept here rather than in that
# catalog so that the conversion stays in one file.
.esqlabsR5Messages <- list()

.esqlabsR5Messages$notProjectConfiguration <- function(path) {
  cliBullets(
    "x" = "{.file {path}} is not the project configuration of an esqlabsR 5 \\
    project: its first sheet has no {.field Property} and {.field Value} \\
    columns."
  )
}

.esqlabsR5Messages$alreadyV6Workbook <- function(path) {
  cliBullets(
    "x" = "{.file {path}} is already a v6 workbook: its property sheet has a \\
    {.field schemaVersion} row.",
    "i" = "Import it with {.fn importProjectFromExcel}."
  )
}

.esqlabsR5Messages$restoreIncomplete <- function(files) {
  cliBullets(
    "!" = "The project folder could not be put back completely. \\
    {cli::qty(length(files))}{?This file is/These files are} not where \\
    {?it was/they were} before: {.file {files}}.",
    "i" = "Find {cli::qty(length(files))}{?it/them} in the {.file esqlabsR5} \\
    folder and move {?it/them} back by hand."
  )
}

.esqlabsR5Messages$foldersOutside <- function(properties, values) {
  n <- length(properties)
  example <- "${SHARED}/Data"
  cliBullets(
    "x" = "{cli::qty(n)}{?A folder/Folders} of the project {?points/point} \\
    outside the project folder:",
    stats::setNames(
      sprintf(
        "{.field {properties[[%1$d]]}}: {.file {values[[%1$d]]}}",
        seq_len(n)
      ),
      rep("*", n)
    ),
    "i" = "A v6 project keeps its folders inside the project folder, or names \\
    them through an environment variable. Move the folder into the project \\
    and give its path from the project folder, or write the value with the \\
    variable, such as {.val {example}}, then convert again."
  )
}

.esqlabsR5Messages$configurationsFolderOutside <- function(value) {
  cliBullets(
    "x" = "{.field configurationsFolder} points outside the project folder: \\
    {.file {value}}.",
    "i" = "The esqlabsR 5 workbooks move into the {.file esqlabsR5} folder of \\
    the project, so they have to be inside it. Move the configurations folder \\
    into the project and give its path from the project folder, then convert \\
    again."
  )
}

.esqlabsR5Messages$noWorkbooks <- function(value) {
  problem <- if (is.null(value)) {
    "The property sheet names no {.field configurationsFolder}, so there is \\
    no esqlabsR 5 workbook to convert."
  } else {
    "No esqlabsR 5 workbook was found in the configurations folder \\
    {.file {value}}, so there is nothing to convert."
  }
  parts <- strsplit(value %||% "", "/", fixed = TRUE)[[1]]
  variables <- parts[vapply(
    parts,
    function(part) !identical(.v5EnvVarSegments(part), part),
    logical(1)
  )]
  n <- length(variables)
  cliBullets(
    "x" = problem,
    "i" = if (n > 0L) {
      "{.val {variables}} {cli::qty(n)}{?is the name of a set environment \\
      variable/are the names of set environment variables}, which esqlabsR 5 \\
      replaced by {?its/their} value. The conversion does not: the \\
      configurations folder has to be a folder of the project."
    },
    "i" = "Point {.field configurationsFolder} at the folder of the project \\
    that holds the workbooks, then convert again."
  )
}

.esqlabsR5Messages$missingWorkbooks <- function(files) {
  n <- length(files)
  cliBullets(
    "!" = "{cli::qty(n)}{n} workbook{?s} the project configuration names \\
    {?is/are} not in the configurations folder: {.file {files}}.",
    "i" = "The converted project has nothing from {cli::qty(n)}{?it/them}."
  )
}

.esqlabsR5Messages$unusedWorkbooks <- function(files) {
  n <- length(files)
  cliBullets(
    "!" = "{cli::qty(n)}{n} workbook{?s} in the configurations folder \\
    {?was/were} not converted: {.file {files}}.",
    "i" = "Only the workbooks the project configuration names are converted. \\
    {cli::qty(n)}{?This one stays/These stay} where {?it is/they are}."
  )
}

.esqlabsR5Messages$dataFileOutside <- function(dataFile) {
  cliBullets(
    "x" = "{.field dataFile} points outside {.field dataFolder}: \\
    {.file {dataFile}}.",
    "i" = "Move the file into that folder, or point {.field dataFolder} at the \\
    folder that holds it, then convert again."
  )
}

.esqlabsR5Messages$missingDataFile <- function(dataFile) {
  cliBullets(
    "!" = "The data file {.file {dataFile}} was not found, so the converted \\
    project has no observed data.",
    "i" = "A plot or a parameter identification that uses observed data does \\
    not work until you add the data with {.fn addObservedDataSource}."
  )
}

.esqlabsR5Messages$populationFileOutside <- function(id, file) {
  cliBullets(
    "x" = "The population {.val {id}} is read from a file outside the \\
    populations folder: {.file {file}}.",
    "i" = "Move the file into the {.field populationsFolder}, give its name \\
    without {.file .csv} as the {.field PopulationId}, and convert again."
  )
}

.esqlabsR5Messages$missingColumns <- function(sheet, filePath, columns) {
  n <- length(columns)
  cliBullets(
    "x" = "The {.field {sheet}} sheet of {.file {filePath}} has no \\
    {.field {columns}} {cli::qty(n)}column{?s}.",
    "i" = "Add {cli::qty(n)}{?it/them} to the sheet, then convert again. The \\
    cells can stay blank."
  )
}

.esqlabsR5Messages$projectNotBuilt <- function() {
  cliBullets(
    "x" = "The esqlabsR 5 workbooks could not be converted. Nothing in the \\
    project folder was changed.",
    "i" = "Fix what the error below points at in the esqlabsR 5 workbooks, \\
    then convert again."
  )
}

.esqlabsR5Messages$changeFailed <- function() {
  cliBullets(
    "x" = "The conversion stopped, and the project folder was put back as it \\
    was.",
    "i" = "Fix what the error below points at, then convert again. A workbook \\
    that is open in Excel cannot be moved, so close it first."
  )
}

.esqlabsR5Messages$converted <- function(folder) {
  cliBullets(
    "v" = "Converted the esqlabsR 5 project. Its esqlabsR 5 workbooks are now \\
    in {.file {folder}}. The v6 project holds:"
  )
}

.esqlabsR5Messages$nextSteps <- function(jsonPath) {
  cliBullets(
    "i" = "Load {.file {jsonPath}} with {.fn loadProject} and check the project \\
    with {.fn validateProject}.",
    "i" = "To work with the project in Excel, write its Excel files with \\
    {.fn exportProjectToExcel}."
  )
}

.esqlabsR5Messages$envVarFolders <- function(properties, from, to) {
  n <- length(properties)
  cliBullets(
    "i" = "{cli::qty(n)}{?A folder names/Folders name} an environment \\
    variable the esqlabsR 5 way, as a part of the path. A v6 project writes \\
    {cli::qty(n)}{?it/them} as {.code ${{NAME}}}, so {cli::qty(n)}{?the value \\
    was/the values were} rewritten:",
    stats::setNames(
      sprintf(
        "{.field {properties[[%1$d]]}}: {.val {from[[%1$d]]}} -> {.val {to[[%1$d]]}}",
        seq_len(n)
      ),
      rep("*", n)
    )
  )
}

# Raised by `.v5RenameParameterSets()`. `bullets` are the `old -> new` templates
# of `.canonicalizedIdBullets()`; the caller binds `sourceLabel` and
# `renamedCount` into their environment and passes it as `.envir`, so a sheet
# name holding `{` is never evaluated. `cli::qty()` re-arms the plural after the
# length-1 `sourceLabel`.
.esqlabsR5Messages$renamedParameterSets <- function(bullets) {
  c(
    "!" = "{renamedCount} parameter set{?s} in {.file {sourceLabel}} \\
    {cli::qty(renamedCount)}reuse{?s/} an id that is already taken, so \\
    {?it was/they were} renamed:",
    bullets,
    "i" = "All parameter sets of a v6 project share one list of ids, so one \\
    sheet name cannot serve two sets. The references to \\
    {cli::qty(renamedCount)}{?this sheet/these sheets} point at the renamed \\
    set{?s}. To choose the id yourself, rename the sheet and its references \\
    in the esqlabsR 5 workbooks and convert the project again, see \\
    {.code ?convertProjectToV6}."
  )
}

.esqlabsR5Messages$skippedNonParameterSheets <- function(filePath, sheets) {
  cliBullets(
    "!" = "{cli::qty(length(sheets))}Skipped {?sheet/sheets} {.val {sheets}} \\
    in {.file {filePath}}: {cli::qty(length(sheets))}not \\
    {?a parameter sheet/parameter sheets}.",
    "i" = "A parameter sheet has the columns {.field {(.parameterSheetColumns)}}."
  )
}

.esqlabsR5Messages$skippedNonNumericRows <- function(
  filePath,
  sheets,
  rows,
  values
) {
  n <- length(rows)
  cliBullets(
    "!" = "{cli::qty(n)}Skipped {n} {?row/rows} in {.file {filePath}}: \\
    the {.field Value} cell is not a number.",
    # One bullet per row, so each can be found in the workbook and corrected.
    stats::setNames(
      sprintf(
        "Sheet {.val {sheets[[%1$d]]}}, row {rows[[%1$d]]}: \\
        {.val {values[[%1$d]]}}.",
        seq_len(n)
      ),
      rep("x", n)
    ),
    "i" = "A blank cell is allowed; any other cell has to hold a number, with \\
    {.val .} as the decimal separator."
  )
}

.esqlabsR5Messages$notNumbers <- function(
  filePath,
  sheet,
  rows,
  columns,
  values
) {
  n <- length(rows)
  cliBullets(
    "!" = "{cli::qty(n)}{n} cell{?s} in the {.field {sheet}} sheet of \\
    {.file {filePath}} {cli::qty(n)}{?holds/hold} text where a number \\
    belongs, so {?it was/they were} not converted:",
    stats::setNames(
      sprintf(
        "Row {rows[[%1$d]]}, column {.field {columns[[%1$d]]}}: \\
        {.val {values[[%1$d]]}}.",
        seq_len(n)
      ),
      rep("x", n)
    ),
    "i" = "Set the {cli::qty(n)}value{?s} in the converted project, or correct \\
    the {cli::qty(n)}cell{?s} and convert the project again, see \\
    {.code ?convertProjectToV6}. The decimal separator is {.val .}."
  )
}

.esqlabsR5Messages$duplicateIds <- function(filePath, sheet, column, ids) {
  cliBullets(
    "x" = "More than one row of the {.field {sheet}} sheet in \\
    {.file {filePath}} has the {.field {column}} {.val {ids}}.",
    "i" = "Give each row its own {.field {column}}, or delete the extra rows, \\
    then convert again."
  )
}

.esqlabsR5Messages$unparametrizedIndividuals <- function(
  filePath,
  ids,
  sheets
) {
  n <- length(ids)
  cliBullets(
    "!" = "{cli::qty(n)}{n} individual{?s} in {.file {filePath}} \\
    {cli::qty(n)}{?is/are} converted without the parameter set {?it/they} \\
    declare{?s/}, because no parameter could be read from the sheet:",
    stats::setNames(
      sprintf(
        "Individual {.val {ids[[%1$d]]}}: sheet {.val {sheets[[%1$d]]}}.",
        seq_along(ids)
      ),
      rep("x", length(ids))
    ),
    "i" = "Nothing else reports this: no parameter set is applied to the \\
    individual, and the project still validates, so every scenario using it \\
    runs on the unmodified model. Add the set with \\
    {.fn addIndividualParameterSet} and name it in the {.arg parameterSets} of \\
    the individual with {.fn setIndividual}."
  )
}

.esqlabsR5Messages$undefinedIndividualSheets <- function(filePath, sheets) {
  n <- length(sheets)
  cliBullets(
    "!" = "{cli::qty(n)}{n} parameter {?sheet/sheets} of {.file {filePath}} \\
    {cli::qty(n)}{?names/name} an individual that \\
    {.field IndividualBiometrics} does not define, so that individual is not \\
    converted: {.val {sheets}}.",
    "i" = "An individual comes from its {.field IndividualBiometrics} row, so \\
    the sheet becomes a parameter set that no individual uses, and the \\
    {cli::qty(n)}scenario{?s} naming the individual {?has/have} nothing to \\
    resolve to.",
    "i" = "Add the individual with {.fn addIndividual} and name the set in its \\
    {.arg parameterSets}."
  )
}

.esqlabsR5Messages$individualParameterSetsColumn <- function(
  filePath,
  ids,
  sets
) {
  n <- length(ids)
  cliBullets(
    "!" = "The {.field Individual Parameter Sets} column of \\
    {.file {filePath}} names {cli::qty(n)}{?a parameter set/parameter sets} \\
    that esqlabsR 5 did not apply, and that {?is/are} not linked to the \\
    individual:",
    stats::setNames(
      sprintf(
        "Individual {.val {ids[[%1$d]]}}: {.val {sets[[%1$d]]}}.",
        seq_along(ids)
      ),
      rep("x", length(ids))
    ),
    "i" = "esqlabsR 5 applies to an individual the sheet named after it, and \\
    so does the converted project. To apply another set as well, add it to the \\
    {.arg parameterSets} of the individual with {.fn setIndividual}."
  )
}

.esqlabsR5Messages$droppedSheets <- function(dropped) {
  workbooks <- names(dropped)
  n <- length(unlist(dropped))
  cliBullets(
    "i" = "{cli::qty(n)}{?A sheet/Some sheets} with no place in a v6 project \\
    {?was/were} not converted. The esqlabsR 5 workbooks in {.file esqlabsR5} \\
    keep {cli::qty(n)}{?it/them}:",
    stats::setNames(
      sprintf(
        "{.file {workbooks[[%1$d]]}}: {.val {dropped[[%1$d]]}}",
        seq_along(dropped)
      ),
      rep("*", length(dropped))
    )
  )
}

# `columns` holds the columns by workbook, then by sheet.
.esqlabsR5Messages$unknownColumns <- function(columns) {
  sheets <- unlist(lapply(columns, names), use.names = FALSE)
  workbooks <- rep(names(columns), lengths(columns))
  columns <- unlist(columns, recursive = FALSE, use.names = FALSE)
  n <- length(unlist(columns))
  cliBullets(
    "i" = "{cli::qty(n)}{?A column/Some columns} with no place in a v6 project \\
    {?was/were} not converted. The esqlabsR 5 workbooks in {.file esqlabsR5} \\
    keep {cli::qty(n)}{?it/them}:",
    stats::setNames(
      sprintf(
        "{.file {workbooks[[%1$d]]}}, sheet {.val {sheets[[%1$d]]}}: \\
        {.field {columns[[%1$d]]}}",
        seq_along(sheets)
      ),
      rep("*", length(sheets))
    )
  )
}

.esqlabsR5Messages$gestationalAge <- function(filePath, columns) {
  n <- length(columns)
  cliBullets(
    "!" = "A v6 population has no gestational age, so \\
    {cli::qty(n)}{?this column/these columns} of the {.field Demographics} \\
    sheet in {.file {filePath}} {cli::qty(n)}{?was/were} not converted: \\
    {.field {columns}}.",
    "i" = "esqlabsR 5 used {cli::qty(n)}{?it/them} to create the \\
    population, so the converted population can differ."
  )
}

.esqlabsR5Messages$renamedProtocols <- function(filePath, from, to) {
  n <- length(from)
  cliBullets(
    "!" = "{cli::qty(n)}{n} application protocol{?s} in {.file {filePath}} \\
    {cli::qty(n)}{?has/have} the same id as an earlier one, so \\
    {?it was/they were} renamed:",
    stats::setNames(
      sprintf("{.val {from[[%1$d]]}} -> {.val {to[[%1$d]]}}", seq_len(n)),
      rep("*", n)
    ),
    "i" = "The scenarios that use {cli::qty(n)}{?this protocol/these \\
    protocols} name the new {?id/ids}."
  )
}

.esqlabsR5Messages$renamedCsvPopulations <- function(from, to) {
  n <- length(from)
  cliBullets(
    "i" = "{cli::qty(n)}{?A population/Populations} that scenarios read from \\
    a CSV file {?has/have} the same id as {?a population/populations} \\
    created from demographics. In a v6 project they are two populations, so \\
    the one read from the file got its own id:",
    stats::setNames(
      sprintf("{.val {from[[%1$d]]}} -> {.val {to[[%1$d]]}}", seq_len(n)),
      rep("*", n)
    )
  )
}

.esqlabsR5Messages$ontogeniesNotReadable <- function(
  recordType,
  recordId,
  proteins,
  ontogenies
) {
  setter <- if (recordType == "individual") "setIndividual" else "setPopulation"
  cliBullets(
    "!" = "The protein ontogenies of {recordType} {.val {recordId}} are not \\
    converted: the {.field Protein} and {.field Ontogeny} columns cannot be \\
    paired.",
    "i" = "{length(proteins)} protein{?s} against {length(ontogenies)} \\
    ontogen{?y/ies}; each protein needs exactly one ontogeny.",
    "i" = "Set them with {.fn {setter}}, for example \\
    {.code proteinOntogenies = \"CYP3A4:CYP3A4\"}."
  )
}

.esqlabsR5Messages$userDefinedVariability <- function(filePath, rows) {
  cliBullets(
    "!" = "The {.field UserDefinedVariability} sheet of {.file {filePath}} is \\
    not converted: {cli::qty(rows)}{rows} row{?s} of parameter variability.",
    "i" = "esqlabsR 5 did not read the sheet, and a v6 population has no \\
    field for it. The esqlabsR 5 workbook in {.file esqlabsR5} keeps it."
  )
}

.esqlabsR5Messages$notLogical <- function(field, value, file) {
  where <- if (is.null(file)) {
    "Cannot read the {.field {field}} value {.val {value}} as true or false."
  } else {
    "Cannot read the {.field {field}} value {.val {value}} in {.file {file}} \\
    as true or false."
  }
  cliBullets(
    "x" = where,
    "i" = "Use {.code TRUE} / {.code FALSE}, {.code 1} / {.code 0} or \\
    {.code Yes} / {.code No}, then convert again."
  )
}

.esqlabsR5Messages$skippedPlotExportConfiguration <- function(
  filePath,
  rows,
  grids
) {
  n <- length(grids)
  cliBullets(
    "!" = "The {.field exportConfiguration} sheet of {.file {filePath}} is \\
    not converted: {cli::qty(rows)}{rows} {?row/rows} describing where a plot \\
    grid's figure is written and at what size.",
    if (length(grids) > 0L) {
      c("x" = "{cli::qty(n)}Plot grid{?s} {.val {grids}}.")
    },
    "i" = "A project has no field for a figure's filename, width or height: \\
    {.fn createPlots} returns the plot objects and the caller saves them, for \\
    example with {.fn ospsuite.plots::exportPlot}. The esqlabsR 5 workbook in \\
    {.file esqlabsR5} keeps the sheet."
  )
}

.esqlabsR5Messages$conflictingPlotIdColumns <- function(sheet, columns, pairs) {
  used <- columns[[1]]
  other <- columns[[2]]
  n <- length(pairs)
  cliBullets(
    "!" = "The {.field {sheet}} sheet has both a {.field {used}} and a \\
    {.field {other}} column, and they hold different ids in {n} \\
    row{?s} ({.field {used}} / {.field {other}}): {.val {pairs}}.",
    "i" = "The converted project has the id from {.field {used}}."
  )
}

.esqlabsR5Messages$duplicatePlotIds <- function(sheet, ids) {
  n <- length(ids)
  cliBullets(
    "!" = "{cli::qty(n)}{n} id{?s} {?is/are} used by more than one row of the \\
    {.field {sheet}} sheet: {.val {ids}}.",
    "i" = "The converted project has only the last row of \\
    {cli::qty(n)}{?this id/each id}. To keep every row, give each one its own \\
    id in the esqlabsR 5 workbook and convert the project again, see \\
    {.code ?convertProjectToV6}."
  )
}

.esqlabsR5Messages$incompleteObservedCurves <- function(ids) {
  n <- length(ids)
  cliBullets(
    "!" = "{cli::qty(n)}{n} data combination{?s} {?has/have} an observed curve \\
    that names no data set: {.val {ids}}.",
    "i" = "A row marked {.val observed} in the {.field DataCombined} sheet has \\
    an empty {.field dataSet} cell. The curve is converted without a data set, \\
    and {.fn validateProject} reports it until you define the data combination \\
    again with {.fn addDataCombined}."
  )
}

.esqlabsR5Messages$unmergedPIParameterGroups <- function(taskId, paths) {
  n <- length(paths)
  cliBullets(
    "!" = "{cli::qty(n)}{n} {.field Group}{cli::qty(n)}{?s} of \\
    parameter-identification task {.val {taskId}} {cli::qty(n)}{?does/do} not \\
    agree on the bounds, so {?its/their} rows were converted as one parameter \\
    each: {.val {paths}}.",
    "i" = "The rows of one {.field Group} are one parameter estimated across \\
    the scenarios they name, so they share one {.field MinValue}, \\
    {.field MaxValue} and {.field StartValue}.",
    "i" = "As converted, each row is estimated independently, which is not \\
    what the group asked for. To estimate them together, remove them with \\
    {.fn removePIParameter} and add one parameter with the scenarios of all of \\
    them with {.fn addPIParameter}."
  )
}

.esqlabsR5Messages$incompletePIOutputMappings <- function(taskId, scenarios) {
  n <- length(scenarios)
  cliBullets(
    "!" = "{cli::qty(n)}{n} output {?mapping/mappings} of \\
    parameter-identification task {.val {taskId}} {cli::qty(n)}{?has/have} no \\
    output path.",
    stats::setNames(
      sprintf(
        "Scenarios cell {.val {scenarios[[%1$d]]}}.",
        seq_along(scenarios)
      ),
      rep("x", length(scenarios))
    ),
    "i" = "This {.field PIOutputMappings} sheet has no {.field OutputPath} \\
    column, so each mapping takes its outputs from the {.field OutputPathsIds} \\
    of the scenarios it names, and these scenarios name none.",
    "i" = "The mappings are kept, and {.fn validateProject} reports each one \\
    until you replace it with one that has an output path, with \\
    {.fn removePIOutputMapping} and {.fn addPIOutputMapping}."
  )
}

.esqlabsR5Messages$missingPIObservedDataSheets <- function(sheets) {
  n <- length(sheets)
  cliBullets(
    "!" = "{cli::qty(n)}{?A sheet/Sheets} named in the \\
    {.field ObservedDataSheet} column of the {.field PIOutputMappings} sheet \\
    {cli::qty(n)}{?is/are} not in the data workbook: {.val {sheets}}.",
    "i" = "A v6 project reads every sheet of the data workbook and finds a \\
    mapping's data set by its name, so the column is not converted. A \\
    data set on a sheet the workbook does not have is not in the project: \\
    the mapping's {.field DataSet} does not resolve, and \\
    {.fn validateProject} reports it.",
    "i" = "Add the data with {.fn addObservedDataSource}."
  )
}

.esqlabsR5Messages$folderHoldsProject <- function(dir, found) {
  v6Files <- setdiff(found, .esqlabsR5Folder)
  cliBullets(
    "x" = "{.file {dir}} already holds a v6 project or an earlier conversion: \\
    {.file {found}}.",
    "i" = "Load the v6 project with {.fn loadProject}.",
    "i" = if (.esqlabsR5Folder %in% found) {
      "To convert the esqlabsR 5 workbooks again, follow \"Converting again\" \\
      in {.code ?convertProjectToV6}."
    } else {
      "To convert the esqlabsR 5 workbooks again, first move {.file {v6Files}} \\
      out of the folder."
    }
  )
}

#' Convert an esqlabsR 5 project to a v6 project
#'
#' @description Turns a project made with esqlabsR 5 into a project this version
#' of esqlabsR loads, in the project's own folder. It reads the
#' `ProjectConfiguration.xlsx` workbook and the workbooks of the
#' `Configurations/` folder it names, and writes `Project.json` and the
#' `definitions/` folder.
#'
#' The conversion does not write Excel files. To work with the converted project
#' in Excel, load it with [loadProject()] and write its Excel files with
#' [exportProjectToExcel()]. The workbooks in the configurations folder get the
#' names the esqlabsR 5 workbooks had, and the project configuration workbook is
#' called `Project.xlsx`.
#'
#' The conversion changes the folder in this order:
#'
#' 1. It reads every esqlabsR 5 workbook and prepares the v6 project. Nothing in
#'    the folder changes yet, and all warnings about the project come from this
#'    step.
#' 2. It moves `ProjectConfiguration.xlsx`, the `ProjectConfiguration.json`
#'    that `snapshotProjectConfiguration()` of esqlabsR 5 saved beside it if
#'    there is one, and the esqlabsR 5 workbooks it read into an `esqlabsR5/`
#'    subfolder, keeping their paths inside it, so
#'    `Configurations/Scenarios.xlsx` becomes
#'    `esqlabsR5/Configurations/Scenarios.xlsx`.
#' 3. It writes `Project.json` beside where `ProjectConfiguration.xlsx` was, and
#'    the `definitions/` folder.
#'
#' If any step fails, or the conversion is interrupted, the folder is put back
#' as it was before and the error is shown.
#'
#' Models, observed data and population files are not moved. A folder value
#' that names an environment variable the esqlabsR 5 way, as a part of the path
#' (`SHARED/Data` with `SHARED` set), is written as `${SHARED}/Data`, which this
#' version reads; a part containing "path" is kept as written, as esqlabsR 5
#' did.
#'
#' @section What is not converted:
#' A v6 project has no place for these parts of an esqlabsR 5 project. The
#' workbooks in `esqlabsR5/` keep them.
#'
#' - Columns you added to a sheet, such as a comment column. The summary of the
#'   conversion lists them.
#' - Sheets without a counterpart, such as the lists of plot types. The summary
#'   lists them too.
#' - Sheets beside the parameter sheets that are not parameter sheets, such as a
#'   notes sheet, and parameter rows with text in the `Value` cell. A warning
#'   names them.
#' - Text in a cell that holds a number, such as `60 kg` for a weight. A warning
#'   names each cell.
#' - The gestational age of a population. A warning names the columns.
#' - The size and file name of a figure (`exportConfiguration`), and the
#'   `UserDefinedVariability` sheet. A warning says so if they are filled.
#'
#' @section When the conversion refuses to start:
#' The conversion stops, before changing anything, for:
#' - a folder that already holds a v6 project (`Project.json`, `Project.xlsx`
#'   or definition files (`.json`) in `definitions/`) or an earlier conversion
#'   (an `esqlabsR5/` folder);
#' - a project configuration workbook that is already in the v6 layout (it has
#'   a `schemaVersion` row);
#' - a workbook name that points outside the configurations folder, a data file
#'   outside the data folder, or a population file outside the populations
#'   folder;
#' - a folder value that points outside the project folder, such as an absolute
#'   path or one starting with `../`: a v6 project reaches such a folder
#'   through an environment variable, written as `${SHARED}/Data`;
#' - two rows with the same scenario name, individual id or population name, or
#'   two different rows for one task in the `PIConfiguration` sheet;
#' - a project whose configurations folder holds no esqlabsR 5 workbook.
#'
#' @section Converting again:
#' A converted project can be converted a second time, for example after you
#' corrected an esqlabsR 5 workbook. Delete `Project.json`, the `definitions/`
#' folder and the Excel files you exported, if any. Then move the content of
#' `esqlabsR5/` back into the project folder, delete the empty `esqlabsR5/`
#' folder, and convert. This discards every change you made to the v6 project.
#'
#' @param projectConfigPath Path to the esqlabsR 5 project configuration
#'   workbook. Defaults to `"ProjectConfiguration.xlsx"`.
#' @param silent Logical. If `TRUE`, the summary of the conversion is not shown.
#'   Warnings are shown either way. Defaults to `FALSE`.
#'
#' @returns The path to the `Project.json` the conversion wrote, invisibly.
#' @export
#' @family projectPersistence
#' @examples
#' \dontrun{
#' jsonPath <- convertProjectToV6("MyProject/ProjectConfiguration.xlsx")
#' project <- loadProject(jsonPath)
#'
#' # Only to work with the project in Excel
#' exportProjectToExcel(project)
#' }
convertProjectToV6 <- function(
  projectConfigPath = "ProjectConfiguration.xlsx",
  silent = FALSE
) {
  ospsuite.utils::validateIsString(projectConfigPath)
  ospsuite.utils::validateIsOfLength(projectConfigPath, 1L)
  .assertNotNA(projectConfigPath, "projectConfigPath")
  .assertFlag(silent, "silent")
  properties <- .v5CheckConvertible(projectConfigPath)
  plan <- .v5PlanConversion(projectConfigPath, properties)
  jsonPath <- .v5ApplyConversion(plan)
  if (!silent) {
    .v5InformConversion(plan, jsonPath)
  }
  invisible(jsonPath)
}

# Abort unless `projectConfigPath` is an esqlabsR 5 property workbook in a folder
# that holds no v6 project and no earlier conversion. Nothing is changed.
#
# @returns The property sheet, as read.
# @keywords internal
# @noRd
.v5CheckConvertible <- function(
  projectConfigPath,
  .call = rlang::caller_env()
) {
  rlang::local_error_call(.call)
  if (!file.exists(projectConfigPath)) {
    cli::cli_abort(messages$fileNotFound(projectConfigPath))
  }
  .excelWorkbookSheets(projectConfigPath)
  properties <- readExcel(projectConfigPath)
  if (!all(c("Property", "Value") %in% names(properties))) {
    cli::cli_abort(
      .esqlabsR5Messages$notProjectConfiguration(projectConfigPath)
    )
  }
  if ("schemaVersion" %in% properties$Property) {
    cli::cli_abort(.esqlabsR5Messages$alreadyV6Workbook(projectConfigPath))
  }

  projectDir <- dirname(fs::path_abs(projectConfigPath))
  found <- .v5ProjectFiles(projectDir)
  # The esqlabsR 5 workbook may itself be called `Project.xlsx`; it moves away
  # with the others, so only another file of that name is in the way.
  if (.samePath(file.path(projectDir, "Project.xlsx"), projectConfigPath)) {
    found <- setdiff(found, "Project.xlsx")
  }
  if (file.exists(file.path(projectDir, .esqlabsR5Folder))) {
    found <- c(found, .esqlabsR5Folder)
  }
  if (length(found) > 0L) {
    cli::cli_abort(.esqlabsR5Messages$folderHoldsProject(projectDir, found))
  }
  as.data.frame(properties)
}

# The files of a v6 project a folder holds: `Project.json`, `Project.xlsx`, and
# `definitions` when that folder holds a definition file.
#
# @keywords internal
# @noRd
.v5ProjectFiles <- function(dir) {
  definitionFiles <- list.files(
    file.path(dir, "definitions"),
    pattern = "\\.json$",
    recursive = TRUE
  )
  c(
    intersect(c("Project.json", "Project.xlsx"), list.files(dir)),
    if (length(definitionFiles) > 0L) "definitions"
  )
}

# The workbook of each section of an esqlabsR 5 project, named by the property
# that names it, with the file name read when the property sheet has no such
# row.
.v5SectionWorkbooks <- c(
  scenariosFile = "Scenarios.xlsx",
  modelParamsFile = "ModelParameters.xlsx",
  individualsFile = "Individuals.xlsx",
  populationsFile = "Populations.xlsx",
  applicationsFile = "Applications.xlsx",
  initialConditionsFile = "InitialConditions.xlsx",
  plotsFile = "Plots.xlsx",
  parameterIdentificationFile = "ParameterIdentification.xlsx"
)

# Read an esqlabsR 5 project and build the v6 project from it, changing nothing
# on disk. Every warning about the project, and every abort about what its
# workbooks hold, comes from here, before the folder is touched.
#
# @returns A list:
#   - project        : the v6 project
#   - projectDir     : the project folder
#   - moves          : the esqlabsR 5 files that move into `esqlabsR5/`
#   - envVarRewrites : the folder values written with `${NAME}`, for the
#                      summary
#   - renamedPopulations : the populations read from a CSV file that got their
#                      own id (`list(from, to)`), for the summary
#   - droppedSheets  : the sheets not converted that no warning names, by
#                      workbook, for the summary
#   - unknownColumns : the filled columns a v6 project has no place for, by
#                      workbook and sheet, for the summary
# @keywords internal
# @noRd
.v5PlanConversion <- function(
  projectConfigPath,
  properties,
  .call = rlang::caller_env()
) {
  rlang::local_error_call(.call)
  projectConfigPath <- as.character(fs::path_abs(projectConfigPath))
  projectDir <- dirname(projectConfigPath)
  table <- .v5PropertyTable(properties)
  configsFolder <- .v5ConfigurationsFolder(
    .v5PropertyLookup(table)("configurationsFolder"),
    projectDir,
    .call
  )
  envVarRewrites <- .v5EnvVarFolders(table, projectDir, configsFolder)
  table$Value <- envVarRewrites$values
  table <- .v5WorkingFolders(table, projectDir, configsFolder, .call)
  props <- .v5PropertyLookup(table)
  targets <- .v5SectionTargets(props, configsFolder, .call)
  found <- vapply(targets, \(target) file.exists(target$path), logical(1))
  sections <- targets[found]
  if (length(sections) == 0L) {
    cli::cli_abort(.esqlabsR5Messages$noWorkbooks(
      props("configurationsFolder")
    ))
  }
  # Every workbook is opened before any is read, so a damaged one is named
  # rather than reported by whichever sheet read reaches it first.
  for (section in sections) {
    .excelWorkbookSheets(section$path)
  }
  pathOf <- function(property) sections[[property]]$path

  # What each workbook reader returns: the `sections` of the project it filled,
  # and what it found no place for.
  jsonData <- list()
  droppedSheets <- list()
  unknownColumns <- list()
  add <- function(property, read) {
    jsonData[names(read$sections)] <<- read$sections
    name <- targets[[property]]$name
    # Two properties can name one workbook. A sheet is dropped only if neither
    # reads it.
    dropped <- as.character(read$dropped)
    droppedSheets[[name]] <<- intersect(
      droppedSheets[[name]] %||% dropped,
      dropped
    )
    unknownColumns[[name]] <<- c(
      unknownColumns[[name]],
      Filter(length, read$unknownColumns)
    )
  }

  observedData <- .v5ObservedData(props, projectDir, .call)
  jsonData$observedDataSources <- observedData$sources
  scenariosWorkbook <- .v5ReadScenariosWorkbook(pathOf("scenariosFile"), .call)
  demographics <- .v5ReadDemographics(pathOf("populationsFile"), .call)
  csvPopulations <- .v5CsvPopulations(
    scenariosWorkbook$sections$scenarios,
    demographics$PopulationName
  )
  .v5CheckPopulationFiles(csvPopulations$populations, props, projectDir, .call)
  scenarios <- csvPopulations$scenarios
  parameterWorkbooks <- .v5ReadParameterWorkbooks(
    pathOf("modelParamsFile"),
    pathOf("individualsFile"),
    pathOf("applicationsFile"),
    scenarios,
    .call
  )
  scenariosWorkbook$sections$scenarios <- .v5RenameScenarioReferences(
    scenarios,
    parameterWorkbooks$modelParameterNames,
    parameterWorkbooks$protocolNames
  )
  add("scenariosFile", scenariosWorkbook)
  for (property in names(parameterWorkbooks$workbooks)) {
    add(property, parameterWorkbooks$workbooks[[property]])
  }
  add(
    "populationsFile",
    .v5ReadPopulationsWorkbook(
      pathOf("populationsFile"),
      demographics,
      csvPopulations$populations
    )
  )
  readers <- list(
    initialConditionsFile = .v5ReadInitialConditionsWorkbook,
    plotsFile = .v5ReadPlotsWorkbook,
    parameterIdentificationFile = function(file) {
      .v5ReadPIWorkbook(file, scenarios, observedData$sheets, .call)
    }
  )
  for (property in intersect(names(readers), names(sections))) {
    add(property, readers[[property]](pathOf(property)))
  }

  # A project whose scenarios read their populations from CSV files needs no
  # populations workbook in esqlabsR 5, but its v6 workbooks list those files.
  used <- union(
    names(sections),
    if (length(jsonData$populations) > 0L) "populationsFile"
  )
  missing <- Filter(
    \(property) !is.null(props(property)),
    setdiff(names(targets), used)
  )
  .v5WarnUnreadWorkbooks(
    missing = vapply(targets[missing], \(x) x$name, character(1)),
    configsFolder = configsFolder,
    read = c(
      projectConfigPath,
      vapply(sections, \(section) section$path, character(1)),
      observedData$path
    )
  )

  table <- .v5DeclareWorkbooks(table, targets[used])
  jsonData <- c(
    .v5ProjectContainer(table),
    # Only a workbook written since 6.0.0 has the sheet.
    list(
      defaultSolverSettings = .readExcelDefaultSolverSettings(
        projectConfigPath,
        call = .call
      )
    ),
    jsonData
  )
  project <- tryCatch(
    {
      jsonData <- .finishImportedJson(.v5DropNulls(jsonData))
      .importedJsonAsProject(jsonData)
    },
    error = function(e) {
      cli::cli_abort(
        .esqlabsR5Messages$projectNotBuilt(),
        parent = e,
        call = .call
      )
    }
  )

  incomplete <- .incompleteObservedCurveIds(jsonData$dataCombined)
  if (length(incomplete) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$incompleteObservedCurves(incomplete),
      class = "esqlabsR_convertIncompleteObservedCurves"
    )
  }

  # The JSON file `snapshotProjectConfiguration()` of esqlabsR 5 saved beside
  # the property workbook describes the same project, so it goes with it.
  snapshot <- as.character(fs::path_ext_set(projectConfigPath, "json"))
  moves <- unique(c(
    projectConfigPath,
    if (file.exists(snapshot)) snapshot,
    vapply(sections, function(section) section$path, character(1))
  ))

  list(
    project = project,
    projectDir = projectDir,
    moves = moves,
    envVarRewrites = envVarRewrites$rewrites,
    renamedPopulations = csvPopulations$renamed,
    droppedSheets = Filter(length, droppedSheets),
    unknownColumns = Filter(length, unknownColumns)
  )
}

# The named sheets of a workbook, read as data frames.
#
# @keywords internal
# @noRd
.v5ReadSheets <- function(file, sheets) {
  stats::setNames(
    lapply(sheets, function(sheet) {
      as.data.frame(readExcel(file, sheet = sheet), check.names = FALSE)
    }),
    sheets
  )
}

# The property sheet as a `Property` / `Value` table of character columns,
# without the rows that name no property.
#
# @keywords internal
# @noRd
.v5PropertyTable <- function(properties) {
  table <- data.frame(
    Property = as.character(properties$Property),
    Value = as.character(properties$Value),
    stringsAsFactors = FALSE
  )
  table[!vapply(table$Property, .isBlankCell, logical(1)), , drop = FALSE]
}

# The working folders of an esqlabsR 5 project. `modelFolder` is the esqlabsR 5
# name of `simulationsFolder`.
.v5FolderProperties <- c(
  "dataFolder",
  "modelFolder",
  "simulationsFolder",
  "populationsFolder",
  "outputFolder"
)

# The working folders whose values esqlabsR 5 reads environment variables in.
.v5EnvVarFolderProperties <- c(
  "dataFolder",
  "modelFolder",
  "populationsFolder",
  "outputFolder"
)

# Write the environment variables a working folder names the esqlabsR 5 way as
# `${NAME}`, the way a v6 project names them.
#
# esqlabsR 5 splits a folder value at `/` and replaces each part that is the
# name of a set environment variable by its value, except a part containing
# "path" (so the `PATH` variable of Windows is never read). A v6 project reads
# only `${NAME}`, so each such part becomes `${NAME}`. The project then resolves
# the folder the same way esqlabsR 5 did, and a colleague's own value of the
# variable is used on their computer. A part that is not a valid variable name
# for `${NAME}` is kept as written.
#
# esqlabsR 5 reads `populationsFolder` inside the configurations folder, unless
# the variable makes it an absolute path, while a v6 project reads it from the
# project folder. So a rewritten `populationsFolder` whose value is relative is
# written under the configurations folder (`Configurations/${POPCSV}`).
#
# @param table The property table.
# @param projectDir The project folder.
# @param configsFolder The configurations folder, or `NULL`.
# @returns `list(values, rewrites)`: the `Value` column with the rewritten
#   folders, and a data frame of the rewrites (`property`, `from`, `to`).
# @keywords internal
# @noRd
.v5EnvVarFolders <- function(table, projectDir, configsFolder) {
  values <- table$Value
  folder <- table$Property %in%
    .v5EnvVarFolderProperties &
    !vapply(values, .isBlankCell, logical(1))
  values[folder] <- vapply(
    values[folder],
    .v5EnvVarSegments,
    character(1),
    USE.NAMES = FALSE
  )
  configsRelative <- if (is.null(configsFolder)) {
    "."
  } else {
    as.character(fs::path_rel(configsFolder, projectDir))
  }
  populations <- which(
    table$Property == "populationsFolder" & folder & values != table$Value
  )
  for (i in populations) {
    if (
      configsRelative != "." &&
        !fs::is_absolute_path(.replaceEnvVarPath(values[[i]]))
    ) {
      values[[i]] <- paste(configsRelative, values[[i]], sep = "/")
    }
  }
  changed <- folder & values != table$Value
  list(
    values = values,
    rewrites = data.frame(
      property = table$Property[changed],
      from = table$Value[changed],
      to = values[changed],
      stringsAsFactors = FALSE
    )
  )
}

# One folder value with each part that names a set environment variable
# written as `${NAME}`; see `.v5EnvVarFolders()`.
#
# @keywords internal
# @noRd
.v5EnvVarSegments <- function(value) {
  segments <- strsplit(value, "/", fixed = TRUE)[[1]]
  for (i in seq_along(segments)) {
    segment <- segments[[i]]
    if (
      !grepl("^[A-Za-z_][A-Za-z0-9_]*$", segment) ||
        grepl("path", segment, ignore.case = TRUE)
    ) {
      next
    }
    if (nzchar(Sys.getenv(segment))) {
      segments[[i]] <- paste0("${", segment, "}")
    }
  }
  rewritten <- paste(segments, collapse = "/")
  # `strsplit()` drops the empty part after a trailing `/`.
  if (endsWith(value, "/")) {
    rewritten <- paste0(rewritten, "/")
  }
  rewritten
}

# Resolve the configurations folder, which has to be inside the project folder:
# the esqlabsR 5 workbooks in it move into `esqlabsR5/`, keeping their path
# inside the project.
#
# @returns The absolute folder, or NULL when the project names none.
# @keywords internal
# @noRd
.v5ConfigurationsFolder <- function(value, projectDir, .call) {
  rlang::local_error_call(.call)
  if (is.null(value)) {
    return(NULL)
  }
  if (.declaresEnvVarPath(value) || .pathEscapesRoot(value, projectDir)) {
    cli::cli_abort(.esqlabsR5Messages$configurationsFolderOutside(value))
  }
  .absoluteAgainstRoot(value, projectDir)
}

# Give the working folders the values a v6 project reads them by, and refuse a
# folder outside the project folder, which a v6 project cannot name except
# through an environment variable.
#
# @keywords internal
# @noRd
.v5WorkingFolders <- function(table, projectDir, configsFolder, .call) {
  rlang::local_error_call(.call)
  populations <- which(table$Property == "populationsFolder")
  if (length(populations) > 0L) {
    table$Value[populations] <- vapply(
      table$Value[populations],
      .v5ResolvePopulationsFolder,
      character(1),
      projectDir = projectDir,
      configsFolder = configsFolder,
      USE.NAMES = FALSE
    )
  }

  outside <- vapply(
    seq_len(nrow(table)),
    function(i) {
      value <- table$Value[[i]]
      table$Property[[i]] %in%
        .v5FolderProperties &&
        !.isBlankCell(value) &&
        !.declaresEnvVarPath(value) &&
        .pathEscapesRoot(value, projectDir)
    },
    logical(1)
  )
  if (any(outside)) {
    cli::cli_abort(.esqlabsR5Messages$foldersOutside(
      table$Property[outside],
      table$Value[outside]
    ))
  }
  table
}

# Point `populationsFolder` at the folder that holds the csv files.
#
# esqlabsR 5 reads `populationsFolder` as a folder under the configurations
# folder (`PopulationsCSV`), while a v6 project reads every working folder from
# the project folder. When the folder is under the configurations folder, the
# value becomes its path from the project folder, also when the project folder
# has a folder of the same name, which esqlabsR 5 did not read. Any other value
# is kept as written.
#
# @param value The `populationsFolder` value.
# @param projectDir The project folder.
# @param configsFolder The resolved configurations folder, or NULL.
# @returns The value the v6 project holds.
# @keywords internal
# @noRd
.v5ResolvePopulationsFolder <- function(value, projectDir, configsFolder) {
  if (
    .isBlankCell(value) ||
      is.null(configsFolder) ||
      .declaresEnvVarPath(value) ||
      fs::is_absolute_path(value)
  ) {
    return(value)
  }
  underConfigs <- fs::path(configsFolder, value)
  if (!fs::dir_exists(underConfigs)) {
    return(value)
  }
  relative <- as.character(fs::path_rel(underConfigs, projectDir))
  if (.pathEscapesRoot(relative, projectDir)) {
    return(value)
  }
  relative
}

# Where each section workbook is, `list(name, path)` by property: the file the
# project names, or the usual name, under the configurations folder. A file name
# that climbs out of the configurations folder aborts naming the property.
#
# @keywords internal
# @noRd
.v5SectionTargets <- function(props, configsFolder, .call) {
  rlang::local_error_call(.call)
  if (is.null(configsFolder)) {
    return(list())
  }
  targets <- list()
  for (property in names(.v5SectionWorkbooks)) {
    name <- props(property) %||% .v5SectionWorkbooks[[property]]
    if (.pathEscapesRoot(name, configsFolder)) {
      cli::cli_abort(messages$projectPathEscapesRoot(
        property,
        name,
        configsFolder
      ))
    }
    targets[[property]] <- list(
      name = name,
      path = .absoluteAgainstRoot(name, configsFolder)
    )
  }
  targets
}

# A `Property -> Value` lookup over the property sheet, returning NULL for a
# property the sheet has no row for or leaves blank.
#
# @keywords internal
# @noRd
.v5PropertyLookup <- function(properties) {
  values <- stats::setNames(
    as.character(properties$Value),
    as.character(properties$Property)
  )
  function(name) {
    if (!(name %in% names(values))) {
      return(NULL)
    }
    value <- values[[name]]
    if (.isBlankCell(value)) NULL else value
  }
}

# Add a row to the property table for each workbook the project read under its
# usual name without naming it, so the converted project names it and
# `exportProjectToExcel()` writes it under that name.
#
# @param table The property table.
# @param used The workbooks of the project, `list(name, path)` by property.
# @keywords internal
# @noRd
.v5DeclareWorkbooks <- function(table, used) {
  for (property in setdiff(names(used), table$Property)) {
    table <- rbind(
      table,
      data.frame(
        Property = property,
        Value = used[[property]]$name,
        stringsAsFactors = FALSE
      )
    )
  }
  table
}

# The fields of a v6 project that come from the property sheet: the working
# folders and data files in `filePaths`, the configurations folder and the
# workbook names in `excel`, and the project's name and description if the sheet
# has them.
#
# `modelFolder` gets its v6 name, `simulationsFolder`. esqlabsR 5 reads only
# `modelFolder`, so its value wins over a `simulationsFolder` row the sheet may
# also have.
#
# @param table The property table.
# @keywords internal
# @noRd
.v5ProjectContainer <- function(table) {
  if ("modelFolder" %in% table$Property) {
    table <- table[table$Property != "simulationsFolder", , drop = FALSE]
    table$Property[table$Property == "modelFolder"] <- "simulationsFolder"
  }
  props <- .v5PropertyLookup(table)
  table <- table[
    !(table$Property %in% c("esqlabsRVersion", "name", "description")),
    ,
    drop = FALSE
  ]
  values <- stats::setNames(as.list(table$Value), table$Property)
  isWorkbook <- names(values) %in% .excelFilePathFields
  list(
    schemaVersion = "2.0",
    esqlabsRVersion = as.character(utils::packageVersion("esqlabsR")),
    name = props("name"),
    description = props("description"),
    filePaths = values[!isWorkbook],
    excel = values[isWorkbook]
  )
}

# Report the workbooks the conversion did not read: those the property sheet
# names that are not there, and those in the configurations folder that the
# project does not use, such as a copy of a workbook.
#
# @param missing The names of the workbooks that are not there.
# @param configsFolder The configurations folder.
# @param read The workbooks the conversion read.
# @keywords internal
# @noRd
.v5WarnUnreadWorkbooks <- function(missing, configsFolder, read) {
  if (length(missing) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$missingWorkbooks(missing),
      class = "esqlabsR_convertMissingWorkbooks"
    )
  }
  unused <- .unconsumedExcelWorkbooks(configsFolder, read)
  if (length(unused) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$unusedWorkbooks(unused),
      class = "esqlabsR_convertUnusedWorkbooks"
    )
  }
  invisible(NULL)
}

# The project's experimental data as an observed-data source: the `dataFile`
# workbook in `dataFolder`, with all its sheets.
#
# @param props The property lookup, with the folder values of the v6 project.
# @param projectDir The project folder.
# @param .call The frame an abort is attributed to.
# @returns `list(sources, sheets, path)`: the `observedDataSources` section, the
#   sheets of the data workbook and its path. Empty when the project names no
#   data workbook, or, with a warning, when it is not there.
# @keywords internal
# @noRd
.v5ObservedData <- function(props, projectDir, .call) {
  rlang::local_error_call(.call)
  dataFile <- props("dataFile")
  if (is.null(dataFile)) {
    return(list())
  }
  dataFolder <- .resolvePathValue(props("dataFolder") %||% ".", projectDir)
  if (.pathEscapesRoot(dataFile, dataFolder)) {
    cli::cli_abort(.esqlabsR5Messages$dataFileOutside(dataFile))
  }
  path <- .absoluteAgainstRoot(dataFile, as.character(fs::path_abs(dataFolder)))
  if (!file.exists(path)) {
    cli::cli_warn(
      .esqlabsR5Messages$missingDataFile(dataFile),
      class = "esqlabsR_convertMissingDataFile"
    )
    return(list())
  }
  sheets <- .excelWorkbookSheets(path, call = .call)
  # `file` and `importerConfiguration` are paths from the data folder.
  id <- .observedDataIdFromFile(dataFile)
  source <- .v5DropNulls(list(
    id = id,
    type = "excel",
    file = dataFile,
    sheets = as.list(sheets),
    importerConfiguration = props("dataImporterConfigurationFile")
  ))
  list(
    sources = stats::setNames(list(source), id),
    sheets = sheets,
    path = path
  )
}

# Report what the conversion did: where the esqlabsR 5 workbooks went, what the
# project holds, what was changed or left out without a warning, and what to do
# next. The messages carry the class `esqlabsR_conversionSummary`.
#
# @param plan The plan the conversion followed.
# @param jsonPath The `Project.json` it wrote.
# @keywords internal
# @noRd
.v5InformConversion <- function(plan, jsonPath) {
  inform <- function(message) {
    cli::cli_inform(message, class = "esqlabsR_conversionSummary")
  }
  inform(.esqlabsR5Messages$converted(
    .readablePath(file.path(plan$projectDir, .esqlabsR5Folder))
  ))
  # The counts `print()` shows, which go to stdout, on the message stream like
  # the rest of the summary.
  cli::cli_verbatim(utils::capture.output(print(plan$project$definitions)))
  rewrites <- plan$envVarRewrites
  if (nrow(rewrites) > 0L) {
    inform(.esqlabsR5Messages$envVarFolders(
      rewrites$property,
      rewrites$from,
      rewrites$to
    ))
  }
  if (length(plan$renamedPopulations$from) > 0L) {
    inform(.esqlabsR5Messages$renamedCsvPopulations(
      plan$renamedPopulations$from,
      plan$renamedPopulations$to
    ))
  }
  if (length(plan$droppedSheets) > 0L) {
    inform(.esqlabsR5Messages$droppedSheets(plan$droppedSheets))
  }
  if (length(plan$unknownColumns) > 0L) {
    inform(.esqlabsR5Messages$unknownColumns(plan$unknownColumns))
  }
  inform(.esqlabsR5Messages$nextSteps(.readablePath(jsonPath)))
  invisible(NULL)
}

# Move the esqlabsR 5 files into `esqlabsR5/` and write the v6 project. On an
# error or an interrupt, the folder is put back as it was and the condition goes
# on to the caller.
#
# @returns The path to the `Project.json` written.
# @keywords internal
# @noRd
.v5ApplyConversion <- function(plan, .call = rlang::caller_env()) {
  projectDir <- plan$projectDir
  definitionsDir <- file.path(projectDir, "definitions")
  state <- rlang::env(
    projectDir = projectDir,
    moved = character(),
    createdDirs = character(),
    # `NULL` when there is nothing of that name, so the restore removes it.
    definitionsBefore = if (file.exists(definitionsDir)) {
      list.files(
        definitionsDir,
        recursive = TRUE,
        all.files = TRUE,
        include.dirs = TRUE
      )
    }
  )
  done <- FALSE
  on.exit(
    if (!done) {
      .v5RestoreFolder(state)
    },
    add = TRUE
  )

  jsonPath <- tryCatch(
    {
      # Each step is recorded before it is taken, so an interrupt between the
      # two still leaves it for the restore, which skips what did not happen.
      for (from in plan$moves) {
        to <- file.path(
          projectDir,
          .esqlabsR5Folder,
          fs::path_rel(from, projectDir)
        )
        .v5CreateDir(dirname(to), state)
        state$moved[[from]] <- to
        fs::file_move(from, to)
      }
      .writeProjectTree(
        plan$project,
        projectDir,
        containerPath = file.path(projectDir, "Project.json")
      )
    },
    error = function(e) {
      cli::cli_abort(
        .esqlabsR5Messages$changeFailed(),
        parent = e,
        call = .call
      )
    }
  )
  done <- TRUE
  jsonPath
}

# Create `dir` and the folders above it that do not exist, recording each one
# before it is created so a restore can remove it again.
#
# @keywords internal
# @noRd
.v5CreateDir <- function(dir, state) {
  missing <- character()
  while (!dir.exists(dir)) {
    missing <- c(dir, missing)
    dir <- dirname(dir)
  }
  for (folder in missing) {
    state$createdDirs <- c(state$createdDirs, folder)
    dir.create(folder)
  }
  invisible(NULL)
}

# Put the project folder back as it was before the conversion: remove what the
# conversion wrote, move the esqlabsR 5 files back, and remove the
# folders the conversion created. Each step goes ahead when an earlier one
# fails, so as much as possible is restored; a file that cannot be moved back is
# named in a warning, and the folder holding it is kept.
#
# @keywords internal
# @noRd
.v5RestoreFolder <- function(state) {
  projectDir <- state$projectDir
  unlink(file.path(projectDir, "Project.json"))
  definitionsDir <- file.path(projectDir, "definitions")
  if (is.null(state$definitionsBefore)) {
    unlink(definitionsDir, recursive = TRUE)
  } else if (dir.exists(definitionsDir)) {
    added <- setdiff(
      list.files(
        definitionsDir,
        recursive = TRUE,
        all.files = TRUE,
        include.dirs = TRUE
      ),
      state$definitionsBefore
    )
    # Deepest first, so a folder is empty by the time it is removed.
    for (path in rev(sort(added))) {
      unlink(file.path(definitionsDir, path), recursive = TRUE)
    }
  }

  notRestored <- character()
  for (from in names(state$moved)) {
    # A move recorded but not taken left the file where it was. A link that
    # does not reach its file from `esqlabsR5/` still has to move back.
    moved <- state$moved[[from]]
    if (!file.exists(moved) && !nzchar(Sys.readlink(moved))) {
      next
    }
    restored <- tryCatch(
      {
        fs::file_move(state$moved[[from]], from)
        TRUE
      },
      error = function(e) FALSE
    )
    if (!restored) {
      notRestored <- c(notRestored, from)
    }
  }
  for (dir in rev(state$createdDirs)) {
    isEmpty <- length(list.files(dir, all.files = TRUE, no.. = TRUE)) == 0L
    if (dir.exists(dir) && isEmpty) {
      unlink(dir, recursive = TRUE)
    }
  }
  if (length(notRestored) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$restoreIncomplete(
        as.character(fs::path_rel(notRestored, projectDir))
      ),
      class = "esqlabsR_convertRestoreIncomplete"
    )
  }
  invisible(NULL)
}

# Parameter sets ----
#
# esqlabsR 5 keeps parameter sets in three workbooks: every sheet of the
# model-parameters workbook, every sheet of the individuals workbook but the
# biometrics one (a sheet named after an individual is that individual's own
# set), and every sheet of the applications workbook (one per application
# protocol). A v6 project has a section for each of the three kinds, and an
# individual and an application name the sets they use.

# Read the parameter sets of the three workbooks, with the individuals and the
# applications that use them.
#
# The three workbooks had a sheet namespace each, while the parameter sets of a
# v6 project share one list of ids, so a sheet name can be taken by an earlier
# workbook, in the order they are read here: the later set is renamed, and the
# references to it follow (see `.v5RenameParameterSets()`). Only scenarios name
# sheets of the model-parameters workbook and protocols, so the new names of
# both are returned for `.v5RenameScenarioReferences()`.
#
# @param modelParamsFile,individualsFile,applicationsFile The workbooks, `NULL`
#   for one the project does not have.
# @param scenarios The scenario records.
# @param .call The frame an abort is attributed to.
# @returns A list: `workbooks`, what was read from each workbook by property;
#   and `modelParameterNames` and `protocolNames`, the new names of the
#   model-parameters sheets and of the protocols by their old ones.
# @keywords internal
# @noRd
.v5ReadParameterWorkbooks <- function(
  modelParamsFile,
  individualsFile,
  applicationsFile,
  scenarios,
  .call = NULL
) {
  taken <- character()
  workbooks <- list()
  modelParameterNames <- character()
  protocolNames <- character()

  if (!is.null(modelParamsFile)) {
    parsed <- .v5ParseParameterSheets(modelParamsFile)
    renamed <- .v5RenameParameterSets(parsed$sets, taken, modelParamsFile)
    taken <- renamed$taken
    modelParameterNames <- renamed$newNames
    workbooks$modelParamsFile <- list(
      sections = list(parameterSets = .withoutPlaceholderSet(renamed$sets)),
      unknownColumns = parsed$unknownColumns
    )
  }
  if (!is.null(individualsFile)) {
    workbooks$individualsFile <- .v5ReadIndividualsWorkbook(
      individualsFile,
      taken,
      scenarios,
      .call
    )
    taken <- workbooks$individualsFile$taken
  }
  if (!is.null(applicationsFile)) {
    workbooks$applicationsFile <- .v5ReadApplicationsWorkbook(
      applicationsFile,
      taken
    )
    protocolNames <- workbooks$applicationsFile$protocolNames
  }

  list(
    workbooks = workbooks,
    modelParameterNames = modelParameterNames,
    protocolNames = protocolNames
  )
}

# Read the parameter sheets of an esqlabsR 5 workbook.
#
# esqlabsR 5 opens only the sheets a scenario, an individual or a protocol
# names, so its workbooks often keep a notes, organ-list or fit-bounds sheet
# beside the parameter sheets. Such a sheet is recognized by its columns and
# skipped with a warning, and so is a row whose `Value` is text (a fit-bounds
# sheet copied from a parameter sheet holds `lower` and `upper` there).
#
# @param filePath The workbook.
# @param sheetNames The sheets to read, all by default.
# @returns `list(sets, unknownColumns)`, both by sheet name: `sets` holds only
#   the sheets that are parameter sheets, with one `list(containerPath,
#   parameterName, value, units)` per row; `unknownColumns` their other filled
#   columns.
# @keywords internal
# @noRd
.v5ParseParameterSheets <- function(
  filePath,
  sheetNames = readxl::excel_sheets(filePath)
) {
  sets <- list()
  unknownColumns <- list()
  skipped <- character()
  # Parallel accumulators for the skipped rows, so one warning covers the whole
  # workbook rather than one per row.
  badSheets <- character()
  badRows <- integer()
  badValues <- character()
  for (sheet in sheetNames) {
    df <- readExcel(filePath, sheet = sheet)
    # The check belongs to the sheet, not the cell: a missing column reads as
    # `NULL`, which the row loop below would turn into an empty `containerPath`
    # / `parameterName` and a value-less entry rather than an error, so guarding
    # per cell would trade a loud abort for a silently corrupted section.
    if (!all(.parameterSheetColumns %in% names(df))) {
      skipped <- c(skipped, sheet)
      next
    }
    # Where each kept row sits in the workbook, so a row reported to the user can
    # be found there. Blank rows were dropped on read, which makes `i` untrue as a
    # workbook coordinate; the fallback covers a frame with no such record.
    sheetRow <- attr(df, "sheetRow") %||% seq_len(nrow(df))
    entries <- list()
    # A row with text only beside the parameter columns, such as a remark in a
    # comment column, is no parameter.
    blank <- Reduce(`&`, lapply(df[.parameterSheetColumns], .blankColumnCells))
    for (i in which(!blank)) {
      value <- df[["Value"]][[i]]
      if (.isUnusableNumericCell(value)) {
        badSheets <- c(badSheets, sheet)
        # +1 for the header, so the number is the row Excel shows.
        badRows <- c(badRows, sheetRow[[i]] + 1L)
        badValues <- c(badValues, as.character(value))
        next
      }
      units <- as.character(df[["Units"]][[i]])
      entries[[length(entries) + 1L]] <- list(
        containerPath = as.character(df[["Container Path"]][[i]]),
        parameterName = as.character(df[["Parameter Name"]][[i]]),
        # A blank cell stays an absent value.
        value = if (.isBlankCell(value)) NA_real_ else as.numeric(value),
        units = if (.isBlankCell(units)) NULL else units
      )
    }
    # A sheet that had rows but kept none describes no parameter at all, so it is
    # left out rather than becoming an empty parameter set, and nothing refers to
    # it. A header-only sheet is a different thing, a real set that happens to be
    # empty, and still comes through.
    if (any(!blank) && length(entries) == 0L) {
      next
    }
    sets[[sheet]] <- entries
    unknownColumns[[sheet]] <- .v5UnknownColumns(df, .parameterSheetColumns)
  }
  if (length(skipped) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$skippedNonParameterSheets(filePath, skipped),
      class = "esqlabsR_convertSkippedNonParameterSheets"
    )
  }
  if (length(badRows) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$skippedNonNumericRows(
        filePath,
        badSheets,
        badRows,
        badValues
      ),
      class = "esqlabsR_convertSkippedNonNumericRows"
    )
  }
  list(sets = sets, unknownColumns = unknownColumns)
}

# The longest sheet name Excel allows.
.v5MaxSheetName <- 31L

# A sheet name for a parameter set whose id is not yet taken.
#
# The name is kept when its canonical id is free. Otherwise `_2`, `_3`, ... is
# added, as `.v5UniqueImportedId()` adds it to an id, cutting the name so the
# result still fits an Excel sheet name, which `exportProjectToExcel()` makes of
# the id. The check is on the canonical id,
# because two names that canonicalize alike (`Rat`, `rat`) become one id.
#
# @param name The sheet name.
# @param taken The canonical ids already taken.
# @returns The name whose canonical id the set gets.
# @keywords internal
# @noRd
.v5UniqueSheetName <- function(name, taken) {
  if (!(.canonicalizeOneId(name) %in% taken)) {
    return(name)
  }
  n <- 1L
  repeat {
    n <- n + 1L
    suffix <- paste0("_", n)
    candidate <- paste0(
      substr(name, 1L, .v5MaxSheetName - nchar(suffix)),
      suffix
    )
    if (!(.canonicalizeOneId(candidate) %in% taken)) {
      return(candidate)
    }
  }
}

# Rename the sets of one workbook whose id a set of an earlier workbook, or an
# earlier sheet of the same workbook, already took.
#
# Before 6.0.0 the model-parameters, individuals and applications workbooks were
# three namespaces, so the same sheet name in two of them is legitimate; in one
# workbook, two sheet names that canonicalize alike are too. The set read first
# keeps the id, the later one is renamed (`Indiv1` -> `Indiv1_2`), and a
# warning names each rename and the workbook.
#
# @param sets The sets of one workbook, by sheet name.
# @param taken The canonical ids of the sets read so far.
# @param source The workbook `sets` was read from, named in the warning.
# @returns `list(sets, newNames, taken)`: `sets` by their new sheet names, a
#   named character vector mapping every old sheet name to the new one, which
#   `.v5ApplyNewNames()` applies to the references to the workbook's sheets, and
#   `taken` with the ids of `sets` added.
# @keywords internal
# @noRd
.v5RenameParameterSets <- function(sets, taken, source) {
  oldNames <- names(sets)
  newNames <- character(length(sets))
  for (i in seq_along(sets)) {
    newNames[[i]] <- .v5UniqueSheetName(oldNames[[i]], taken)
    taken <- c(taken, .canonicalizeOneId(newNames[[i]]))
  }

  renamed <- newNames != oldNames
  if (any(renamed)) {
    rendered <- .canonicalizedIdBullets(oldNames[renamed], newNames[renamed])
    rendered$envir$sourceLabel <- basename(source)
    rendered$envir$renamedCount <- sum(renamed)
    cli::cli_warn(
      .esqlabsR5Messages$renamedParameterSets(rendered$bullets),
      .envir = rendered$envir,
      class = "esqlabsR_convertRenamedParameterSets"
    )
  }

  list(
    sets = stats::setNames(sets, newNames),
    newNames = stats::setNames(newNames, oldNames),
    taken = taken
  )
}

# Point parameter-set references at the sets `.v5RenameParameterSets()` renamed.
#
# A reference means the sheet with exactly its name, as in esqlabsR 5: `Dose A`
# and `Dose_A` are two sheets, although both names give the id `dose_a`. Only a
# reference that is the name of no sheet is matched on the canonical id, so a
# cell with `indiv1` names the sheet `Indiv1`.
#
# @param ids Referenced sheet names.
# @param newNames Named character vector, old sheet name -> new sheet name.
# @returns `ids` with each reference to a renamed sheet replaced.
# @keywords internal
# @noRd
.v5ApplyNewNames <- function(ids, newNames) {
  if (length(newNames) == 0L || length(ids) == 0L) {
    return(ids)
  }
  canonical <- function(x) {
    vapply(x, .canonicalizeOneId, character(1), USE.NAMES = FALSE)
  }
  ids <- as.character(ids)
  oldNames <- names(newNames)
  sheet <- match(ids, oldNames)
  inexact <- is.na(sheet)
  sheet[inexact] <- match(canonical(ids[inexact]), canonical(oldNames))
  renamed <- !is.na(sheet) & newNames[sheet] != oldNames[sheet]
  ids[renamed] <- unname(newNames[sheet[renamed]])
  ids
}

# Point the parameter sets and the application of each scenario at the renamed
# sheets.
#
# @param scenarios The scenario records.
# @param modelParameterNames,protocolNames Named character vectors, old name ->
#   new name.
# @keywords internal
# @noRd
.v5RenameScenarioReferences <- function(
  scenarios,
  modelParameterNames,
  protocolNames
) {
  lapply(scenarios, function(scenario) {
    scenario["parameterSets"] <- list(.v5ApplyNewNames(
      scenario$parameterSets,
      modelParameterNames
    ))
    scenario["application"] <- list(.v5ApplyNewNames(
      scenario$application,
      protocolNames
    ))
    scenario
  })
}

# Drop the references to sheets of a workbook that are not parameter sheets.
#
# A `ParameterSets` cell names sheets of its own workbook, so a sheet that did
# not parse as a parameter set leaves a reference to a set that does not exist.
# Only those references are dropped; the cell may also name a set of another
# workbook. Matched on the canonical id.
#
# @param refs Referenced parameter-set ids.
# @param skippedSheets The sheets of the workbook that are not parameter sheets.
# @returns `refs` without the dropped references.
# @keywords internal
# @noRd
.v5DropSkippedSheetRefs <- function(refs, skippedSheets) {
  if (length(refs) == 0L || length(skippedSheets) == 0L) {
    return(refs)
  }
  skipped <- vapply(skippedSheets, .canonicalizeOneId, character(1))
  refs[!(vapply(refs, .canonicalizeOneId, character(1)) %in% skipped)]
}

# The columns of the `IndividualBiometrics` sheet the conversion reads.
.v5BiometricsColumns <- c(
  "IndividualId",
  "Species",
  "Population",
  "Gender",
  "Weight [kg]",
  "Height [cm]",
  "Age [year(s)]",
  "Seed",
  "Protein Ontogenies",
  "Protein",
  "Ontogeny",
  "ParameterSets",
  "Individual Parameter Sets"
)

# The individuals of the `IndividualBiometrics` sheet, and the individual
# parameter sets, which are the other sheets of the workbook. Each individual
# uses the sets its `ParameterSets` cell names and the set named after it.
#
# @param file The esqlabsR 5 individuals workbook.
# @param taken The canonical ids of the parameter sets read so far.
# @param scenarios The scenario records.
# @param .call The frame an abort is attributed to.
# @returns `list(sections, unknownColumns, taken)`, `taken` with the ids of this
#   workbook added.
# @keywords internal
# @noRd
.v5ReadIndividualsWorkbook <- function(file, taken, scenarios, .call = NULL) {
  sheetNames <- readxl::excel_sheets(file)
  paramSheetNames <- setdiff(sheetNames, "IndividualBiometrics")
  parsed <- .v5ParseParameterSheets(file, sheetNames = paramSheetNames)
  setSheetNames <- names(parsed$sets)
  renamed <- .v5RenameParameterSets(parsed$sets, taken, file)
  read <- list(
    sections = list(individualParameterSets = renamed$sets),
    unknownColumns = parsed$unknownColumns,
    taken = renamed$taken
  )
  if (!("IndividualBiometrics" %in% sheetNames)) {
    return(read)
  }

  biometrics <- .v5TypedColumns(
    .v5DropRowsWithoutId(
      readExcel(file, sheet = "IndividualBiometrics"),
      "IndividualId"
    ),
    "IndividualBiometrics",
    file,
    numbers = c("Weight [kg]", "Height [cm]", "Age [year(s)]", "Seed")
  )
  .v5RequireColumns(
    biometrics,
    c("IndividualId", "Species", "Population"),
    "IndividualBiometrics",
    file,
    .call
  )
  read$unknownColumns$IndividualBiometrics <- .v5UnknownColumns(
    biometrics,
    .v5BiometricsColumns
  )
  skippedSheets <- setdiff(paramSheetNames, setSheetNames)
  ids <- biometrics$IndividualId
  .v5RequireUniqueIds(
    ids,
    "IndividualId",
    "IndividualBiometrics",
    file,
    .call
  )
  declared <- lapply(seq_along(ids), function(i) {
    .parseCommaListToArray(.v5CellValue(biometrics, "ParameterSets", i))
  })
  .v5WarnUnparametrizedIndividuals(ids, declared, skippedSheets, file)
  .v5WarnUndefinedIndividualSheets(ids, setSheetNames, scenarios, file)
  .v5WarnIndividualParameterSetsColumn(biometrics, ids, file)

  read$sections$individuals <- lapply(seq_along(ids), function(i) {
    cells <- .v5RowReader(biometrics, i)
    refs <- .v5DropSkippedSheetRefs(declared[[i]], skippedSheets)
    # The sheet named exactly like the individual is the individual's own set,
    # as in esqlabsR 5.
    refs <- unique(.v5ApplyNewNames(
      c(refs, intersect(ids[[i]], setSheetNames)),
      renamed$newNames
    ))
    .v5DropNulls(list(
      id = ids[[i]],
      species = cells$text("Species"),
      population = cells$text("Population"),
      # `UNKNOWN` is the only gender PK-Sim has for some animal species.
      gender = cells$text("Gender") %||% "UNKNOWN",
      weight = cells$number("Weight [kg]"),
      height = cells$number("Height [cm]"),
      age = cells$number("Age [year(s)]"),
      seed = cells$number("Seed"),
      proteinOntogenies = .v5ProteinOntogenies(cells, "individual", ids[[i]]),
      parameterSets = if (length(refs) > 0L) as.list(refs)
    ))
  })
  read
}

# The applications and the application parameter sets of the applications
# workbook.
#
# esqlabsR 5 has one sheet per protocol, so each sheet that is a parameter set
# becomes an application of the same name that uses it. In a workbook that has
# an `ApplicationProtocols` sheet, that sheet lists the applications, and the
# other sheets are the parameter sets they name.
#
# @param file The esqlabsR 5 applications workbook.
# @param taken The canonical ids of the parameter sets read so far.
# @returns `list(sections, unknownColumns, protocolNames)`, `protocolNames` with
#   the new names of the protocols by their old ones.
# @keywords internal
# @noRd
.v5ReadApplicationsWorkbook <- function(file, taken) {
  sheetNames <- readxl::excel_sheets(file)
  paramSheetNames <- setdiff(sheetNames, "ApplicationProtocols")
  parsed <- .v5ParseParameterSheets(file, sheetNames = paramSheetNames)
  renamed <- .v5RenameParameterSets(parsed$sets, taken, file)
  read <- list(
    sections = list(applicationParameterSets = renamed$sets),
    unknownColumns = parsed$unknownColumns,
    protocolNames = character()
  )

  if ("ApplicationProtocols" %in% sheetNames) {
    protocols <- .v5TextIds(
      .v5DropRowsWithoutId(
        readExcel(file, sheet = "ApplicationProtocols"),
        "ApplicationId"
      ),
      c("ApplicationId", "ParameterSets")
    )
    skippedSheets <- setdiff(paramSheetNames, names(parsed$sets))
    sets <- lapply(seq_len(nrow(protocols)), function(i) {
      refs <- .parseCommaListToArray(.v5CellValue(
        protocols,
        "ParameterSets",
        i
      ))
      refs <- .v5DropSkippedSheetRefs(refs, skippedSheets)
      .v5ApplyNewNames(refs, renamed$newNames)
    })
    ids <- as.character(protocols[["ApplicationId"]])
    read$unknownColumns$ApplicationProtocols <- .v5UnknownColumns(
      protocols,
      c("ApplicationId", "ParameterSets")
    )
  } else {
    read$protocolNames <- .v5ProtocolNames(names(parsed$sets), file)
    ids <- unname(read$protocolNames)
    sets <- as.list(names(renamed$sets))
  }
  read$sections$applications <- stats::setNames(
    lapply(sets, function(refs) {
      if (length(refs) > 0L) list(parameterSets = as.list(refs)) else list()
    }),
    ids
  )
  read
}

# The id of each protocol: the name of its sheet, or, when an earlier sheet name
# gives the same id (`IV 5mg`, `IV_5mg`), that name with `_2`, `_3`, ...
#
# @param sheetNames The protocol sheets.
# @param file The workbook, named in the warning.
# @returns Named character vector, sheet name -> protocol id.
# @keywords internal
# @noRd
.v5ProtocolNames <- function(sheetNames, file) {
  ids <- character(length(sheetNames))
  taken <- character()
  for (i in seq_along(sheetNames)) {
    ids[[i]] <- .v5UniqueSheetName(sheetNames[[i]], taken)
    taken <- c(taken, .canonicalizeOneId(ids[[i]]))
  }
  renamed <- ids != sheetNames
  if (any(renamed)) {
    cli::cli_warn(
      .esqlabsR5Messages$renamedProtocols(
        basename(file),
        sheetNames[renamed],
        ids[renamed]
      ),
      class = "esqlabsR_convertRenamedProtocols"
    )
  }
  stats::setNames(ids, sheetNames)
}

# Report the sets an `Individual Parameter Sets` cell names besides the
# individual's own sheet.
#
# esqlabsR 5 does not read the column: it applies to an individual the sheet
# named after it, which the converted individual names too.
# Any other set the cell names was never applied, so it is not linked either,
# and is named here, since a modeler may have expected it to be.
#
# @param biometrics The `IndividualBiometrics` sheet.
# @param ids The `IndividualId` cells.
# @param file The workbook, named in the warning.
# @keywords internal
# @noRd
.v5WarnIndividualParameterSetsColumn <- function(biometrics, ids, file) {
  column <- "Individual Parameter Sets"
  if (!(column %in% names(biometrics))) {
    return(invisible(NULL))
  }
  namedIds <- character()
  namedSets <- character()
  for (i in seq_along(ids)) {
    sets <- .parseCommaListToArray(.v5CellValue(biometrics, column, i))
    own <- .canonicalizeOneId(ids[[i]])
    other <- sets[vapply(sets, .canonicalizeOneId, character(1)) != own]
    namedIds <- c(namedIds, rep(ids[[i]], length(other)))
    namedSets <- c(namedSets, other)
  }
  if (length(namedIds) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    .esqlabsR5Messages$individualParameterSetsColumn(file, namedIds, namedSets),
    class = "esqlabsR_convertIndividualParameterSets"
  )
}

# Report the individuals a skipped sheet leaves without their parameter set.
#
# A sheet of the individuals workbook that is not a parameter sheet is reported
# on its own (`.v5ParseParameterSheets()`), but not what it costs: an
# individual parametrized through that sheet, by its name or through its
# `ParameterSets` cell, is converted without the set, and the project still
# validates.
#
# @param ids The `IndividualId` cells.
# @param declared The sets each individual's `ParameterSets` cell names.
# @param skippedSheets The sheets of the workbook that are not parameter sheets.
# @param file The workbook, named in the warning.
# @keywords internal
# @noRd
.v5WarnUnparametrizedIndividuals <- function(
  ids,
  declared,
  skippedSheets,
  file
) {
  if (length(ids) == 0L || length(skippedSheets) == 0L) {
    return(invisible(NULL))
  }
  skipped <- vapply(skippedSheets, .canonicalizeOneId, character(1))
  lostIds <- character()
  lostSheets <- character()
  for (i in seq_along(ids)) {
    named <- vapply(
      as.character(declared[[i]]),
      .canonicalizeOneId,
      character(1)
    )
    lost <- skippedSheets[skippedSheets == ids[[i]] | skipped %in% named]
    lostIds <- c(lostIds, rep(ids[[i]], length(lost)))
    lostSheets <- c(lostSheets, lost)
  }
  if (length(lostIds) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    .esqlabsR5Messages$unparametrizedIndividuals(file, lostIds, lostSheets),
    class = "esqlabsR_convertUnparametrizedIndividuals"
  )
}

# Report a parameter sheet named after an individual that the
# `IndividualBiometrics` sheet does not define.
#
# Individuals come from the biometrics rows, so such an individual is not
# converted: its sheet becomes a parameter set no individual uses, and a
# scenario naming the individual names nothing. Only a sheet named after an
# individual a scenario uses is reported, so a set that only lives in this
# workbook is not mistaken for a dropped individual.
#
# @param ids The `IndividualId` cells.
# @param setSheetNames The sheets of the workbook that are parameter sets.
# @param scenarios The scenario records.
# @param file The workbook, named in the warning.
# @keywords internal
# @noRd
.v5WarnUndefinedIndividualSheets <- function(
  ids,
  setSheetNames,
  scenarios,
  file
) {
  if (length(setSheetNames) == 0L) {
    return(invisible(NULL))
  }
  defined <- vapply(ids, .canonicalizeOneId, character(1))
  wanted <- unique(vapply(
    scenarios,
    function(scenario) {
      .canonicalizeOneId(scenario$individual %||% NA_character_)
    },
    character(1)
  ))
  sheetIds <- vapply(setSheetNames, .canonicalizeOneId, character(1))
  dropped <- setSheetNames[sheetIds %in% setdiff(wanted, defined)]
  if (length(dropped) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    .esqlabsR5Messages$undefinedIndividualSheets(file, dropped),
    class = "esqlabsR_convertUndefinedIndividualSheets"
  )
}

# Scenarios ----

# The columns a `Scenarios` sheet must have, and the ones it may have.
.v5ScenarioRequiredColumns <- c(
  "Scenario_name",
  "IndividualId",
  "PopulationId",
  "ModelParameterSheets",
  "ApplicationProtocol",
  "SimulationTime",
  "SimulationTimeUnit",
  "SteadyState",
  "SteadyStateTime",
  "SteadyStateTimeUnit",
  "ModelFile",
  "OutputPathsIds"
)
.v5ScenarioOptionalColumns <- c(
  "ReadPopulationFromCSV",
  "OverwriteFormulasInSS",
  "InitialConditions",
  "Label"
)

# The scenarios and the output paths of the scenarios workbook.
#
# @param file The esqlabsR 5 scenarios workbook, or `NULL` when the project has
#   none.
# @param .call The frame an abort is attributed to.
# @returns `list(sections, dropped, unknownColumns)`, `dropped` naming the other
#   sheets. Each scenario record has a `readsCsv` field, which
#   `.v5CsvPopulations()` takes out.
# @keywords internal
# @noRd
.v5ReadScenariosWorkbook <- function(file, .call = NULL) {
  if (is.null(file)) {
    return(list(sections = list(scenarios = list())))
  }
  sheetNames <- readxl::excel_sheets(file)
  sheets <- lapply(
    .v5ReadSheets(file, intersect(sheetNames, c("Scenarios", "OutputPaths"))),
    .v5CleanText
  )
  read <- list(
    sections = list(scenarios = list(), outputPaths = list()),
    dropped = setdiff(sheetNames, c("Scenarios", "OutputPaths")),
    unknownColumns = list(
      Scenarios = .v5UnknownColumns(
        sheets$Scenarios,
        c(.v5ScenarioRequiredColumns, .v5ScenarioOptionalColumns)
      ),
      OutputPaths = .v5UnknownColumns(
        sheets$OutputPaths,
        c("OutputPathId", "OutputPath")
      )
    )
  )
  if (!is.null(sheets$Scenarios)) {
    read$sections$scenarios <- .v5ReadScenarios(sheets$Scenarios, file, .call)
  }
  if (!is.null(sheets$OutputPaths)) {
    paths <- .v5ReadOutputPaths(sheets$OutputPaths, file)
    read$sections$outputPaths <- paths$outputPaths
    read$sections$scenarios <- lapply(
      read$sections$scenarios,
      function(scenario) {
        scenario["outputPaths"] <- list(unlist(
          lapply(scenario$outputPaths, \(id) paths$ids[[id]] %||% id)
        ))
        scenario
      }
    )
  }
  read
}

# The scenarios of a `Scenarios` sheet, one record per row that names one.
#
# @param df The sheet.
# @param file The workbook, named when the sheet cannot be read.
# @param .call The frame an abort is attributed to.
# @keywords internal
# @noRd
.v5ReadScenarios <- function(df, file, .call = NULL) {
  .v5RequireColumns(df, .v5ScenarioRequiredColumns, "Scenarios", file, .call)
  df <- .v5TypedColumns(
    .v5DropRowsWithoutId(df, "Scenario_name"),
    "Scenarios",
    file,
    numbers = "SteadyStateTime"
  )
  .v5RequireUniqueIds(
    df$Scenario_name,
    "Scenario_name",
    "Scenarios",
    file,
    .call
  )
  lapply(seq_len(nrow(df)), function(i) {
    cells <- .v5RowReader(df, i, file, .call)
    name <- cells$text("Scenario_name")
    # `list(NULL)` elements stay, so every record has every field.
    list(
      id = name,
      label = cells$text("Label") %||% .v5ScenarioLabel(name),
      individual = cells$text("IndividualId"),
      population = cells$text("PopulationId"),
      readsCsv = isTRUE(cells$flag("ReadPopulationFromCSV")),
      parameterSets = cells$values("ModelParameterSheets"),
      initialConditions = cells$values("InitialConditions"),
      application = cells$text("ApplicationProtocol"),
      simulationTime = cells$text("SimulationTime"),
      # The defaults of `addScenario()`, so a blank cell means the same as an
      # argument left out.
      simulationTimeUnit = cells$text("SimulationTimeUnit") %||% "h",
      steadyState = cells$flag("SteadyState"),
      steadyStateTime = cells$number("SteadyStateTime") %||% 1000,
      steadyStateTimeUnit = cells$text("SteadyStateTimeUnit") %||% "min",
      overwriteFormulasInSS = cells$flag("OverwriteFormulasInSS"),
      modelFile = cells$text("ModelFile"),
      outputPaths = cells$values("OutputPathsIds")
    )
  })
}

# The label of a scenario whose sheet gives none: its `Scenario_name` when
# canonicalizing it into an id changes more than its case, so the spelling
# esqlabsR 5 showed is not lost: `Aciclovir_IV-2.5mg/kg` gets the id
# `aciclovir_iv-2.5mg_kg` and the label `Aciclovir_IV-2.5mg/kg`. A name the id
# only lowercases gets no label, since the id reads the same. Wrapping quotes
# are cell syntax, not part of the name, so they are stripped first.
#
# @param name The `Scenario_name` cell.
# @returns The label, or `NULL`.
# @keywords internal
# @noRd
.v5ScenarioLabel <- function(name) {
  name <- .stripWrappingQuotes(name)
  if (identical(.canonicalizeOneId(name), tolower(name))) {
    return(NULL)
  }
  name
}

# The output paths of an `OutputPaths` sheet, with an id of their own for each
# path of an `OutputPathId` listed for several paths.
#
# esqlabsR 5 reads every row of the id a scenario names, so the scenario has all
# those paths. A v6 output path has one path: the first row keeps the id, a later
# one gets `<OutputPathId>_2`, `_3`, ..., and a scenario naming the id names all
# of them.
#
# @param df The sheet.
# @param file The workbook, named when the sheet cannot be read.
# @returns `list(outputPaths, ids)`: the paths by their id, and for each
#   `OutputPathId` of the sheet the ids that now stand for it.
# @keywords internal
# @noRd
.v5ReadOutputPaths <- function(df, file) {
  .v5RequireColumns(df, c("OutputPathId", "OutputPath"), "OutputPaths", file)
  df <- .v5TypedColumns(
    .v5DropRowsWithoutId(df, "OutputPathId"),
    "OutputPaths",
    file
  )
  df <- df[!duplicated(df[c("OutputPathId", "OutputPath")]), , drop = FALSE]
  ids <- as.character(df$OutputPathId)
  newIds <- ids
  for (i in which(duplicated(ids))) {
    taken <- vapply(newIds, .canonicalizeOneId, character(1))
    n <- 2L
    while (.canonicalizeOneId(paste0(ids[[i]], "_", n)) %in% taken) {
      n <- n + 1L
    }
    newIds[[i]] <- paste0(ids[[i]], "_", n)
  }
  list(
    outputPaths = stats::setNames(as.list(as.character(df$OutputPath)), newIds),
    ids = split(newIds, ids)
  )
}

# Read one esqlabsR 5 boolean cell as `TRUE`, `FALSE` or `NA` (blank).
#
# esqlabsR 5 sheets spell a boolean as `TRUE` / `FALSE`, `1` / `0`, `Yes` /
# `No` or `true` / `false`, in any case. A value that is none of these aborts
# naming the field, so a typo stops the conversion rather than turning into
# `FALSE`.
#
# @param x One cell.
# @param field The column, for the abort.
# @param file The workbook, for the abort, or `NULL`.
# @param .call The frame the abort is attributed to.
# @keywords internal
# @noRd
.v5ToLogical <- function(x, field, file = NULL, .call = NULL) {
  if (is.null(x) || length(x) == 0L || is.na(x)) {
    return(NA)
  }
  if (is.logical(x)) {
    return(x)
  }
  if (is.numeric(x)) {
    if (x == 1) {
      return(TRUE)
    }
    if (x == 0) {
      return(FALSE)
    }
  } else {
    token <- tolower(trimws(as.character(x)))
    if (token == "") {
      return(NA)
    }
    if (token %in% c("true", "t", "yes", "y", "1")) {
      return(TRUE)
    }
    if (token %in% c("false", "f", "no", "n", "0")) {
      return(FALSE)
    }
  }
  cli::cli_abort(
    .esqlabsR5Messages$notLogical(field, x, file),
    call = .call
  )
}

# Plots ----

# The columns of the plot sheets the conversion reads, under their esqlabsR 5
# and their v6 names: the fields a v6 definition can have.
#
# @param grids The columns of the `plotGrids` sheet. Those that are settings of a
#   plot grid are read.
# @keywords internal
# @noRd
.v5PlotColumns <- function(grids) {
  list(
    DataCombined = .dataCombinedSheetColumns,
    plotConfiguration = c(
      "plotId",
      "plotID",
      "dataCombined",
      "DataCombinedName",
      "plotType",
      names(.plotFields)
    ),
    plotGrids = c(
      "plotGridId",
      "name",
      "plots",
      "plotIDs",
      intersect(grids, names(createEsqlabsPlotGridConfiguration()))
    )
  )
}

# The data combinations, plots and plot grids of the plots workbook. The other
# sheets have no place in a v6 project: the `dataTypes`, `plotTypes` and
# `ObservedDataNames` lookup lists are dropped, and an `exportConfiguration`
# sheet that holds rows is reported.
#
# @param file The esqlabsR 5 plots workbook.
# @returns `list(sections, dropped, unknownColumns)`, `dropped` naming the
#   sheets not converted that no warning names.
# @keywords internal
# @noRd
.v5ReadPlotsWorkbook <- function(file) {
  sheetNames <- readxl::excel_sheets(file)
  sheets <- .v5ReadSheets(
    file,
    intersect(
      sheetNames,
      c("DataCombined", "plotConfiguration", "plotGrids", "exportConfiguration")
    )
  )
  exportRows <- NROW(sheets$exportConfiguration)
  if (exportRows > 0L) {
    .v5WarnSkippedPlotExportConfiguration(sheets$exportConfiguration, file)
  }
  if (NROW(sheets$DataCombined) > 0L) {
    .v5RequireColumns(
      sheets$DataCombined,
      "DataCombinedName",
      "DataCombined",
      file
    )
    sheets$DataCombined <- .v5TypedColumns(
      .v5DropRowsWithoutId(sheets$DataCombined, "DataCombinedName"),
      "DataCombined",
      file,
      numbers = .dataCombinedNumericFields
    )
  }
  # The other columns of these two sheets keep their type, which the settings of
  # a plot need.
  idColumns <- list(
    plotConfiguration = c(
      "plotId",
      "plotID",
      "dataCombined",
      "DataCombinedName"
    ),
    plotGrids = c("plotGridId", "name", "plots", "plotIDs")
  )
  for (sheet in intersect(names(idColumns), names(sheets))) {
    sheets[[sheet]] <- .v5TextIds(sheets[[sheet]], idColumns[[sheet]])
  }
  unknownColumns <- list()
  known <- .v5PlotColumns(names(sheets$plotGrids))
  for (sheet in intersect(names(known), names(sheets))) {
    df <- sheets[[sheet]]
    unknownColumns[[sheet]] <- .v5UnknownColumns(df, known[[sheet]])
    sheets[[sheet]] <- df[names(df) %in% known[[sheet]]]
  }
  list(
    sections = list(
      dataCombined = .v5ReadDataCombined(sheets$DataCombined),
      plots = .v5ReadPlots(sheets$plotConfiguration),
      plotGrids = .v5ReadPlotGrids(sheets$plotGrids)
    ),
    dropped = setdiff(
      sheetNames,
      c(
        "DataCombined",
        "plotConfiguration",
        "plotGrids",
        if (exportRows > 0L) "exportConfiguration"
      )
    ),
    unknownColumns = unknownColumns
  )
}

# The data combinations of a `DataCombined` sheet, which has one row per
# simulated or observed curve, grouped by `DataCombinedName`.
#
# @param df The sheet, or `NULL`.
# @keywords internal
# @noRd
.v5ReadDataCombined <- function(df) {
  df <- .v5DropRowsWithoutId(df, "DataCombinedName")
  # Grouped on the unquoted name, the name the definition is stored under:
  # a sheet can spell one name both with and without quotes.
  names <- .stripWrappingQuotes(as.character(df[["DataCombinedName"]]))
  curves <- lapply(seq_along(names), function(i) {
    curve <- .v5RowFields(df, i, drop = c("DataCombinedName", "dataType"))
    for (field in intersect(names(curve), .dataCombinedNumericFields)) {
      curve[[field]] <- as.numeric(curve[[field]])
    }
    curve
  })
  observed <- vapply(
    seq_along(names),
    \(i) identical(as.character(.v5CellValue(df, "dataType", i)), "observed"),
    logical(1)
  )
  lapply(unique(names), function(name) {
    list(
      id = name,
      simulated = curves[names == name & !observed],
      observed = curves[names == name & observed]
    )
  })
}

# The plots of a `plotConfiguration` sheet. `plotID` and `DataCombinedName`
# become `id` and `dataCombined`, and `"lin"`, the esqlabsR 5 spelling of the
# linear axis scale, becomes `"linear"`.
#
# @param df The sheet, or `NULL`.
# @keywords internal
# @noRd
.v5ReadPlots <- function(df) {
  .v5ReadPlotRows(
    df,
    sheet = "plotConfiguration",
    idColumns = c("plotId", "plotID"),
    field = "dataCombined",
    column = "DataCombinedName",
    convert = function(plot) {
      for (field in names(plot)) {
        plot[[field]] <- .v5PlotFieldValue(field, plot[[field]])
      }
      for (scale in intersect(c("xAxisScale", "yAxisScale"), names(plot))) {
        if (identical(plot[[scale]], "lin")) {
          plot[[scale]] <- "linear"
        }
      }
      plot
    }
  )
}

# The plot grids of a `plotGrids` sheet. `name` and `plotIDs` become `id` and
# `plots`, a list of plot ids.
#
# @param df The sheet, or `NULL`.
# @keywords internal
# @noRd
.v5ReadPlotGrids <- function(df) {
  .v5ReadPlotRows(
    df,
    sheet = "plotGrids",
    idColumns = c("plotGridId", "name"),
    field = "plots",
    column = "plotIDs",
    convert = function(grid) {
      if (!is.null(grid$plots)) {
        grid$plots <- as.list(.parseCommaListToArray(as.character(grid$plots)))
      }
      grid
    }
  )
}

# One record per row of a plot sheet that has an id, with a field per filled
# cell.
#
# @param df The sheet, or `NULL`.
# @param sheet The sheet name, for the warnings.
# @param idColumns The v6 id column, then its esqlabsR 5 name; the first one
#   filled gives the id.
# @param field,column The v6 field that esqlabsR 5 names `column`, whose cell
#   wins over a `field` column.
# @param convert Function that converts the fields of one record.
# @keywords internal
# @noRd
.v5ReadPlotRows <- function(df, sheet, idColumns, field, column, convert) {
  if (is.null(df)) {
    return(list())
  }
  .v5WarnConflictingPlotIdColumns(df, idColumns, sheet)
  records <- list()
  for (i in seq_len(nrow(df))) {
    cells <- .v5RowReader(df, i)
    id <- cells$text(idColumns[[1]]) %||% cells$text(idColumns[[2]])
    if (is.null(id)) {
      next
    }
    fields <- .v5RowFields(df, i, drop = idColumns)
    if (column %in% names(fields)) {
      fields[[field]] <- NULL
      names(fields)[names(fields) == column] <- field
    }
    records[[length(records) + 1L]] <- convert(c(list(id = id), fields))
  }
  .v5WarnDuplicatePlotIds(records, sheet)
  records
}

# One plot setting as the type `addPlot()` stores it with: a number for a cell
# that holds one as text, `TRUE` / `FALSE` for any esqlabsR 5 spelling of a
# boolean. A cell that does not convert is kept, so validation reports it.
#
# @keywords internal
# @noRd
.v5PlotFieldValue <- function(field, value) {
  type <- .plotFields[[field]]$type
  if (identical(type, "logical")) {
    return(tryCatch(.v5ToLogical(value, field), error = function(e) value))
  }
  if (identical(type, "number")) {
    number <- suppressWarnings(as.numeric(value))
    return(if (is.na(number)) value else number)
  }
  value
}

# Report the rows of a plot sheet that reuse the id of an earlier row. Each id
# is one definition, made from the last row that has it.
#
# @param records The records of the sheet.
# @param sheet The sheet name.
# @keywords internal
# @noRd
.v5WarnDuplicatePlotIds <- function(records, sheet) {
  ids <- vapply(
    records,
    \(record) .stripWrappingQuotes(record$id),
    character(1)
  )
  repeated <- unique(ids[duplicated(ids)])
  if (length(repeated) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    .esqlabsR5Messages$duplicatePlotIds(sheet, repeated),
    class = "esqlabsR_convertDuplicatePlotIds"
  )
}

# Report an esqlabsR 5 `exportConfiguration` sheet that holds rows.
#
# The sheet says where each grid's figure is written and at what size, and a v6
# project has no field for any of it: figures are saved by the caller, from the
# plot objects `createPlots()` returns.
#
# @param exportDf The sheet.
# @param plotsFile The workbook, named in the warning.
# @keywords internal
# @noRd
.v5WarnSkippedPlotExportConfiguration <- function(exportDf, plotsFile) {
  grids <- if ("plotGridName" %in% names(exportDf)) {
    unique(as.character(exportDf$plotGridName))
  } else {
    character()
  }
  cli::cli_warn(
    .esqlabsR5Messages$skippedPlotExportConfiguration(
      plotsFile,
      nrow(exportDf),
      grids[!is.na(grids)]
    ),
    class = "esqlabsR_convertSkippedPlotExportConfiguration"
  )
}

# Report the rows of a plot sheet whose two id columns both hold a value and
# disagree. A sheet has both only when columns were merged by hand: the v6 one
# (`plotId` / `plotGridId`) and the esqlabsR 5 one (`plotID` / `name`). The v6
# column wins; without the warning a grid naming the other id fails later with
# an unknown-plot error that does not say why.
#
# @param df The sheet.
# @param idColumn The v6 id column, then its esqlabsR 5 name.
# @param sheet The sheet name, for the warning.
# @keywords internal
# @noRd
.v5WarnConflictingPlotIdColumns <- function(df, idColumn, sheet) {
  if (!all(idColumn %in% names(df))) {
    return(invisible(NULL))
  }
  used <- as.character(df[[idColumn[[1]]]])
  other <- as.character(df[[idColumn[[2]]]])
  rows <- which(!is.na(used) & !is.na(other) & used != other)
  if (length(rows) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    .esqlabsR5Messages$conflictingPlotIdColumns(
      sheet,
      idColumn,
      paste0(used[rows], " / ", other[rows])
    ),
    class = "esqlabsR_convertConflictingPlotIdColumns"
  )
}

# Parameter identification ----
#
# The esqlabsR 5 layout keys every sheet by a `PITaskName` column and splits a
# task's configuration across `PIConfiguration`, `AlgorithmOptions` and
# `CIOptions`.

# The sheets of the esqlabsR 5 parameter-identification layout, with the columns
# the conversion reads.
.v5PIColumns <- list(
  PIParameters = c(
    "PITaskName",
    "Scenarios",
    "Container Path",
    "Parameter Name",
    "Units",
    "MinValue",
    "MaxValue",
    "StartValue",
    "Group"
  ),
  PIOutputMappings = c(
    "PITaskName",
    "Scenarios",
    "OutputPath",
    "ObservedDataSheet",
    "DataSet",
    "Scaling",
    "xOffset",
    "yOffset",
    "xFactor",
    "yFactor",
    "Weight"
  ),
  PIConfiguration = c(
    "PITaskName",
    "Algorithm",
    "CIMethod",
    "PrintEvaluationFeedback",
    "AutoEstimateCI",
    "numberOfCores",
    "checkForNegativeValues",
    "ObjectiveFunctionType",
    "ResidualWeightingMethod",
    "RobustMethod",
    "ScaleVar",
    "LinScaleCV",
    "LogScaleSD"
  ),
  AlgorithmOptions = c("PITaskName", "OptionName", "OptionValue"),
  CIOptions = c("PITaskName", "OptionName", "OptionValue")
)

# The columns of the parameter-identification sheets that hold numbers. `Weight`
# holds one number or a list of them.
.v5PINumbers <- list(
  PIParameters = c("MinValue", "MaxValue", "StartValue"),
  PIOutputMappings = c("xOffset", "yOffset", "xFactor", "yFactor"),
  PIConfiguration = c("numberOfCores", "LinScaleCV", "LogScaleSD")
)

# The tasks of the parameter-identification workbook. A workbook that already
# has the v6 `PITasks` sheet is read as the v6 workbook it is.
#
# @param file The esqlabsR 5 parameter-identification workbook.
# @param scenarios The scenario records, with the names they have in the
#   workbooks.
# @param dataSheets The sheets of the data workbook, or `NULL` when the project
#   has none.
# @param .call The frame an abort is attributed to.
# @returns `list(sections, dropped, unknownColumns)`.
# @keywords internal
# @noRd
.v5ReadPIWorkbook <- function(file, scenarios, dataSheets, .call = NULL) {
  sheetNames <- readxl::excel_sheets(file)
  if ("PITasks" %in% sheetNames) {
    return(list(
      sections = list(
        parameterIdentification = .parseExcelParameterIdentification(file)
      )
    ))
  }
  sheets <- .v5ReadPISheets(
    file,
    intersect(names(.v5PIColumns), sheetNames),
    .call
  )
  tasks <- .v5ParsePI(sheets, scenarios)
  .v5WarnMissingPIObservedDataSheets(
    .v5PIObservedDataSheets(sheets$PIOutputMappings),
    dataSheets
  )
  list(
    sections = list(parameterIdentification = tasks),
    dropped = setdiff(sheetNames, names(.v5PIColumns)),
    unknownColumns = Map(
      .v5UnknownColumns,
      sheets,
      .v5PIColumns[names(sheets)]
    )
  )
}

# The parameter-identification sheets, ready to be read by task.
#
# As in esqlabsR 5, a row that repeats another one counts once, so a repeated
# mapping does not give its data twice the weight, and a task has one row in the
# `PIConfiguration` sheet at most.
#
# @param file The workbook.
# @param sheetNames The sheets of it to read.
# @param .call The frame an abort is attributed to.
# @returns The sheets, by name.
# @keywords internal
# @noRd
.v5ReadPISheets <- function(file, sheetNames, .call = NULL) {
  sheets <- .v5ReadSheets(file, sheetNames)
  for (sheet in sheetNames) {
    df <- .v5DropRowsWithoutId(.v5CleanText(sheets[[sheet]]), "PITaskName")
    if (sheet %in% names(.v5PINumbers)) {
      df <- .v5TypedColumns(
        df,
        sheet,
        file,
        numbers = .v5PINumbers[[sheet]],
        numberLists = "Weight"
      )
      known <- intersect(.v5PIColumns[[sheet]], names(df))
      df <- df[!duplicated(df[known]), , drop = FALSE]
    } else {
      df <- .v5TextIds(df, "PITaskName")
    }
    sheets[[sheet]] <- df
  }
  .v5RequireUniqueIds(
    .stripWrappingQuotes(as.character(sheets$PIConfiguration$PITaskName)),
    "PITaskName",
    "PIConfiguration",
    file,
    .call
  )
  sheets
}

# The distinct `ObservedDataSheet` cells of the `PIOutputMappings` sheet.
#
# The column names the sheet of the data workbook a mapping's data set is read
# from. A v6 project lists the data sheets in its observed-data source and
# finds a data set by its name, so the column is not converted.
#
# @param df The `PIOutputMappings` sheet, or `NULL`.
# @keywords internal
# @noRd
.v5PIObservedDataSheets <- function(df) {
  declared <- unique(as.character(df$ObservedDataSheet))
  declared[!is.na(declared) & nzchar(declared)]
}

# Report an `ObservedDataSheet` that is not a sheet of the data workbook: the
# data sets on it are not in the project. Silent when the project has no data
# workbook, which `.v5ObservedData()` reports.
#
# @param declared The sheets the `ObservedDataSheet` column names.
# @param dataSheets The sheets of the data workbook, or `NULL`.
# @keywords internal
# @noRd
.v5WarnMissingPIObservedDataSheets <- function(declared, dataSheets) {
  if (length(declared) == 0L || is.null(dataSheets)) {
    return(invisible(NULL))
  }
  missing <- setdiff(declared, dataSheets)
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    .esqlabsR5Messages$missingPIObservedDataSheets(missing),
    class = "esqlabsR_convertMissingPIObservedDataSheets"
  )
}

# Read the esqlabsR 5 parameter-identification layout into task records. One
# task is built per distinct `PITaskName`, gathering its parameters, output
# mappings and configuration from the five sheets, as
# `{id, scenarios[], parameters[], outputMappings[], configuration}`.
#
# @param sheets The workbook's sheets of the layout, by name.
# @param scenarios The scenario records, which the oldest mapping layout takes
#   its output paths from.
# @returns An unnamed list of task records (empty when no sheet names a task).
# @keywords internal
# @noRd
.v5ParsePI <- function(sheets, scenarios) {
  # A task is one that has parameters or output mappings, as in esqlabsR 5.
  # Gathered unquoted, as `.v5PITaskRows()` matches them, so a sheet quoting a
  # task name still describes the same task.
  taskNames <- unique(unlist(lapply(
    sheets[c("PIParameters", "PIOutputMappings")],
    \(df) .stripWrappingQuotes(as.character(df$PITaskName))
  )))
  taskNames <- taskNames[!is.na(taskNames)]

  lapply(taskNames, function(task) {
    params <- .v5ParsePIParams(sheets$PIParameters, task)
    mappings <- .v5ParsePIMappings(sheets$PIOutputMappings, task, scenarios)
    # A task's scenarios are those its parameters and mappings name: the layout
    # has no list of its own.
    taskScenarios <- unique(unlist(lapply(
      c(params, mappings),
      function(x) unlist(x$scenarios)
    )))
    list(
      id = task,
      scenarios = as.list(taskScenarios),
      parameters = params,
      outputMappings = mappings,
      configuration = .v5ParsePIConfig(
        sheets$PIConfiguration,
        sheets$AlgorithmOptions,
        sheets$CIOptions,
        task
      )
    )
  })
}

# One task's parameters from the `PIParameters` rows. `Container Path` and
# `Parameter Name` become the `path`, and the id is coined from the parameter
# name, unique within the task. The rows sharing a `Group` are one parameter
# estimated across the scenarios they name (see `.v5PIParameterGroups()`).
#
# @keywords internal
# @noRd
.v5ParsePIParams <- function(df, task) {
  rows <- .v5PITaskRows(df, task)
  ids <- character()
  lapply(.v5PIParameterGroups(rows, task), function(group) {
    row <- rows[group[[1]], ]
    id <- .v5UniqueImportedId(as.character(row[["Parameter Name"]]), ids)
    ids[[length(ids) + 1L]] <<- id
    scenarios <- unique(unlist(lapply(group, function(i) {
      .parseCommaListToArray(rows[i, ][["Scenarios"]])
    })))
    .v5DropNulls(list(
      id = id,
      scenarios = as.list(scenarios),
      path = .v5PIPath(row[["Container Path"]], row[["Parameter Name"]]),
      units = .naToNull(as.character(row[["Units"]])),
      minValue = .naToNull(as.numeric(row[["MinValue"]])),
      maxValue = .naToNull(as.numeric(row[["MaxValue"]])),
      startValue = .naToNull(as.numeric(row[["StartValue"]]))
    ))
  })
}

# Which rows of a task's `PIParameters` sheet are one parameter.
#
# Rows sharing a `Group`, a container path and a parameter name are one
# parameter estimated across the scenarios they name between them. A blank
# `Group` is a parameter of its own, and two rows of one group at different
# paths are two parameters, as esqlabsR 5 read the sheet. One parameter has one
# set of bounds, so a group whose rows disagree about them is left unmerged (one
# parameter per row) and named in a warning; esqlabsR 5 refused such a task.
#
# @param rows One task's rows of the sheet.
# @param task The task id, for the warning.
# @returns A list of integer vectors of row indices, one per parameter.
# @keywords internal
# @noRd
.v5PIParameterGroups <- function(rows, task) {
  if (nrow(rows) == 0L) {
    return(list())
  }
  cell <- function(column, i) as.character(.v5CellValue(rows, column, i))
  # `\r` cannot occur in an Excel cell, so it separates the key parts without a
  # path or a name holding the separator merging two parameters.
  keys <- vapply(
    seq_len(nrow(rows)),
    function(i) {
      group <- .v5CellValue(rows, "Group", i)
      if (.isBlankCell(group)) {
        return(paste0("\r", i))
      }
      paste(
        as.character(group),
        cell("Container Path", i),
        cell("Parameter Name", i),
        sep = "\r"
      )
    },
    character(1)
  )
  boundsOf <- function(i) {
    vapply(
      c("MinValue", "MaxValue", "StartValue"),
      function(column) {
        suppressWarnings(as.numeric(.v5CellValue(rows, column, i)))
      },
      numeric(1)
    )
  }

  groups <- list()
  mismatched <- character()
  for (key in unique(keys)) {
    members <- which(keys == key)
    bounds <- boundsOf(members[[1]])
    agree <- all(vapply(
      members,
      function(i) isTRUE(all.equal(bounds, boundsOf(i))),
      logical(1)
    ))
    if (agree) {
      groups[[length(groups) + 1L]] <- members
      next
    }
    mismatched <- c(
      mismatched,
      .v5PIPath(
        cell("Container Path", members[[1]]),
        cell("Parameter Name", members[[1]])
      ) %||%
        cell("Parameter Name", members[[1]])
    )
    for (i in members) {
      groups[[length(groups) + 1L]] <- i
    }
  }

  if (length(mismatched) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$unmergedPIParameterGroups(task, mismatched),
      class = "esqlabsR_convertUnmergedPIParameterGroups"
    )
  }
  groups
}

# One task's output mappings from the `PIOutputMappings` rows. The id is coined
# from the output path's last part, unique within the task.
#
# The oldest revision of the sheet has no `OutputPath` column: it identified a
# mapping's outputs through the scenarios it names, and
# `.v5PIDerivedMappingRows()` does the same. A blank cell in a present column is
# an authoring gap instead, left for `validateProject()` to report.
#
# @keywords internal
# @noRd
.v5ParsePIMappings <- function(df, task, scenarios) {
  rows <- .v5PITaskRows(df, task)
  if (nrow(rows) > 0L && !("OutputPath" %in% names(rows))) {
    rows <- .v5PIDerivedMappingRows(rows, task, scenarios)
  }
  ids <- character()
  lapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    outputPath <- as.character(row[["OutputPath"]])
    id <- .v5UniqueImportedId(sub(".*\\|", "", outputPath), ids)
    ids[[length(ids) + 1L]] <<- id
    .v5DropNulls(list(
      id = id,
      scenarios = as.list(.parseCommaListToArray(row[["Scenarios"]])),
      outputPath = .naToNull(outputPath),
      observedData = .naToNull(as.character(row[["DataSet"]])),
      scaling = .naToNull(as.character(row[["Scaling"]])),
      xOffset = .naToNull(as.numeric(row[["xOffset"]])),
      yOffset = .naToNull(as.numeric(row[["yOffset"]])),
      xFactor = .naToNull(as.numeric(row[["xFactor"]])),
      yFactor = .naToNull(as.numeric(row[["yFactor"]])),
      weight = .v5Numbers(row[["Weight"]])
    ))
  })
}

# Give the rows of an `OutputPath`-less `PIOutputMappings` sheet that column,
# taking each row's outputs from the scenarios it names.
#
# A row becomes one row per output path its scenarios declare, naming the
# scenarios that declare it. A row whose scenarios declare none still yields one
# row, with no path, and is named in a warning, which can say which cell to fill
# as validation cannot. Scenarios are matched on the canonical id, since the two
# sheets are maintained separately.
#
# @param rows One task's rows of the sheet.
# @param task The task id, for the warning.
# @param scenarios The scenario records.
# @returns The rows with an `OutputPath` column.
# @keywords internal
# @noRd
.v5PIDerivedMappingRows <- function(rows, task, scenarios) {
  canonical <- vapply(
    scenarios %||% list(),
    function(scenario) .canonicalizeOneId(as.character(scenario$id)),
    character(1)
  )
  outputPathsOf <- function(name) {
    match <- which(canonical == .canonicalizeOneId(name))
    if (length(match) == 0L) {
      return(NULL)
    }
    unlist(scenarios[[match[[1]]]]$outputPaths)
  }

  derived <- list()
  unresolved <- character()
  for (i in seq_len(nrow(rows))) {
    named <- .parseCommaListToArray(rows[i, ][["Scenarios"]])
    byPath <- list()
    for (name in named %||% character()) {
      for (path in outputPathsOf(name)) {
        byPath[[path]] <- c(byPath[[path]], name)
      }
    }
    if (length(byPath) == 0L) {
      unresolved <- c(
        unresolved,
        if (length(named) == 0L) "" else paste(named, collapse = ", ")
      )
      byPath <- stats::setNames(list(named), NA_character_)
    }
    for (path in names(byPath)) {
      row <- rows[i, , drop = FALSE]
      row[["OutputPath"]] <- path
      row[["Scenarios"]] <- .formatArrayToCommaList(byPath[[path]])
      derived[[length(derived) + 1L]] <- row
    }
  }

  if (length(unresolved) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$incompletePIOutputMappings(task, unresolved),
      class = "esqlabsR_convertIncompletePIOutputMappings"
    )
  }
  if (length(derived) == 0L) {
    return(rows[0, , drop = FALSE])
  }
  as.data.frame(dplyr::bind_rows(derived))
}

# One task's `configuration`, from its `PIConfiguration` row and its
# `AlgorithmOptions` / `CIOptions` rows. Blank values are left out.
#
# @keywords internal
# @noRd
.v5ParsePIConfig <- function(configDf, algDf, ciDf, task) {
  configuration <- list()
  configRows <- .v5PITaskRows(configDf, task)
  if (nrow(configRows) > 0L) {
    row <- configRows[1, ]
    scalar <- list(
      algorithm = .naToNull(as.character(row[["Algorithm"]])),
      ciMethod = .naToNull(as.character(row[["CIMethod"]])),
      printEvaluationFeedback = .naToNull(
        .v5ToLogical(
          row[["PrintEvaluationFeedback"]],
          "PrintEvaluationFeedback"
        )
      ),
      autoEstimateCI = .naToNull(
        .v5ToLogical(row[["AutoEstimateCI"]], "AutoEstimateCI")
      )
    )
    for (nm in names(scalar)) {
      if (!is.null(scalar[[nm]])) configuration[[nm]] <- scalar[[nm]]
    }

    objective <- .v5DropNulls(list(
      type = .naToNull(as.character(row[["ObjectiveFunctionType"]])),
      residualWeightingMethod = .naToNull(
        as.character(row[["ResidualWeightingMethod"]])
      ),
      robustMethod = .naToNull(as.character(row[["RobustMethod"]])),
      scaleVar = .naToNull(.v5ToLogical(row[["ScaleVar"]], "ScaleVar")),
      linScaleCV = .naToNull(as.numeric(row[["LinScaleCV"]])),
      logScaleSD = .naToNull(as.numeric(row[["LogScaleSD"]]))
    ))
    if (length(objective) > 0L) {
      configuration$objectiveFunction <- objective
    }

    runOptions <- .v5DropNulls(list(
      numberOfCores = .naToNull(as.numeric(row[["numberOfCores"]])),
      checkForNegativeValues = .naToNull(
        .v5ToLogical(row[["checkForNegativeValues"]], "checkForNegativeValues")
      )
    ))
    if (length(runOptions) > 0L) {
      configuration$simulationRunOptions <- runOptions
    }
  }

  algorithmOptions <- .v5PIOptionRows(algDf, task)
  if (length(algorithmOptions) > 0L) {
    configuration$algorithmOptions <- algorithmOptions
  }
  ciOptions <- .v5PIOptionRows(ciDf, task)
  if (length(ciOptions) > 0L) {
    configuration$ciOptions <- ciOptions
  }
  configuration
}

# The rows of a sheet belonging to one task (none when the sheet is absent).
#
# @keywords internal
# @noRd
.v5PITaskRows <- function(df, task) {
  if (is.null(df)) {
    return(data.frame())
  }
  if (!("PITaskName" %in% names(df)) || nrow(df) == 0L) {
    return(df[0, , drop = FALSE])
  }
  df[
    !is.na(df$PITaskName) &
      .stripWrappingQuotes(as.character(df$PITaskName)) == task,
    ,
    drop = FALSE
  ]
}

# The `OptionName` -> `OptionValue` rows of an `AlgorithmOptions` / `CIOptions`
# sheet for one task, as a named list. A number stays a number (so a `1` / `0`
# option is not read as a boolean), `true` / `false` becomes a logical, and
# anything else stays text.
#
# @keywords internal
# @noRd
.v5PIOptionRows <- function(df, task) {
  rows <- .v5PITaskRows(df, task)
  if (nrow(rows) == 0L) {
    return(list())
  }
  options <- list()
  for (i in seq_len(nrow(rows))) {
    name <- .v5CellValue(rows, "OptionName", i)
    raw <- .v5CellValue(rows, "OptionValue", i)
    # Without a value, the option keeps its default.
    if (.isBlankCell(name) || .isBlankCell(raw)) {
      next
    }
    name <- as.character(name)
    numeric <- suppressWarnings(as.numeric(raw))
    token <- tolower(trimws(as.character(raw)))
    options[[name]] <- if (!is.na(numeric)) {
      numeric
    } else if (token %in% c("true", "false")) {
      token == "true"
    } else {
      as.character(raw)
    }
  }
  options
}

# Join a container path and a parameter name into a parameter `path`
# (`<container>|<parameter>`). A blank container gives the parameter name, and a
# blank parameter name gives `NULL`, so validation reports the incomplete
# parameter instead of a `<container>|NA` path that names nothing.
#
# @keywords internal
# @noRd
.v5PIPath <- function(containerPath, parameterName) {
  if (.isBlankCell(parameterName)) {
    return(NULL)
  }
  parameter <- as.character(parameterName)
  if (.isBlankCell(containerPath)) {
    return(parameter)
  }
  paste(as.character(containerPath), parameter, sep = "|")
}

# An id unique within `existing`, coined from `base` canonicalized, with `_2`,
# `_3`, ... added on a clash. Used for the parameter and output-mapping ids the
# esqlabsR 5 sheets have no column for.
#
# @keywords internal
# @noRd
.v5UniqueImportedId <- function(base, existing) {
  base <- if (.isBlankCell(base)) "item" else as.character(base)
  base <- .canonicalizeOneId(base)
  candidate <- base
  n <- 1L
  while (candidate %in% existing) {
    n <- n + 1L
    candidate <- paste0(base, "_", n)
  }
  candidate
}

# Drop the `NULL` elements of a list, so an optional field stays absent.
#
# @keywords internal
# @noRd
.v5DropNulls <- function(x) {
  x[!vapply(x, is.null, logical(1))]
}

# Populations ----
#
# In esqlabsR 5 a scenario decides how its population is made: with
# `ReadPopulationFromCSV` it loads `<PopulationId>.csv` from the populations
# folder, without it the row `<PopulationId>` of the `Demographics` sheet is
# sampled. In a v6 project the population itself says so, and a scenario only
# names a population.

# The columns of the `Demographics` sheet that are fields of a v6 population,
# with what their cells hold.
.v5DemographicsFields <- c(
  species = "text",
  population = "text",
  numberOfIndividuals = "number",
  proportionOfFemales = "number",
  weightMin = "number",
  weightMax = "number",
  weightUnit = "text",
  heightMin = "number",
  heightMax = "number",
  heightUnit = "text",
  ageMin = "number",
  ageMax = "number",
  ageUnit = "text",
  BMIMin = "number",
  BMIMax = "number",
  BMIUnit = "text",
  seed = "number"
)

# The columns esqlabsR 5 used and a v6 population has no field for.
.v5GestationalAgeColumns <- c(
  "gestationalAgeMin",
  "gestationalAgeMax",
  "gestationalAgeUnit"
)

# The `Demographics` sheet of an esqlabsR 5 populations workbook, the only sheet
# esqlabsR 5 reads populations from.
#
# @param file The workbook, or `NULL` when the project has none.
# @param .call The frame an abort is attributed to.
# @returns The sheet, or `NULL` when there is none.
# @keywords internal
# @noRd
.v5ReadDemographics <- function(file, .call = NULL) {
  if (is.null(file) || !("Demographics" %in% readxl::excel_sheets(file))) {
    return(NULL)
  }
  demographics <- .v5ReadSheets(file, "Demographics")[[1L]]
  .v5RequireColumns(
    demographics,
    c("PopulationName", "species", "population"),
    "Demographics",
    file,
    .call
  )
  demographics <- .v5TypedColumns(
    .v5DropRowsWithoutId(demographics, "PopulationName"),
    "Demographics",
    file,
    numbers = names(.v5DemographicsFields)[.v5DemographicsFields == "number"]
  )
  .v5RequireUniqueIds(
    demographics$PopulationName,
    "PopulationName",
    "Demographics",
    file,
    .call
  )
  demographics
}

# The populations of a project: those of the `Demographics` sheet, then those
# read from a CSV file. The other sheets of the workbook have no place in a v6
# project; a `UserDefinedVariability` sheet that holds rows is reported.
#
# @param file The esqlabsR 5 populations workbook, or `NULL` when the project
#   has none.
# @param demographics Its `Demographics` sheet, or `NULL`.
# @param csvPopulations The populations read from a CSV file.
# @returns `list(sections, dropped, unknownColumns)`, `dropped` naming the
#   sheets not converted that no warning names.
# @keywords internal
# @noRd
.v5ReadPopulationsWorkbook <- function(file, demographics, csvPopulations) {
  populations <- lapply(seq_len(NROW(demographics)), function(i) {
    cells <- .v5RowReader(demographics, i)
    id <- cells$text("PopulationName")
    population <- list(id = id)
    for (field in names(.v5DemographicsFields)) {
      read <- cells[[.v5DemographicsFields[[field]]]]
      population[[field]] <- read(field)
    }
    population$proteinOntogenies <- .v5ProteinOntogenies(
      cells,
      "population",
      id
    )
    population
  })
  gestationalAge <- intersect(
    .v5GestationalAgeColumns,
    .v5UnknownColumns(demographics, character())
  )
  if (length(gestationalAge) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$gestationalAge(file, gestationalAge),
      class = "esqlabsR_convertGestationalAge"
    )
  }

  dropped <- if (!is.null(file)) {
    setdiff(readxl::excel_sheets(file), "Demographics")
  }
  if ("UserDefinedVariability" %in% dropped) {
    rows <- nrow(readExcel(file, sheet = "UserDefinedVariability"))
    if (rows > 0L) {
      cli::cli_warn(
        .esqlabsR5Messages$userDefinedVariability(file, rows),
        class = "esqlabsR_convertUserDefinedVariability"
      )
      dropped <- setdiff(dropped, "UserDefinedVariability")
    }
  }
  list(
    sections = list(populations = c(populations, csvPopulations)),
    dropped = dropped,
    unknownColumns = list(
      Demographics = .v5UnknownColumns(
        demographics,
        c(
          "PopulationName",
          names(.v5DemographicsFields),
          .v5GestationalAgeColumns,
          "Protein Ontogenies",
          "Protein",
          "Ontogeny"
        )
      )
    )
  )
}

# Turn `ReadPopulationFromCSV` into populations read from a CSV file.
#
# A scenario with `TRUE` uses such a population, which reads
# `<PopulationId>.csv`. The population keeps the id, unless the id also stands
# for a population created from demographics: one of the `Demographics` sheet, or
# one a scenario without `TRUE` names. It then gets the id `<PopulationId>_CSV`,
# and the scenarios that read the file use that id.
#
# @param scenarios The scenario records, with `readsCsv`.
# @param demographicsIds The ids of the `Demographics` sheet, or `NULL`.
# @returns A list: `scenarios`, the records without `readsCsv`; `populations`,
#   the records of the populations read from a file; and `renamed`,
#   `list(from, to)` with the ids that changed.
# @keywords internal
# @noRd
.v5CsvPopulations <- function(scenarios, demographicsIds) {
  ids <- vapply(scenarios, \(x) x$population %||% NA_character_, character(1))
  readsCsv <- vapply(scenarios, \(x) isTRUE(x$readsCsv), logical(1)) &
    !is.na(ids)

  canonical <- function(x) {
    vapply(x, .canonicalizeOneId, character(1), USE.NAMES = FALSE)
  }
  populations <- unique(ids[readsCsv])
  own <- canonical(populations)
  taken <- canonical(c(
    as.character(demographicsIds),
    ids[!readsCsv & !is.na(ids)]
  ))
  clashes <- own %in% taken | duplicated(own)
  taken <- c(taken, own[!clashes])
  newIds <- populations
  for (i in which(clashes)) {
    newIds[[i]] <- .v5UniqueSheetName(paste0(populations[[i]], "_CSV"), taken)
    taken <- c(taken, canonical(newIds[[i]]))
  }

  for (i in seq_along(scenarios)) {
    if (readsCsv[[i]]) {
      scenarios[[i]]$population <- newIds[[match(ids[[i]], populations)]]
    }
    scenarios[[i]]$readsCsv <- NULL
  }
  list(
    scenarios = scenarios,
    populations = lapply(seq_along(populations), function(i) {
      list(
        id = newIds[[i]],
        type = "csv",
        file = paste0(populations[[i]], ".csv")
      )
    }),
    renamed = list(from = populations[clashes], to = newIds[clashes])
  )
}

# Abort when a population is read from a file outside the populations folder,
# which a v6 project refuses to read.
#
# @param populations The populations read from a CSV file.
# @param props The property lookup, with the folder values of the v6 project.
# @param projectDir The project folder.
# @param .call The frame the abort is attributed to.
# @keywords internal
# @noRd
.v5CheckPopulationFiles <- function(populations, props, projectDir, .call) {
  folder <- .resolvePathValue(props("populationsFolder") %||% ".", projectDir)
  for (population in populations) {
    if (.pathEscapesRoot(population$file, folder)) {
      cli::cli_abort(
        .esqlabsR5Messages$populationFileOutside(
          population$id,
          population$file
        ),
        call = .call
      )
    }
  }
  invisible(NULL)
}

# One row's protein ontogenies, from either spelling an esqlabsR 5 sheet uses.
#
# A single `Protein Ontogenies` cell holds `Protein:Ontogeny,Protein:Ontogeny`;
# a `Protein` + `Ontogeny` pair holds two comma-separated lists, paired up
# positionally (`A,B` with `X,Y` means `A:X` and `B:Y`). The single cell wins
# when both carry a value. A pair that cannot be paired (one column filled, or a
# different number of proteins and ontogenies) warns naming the record, since
# the ontogenies would otherwise leave the project in silence.
#
# @param cells The row's reader (`.v5RowReader()`).
# @param recordType `"individual"` or `"population"`, for the warning.
# @param recordId The row's id, for the warning.
# @returns `Protein:Ontogeny` entries, one per ontogeny, or `NULL`.
# @keywords internal
# @noRd
.v5ProteinOntogenies <- function(cells, recordType, recordId) {
  single <- .splitProteinOntogenies(cells$text("Protein Ontogenies"))
  if (length(single) > 0L) {
    return(single)
  }
  proteins <- .splitProteinOntogenies(cells$text("Protein"))
  ontogenies <- .splitProteinOntogenies(cells$text("Ontogeny"))
  if (length(proteins) == 0L && length(ontogenies) == 0L) {
    return(NULL)
  }
  if (length(proteins) != length(ontogenies)) {
    cli::cli_warn(
      .esqlabsR5Messages$ontogeniesNotReadable(
        recordType,
        recordId,
        proteins,
        ontogenies
      ),
      class = "esqlabsR_convertOntogeniesNotReadable"
    )
    return(NULL)
  }
  paste0(proteins, ":", ontogenies)
}

# Initial conditions ----

# The columns of an initial-conditions sheet.
.v5InitialConditionsColumns <- c(
  "Container Path",
  "Molecule Name",
  "Is Present",
  "Value",
  "Units",
  "Scale Divisor",
  "Neg. Values Allowed"
)

# The initial-condition sets of the initial-conditions workbook, whose layout is
# the same in a v6 project.
#
# @param file The workbook.
# @returns `list(sections, unknownColumns)`.
# @keywords internal
# @noRd
.v5ReadInitialConditionsWorkbook <- function(file) {
  list(
    sections = list(
      initialConditions = .withoutPlaceholderSet(
        .parseExcelInitialConditions(file)
      )
    ),
    unknownColumns = lapply(
      .v5ReadSheets(file, readxl::excel_sheets(file)),
      .v5UnknownColumns,
      known = .v5InitialConditionsColumns
    )
  )
}

# Shared cell readers ----

# Abort when a sheet lacks a column the conversion needs.
#
# @param df The sheet.
# @param columns The columns it must have.
# @param sheet,file The sheet name and the workbook, for the message.
# @param .call The frame the abort is attributed to.
# @keywords internal
# @noRd
.v5RequireColumns <- function(df, columns, sheet, file, .call = NULL) {
  missing <- setdiff(columns, names(df))
  if (length(missing) > 0L) {
    cli::cli_abort(
      .esqlabsR5Messages$missingColumns(sheet, file, missing),
      call = .call
    )
  }
  invisible(NULL)
}

# The filled columns of a sheet the conversion does not read, such as a comment
# column, for the summary.
#
# @param df The sheet, or `NULL`.
# @param known The columns the conversion reads.
# @keywords internal
# @noRd
.v5UnknownColumns <- function(df, known) {
  columns <- setdiff(names(df), known)
  filled <- vapply(
    columns,
    \(column) !all(.blankColumnCells(df[[column]])),
    logical(1)
  )
  columns[filled]
}

# Functions that read a cell of one row by its column: `text()`, `number()` and
# `flag()` give one value, `values()` the entries of a comma-separated list.
# Each gives `NULL` for a blank cell or a column the sheet does not have.
#
# @param df The sheet.
# @param i The row.
# @param file The workbook, named when a boolean cell cannot be read, or `NULL`.
# @param .call The frame that abort is attributed to.
# @keywords internal
# @noRd
.v5RowReader <- function(df, i, file = NULL, .call = NULL) {
  cell <- function(column) {
    value <- .v5CellValue(df, column, i)
    if (.isBlankCell(value)) NULL else value
  }
  as <- function(convert) {
    function(column) {
      value <- cell(column)
      if (is.null(value)) NULL else convert(value)
    }
  }
  list(
    text = as(as.character),
    number = as(function(value) .naToNull(as.numeric(value))),
    values = as(.parseCommaListToArray),
    flag = function(column) {
      .naToNull(.v5ToLogical(cell(column), column, file, .call))
    }
  )
}

# The filled cells of one row as a named list, without the columns in `drop`.
#
# @keywords internal
# @noRd
.v5RowFields <- function(df, i, drop) {
  fields <- lapply(
    stats::setNames(nm = setdiff(names(df), drop)),
    \(column) df[[column]][[i]]
  )
  fields[!vapply(fields, is.na, logical(1))]
}

# A sheet without the rows that have no id. esqlabsR 5 looks a row up by its id,
# so it never reads such a row (a remark below the table).
#
# @param df The sheet, or `NULL`.
# @param idColumn The id column.
# @returns The sheet, whose `sheetRow` attribute still says where each row is in
#   the workbook.
# @keywords internal
# @noRd
.v5DropRowsWithoutId <- function(df, idColumn) {
  if (!(idColumn %in% names(df))) {
    return(df)
  }
  kept <- !.blankColumnCells(df[[idColumn]])
  sheetRow <- attr(df, "sheetRow")
  df <- df[kept, , drop = FALSE]
  attr(df, "sheetRow") <- sheetRow[kept]
  df
}

# A sheet with the numbers in its id columns written out as text, so an id is
# spelled like the sheet or file it names: `100000`, where `as.character()`
# gives `1e+05`.
#
# @param df The sheet, or `NULL`.
# @param columns The id columns, those `df` lacks ignored.
# @keywords internal
# @noRd
.v5TextIds <- function(df, columns) {
  for (column in intersect(columns, names(df))) {
    if (is.numeric(df[[column]])) {
      df[[column]] <- vapply(
        df[[column]],
        function(id) {
          if (is.na(id)) {
            return(NA_character_)
          }
          format(id, scientific = FALSE, digits = 15)
        },
        character(1)
      )
    }
  }
  df
}

# Remove the line breaks and tabs, and the spaces around the text, of every text
# cell. esqlabsR 5 did so for the sheets of the scenarios and the
# parameter-identification workbook, where a path that wraps over two lines of a
# cell is common.
#
# @param df A sheet.
# @keywords internal
# @noRd
.v5CleanText <- function(df) {
  for (column in names(df)[vapply(df, is.character, logical(1))]) {
    df[[column]] <- gsub("[\r\n\t]+", "", trimws(df[[column]]))
  }
  df
}

# Give each column of a sheet the type its content has in esqlabsR 5.
#
# readxl takes the type of a column from its cells: a column of names that are
# all numbers arrives as numbers, and one cell with text turns a column of
# numbers into text. A cell that holds text where a number belongs is reported
# and left empty.
#
# @param df The sheet, without the rows that are not used.
# @param sheet,file Named in the warning.
# @param numbers The columns that hold numbers. Every other column of numbers
#   becomes text.
# @param numberLists The columns whose cells hold one number or several, between
#   commas. They keep their type, for `.v5Numbers()` to read.
# @returns `df` with the types changed.
# @keywords internal
# @noRd
.v5TypedColumns <- function(
  df,
  sheet,
  file,
  numbers = character(),
  numberLists = character()
) {
  sheetRow <- attr(df, "sheetRow") %||% seq_len(nrow(df))
  rows <- integer()
  columns <- character()
  values <- character()
  for (column in intersect(c(numbers, numberLists), names(df))) {
    unusable <- which(vapply(
      df[[column]],
      function(cell) {
        if (column %in% numbers) {
          .isUnusableNumericCell(cell)
        } else {
          anyNA(.v5Numbers(cell))
        }
      },
      logical(1)
    ))
    # +1 for the header, so the number is the row Excel shows.
    rows <- c(rows, sheetRow[unusable] + 1L)
    columns <- c(columns, rep(column, length(unusable)))
    values <- c(values, as.character(df[[column]][unusable]))
    df[[column]][unusable] <- NA
    if (column %in% numbers) {
      df[[column]] <- as.numeric(df[[column]])
    }
  }
  if (length(rows) > 0L) {
    cli::cli_warn(
      .esqlabsR5Messages$notNumbers(file, sheet, rows, columns, values),
      class = "esqlabsR_convertNotNumbers"
    )
  }
  .v5TextIds(df, setdiff(names(df), c(numbers, numberLists)))
}

# The numbers of a cell that holds one or several, between commas. `NULL` for a
# blank cell, and `NA` for a part that is not a number.
#
# @param cell The cell.
# @keywords internal
# @noRd
.v5Numbers <- function(cell) {
  if (is.null(cell) || .isBlankCell(cell)) {
    return(NULL)
  }
  if (is.numeric(cell)) {
    return(cell)
  }
  suppressWarnings(as.numeric(strsplit(cell, ",", fixed = TRUE)[[1L]]))
}

# Abort when two rows of a sheet have the same id. esqlabsR 5 stops at such an
# id too, and which of the rows is the right one cannot be told.
#
# @param ids The ids of the rows.
# @param column,sheet,file Named in the error.
# @param .call The frame the abort is attributed to.
# @keywords internal
# @noRd
.v5RequireUniqueIds <- function(ids, column, sheet, file, .call = NULL) {
  repeated <- unique(ids[duplicated(ids)])
  if (length(repeated) > 0L) {
    cli::cli_abort(
      .esqlabsR5Messages$duplicateIds(file, sheet, column, repeated),
      call = .call
    )
  }
  invisible(NULL)
}

# One cell of a parsed sheet, `NA` where the sheet has no such column or row.
#
# @keywords internal
# @noRd
.v5CellValue <- function(df, column, i = 1L) {
  values <- df[[column]]
  if (is.null(values) || length(values) < i) {
    return(NA)
  }
  values[[i]]
}
