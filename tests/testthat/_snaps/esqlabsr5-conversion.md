# convertProjectToV6() takes one path and one TRUE or FALSE

    Code
      convertProjectToV6(NA_character_)
    Condition
      Error in `convertProjectToV6()`:
      ! `projectConfigPath` must not be `NA`.
    Code
      convertProjectToV6("A.xlsx", silent = NA)
    Condition
      Error in `convertProjectToV6()`:
      ! `silent` must be a single `TRUE` or `FALSE`.
    Code
      convertProjectToV6("A.xlsx", silent = c(TRUE, FALSE))
    Condition
      Error in `convertProjectToV6()`:
      ! `silent` must be a single `TRUE` or `FALSE`.

# convertProjectToV6() refuses a path that is not an esqlabsR 5 workbook

    Code
      convertProjectToV6(file.path(projectDir, "Missing.xlsx"))
    Condition
      Error in `convertProjectToV6()`:
      ! File not found: '<tmp-path>'

---

    Code
      convertProjectToV6(file.path(projectDir, "Data",
        "TestProject_TimeValuesData.xlsx"))
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' is not the project configuration of an esqlabsR 5 project: its first sheet has no Property and Value columns.

# convertProjectToV6() refuses a workbook that is already in the v6 layout

    Code
      convertProjectToV6(workbook)
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' is already a v6 workbook: its property sheet has a schemaVersion row.
      i Import it with `importProjectFromExcel()`.

# convertProjectToV6() does not overwrite a v6 project or an earlier conversion beside the workbook

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' already holds 'Project.json' and 'definitions', names a converted project uses.
      i If the folder holds a v6 project, load it with `loadProject()`.
      i To convert the esqlabsR 5 workbooks, first move 'Project.json' and 'definitions' out of the folder or rename them.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' already holds 'Project.xlsx' and 'esqlabsR5', names a converted project uses.
      i If the folder holds a v6 project, load it with `loadProject()`.
      i To convert the esqlabsR 5 workbooks again, follow "Converting again" in `?convertProjectToV6`.

# convertProjectToV6() stops on two scenario names that give one id, and changes nothing

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The esqlabsR 5 workbooks could not be converted. Nothing in the project folder was changed.
      i Fix what the error below points at in the esqlabsR 5 workbooks, then convert again.
      Caused by error in `.canonicalizeId()`:
      ! Ids collide after canonicalization:
      x "Adult Scenario" and "Adult,Scenario" -> "adult_scenario"
      i Two distinct ids that canonicalize to the same id are ambiguous; rename so they differ by more than case or forbidden characters.

# a workbook without a sheet of the esqlabsR 5.7 layout is named, and nothing changes

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' has no OutputPaths sheet.
      i The conversion reads only the workbook layout of esqlabsR 5.7.0. Bring the workbook to that layout, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' has no IndividualBiometrics sheet.
      i The conversion reads only the workbook layout of esqlabsR 5.7.0. Bring the workbook to that layout, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' has no Demographics sheet.
      i The conversion reads only the workbook layout of esqlabsR 5.7.0. Bring the workbook to that layout, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' has no DataCombined and plotGrids sheets.
      i The conversion reads only the workbook layout of esqlabsR 5.7.0. Bring the workbook to that layout, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' has no PIParameters sheet.
      i The conversion reads only the workbook layout of esqlabsR 5.7.0. Bring the workbook to that layout, then convert again.

# a sheet without a column of the esqlabsR 5.7 layout is named, and nothing changes

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The Scenarios sheet of '<tmp-path>' has no ReadPopulationFromCSV and ModelFile columns.
      i The conversion reads only the workbook layout of esqlabsR 5.7.0. Bring the sheet to that layout, then convert again.

# convertProjectToV6() puts the folder back when the project cannot be written

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The conversion stopped, and the project folder was put back as it was.
      i Fix what the error below points at, then convert again. A workbook that is open in Excel cannot be moved, so close it first.
      Caused by error in `fail()`:
      ! The disk is full.

# convertProjectToV6() refuses a folder with a definitions folder of the user

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' already holds 'definitions', a name a converted project uses.
      i If the folder holds a v6 project, load it with `loadProject()`.
      i To convert the esqlabsR 5 workbooks, first move 'definitions' out of the folder or rename it.

# a file the restore cannot move back is named, and kept in esqlabsR5/

    Code
      cat(warnings, sep = "\n")
    Output
      ! The project folder could not be put back completely. These files are not where they were before: 'ProjectConfiguration.xlsx', 'Configurations/Scenarios.xlsx', 'Configurations/ModelParameters.xlsx', 'Configurations/Individuals.xlsx', 'Configurations/Populations.xlsx', 'Configurations/Applications.xlsx', 'Configurations/Plots.xlsx', and 'Configurations/ParameterIdentification.xlsx'.
      i Find them in the 'esqlabsR5' folder and move them back by hand.

# convertProjectToV6() converts every part of an esqlabsR 5.7 project

    Code
      .printConvertedProject(projectDir)
    Output
      ## Project.json 
      {
        "schemaVersion": "2.0",
        "esqlabsRVersion": "<version>",
        "definitionsFolder": "definitions",
        "filePaths": {
          "simulationsFolder": "Models/Simulations/",
          "populationsFolder": "Configurations/PopulationsCSV",
          "dataFolder": "Data/",
          "dataFile": "TestProject_TimeValuesData.xlsx",
          "dataImporterConfigurationFile": "esqlabs_dataImporter_configuration.xml",
          "outputFolder": "Results/"
        },
        "observedDataSources": [],
        "outputPaths": {},
        "scenarios": [],
        "parameterSets": {},
        "individualParameterSets": {},
        "applicationParameterSets": {},
        "initialConditions": {},
        "individuals": [],
        "populations": [],
        "applications": {},
        "dataCombined": null,
        "plots": null,
        "plotGrids": null,
        "parameterIdentification": null,
        "excel": {
          "configurationsFolder": "Configurations/",
          "modelParamsFile": "ModelParameters.xlsx",
          "individualsFile": "Individuals.xlsx",
          "populationsFile": "Populations.xlsx",
          "scenariosFile": "Scenarios.xlsx",
          "applicationsFile": "Applications.xlsx",
          "plotsFile": "Plots.xlsx",
          "parameterIdentificationFile": "ParameterIdentification.xlsx"
        }
      }
      ## definitions/application-parameter-sets/aciclovir_iv_250mg.json 
      {
        "id": "aciclovir_iv_250mg",
        "parameters": [
          {
            "containerPath": "Events|IV 250mg 10min|Application_1|ProtocolSchemaItem",
            "parameterName": "Dose",
            "value": 250,
            "units": "mg"
          }
        ]
      }
      ## definitions/application-parameter-sets/protocol_250mg.json 
      {
        "id": "protocol_250mg",
        "parameters": [
          {
            "containerPath": "Events|IV 250mg 10min|Application_1|ProtocolSchemaItem",
            "parameterName": "Dose",
            "value": 250,
            "units": "mg"
          }
        ]
      }
      ## definitions/application-parameter-sets/protocol_500mg.json 
      {
        "id": "protocol_500mg",
        "parameters": [
          {
            "containerPath": "Events|IV 250mg 10min|Application_1|ProtocolSchemaItem",
            "parameterName": "Dose",
            "value": 500,
            "units": "mg"
          }
        ]
      }
      ## definitions/applications/aciclovir_iv_250mg.json 
      {
        "id": "aciclovir_iv_250mg",
        "parameterSets": [
          "aciclovir_iv_250mg"
        ]
      }
      ## definitions/applications/protocol_250mg.json 
      {
        "id": "protocol_250mg",
        "parameterSets": [
          "protocol_250mg"
        ]
      }
      ## definitions/applications/protocol_500mg.json 
      {
        "id": "protocol_500mg",
        "parameterSets": [
          "protocol_500mg"
        ]
      }
      ## definitions/data-combined/aciclovirpop.json 
      {
        "id": "aciclovirpop",
        "simulated": [
          {
            "label": "Aciclovir simulated",
            "scenario": "populationscenario",
            "path": "aciclovir_pvb",
            "group": "AciclovirPop",
            "xOffsets": 1,
            "xOffsetsUnits": "h"
          }
        ],
        "observed": [
          {
            "label": "Aciclovri observed",
            "dataSet": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_",
            "group": "AciclovirPop",
            "xOffsets": 1,
            "xOffsetsUnits": "min"
          }
        ]
      }
      ## definitions/data-combined/aciclovirpvb.json 
      {
        "id": "aciclovirpvb",
        "simulated": [
          {
            "label": "Aciclovir simulated",
            "scenario": "testscenario",
            "path": "aciclovir_pvb",
            "group": "Aciclovir PVB",
            "xOffsets": 1,
            "xOffsetsUnits": "h"
          }
        ],
        "observed": [
          {
            "label": "Aciclovri observed",
            "dataSet": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_",
            "group": "Aciclovir PVB",
            "xOffsets": 1,
            "xOffsetsUnits": "min"
          }
        ]
      }
      ## definitions/individual-parameter-sets/indiv1.json 
      {
        "id": "indiv1",
        "parameters": [
          {
            "containerPath": "Organism|Kidney",
            "parameterName": "GFR",
            "value": 90,
            "units": "ml/min"
          }
        ]
      }
      ## definitions/individuals/indiv1.json 
      {
        "id": "indiv1",
        "species": "Human",
        "population": "European_ICRP_2002",
        "gender": "MALE",
        "weight": 73,
        "height": 176,
        "age": 30,
        "proteinOntogenies": ["CYP3A4:CYP3A4", "CYP2D6:CYP2C8"],
        "parameterSets": [
          "indiv1"
        ]
      }
      ## definitions/observed-data-sources/testproject_timevaluesdata.json 
      {
        "id": "testproject_timevaluesdata",
        "type": "excel",
        "file": "TestProject_TimeValuesData.xlsx",
        "sheets": [
          "<Study Id 1>",
          "Laskin 1982.Group A"
        ],
        "importerConfiguration": "esqlabs_dataImporter_configuration.xml"
      }
      ## definitions/output-paths/aciclovir_fat_cell.json 
      {
        "id": "aciclovir_fat_cell",
        "path": "Organism|Fat|Intracellular|Aciclovir|Concentration in container"
      }
      ## definitions/output-paths/aciclovir_pvb.json 
      {
        "id": "aciclovir_pvb",
        "path": "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
      }
      ## definitions/parameter-identification/aciclovirmultiscenario.json 
      {
        "id": "aciclovirmultiscenario",
        "scenarios": [
          "piscenario_250mg",
          "piscenario_500mg"
        ],
        "parameters": [
          {
            "id": "lipophilicity",
            "scenarios": [
              "piscenario_250mg",
              "piscenario_500mg"
            ],
            "path": "Aciclovir|Lipophilicity",
            "units": "Log Units",
            "minValue": -10,
            "maxValue": 10,
            "startValue": 1
          },
          {
            "id": "tsspec",
            "scenarios": [
              "piscenario_250mg"
            ],
            "path": "Neighborhoods|Kidney_pls_Kidney_ur|Aciclovir|Renal Clearances-TS-Aciclovir|TSspec",
            "units": null,
            "minValue": 0,
            "maxValue": 10,
            "startValue": 0.5
          },
          {
            "id": "tsspec_2",
            "scenarios": [
              "piscenario_500mg"
            ],
            "path": "Neighborhoods|Kidney_pls_Kidney_ur|Aciclovir|Renal Clearances-TS-Aciclovir|TSspec",
            "units": null,
            "minValue": 0,
            "maxValue": 10,
            "startValue": 0.5
          }
        ],
        "outputMappings": [
          {
            "id": "plasma_(peripheral_venous_blood)",
            "scenarios": [
              "piscenario_250mg"
            ],
            "outputPath": "aciclovir_pvb",
            "observedData": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_",
            "scaling": "log",
            "xOffset": 0,
            "yOffset": 0,
            "xFactor": 1,
            "yFactor": 1,
            "weight": null
          },
          {
            "id": "plasma_(peripheral_venous_blood)_2",
            "scenarios": [
              "piscenario_500mg"
            ],
            "outputPath": "aciclovir_pvb",
            "observedData": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_5.0 mg/kg_iv_",
            "scaling": "log",
            "xOffset": 0,
            "yOffset": 0,
            "xFactor": 1,
            "yFactor": 1,
            "weight": null
          }
        ],
        "configuration": {}
      }
      ## definitions/parameter-identification/aciclovirsimple.json 
      {
        "id": "aciclovirsimple",
        "scenarios": [
          "pitestscenario"
        ],
        "parameters": [
          {
            "id": "lipophilicity",
            "scenarios": [
              "pitestscenario"
            ],
            "path": "Aciclovir|Lipophilicity",
            "units": "Log Units",
            "minValue": -10,
            "maxValue": 10,
            "startValue": 1
          }
        ],
        "outputMappings": [
          {
            "id": "plasma_(peripheral_venous_blood)",
            "scenarios": [
              "pitestscenario"
            ],
            "outputPath": "aciclovir_pvb",
            "observedData": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_",
            "scaling": "lin",
            "xOffset": 0,
            "yOffset": 0,
            "xFactor": 1,
            "yFactor": 1,
            "weight": null
          }
        ],
        "configuration": {
          "algorithm": "BOBYQA",
          "ciMethod": "hessian",
          "printEvaluationFeedback": true,
          "autoEstimateCI": false,
          "algorithmOptions": {
            "maxeval": 100,
            "ftol_rel": 0
          },
          "ciOptions": {
            "confLevel": 0.95
          }
        }
      }
      ## definitions/parameter-identification/aciclovirsimplepathid.json 
      {
        "id": "aciclovirsimplepathid",
        "scenarios": [
          "pitestscenario"
        ],
        "parameters": [
          {
            "id": "lipophilicity",
            "scenarios": [
              "pitestscenario"
            ],
            "path": "Aciclovir|Lipophilicity",
            "units": "Log Units",
            "minValue": -10,
            "maxValue": 10,
            "startValue": 1
          }
        ],
        "outputMappings": [
          {
            "id": "aciclovir_pvb",
            "scenarios": [
              "pitestscenario"
            ],
            "outputPath": "aciclovir_pvb",
            "observedData": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_",
            "scaling": "lin",
            "xOffset": 0,
            "yOffset": 0,
            "xFactor": 1,
            "yFactor": 1,
            "weight": null
          }
        ],
        "configuration": {}
      }
      ## definitions/parameter-sets/aciclovir.json 
      {
        "id": "aciclovir",
        "parameters": [
          {
            "containerPath": "Aciclovir",
            "parameterName": "Lipophilicity",
            "value": -0.1,
            "units": "Log Units"
          }
        ]
      }
      ## definitions/parameter-sets/global.json 
      {
        "id": "global",
        "parameters": [
          {
            "containerPath": "Organism|Liver",
            "parameterName": "EHC continuous fraction",
            "value": 1,
            "units": null
          }
        ]
      }
      ## definitions/parameter-sets/missingparam.json 
      {
        "id": "missingparam",
        "parameters": [
          {
            "containerPath": "foo",
            "parameterName": "bar",
            "value": 2,
            "units": null
          }
        ]
      }
      ## definitions/parameter-sets/sheet__with_comma.json 
      {
        "id": "sheet__with_comma",
        "parameters": [
          {
            "containerPath": "Organism|Liver",
            "parameterName": "EHC continuous fraction",
            "value": 1,
            "units": null
          }
        ]
      }
      ## definitions/plot-grids/aciclovir.json 
      {
        "id": "aciclovir",
        "plots": [
          "p1",
          "p2",
          "p3"
        ],
        "title": "GridTitle",
        "subtitle": "GridSubtitle"
      }
      ## definitions/plot-grids/aciclovir2.json 
      {
        "id": "aciclovir2",
        "plots": [
          "p2"
        ]
      }
      ## definitions/plot-grids/aciclovir3.json 
      {
        "id": "aciclovir3",
        "plots": [
          "p4"
        ]
      }
      ## definitions/plots/p1.json 
      {
        "id": "p1",
        "dataCombined": "aciclovirpvb",
        "plotType": "individual",
        "title": "PlotTitle",
        "xUnit": "h",
        "xValuesLimits": "0, 24",
        "subtitle": "PlotSubtitle"
      }
      ## definitions/plots/p2.json 
      {
        "id": "p2",
        "dataCombined": "aciclovirpvb",
        "plotType": "observedVsSimulated",
        "foldDistance": "2, 3"
      }
      ## definitions/plots/p3.json 
      {
        "id": "p3",
        "dataCombined": "aciclovirpvb",
        "plotType": "residualsVsSimulated"
      }
      ## definitions/plots/p4.json 
      {
        "id": "p4",
        "dataCombined": "aciclovirpop",
        "plotType": "population",
        "xUnit": "h",
        "xValuesLimits": "0, 24",
        "aggregation": "arithmetic",
        "nsd": 1.96
      }
      ## definitions/populations/testpopulation.json 
      {
        "id": "testpopulation",
        "species": "Human",
        "population": "European_ICRP_2002",
        "numberOfIndividuals": 2,
        "proportionOfFemales": 0,
        "weightUnit": "kg",
        "heightUnit": "cm",
        "ageMin": 22,
        "ageMax": 41,
        "BMIUnit": "kg/m²",
        "proteinOntogenies": ["CYP3A4:CYP3A4", "CYP2D6:CYP2C8"]
      }
      ## definitions/populations/testpopulation_csv.json 
      {
        "id": "testpopulation_csv",
        "type": "csv",
        "file": "TestPopulation.csv"
      }
      ## definitions/populations/testpopulation_noonto.json 
      {
        "id": "testpopulation_noonto",
        "species": "Human",
        "population": "European_ICRP_2002",
        "numberOfIndividuals": 2,
        "proportionOfFemales": 0,
        "weightUnit": "kg",
        "heightUnit": "cm",
        "ageMin": 22,
        "ageMax": 41,
        "BMIUnit": "kg/m²"
      }
      ## definitions/scenarios/piscenario_250mg.json 
      {
        "id": "piscenario_250mg",
        "individual": null,
        "population": null,
        "parameterSets": [
          "aciclovir"
        ],
        "initialConditions": [],
        "application": "protocol_250mg",
        "simulationTime": "0, 120, 1",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": []
      }
      ## definitions/scenarios/piscenario_500mg.json 
      {
        "id": "piscenario_500mg",
        "individual": null,
        "population": null,
        "parameterSets": [
          "aciclovir"
        ],
        "initialConditions": [],
        "application": "protocol_500mg",
        "simulationTime": "0, 120, 1",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": []
      }
      ## definitions/scenarios/pitestscenario.json 
      {
        "id": "pitestscenario",
        "individual": null,
        "population": null,
        "parameterSets": [],
        "initialConditions": [],
        "application": null,
        "simulationTime": null,
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": []
      }
      ## definitions/scenarios/populationscenario.json 
      {
        "id": "populationscenario",
        "individual": "indiv1",
        "population": "testpopulation",
        "parameterSets": [
          "global"
        ],
        "initialConditions": [],
        "application": "aciclovir_iv_250mg",
        "simulationTime": "0, 12, 20",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": []
      }
      ## definitions/scenarios/populationscenariofromcsv.json 
      {
        "id": "populationscenariofromcsv",
        "individual": "indiv1",
        "population": "testpopulation_csv",
        "parameterSets": [
          "global"
        ],
        "initialConditions": [],
        "application": "aciclovir_iv_250mg",
        "simulationTime": "0, 12, 20",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": []
      }
      ## definitions/scenarios/testscenario.json 
      {
        "id": "testscenario",
        "individual": "indiv1",
        "population": null,
        "parameterSets": [
          "global"
        ],
        "initialConditions": [],
        "application": "aciclovir_iv_250mg",
        "simulationTime": "0, 24, 60",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": [
          "aciclovir_pvb"
        ]
      }
      ## definitions/scenarios/testscenario2.json 
      {
        "id": "testscenario2",
        "individual": "indiv1",
        "population": null,
        "parameterSets": [
          "global",
          "aciclovir",
          "sheet__with_comma"
        ],
        "initialConditions": [],
        "application": "aciclovir_iv_250mg",
        "simulationTime": "0, 1, 60; 1, 12, 20",
        "simulationTimeUnit": "h",
        "steadyState": true,
        "steadyStateTime": 500,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": [
          "aciclovir_pvb",
          "aciclovir_fat_cell"
        ]
      }
      ## definitions/scenarios/testscenario_missingparam.json 
      {
        "id": "testscenario_missingparam",
        "individual": "indiv1",
        "population": null,
        "parameterSets": [
          "global",
          "missingparam"
        ],
        "initialConditions": [],
        "application": "aciclovir_iv_250mg",
        "simulationTime": "0, 24, 60",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": []
      }

# convertProjectToV6() converts an esqlabsR 5.7 project with quoted names and CSV populations

    Code
      .printConvertedProject(projectDir)
    Output
      ## Project.json 
      {
        "schemaVersion": "2.0",
        "esqlabsRVersion": "<version>",
        "definitionsFolder": "definitions",
        "filePaths": {
          "simulationsFolder": "Models/Simulations/",
          "populationsFolder": "Configurations/PopulationsCSV",
          "dataFolder": "Data/",
          "dataFile": "TestProject_TimeValuesData.xlsx",
          "dataImporterConfigurationFile": "esqlabs_dataImporter_configuration.xml",
          "outputFolder": "Results/"
        },
        "observedDataSources": [],
        "outputPaths": {},
        "scenarios": [],
        "parameterSets": {},
        "individualParameterSets": {},
        "applicationParameterSets": {},
        "initialConditions": {},
        "individuals": [],
        "populations": [],
        "applications": {},
        "dataCombined": null,
        "plots": null,
        "plotGrids": null,
        "parameterIdentification": null,
        "excel": {
          "configurationsFolder": "Configurations/",
          "modelParamsFile": "ModelParameters.xlsx",
          "individualsFile": "Individuals.xlsx",
          "populationsFile": "Populations.xlsx",
          "scenariosFile": "Scenarios.xlsx",
          "applicationsFile": "Applications.xlsx",
          "plotsFile": "Plots.xlsx",
          "parameterIdentificationFile": "ParameterIdentification.xlsx"
        }
      }
      ## definitions/application-parameter-sets/iv_250mg.json 
      {
        "id": "iv_250mg",
        "parameters": [
          {
            "containerPath": "Events|IV 250mg 10min|No formulation|Application_1|ProtocolSchemaItem",
            "parameterName": "Dose",
            "value": 250,
            "units": "mg"
          }
        ]
      }
      ## definitions/applications/iv_250mg.json 
      {
        "id": "iv_250mg",
        "parameterSets": [
          "iv_250mg"
        ]
      }
      ## definitions/data-combined/aciclovirpop.json 
      {
        "id": "aciclovirpop",
        "simulated": [
          {
            "label": "Population",
            "scenario": "adultpopscenario",
            "path": "aciclovir_pvb",
            "group": "Aciclovir Pop"
          }
        ]
      }
      ## definitions/data-combined/aciclovirpvb.json 
      {
        "id": "aciclovirpvb",
        "simulated": [
          {
            "label": "Aciclovir simulated",
            "scenario": "adultscenario",
            "path": "aciclovir_pvb",
            "group": "Aciclovir PVB"
          }
        ],
        "observed": [
          {
            "label": "Aciclovir observed",
            "dataSet": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_",
            "group": "Aciclovir PVB"
          }
        ]
      }
      ## definitions/individual-parameter-sets/adult.json 
      {
        "id": "adult",
        "parameters": [
          {
            "containerPath": "Organism|Kidney",
            "parameterName": "GFR",
            "value": 90,
            "units": "ml/min"
          }
        ]
      }
      ## definitions/individual-parameter-sets/child.json 
      {
        "id": "child",
        "parameters": [
          {
            "containerPath": "Organism|Kidney",
            "parameterName": "GFR",
            "value": 60,
            "units": "ml/min"
          }
        ]
      }
      ## definitions/individuals/adult.json 
      {
        "id": "adult",
        "species": "Human",
        "population": "European_ICRP_2002",
        "gender": "MALE",
        "weight": 73,
        "height": 176,
        "age": 30,
        "proteinOntogenies": "CYP3A4:CYP3A4",
        "parameterSets": [
          "adult"
        ]
      }
      ## definitions/individuals/child.json 
      {
        "id": "child",
        "species": "Human",
        "population": "European_ICRP_2002",
        "gender": "FEMALE",
        "weight": 20,
        "height": 115,
        "age": 6,
        "proteinOntogenies": ["CYP3A4:CYP3A4", "CYP2D6:CYP2C8"],
        "parameterSets": [
          "child"
        ]
      }
      ## definitions/observed-data-sources/testproject_timevaluesdata.json 
      {
        "id": "testproject_timevaluesdata",
        "type": "excel",
        "file": "TestProject_TimeValuesData.xlsx",
        "sheets": [
          "<Study Id 1>",
          "Laskin 1982.Group A"
        ],
        "importerConfiguration": "esqlabs_dataImporter_configuration.xml"
      }
      ## definitions/output-paths/aciclovir_fat.json 
      {
        "id": "aciclovir_fat",
        "path": "Organism|Fat|Intracellular|Aciclovir|Concentration in container"
      }
      ## definitions/output-paths/aciclovir_pvb.json 
      {
        "id": "aciclovir_pvb",
        "path": "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
      }
      ## definitions/parameter-identification/aciclovirfit.json 
      {
        "id": "aciclovirfit",
        "scenarios": [
          "piscenario",
          "piscenario2"
        ],
        "parameters": [
          {
            "id": "lipophilicity",
            "scenarios": [
              "piscenario"
            ],
            "path": "Aciclovir|Lipophilicity",
            "units": "Log Units",
            "minValue": -10,
            "maxValue": 10,
            "startValue": 1
          },
          {
            "id": "tsspec",
            "scenarios": [
              "piscenario",
              "piscenario2"
            ],
            "path": "Neighborhoods|Kidney_pls_Kidney_ur|Aciclovir|Renal Clearances-TS-Aciclovir|TSspec",
            "units": "mg",
            "minValue": 0,
            "maxValue": 10,
            "startValue": 0.5
          }
        ],
        "outputMappings": [
          {
            "id": "plasma_(peripheral_venous_blood)",
            "scenarios": [
              "piscenario"
            ],
            "outputPath": "aciclovir_pvb",
            "observedData": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_",
            "scaling": "lin",
            "xOffset": 0,
            "yOffset": 0,
            "xFactor": 1,
            "yFactor": 1,
            "weight": null
          },
          {
            "id": "plasma_(peripheral_venous_blood)_2",
            "scenarios": [
              "piscenario2"
            ],
            "outputPath": "aciclovir_pvb",
            "observedData": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_",
            "scaling": "lin",
            "xOffset": 0,
            "yOffset": 0,
            "xFactor": 1,
            "yFactor": 1,
            "weight": null
          }
        ],
        "configuration": {
          "algorithm": "BOBYQA",
          "ciMethod": "hessian",
          "printEvaluationFeedback": true,
          "autoEstimateCI": false,
          "algorithmOptions": {
            "maxeval": 100,
            "ftol_rel": 0
          },
          "ciOptions": {
            "confLevel": 0.95
          }
        }
      }
      ## definitions/parameter-sets/aciclovir.json 
      {
        "id": "aciclovir",
        "parameters": [
          {
            "containerPath": "Aciclovir",
            "parameterName": "Lipophilicity",
            "value": -0.1,
            "units": "Log Units"
          }
        ]
      }
      ## definitions/parameter-sets/global.json 
      {
        "id": "global",
        "parameters": [
          {
            "containerPath": "Organism|Liver",
            "parameterName": "EHC continuous fraction",
            "value": 1,
            "units": null
          }
        ]
      }
      ## definitions/parameter-sets/sheet__with_comma.json 
      {
        "id": "sheet__with_comma",
        "parameters": [
          {
            "containerPath": "Organism|Liver",
            "parameterName": "EHC continuous fraction",
            "value": 1,
            "units": null
          }
        ]
      }
      ## definitions/plot-grids/aciclovir.json 
      {
        "id": "aciclovir",
        "plots": [
          "p1",
          "p2"
        ],
        "title": "GridTitle",
        "subtitle": "GridSubtitle"
      }
      ## definitions/plot-grids/aciclovirpop.json 
      {
        "id": "aciclovirpop",
        "plots": [
          "p3"
        ]
      }
      ## definitions/plots/p1.json 
      {
        "id": "p1",
        "dataCombined": "aciclovirpvb",
        "plotType": "individual",
        "title": "PlotTitle",
        "xUnit": "h",
        "xValuesLimits": "0, 24",
        "subtitle": "PlotSubtitle"
      }
      ## definitions/plots/p2.json 
      {
        "id": "p2",
        "dataCombined": "aciclovirpvb",
        "plotType": "observedVsSimulated",
        "foldDistance": "2, 3"
      }
      ## definitions/plots/p3.json 
      {
        "id": "p3",
        "dataCombined": "aciclovirpop",
        "plotType": "population",
        "xUnit": "h",
        "xValuesLimits": "0, 24",
        "aggregation": "arithmetic",
        "nsd": 1.96
      }
      ## definitions/populations/adultpop.json 
      {
        "id": "adultpop",
        "species": "Human",
        "population": "European_ICRP_2002",
        "numberOfIndividuals": 2,
        "proportionOfFemales": 0,
        "weightUnit": "kg",
        "heightUnit": "cm",
        "ageMin": 22,
        "ageMax": 41,
        "BMIUnit": "kg/m²",
        "proteinOntogenies": ["CYP3A4:CYP3A4", "CYP2D6:CYP2C8"]
      }
      ## definitions/populations/csvpop.json 
      {
        "id": "csvpop",
        "species": "Human",
        "population": "European_ICRP_2002",
        "numberOfIndividuals": 2,
        "proportionOfFemales": 0,
        "weightUnit": "kg",
        "heightUnit": "cm",
        "ageMin": 22,
        "ageMax": 41,
        "BMIUnit": "kg/m²"
      }
      ## definitions/populations/csvpop_csv.json 
      {
        "id": "csvpop_csv",
        "type": "csv",
        "file": "CsvPop.csv"
      }
      ## definitions/scenarios/adultpopscenario.json 
      {
        "id": "adultpopscenario",
        "individual": "adult",
        "population": "adultpop",
        "parameterSets": [
          "global"
        ],
        "initialConditions": [],
        "application": "iv_250mg",
        "simulationTime": "0, 12, 20",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": []
      }
      ## definitions/scenarios/adultscenario.json 
      {
        "id": "adultscenario",
        "individual": "adult",
        "population": null,
        "parameterSets": [
          "global",
          "aciclovir",
          "sheet__with_comma"
        ],
        "initialConditions": [],
        "application": "iv_250mg",
        "simulationTime": "0, 24, 60",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": [
          "aciclovir_pvb"
        ]
      }
      ## definitions/scenarios/childscenario.json 
      {
        "id": "childscenario",
        "individual": "child",
        "population": null,
        "parameterSets": [
          "global"
        ],
        "initialConditions": [],
        "application": "iv_250mg",
        "simulationTime": "0, 24, 60",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": [
          "aciclovir_pvb",
          "aciclovir_fat"
        ]
      }
      ## definitions/scenarios/csvpopscenario.json 
      {
        "id": "csvpopscenario",
        "individual": "adult",
        "population": "csvpop_csv",
        "parameterSets": [
          "global"
        ],
        "initialConditions": [],
        "application": "iv_250mg",
        "simulationTime": "0, 12, 20",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": []
      }
      ## definitions/scenarios/piscenario.json 
      {
        "id": "piscenario",
        "individual": null,
        "population": null,
        "parameterSets": [
          "aciclovir"
        ],
        "initialConditions": [],
        "application": "iv_250mg",
        "simulationTime": "0, 120, 1",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": [
          "aciclovir_pvb"
        ]
      }
      ## definitions/scenarios/piscenario2.json 
      {
        "id": "piscenario2",
        "individual": null,
        "population": null,
        "parameterSets": [
          "aciclovir"
        ],
        "initialConditions": [],
        "application": "iv_250mg",
        "simulationTime": "0, 120, 1",
        "simulationTimeUnit": "h",
        "steadyState": false,
        "steadyStateTime": 1000,
        "steadyStateTimeUnit": "min",
        "overwriteFormulasInSS": false,
        "modelFile": "Aciclovir.pkml",
        "outputPaths": [
          "aciclovir_pvb"
        ]
      }

# a workbook the property sheet does not name is reported and not converted

    Code
      cat(converted$warnings, sep = "\n\n")
    Output
      ! 1 workbook in the configurations folder was not converted: 'Plots.xlsx'.
      i Only the workbooks the project configuration names are converted. This one stays where it is.

# a workbook that is missing and one that is not used are reported

    Code
      cat(converted$warnings, sep = "\n\n")
    Output
      ! 1 workbook the project configuration names is not in the configurations folder: 'Plots.xlsx'.
      i The converted project has nothing from it.
      
      ! 1 workbook in the configurations folder was not converted: 'Scenarios - Copy.xlsx'.
      i Only the workbooks the project configuration names are converted. This one stays where it is.

# convertProjectToV6() refuses a data file outside the data folder

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x dataFile points outside dataFolder: '../Elsewhere/Data.xlsx'.
      i Move the file into that folder, or point dataFolder at the folder that holds it, then convert again.

# convertProjectToV6() refuses a workbook file name outside the configurations folder

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x plotsFile points outside configurationsFolder: '../Plots.xlsx'.
      i Move the file into that folder, or point configurationsFolder at the folder that holds it, then convert again.

# convertProjectToV6() refuses a project whose workbooks it cannot find

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x The configurations folder 'Missing' holds none of the workbooks the project configuration names, so there is nothing to convert.
      i Point configurationsFolder at the folder of the project that holds the workbooks, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x The configurations folder 'MYCONF' holds none of the workbooks the project configuration names, so there is nothing to convert.
      i "MYCONF" is the name of a set environment variable, which esqlabsR 5 replaced by its value. The conversion does not: the configurations folder has to be a folder of the project.
      i Point configurationsFolder at the folder of the project that holds the workbooks, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x The property sheet names no configurationsFolder, so there is no esqlabsR 5 workbook to convert.
      i Point configurationsFolder at the folder of the project that holds the workbooks, then convert again.

# convertProjectToV6() refuses a folder outside the project folder

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x A folder of the project points outside the project folder:
      * dataFolder: '<tmp-path>'
      i A v6 project keeps its folders inside the project folder, or names them through an environment variable. Move the folder into the project and give its path from the project folder, or write the value with the variable, such as "${SHARED}/Data", then convert again.

---

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x A folder of the project points outside the project folder:
      * dataFolder: '../elsewhere'
      i A v6 project keeps its folders inside the project folder, or names them through an environment variable. Move the folder into the project and give its path from the project folder, or write the value with the variable, such as "${SHARED}/Data", then convert again.

---

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x A folder of the project points outside the project folder:
      * modelFolder: '../Models/Simulations'
      i A v6 project keeps its folders inside the project folder, or names them through an environment variable. Move the folder into the project and give its path from the project folder, or write the value with the variable, such as "${SHARED}/Data", then convert again.

---

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x A folder of the project points outside the project folder:
      * outputFolder: 'Results/../../Results'
      i A v6 project keeps its folders inside the project folder, or names them through an environment variable. Move the folder into the project and give its path from the project folder, or write the value with the variable, such as "${SHARED}/Data", then convert again.

---

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x configurationsFolder points outside the project folder: '../Configurations'.
      i The esqlabsR 5 workbooks move into the 'esqlabsR5' folder of the project, so they have to be inside it. Move the configurations folder into the project and give its path from the project folder, then convert again.

---

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x configurationsFolder points outside the project folder: '${ESQLABSR_TEST_CONFIGURATIONS}'.
      i The esqlabsR 5 workbooks move into the 'esqlabsR5' folder of the project, so they have to be inside it. Move the configurations folder into the project and give its path from the project folder, then convert again.

# convertProjectToV6() refuses a property esqlabsR 5.7.0 does not know

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' has properties that esqlabsR 5.7.0 does not know: simulationsFolder and reviewedBy.
      i Remove the rows or give them the names esqlabsR 5.7.0 uses, then convert again.

# convertProjectToV6() refuses a project without a data folder

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x The project configuration names no dataFolder.
      i Give dataFolder the path of the data folder from the project folder, then convert again.

# convertProjectToV6() refuses an output mapping without an output path

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x An output mapping of parameter identification task "AciclovirSimplePathId" has no output path.
      i Fill the OutputPath column in every row of the PIOutputMappings sheet, then convert again.

# convertProjectToV6() refuses a population file outside the populations folder

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x The population "../CsvPop" is read from a file outside the populations folder: '../CsvPop.csv'.
      i Move the file into the populationsFolder, give its name without '.csv' as the PopulationId, and convert again.

# the conversion summary names each folder value it rewrote

    Code
      cat(summary, sep = "\n")
    Output
      v Converted the esqlabsR 5 project. Its esqlabsR 5 workbooks are now in '<tmp-path>'. The v6 project holds:
      i Folders name an environment variable the esqlabsR 5 way, as a part of the path. A v6 project writes them as `${NAME}`, so the values were rewritten:
      * modelFolder: "MDL/Simulations/" -> "${MDL}/Simulations/"
      * dataFolder: "OBSDATA" -> "${OBSDATA}"
      i A population that scenarios read from a CSV file has the same id as a population created from demographics. In a v6 project they are two populations, so the one read from the file got its own id:
      * "TestPopulation" -> "TestPopulation_CSV"
      i Some sheets with no place in a v6 project were not converted. The esqlabsR 5 workbooks in 'esqlabsR5' keep them:
      * 'Populations.xlsx': "UserDefinedVariability"
      * 'Plots.xlsx': "exportConfiguration", "dataTypes", "plotTypes", and "ObservedDataNames"
      i Load '<tmp-path>' with `loadProject()` and check the project with `validateProject()`.
      i To work with the project in Excel, write its Excel files with `exportProjectToExcel()`.

# the conversion summary lists the columns a v6 project has no place for

    Code
      cat(grep("column", summary, value = TRUE))
    Output
      i Some columns with no place in a v6 project were not converted. The esqlabsR 5 workbooks in 'esqlabsR5' keep them:
      * 'Scenarios.xlsx', sheet "Scenarios": Comment and Reviewed {by}
      * 'ModelParameters.xlsx', sheet "Global": Source
      * 'Plots.xlsx', sheet "DataCombined": Comment
      * 'Plots.xlsx', sheet "plotConfiguration": Comment
      * 'Plots.xlsx', sheet "plotGrids": Comment

# a workbook that holds the sheets of two others is converted once for each

    Code
      cat(grep("Notes", summary, value = TRUE))
    Output
      i Some sheets with no place in a v6 project were not converted. The esqlabsR 5 workbooks in 'esqlabsR5' keep them:
      * 'All.xlsx': "exportConfiguration", "dataTypes", "plotTypes", and "Notes"
      * 'Populations.xlsx': "UserDefinedVariability"

# references to two sheets whose names give one id keep their own sheet

    Code
      cat(.redactTmpDir(grep("renamed:", converted$warnings, value = TRUE)), sep = "\n")
    Output
      ! 1 parameter set in 'ModelParameters.xlsx' reuses an id that is already taken, so it was renamed:
      * "Dose_A" -> "Dose_A_2"
      i All parameter sets of a v6 project share one list of ids, so one sheet name cannot serve two sets. The references to this sheet point at the renamed set. To choose the id yourself, rename the sheet and its references in the esqlabsR 5 workbooks and convert the project again, see `?convertProjectToV6`.
      ! 1 parameter set in 'Individuals.xlsx' reuses an id that is already taken, so it was renamed:
      * "Child 1" -> "Child 1_2"
      i All parameter sets of a v6 project share one list of ids, so one sheet name cannot serve two sets. The references to this sheet point at the renamed set. To choose the id yourself, rename the sheet and its references in the esqlabsR 5 workbooks and convert the project again, see `?convertProjectToV6`.
      ! 1 parameter set in 'Applications.xlsx' reuses an id that is already taken, so it was renamed:
      * "IV_5mg" -> "IV_5mg_2"
      i All parameter sets of a v6 project share one list of ids, so one sheet name cannot serve two sets. The references to this sheet point at the renamed set. To choose the id yourself, rename the sheet and its references in the esqlabsR 5 workbooks and convert the project again, see `?convertProjectToV6`.

# a filled UserDefinedVariability sheet is reported

    Code
      cat(conditionMessage(warning))
    Output
      ! The UserDefinedVariability sheet of '<tmp-path>' is not converted: 1 row of parameter variability.
      i esqlabsR 5 did not read the sheet, and a v6 population has no field for it. The esqlabsR 5 workbook in 'esqlabsR5' keeps it.

# the age unit of a population is kept, and its gestational age is reported

    Code
      cat(inMonths$warnings, sep = "\n")
    Output
      ! A v6 population has no gestational age, so these columns of the Demographics sheet in '<tmp-path>' were not converted: gestationalAgeMin and gestationalAgeMax.
      i esqlabsR 5 used them to create the population, so the converted population can differ.

# convertProjectToV6() stops on a scenario boolean it cannot read, before changing the folder

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x Cannot read the SteadyState value "yes" in '<tmp-path>' as true or false.
      i Use `TRUE` or `FALSE`, then convert again.

# convertProjectToV6() stops at a time without a unit, before changing the folder

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x Scenarios "AdultScenario" and "ChildScenario" in '<tmp-path>' have a SimulationTime without a SimulationTimeUnit.
      i Fill the unit, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x Scenarios "AdultScenario" and "ChildScenario" in '<tmp-path>' have a SteadyStateTime without a SteadyStateTimeUnit.
      i Fill the unit, then convert again.

# convertProjectToV6() stops at an id used by two rows, before changing the folder

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the Scenarios sheet in '<tmp-path>' has the Scenario_name "AdultScenario".
      i Give each row its own Scenario_name, or delete the extra rows, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the IndividualBiometrics sheet in '<tmp-path>' has the IndividualId "Adult".
      i Give each row its own IndividualId, or delete the extra rows, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the Demographics sheet in '<tmp-path>' has the PopulationName "AdultPop".
      i Give each row its own PopulationName, or delete the extra rows, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the PIConfiguration sheet in '<tmp-path>' has the PITaskName "AciclovirFit".
      i Give each row its own PITaskName, or delete the extra rows, then convert again.

# text in a cell that holds a number is left out, and the cell is named

    Code
      cat(.redactTmpDir(converted$warnings), sep = "\n")
    Output
      ! 2 cells in the Demographics sheet of '<tmp-path>' hold text where a number belongs, so they were not converted:
      x Row 3, column weightMin: "60 kg".
      x Row 4, column weightMin: "60 kg".
      i Set the values in the converted project, or correct the cells and convert the project again, see `?convertProjectToV6`. The decimal separator is ".".
      ! 1 cell in the IndividualBiometrics sheet of '<tmp-path>' holds text where a number belongs, so it was not converted:
      x Row 2, column Weight [kg]: "about {70}".
      i Set the value in the converted project, or correct the cell and convert the project again, see `?convertProjectToV6`. The decimal separator is ".".
      ! 1 cell in the PIOutputMappings sheet of '<tmp-path>' holds text where a number belongs, so it was not converted:
      x Row 2, column Weight: "1, x".
      i Set the value in the converted project, or correct the cell and convert the project again, see `?convertProjectToV6`. The decimal separator is ".".

# a plot id used by two rows is reported, and the last row is kept

    Code
      cat(conditionMessage(warning))
    Output
      ! 1 id is used by more than one row of the plotConfiguration sheet: "P1".
      i The converted project has only the last row of this id. To keep every row, give each one its own id in the esqlabsR 5 workbook and convert the project again, see `?convertProjectToV6`.

# an observed curve without a data set is converted and reported

    Code
      cat(converted$warnings[[1]])
    Output
      ! 1 data combination has an observed curve that names no data set: "aciclovirpvb".
      i A row marked "observed" in the DataCombined sheet has an empty dataSet cell. The curve is converted without a data set, and `validateProject()` reports it until you define the data combination again with `addDataCombined()`.

# an ObservedDataSheet the data workbook lacks is reported

    Code
      cat(conditionMessage(warning))
    Output
      ! A sheet named in the ObservedDataSheet column of the PIOutputMappings sheet is not in the data workbook: "Laskin 1982.Group B".
      i A v6 project reads every sheet of the data workbook and finds a mapping's data set by its name, so the column is not converted. A data set on a sheet the workbook does not have is not in the project, and `validateProject()` reports the mapping that names it.
      i Add the data with `addObservedDataSource()`.

# a missing data workbook is reported once, not for each ObservedDataSheet

    Code
      cat(converted$warnings[[1]])
    Output
      ! The data file 'TestProject_TimeValuesData.xlsx' was not found, so the converted project has no observed data.
      i A plot or a parameter identification that uses observed data does not work until you add the data with `addObservedDataSource()`.

# the conversion warns naming each renamed duplicate parameter set

    Code
      cat(renameWarning)
    Output
      ! 1 parameter set in 'Individuals.xlsx' reuses an id that is already taken, so it was renamed:
      * "Global" -> "Global_2"
      i All parameter sets of a v6 project share one list of ids, so one sheet name cannot serve two sets. The references to this sheet point at the renamed set. To choose the id yourself, rename the sheet and its references in the esqlabsR 5 workbooks and convert the project again, see `?convertProjectToV6`.

