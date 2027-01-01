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
      x '<tmp-path>' is already the project configuration of a v6 project: it has a schemaVersion row.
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
      x "Test Scenario" and "Test,Scenario" -> "test_scenario"
      i Two distinct ids that canonicalize to the same id are ambiguous; rename so they differ by more than case or forbidden characters.

# all sheets and columns missing from the esqlabsR 5.7 layout are named at once

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The conversion reads only the workbook layout of esqlabsR 5.7.0, and this project does not have it:
      * 'Scenarios.xlsx' has no OutputPaths sheet.
      * 'Populations.xlsx' has no Demographics sheet.
      * 'Plots.xlsx' has no DataCombined and plotGrids sheets.
      * 'ParameterIdentification.xlsx' has no PIParameters sheet.
      * The Scenarios sheet of 'Scenarios.xlsx' has no ReadPopulationFromCSV and ModelFile columns.
      * The IndividualBiometrics sheet of 'Individuals.xlsx' has no Protein Ontogenies column.
      * The plotConfiguration sheet of 'Plots.xlsx' has no plotID column.
      * The PIOutputMappings sheet of 'ParameterIdentification.xlsx' has no OutputPath column.
      * The PIConfiguration sheet of 'ParameterIdentification.xlsx' has no CIMethod column.
      i Add what is missing, then convert again.

# convertProjectToV6() puts the folder back when the project cannot be written

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The conversion stopped, and the project folder was put back as it was.
      i Fix what the error below points at, then convert again. A workbook that is open in Excel cannot be moved, so close it first.
      Caused by error in `fail()`:
      ! The disk is full.

# a file the restore cannot move back is named, and kept in esqlabsR5/

    Code
      cat(warnings, sep = "\n")
    Output
      ! The project folder could not be put back completely. These files are not where they were before: 'ProjectConfiguration.xlsx', 'ProjectConfiguration.json', 'Configurations/Scenarios.xlsx', 'Configurations/ModelParameters.xlsx', 'Configurations/Individuals.xlsx', 'Configurations/Populations.xlsx', 'Configurations/Applications.xlsx', 'Configurations/Plots.xlsx', and 'Configurations/ParameterIdentification.xlsx'.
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
            "observedData": "Laskin 1982.Group A_Aciclovir_1_Human_MALE_PeripheralVenousBlood_Plasma_2.5 mg/kg_iv_",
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
          "objectiveFunction": {
            "type": "lsq",
            "residualWeightingMethod": "std",
            "robustMethod": "huber",
            "scaleVar": true,
            "linScaleCV": 0.2,
            "logScaleSD": 0.1
          },
          "simulationRunOptions": {
            "numberOfCores": 2,
            "checkForNegativeValues": false
          },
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
        "xAxisScale": "linear",
        "xValuesLimits": "0, 24",
        "subtitle": "PlotSubtitle",
        "linesColor": "red, blue",
        "legendPosition": "insideTopRight",
        "titleSize": 14,
        "displayLLOQ": false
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
        "plotType": "residualsVsSimulated",
        "xAxisScale": "log"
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
      ## definitions/scenarios/childscenario.json 
      {
        "id": "childscenario",
        "label": "ChildScenario",
        "individual": "child",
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
      ## definitions/scenarios/piscenario_250mg.json 
      {
        "id": "piscenario_250mg",
        "label": "PIScenario_250mg",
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
        "label": "PIScenario_500mg",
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
        "label": "PITestScenario",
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
        "label": "PopulationScenario",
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
        "label": "PopulationScenarioFromCSV",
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
        "label": "TestScenario",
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
        "label": "TestScenario2",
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
        "label": "TestScenario_missingParam",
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

# convertProjectToV6() stops when a folder or a file the project configuration names is not found

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x The project configuration names folders or files that were not found:
      * dataFolder: 'Data/'
      * plotsFile: 'Plots.xlsx'
      * dataFile: 'TestProject_TimeValuesData.xlsx'
      * dataImporterConfigurationFile: 'esqlabs_dataImporter_configuration.xml'
      i Correct the Value of each, then convert again.

# convertProjectToV6() refuses a data file and a workbook outside their folders

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x dataFile points outside dataFolder: '../Elsewhere/Data.xlsx'.
      i Move the file into that folder, or point dataFolder at the folder that holds it, then convert again.

---

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x plotsFile points outside configurationsFolder: '../Plots.xlsx'.
      i Move the file into that folder, or point configurationsFolder at the folder that holds it, then convert again.

# convertProjectToV6() refuses a folder outside the project folder

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x Folders of the project point outside the project folder:
      * modelFolder: '../Models/Simulations'
      * dataFolder: '<tmp-path>'
      * outputFolder: 'Results/../../Results'
      i A v6 project keeps its folders inside the project folder, or names them through an environment variable. Move the folder into the project and give its path from the project folder, or write the value with the variable, such as "${SHARED}/Data", then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x configurationsFolder points outside the project folder: '../Configurations'.
      i The esqlabsR 5 workbooks move into the 'esqlabsR5' folder of the project, so they have to be inside it. Move the configurations folder into the project and give its path from the project folder, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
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

# convertProjectToV6() names all values the project configuration lacks

    Code
      convertProjectToV6(configPath)
    Condition
      Error in `convertProjectToV6()`:
      x '<tmp-path>' gives no Value for plotsFile and dataFolder.
      i Fill them, then convert again.

# convertProjectToV6() refuses an output mapping without an output path

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x An output mapping of parameter identification task "AciclovirSimplePathId" has no output path.
      i Fill the OutputPath column in every row of the PIOutputMappings sheet, then convert again.

# the conversion summary names the rewritten folders, the renamed populations and the next steps

    Code
      cat(summary, sep = "\n")
    Output
      v Converted the esqlabsR 5 project. Its esqlabsR 5 workbooks are now in '<tmp-path>'. The v6 project holds:
      i Folders name an environment variable the esqlabsR 5 way, as a part of the path. A v6 project writes them as `${NAME}`, so the values were rewritten:
      * modelFolder: "MDL/Simulations/" -> "${MDL}/Simulations/"
      * dataFolder: "OBSDATA" -> "${OBSDATA}"
      i A population that scenarios read from a CSV file has the same id as a population created from demographics. In a v6 project they are two populations, so the one read from the file got its own id:
      * "TestPopulation" -> "TestPopulation_CSV"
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

# sheets and rows that are no parameters are left out

    Code
      cat(.redactTmpDir(converted$warnings), sep = "\n")
    Output
      ! Skipped sheet "Notes {draft}" in '<tmp-path>': not a parameter sheet.
      i A parameter sheet has the columns Container Path, Parameter Name, Value, and Units.
      ! Skipped sheet "Child" in '<tmp-path>': not a parameter sheet.
      i A parameter sheet has the columns Container Path, Parameter Name, Value, and Units.
      ! 1 individual in '<tmp-path>' is converted without the parameter set of its own sheet, because the sheet is not a parameter sheet: "Child".
      i Nothing else reports this: no parameter set is applied to the individual, and the project still validates, so every scenario using it runs on the unmodified model. Add the set with `addIndividualParameterSet()` and name it in the `parameterSets` of the individual with `setIndividual()`.
      ! Skipped sheet "Notes" in '<tmp-path>': not a parameter sheet.
      i A parameter sheet has the columns Container Path, Parameter Name, Value, and Units.

# the conversion warns that the gestational age of a population is not converted

    Code
      cat(.redactTmpDir(converted$warnings), sep = "\n")
    Output
      ! A v6 population has no gestational age, so these columns of the Demographics sheet in '<tmp-path>' were not converted: gestationalAgeMin and gestationalAgeMax.
      i esqlabsR 5 used them to create the population, so the converted population can differ.

# convertProjectToV6() stops when SteadyState is neither TRUE nor FALSE

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x Cannot read the SteadyState value "yes" in '<tmp-path>' as true or false.
      i Use `TRUE` or `FALSE`, then convert again.

# convertProjectToV6() stops when a scenario has a time without a unit

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x Scenarios "TestScenario" and "TestScenario2" in '<tmp-path>' have a SimulationTime without a SimulationTimeUnit.
      i Fill the unit, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir))
    Condition
      Error in `convertProjectToV6()`:
      x Scenarios "TestScenario" and "TestScenario2" in '<tmp-path>' have a SteadyStateTime without a SteadyStateTimeUnit.
      i Fill the unit, then convert again.

# convertProjectToV6() stops when two rows have the same id

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the Scenarios sheet in '<tmp-path>' has the Scenario_name "TestScenario".
      i Give each row its own Scenario_name, or delete the extra rows, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the OutputPaths sheet in '<tmp-path>' has the OutputPathId "Aciclovir_PVB".
      i Give each row its own OutputPathId, or delete the extra rows, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the IndividualBiometrics sheet in '<tmp-path>' has the IndividualId "Indiv1".
      i Give each row its own IndividualId, or delete the extra rows, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the Demographics sheet in '<tmp-path>' has the PopulationName "TestPopulation".
      i Give each row its own PopulationName, or delete the extra rows, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the PIConfiguration sheet in '<tmp-path>' has the PITaskName "AciclovirSimple".
      i Give each row its own PITaskName, or delete the extra rows, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the plotConfiguration sheet in '<tmp-path>' has the plotID "P1".
      i Give each row its own plotID, or delete the extra rows, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x More than one row of the plotGrids sheet in '<tmp-path>' has the name "Aciclovir".
      i Give each row its own name, or delete the extra rows, then convert again.

# convertProjectToV6() stops when a name is written with and without quotes

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The Scenario_name column in '<tmp-path>' has the same name with and without quotes: TestScenario and "TestScenario".
      i A v6 project does not keep the quotes. Write the name the same way everywhere, or use different names, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The DataCombinedName column in '<tmp-path>' has the same name with and without quotes: AciclovirPVB and "AciclovirPVB".
      i A v6 project does not keep the quotes. Write the name the same way everywhere, or use different names, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The PITaskName column in '<tmp-path>' has the same name with and without quotes: AciclovirSimple and "AciclovirSimple".
      i A v6 project does not keep the quotes. Write the name the same way everywhere, or use different names, then convert again.

# convertProjectToV6() stops at text in a cell that holds a number, and names the cell

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x Cells in the Demographics sheet of '<tmp-path>' hold text where a number belongs:
      * Row 3, column weightMin: "60 kg"
      * Row 4, column weightMin: "60 kg"
      * Row 3, column weightMax: "about {95}"
      i Enter numbers, with "." as the decimal separator, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x A cell in the Global sheet of '<tmp-path>' holds text where a number belongs:
      * Row 2, column Value: "1,5"
      i Enter a number, with "." as the decimal separator, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x A cell in the plotConfiguration sheet of '<tmp-path>' holds text where a number belongs:
      * Row 2, column titleSize: "large"
      i Enter a number, with "." as the decimal separator, then convert again.

---

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x A cell in the PIOutputMappings sheet of '<tmp-path>' holds text where a number belongs:
      * Row 2, column Weight: "1, x"
      i Enter a number, with "." as the decimal separator, then convert again.

# convertProjectToV6() stops when cells a plot needs are empty

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x Required cells in '<tmp-path>' are empty:
      * Sheet DataCombined, row 4: dataType
      * Sheet DataCombined, row 5: label
      * Sheet DataCombined, row 6: scenario
      * Sheet DataCombined, row 6: path
      * Sheet DataCombined, row 7: dataSet
      * Sheet plotConfiguration, row 2: DataCombinedName
      * Sheet plotConfiguration, row 3: plotType
      * Sheet plotGrids, row 2: plotIDs
      i Fill the cells, or delete the rows, then convert again.

# convertProjectToV6() stops when an ObservedDataSheet is not in the data workbook

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The ObservedDataSheet column of the PIOutputMappings sheet in '<tmp-path>' names a sheet that is not in the data workbook: "Laskin 1982.Group B".
      i Correct the name, or add the sheet to the data workbook, then convert again.

# convertProjectToV6() stops when the rows of a parameter-identification Group differ

    Code
      convertProjectToV6(legacyExcelProjectPath(projectDir), silent = TRUE)
    Condition
      Error in `convertProjectToV6()`:
      x The rows of a Group in the PIParameters sheet differ in MinValue, MaxValue or StartValue. Parameter identification task "AciclovirMultiScenario", parameter "Aciclovir|Lipophilicity".
      i The rows of a Group are one parameter estimated for all their scenarios. Give them the same values, or a Group each, then convert again.

