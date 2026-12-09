# Copyright 2026 European Medicines Agency
#
# This software is developed by the DARWIN EU Coordination Centre
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# This study code contains unmodified open source dependencies.

test_that("Objective 1a Main", {

  # Required variables
  cohortSet <- CDMConnector::readCohortSet(path = system.file(package = "EUPAS107708",
                                                              "cohorts",
                                                              "cohorts"))
  runDir <- file.path(tempdir())

  # Read patients if JSON has not been created
  TestGenerator::readPatients(filePath = testthat::test_path("RSV_Test_Data_sensitivity_analyses.xlsx"),
                              testName = "RSV_Test_Data_sensitivity_analyses")

  # Push patients to CDM
  cdm <- TestGenerator::patientsCDM(testName = "RSV_Test_Data_sensitivity_analyses")

  # cdm$person

  # Run study objective
  objective1a <- Objective1A$new(cdm, cohortSet, runDir)
  objective1a$run()

  # objective1a$incidence

  # TESTS
  expect_true(!is.null(objective1a$incidence))

  # Delete directory
  unlink(runDir, recursive = TRUE)
})

test_that("Objective 1a Sensitivity", {

  # Required variables
  cohortSet <- CDMConnector::readCohortSet(path = system.file(package = "EUPAS107708",
                                                              "cohorts",
                                                              "cohorts"))
  runDir <- file.path(tempdir())

  # Read patients if JSON has not been created
  TestGenerator::readPatients(filePath = testthat::test_path("testPatientsRSV.xlsx"),
                              testName = "rsvpatients")

  # Push patients to CDM
  cdm <- TestGenerator::patientsCDM(testName = "rsvpatients")

  # cdm$person

  # Run study objective
  objective1a <- Objective1A$new(cdm, cohortSet, runDir)
  objective1a$run()

  # objective1a$incidence

  # TESTS
  expect_true(!is.null(objective1a$incidence))

  # Delete directory
  unlink(runDir, recursive = TRUE)
})

test_that("Objective 1b", {

  # Required variables
  runDir <- file.path(tempdir())
  dbName <- "blankcdm"

  # Read patients if JSON has not been created
  # TestGenerator::readPatients(filePath = testthat::test_path("testPatientsRSV.xlsx"),
  #                             testName = "rsvpatients")

  # Push patients to CDM
  cdm <- TestGenerator::patientsCDM(testName = "rsvpatients")
  cohortSet <- CDMConnector::readCohortSet(path = system.file(package = "EUPAS107708",
                                                              "cohorts",
                                                              "cohorts"))

  # Run study objective
  objective1b = Objective1B$new(cdm, cohortSet, runDir)
  objective1b$run()

  # TESTS
  expect_true(!is.null(objective1b$incidence))
  expect_true(!is.null(objective1b$prevalence))

  # Delete directory
  unlink(runDir, recursive = TRUE)
})

test_that("Objective 2", {

  # Required variables
  runDir <- file.path(tempdir())
  dbName <- "blankcdm"

  # Read patients if JSON has not been created
  # TestGenerator::readPatients(filePath = testthat::test_path("testPatientsRSV.xlsx"),
  #                             testName = "rsvpatients")

  # Push patients to CDM
  cdm <- TestGenerator::patientsCDM(testName = "rsvpatients")
  cohortSet <- CDMConnector::readCohortSet(path = system.file(package = "EUPAS107708",
                                                              "cohorts",
                                                              "cohorts"))

  # Run study objective
  objective2 = Objective2$new(cdm, cohortSet, runDir, dbName)
  objective2$run()

  # TESTS
  expect_true(!is.null(list.files(objective2$workDir)))

  # Delete directory
  unlink(runDir, recursive = TRUE)
})

test_that("Objective 3", {

  # Required variables
  runDir <- file.path(tempdir())
  dbName <- "blankcdm"

  # Read patients if JSON has not been created
  # TestGenerator::readPatients(filePath = testthat::test_path("testPatientsRSV.xlsx"),
  #                             testName = "rsvpatients")

  # Push patients to CDM
  cdm <- TestGenerator::patientsCDM(testName = "rsvpatients")
  cohortSet <- CDMConnector::readCohortSet(path = system.file(package = "EUPAS107708",
                                                              "cohorts",
                                                              "cohorts"))

  # Run study objective
  objective3 = Objective3$new(cdm, cohortSet, runDir)
  objective3$run()

  # TESTS
  expect_true(!is.null(objective3$prevalence))

  # Delete directory
  unlink(runDir, recursive = TRUE)
})

test_that("Objective 4a", {

  # Required variables
  runDir <- file.path(tempdir())
  dbName <- "blankcdm"

  # Read patients if JSON has not been created
  # TestGenerator::readPatients(filePath = testthat::test_path("testPatientsRSV.xlsx"),
  #                             testName = "rsvpatients")

  # Push patients to CDM
  cdm <- TestGenerator::patientsCDM(testName = "rsvpatients")
  cohortSet <- CDMConnector::readCohortSet(path = system.file(package = "EUPAS107708",
                                                              "cohorts",
                                                              "cohorts"))

  # Run study objective
  objective4a = Objective4A$new(cdm, cohortSet, runDir)
  objective4a$run()

  # TESTS
  expect_true(!is.null(objective4a$prevalence))

  # Delete directory
  unlink(runDir, recursive = TRUE)
})

test_that("Objective 4b", {

  # Required variables
  runDir <- file.path(tempdir())
  dbName <- "blankcdm"

  # Read patients if JSON has not been created
  # TestGenerator::readPatients(filePath = testthat::test_path("testPatientsRSV.xlsx"),
  #                             testName = "rsvpatients")

  # Push patients to CDM
  cdm <- TestGenerator::patientsCDM(testName = "rsvpatients")
  cohortSet <- CDMConnector::readCohortSet(path = system.file(package = "EUPAS107708",
                                                              "cohorts",
                                                              "cohorts"))

  # Run study objective
  objective4b = Objective4B$new(cdm, cohortSet, runDir)
  objective4b$run()

  # TESTS
  expect_true(!is.null(objective4b$prevalence))

  # Delete directory
  unlink(runDir, recursive = TRUE)
})

test_that("Objective 5", {

  # Required variables
  runDir <- file.path(tempdir())
  dbName <- "blankcdm"

  # Read patients if JSON has not been created
  # TestGenerator::readPatients(filePath = testthat::test_path("testPatientsRSV.xlsx"),
  #                             testName = "rsvpatients")

  # Push patients to CDM
  cdm <- TestGenerator::patientsCDM(testName = "rsvpatients")
  cohortSet <- CDMConnector::readCohortSet(path = system.file(package = "EUPAS107708",
                                                              "cohorts",
                                                              "cohorts"))

  # Run study objective
  objective5 = Objective5$new(cdm, cohortSet, runDir)
  objective5$run()

  # TESTS
  expect_true(!is.null(objective5$mortality))

  # Delete directory
  unlink(runDir, recursive = TRUE)
})






