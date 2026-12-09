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

# Objective 5: To estimate RSV-related mortality rates among patients diagnosed with RSV infection,
# stratified by year and age groups, between January 1, 2013, and December 31, 2022.

Objective5 <- R6::R6Class(
  classname = "Objective5",

  # Public ----
  public = list(
    ## Fields ----
    workDir = "./",

    ## Methods ----
    initialize = function(cdm, cohortSet, workDir) {
      private$.cdm <- cdm
      self$workDir <- workDir
      private$.cohortSet <- cohortSet
      private$.logger <- log4r::logger(threshold = "INFO", appenders = log4r::file_appender(file = file.path(self$workDir, "log.txt")))
      self$validate()
      return(invisible(self))
    },

    validate = function() {
      assertions <- checkmate::makeAssertCollection()
      checkmate::assertClass(private$.cdm, classes = "cdm_reference")
      checkmate::reportAssertions(assertions)
      return(invisible(self))
    },

    run = function() {
      private$createCohorts()
      private$computeMortality()
      private$export()
    }
  ),

  # Private ----
  private = list(
    ## Fields ----
    .cdm = NULL,
    .cohortSet = NULL,
    .logger = NULL,
    .cohortNames = c("RSV_Infection_main_cohort", "RSV_Mortality"),
    .targetCohortTable = "obj5_cohort_table",
    .mortalityTableName = "RSV_Mortality",

    .ageGroup = list(c(0, 1), c(2, 5), c(6, 17), c(18, 59), c(60, 150)),
    .timeGap = 30,
    .minCellCount = 5,

    .mortality = NULL,

    .outputFileName = "obj5_mortality.csv",

    ## Methods ----
    createCohorts = function() {
      # - Load mortality cohort
      log4r::info(private$.logger, "Load mortality cohort")
      cohortSet <- private$.cohortSet %>%
        dplyr::filter(.data$cohort_name %in% private$.cohortNames)

      private$.cdm <- CDMConnector::generateCohortSet(
        private$.cdm,
        cohortSet,
        name = private$.targetCohortTable,
        overwrite = TRUE
      )
    },

    getNRows = function() {
      private$.cdm[[private$.mortalityTableName]] %>%
        dplyr::summarize(n()) %>%
        dplyr::pull()
    },

    computeMortality = function() {
      log4r::info(private$.logger, "Start calculating mortality")

      # add agegroups to target cohort
      private$.cdm[[private$.mortalityTableName]] <- private$.cdm[[private$.targetCohortTable]] %>%
        PatientProfiles::addAge(cdm = private$.cdm, ageGroup = private$.ageGroup)

      log4r::info(private$.logger, "Estimate survival rates")
      if (private$getNRows() > 0) {
        targetId <- private$.cohortSet %>%
          dplyr::filter(.data$cohort_name == "RSV_Infection_main_cohort") %>%
          dplyr::pull(.data$cohort_definition_id)

        outcomeId <- private$.cohortSet %>%
          dplyr::filter(.data$cohort_name == "RSV_Mortality") %>%
          dplyr::pull(.data$cohort_definition_id)

        private$.mortality <- CohortSurvival::estimateSingleEventSurvival(
          cdm = private$.cdm,
          timeGap = c(1, 7, 30),
          targetCohortTable = private$.mortalityTableName,
          outcomeCohortTable = private$.mortalityTableName,
          targetCohortId = targetId,
          outcomeCohortId = outcomeId,
          followUpDays = 30,
          strata = list("Age_group" = c("age_group")),
          minCellCount = private$.minCellCount
        )
      } else {
        log4r::info(private$.logger, "Mortality cohort empty")
      }
    },

    export = function() {
      if (!dir.exists(self$workDir)) {
        dir.create(self$workDir)
      }
      path <- file.path(self$workDir, private$.outputFileName)
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(private$.mortality, path)

      path <- file.path(self$workDir, "obj5_mortality_summary.csv")
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(CohortSurvival::survivalSummary(private$.mortality), path)
    }
  ),

  # Active ----
  active = list(
    mortality = function() return(private$.mortality)
  )
)

Objective5_lab <- R6::R6Class(
  classname = "Objective5_lab",
  inherit = Objective5,
  public = list(),
  private = list(
    .cohortNames = c("Lab-confirmed_RSV_Infection", "RSV_Mortality"),
    .targetCohortTable = "obj5_cohort_table_lab",
    .mortalityTableName = "obj5_mortality_lab",
    .outputFileName = "obj5_lab_mortality.csv",

    computeMortality = function() {
      log4r::info(private$.logger, "Start calculating mortality")

      # add agegroups to target cohort
      private$.cdm[[private$.mortalityTableName]] <- private$.cdm[[private$.targetCohortTable]] %>%
        PatientProfiles::addAge(cdm = private$.cdm, ageGroup = private$.ageGroup)

      log4r::info(private$.logger, "Estimate survival rates")
      if (private$getNRows() > 0) {
        targetId <- private$.cohortSet %>%
          dplyr::filter(.data$cohort_name == "Lab-confirmed_RSV_Infection") %>%
          dplyr::pull(.data$cohort_definition_id)

        outcomeId <- private$.cohortSet %>%
          dplyr::filter(.data$cohort_name == "RSV_Mortality") %>%
          dplyr::pull(.data$cohort_definition_id)

        private$.mortality <- CohortSurvival::estimateSingleEventSurvival(
          cdm = private$.cdm,
          timeGap = c(1, 7, 30),
          targetCohortTable = private$.mortalityTableName,
          outcomeCohortTable = private$.mortalityTableName,
          targetCohortId = targetId,
          outcomeCohortId = outcomeId,
          followUpDays = 30,
          strata = list("Age_group" = c("age_group")),
          minCellCount = private$.minCellCount
        )
      } else {
        log4r::info(private$.logger, "Mortality cohort empty")
      }
    },

    export = function() {
      if (!dir.exists(self$workDir)) {
        dir.create(self$workDir)
      }
      path <- file.path(self$workDir, private$.outputFileName)
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(private$.mortality, path)

      path <- file.path(self$workDir, "obj5_lab_mortality_summary.csv")
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(CohortSurvival::survivalSummary(private$.mortality), path)
    }
  ),
  active = list()
)
