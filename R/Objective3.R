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

# Objective 3: To estimate the prevalence of RSV-related intensive care unit (ICU) admissions among patients diagnosed with RSV infection,
# stratified by year and age groups, between January 1, 2013, and December 31, 2022.

# Objective 3 ----
Objective3 <- R6::R6Class(
  classname = "Objective3",

  ## Public ----
  public = list(
    ### Fields ----
    workDir = "./",

    ### Methods ----
    initialize = function(cdm, cohortSet, workDir) {
      private$.cdm <- cdm
      self$workDir <- workDir
      private$.cohortSet <- cohortSet
      private$.logger <- log4r::logger(threshold = "INFO", appenders = log4r::file_appender(file = file.path(self$workDir, "log.txt")))
    },

    validate = function() {},

    run = function() {
      private$generateCohorts()
      private$computePrevalence()
      private$export()
    }
  ),

  ## Private ----
  private = list(
    ### Fields ----
    .cdm = NULL,
    .cohortSet = NULL,
    .cohortNames = c("RSV_ICU", "RSV_Hosp..json"),
    .cohortTableName = "obj3_cohort_table",

    .minCellCount = 5,
    .ageGroups = list(c(0,0), c(1,5), c(6,17), c(18,59), c(60,150), c(0,150)),

    .logger = NULL,

    .prevalence = NULL,

    .outputFileName = "obj3_pervalenceICU.csv",

    ### Methods ----
    finalize = function() {},

    generateCohorts = function() {
      cohortSet <- private$.cohortSet %>%
        dplyr::filter(.data$cohort_name %in% private$.cohortNames)

      private$.cdm <- CDMConnector::generateCohortSet(
        cdm = private$.cdm,
        cohortSet = cohortSet,
        name = private$.cohortTableName,
        overwrite = TRUE
      )
    },

    computePrevalence = function() {
      private$.cdm <- IncidencePrevalence::generateTargetDenominatorCohortSet(
        cdm = private$.cdm,
        name = "denom",
        targetCohortTable = private$.cohortTableName,
        ageGroup = private$.ageGroups,
        cohortDateRange = c(as.Date("2013-01-01"), as.Date("2022-12-31"))
      )

      prevalenceAge <- IncidencePrevalence::estimatePeriodPrevalence(
        cdm = private$.cdm,
        denominatorTable = "denom",
        outcomeTable = private$.cohortTableName,
        interval = "overall",
        includeOverallStrata = TRUE,
        completeDatabaseIntervals = FALSE,
        minCellCount = private$.minCellCount
      )

      private$.cdm <- IncidencePrevalence::generateTargetDenominatorCohortSet(
        cdm = private$.cdm,
        name = "denom",
        targetCohortTable = private$.cohortTableName,
        cohortDateRange = c(as.Date("2013-01-01"), as.Date("2022-12-31"))
      )

      prevalenceYears <- IncidencePrevalence::estimatePeriodPrevalence(
        cdm = private$.cdm,
        denominatorTable = "denom",
        outcomeTable = private$.cohortTableName,
        interval = "years",
        includeOverallStrata = TRUE,
        completeDatabaseIntervals = FALSE,
        minCellCount = private$.minCellCount
      )

      private$.prevalence <- dplyr::bind_rows(
        prevalenceAge,
        prevalenceYears
      )
    },

    export = function() {
      if (!dir.exists(self$workDir)) {
        dir.create(self$workDir)
      }
      path <- file.path(self$workDir, private$.outputFileName)
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(private$.prevalence, path)
    }
  ),

  ## Active ----
  active = list(
    prevalence = function() return(private$.prevalence)
  )
)

# Objective 3 lab ----
Objective3_lab <- R6::R6Class(
  classname = "Objective3_lab",
  inherit = Objective3,

  public = list(),
  private = list(
    .cohortNames = c("Lab_RSV_ICU", "Lab_RSV_Hosp..json"),
    .cohortTableName = "obj3_cohort_table_lab",
    .outputFileName = "obj3_lab_pervalenceICU.csv"
  ),
  active = list()
)
