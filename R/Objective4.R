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

# Objective 4: To estimate the prevalence of RSV co-infections with other common viral respiratory pathogens
# — such as Influenza Viruses, SARS-CoV-2, Parainfluenza Viruses, Adenoviruses, Metapneumovirus, Bocavirus,
# Rhinoviruses, Coxsackieviruses, Parechoviruses, and Echoviruses — in the general population,
# stratified by year and age groups, during the period from January 1, 2013, to December 31, 2022.

Objective4 <- R6::R6Class(
  classname = "Objective4",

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
      private$createDenominator()
      private$computePrevalence()
      private$export()
    }
  ),

  # Private ----
  private = list(
    ## Fields ----
    .cdm = NULL,
    .cohortSet = NULL,
    .logger = NULL,

    .cohortNames = c(),

    .ageGroup = list(c(1,5), c(6,17), c(18,59), c(60,150), c(0, 150)),
    .daysPriorHistory = 0,
    .minCellCount = 5,
    .denominatorTableName = "",
    .cohortTableName = "",

    .prevalence = NULL,

    .outputFileName = "",

    ## Methods ----
    finalize = function() {
      private$.cdm[[private$.cohortTableName]] <- NULL
    },

    createCohorts = function() {
      cohortSet <- private$.cohortSet %>%
        dplyr::filter(.data$cohort_name %in% private$.cohortNames)

      private$.cdm <- CDMConnector::generateCohortSet(
        cdm = private$.cdm,
        cohortSet = cohortSet,
        name = private$.cohortTableName,
        overwrite = TRUE
      )
    },

    createDenominator = function() {
      private$.cdm <- IncidencePrevalence::generateDenominatorCohortSet(
        cdm = private$.cdm,
        name = private$.denominatorTableName,
        cohortDateRange = c(as.Date("2013-01-01"), as.Date("2022-12-31")),
        ageGroup = private$.ageGroup,
        sex = c("Both"),
        daysPriorObservation = private$.daysPriorHistory
      )
    },

    computePrevalence = function() {
      private$.prevalence <- IncidencePrevalence::estimatePeriodPrevalence(
        cdm = private$.cdm,
        denominatorTable = private$.denominatorTableName,
        outcomeTable = private$.cohortTableName,
        interval = "overall",
        completeDatabaseIntervals = FALSE,
        minCellCount = private$.minCellCount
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

  # Active ----
  active = list(
    prevalence = function() return(private$.prevalence)
  )
)

# Objective 4 A ----
Objective4A <- R6::R6Class(
  classname = "Objective4A",
  inherit = Objective4,
  public = list(),
  private = list(
    .cohortNames = c(
      "CoP_RSV_Covid",
      "CoP_RSV_Metapvirus",
      "CoP_RSV_Parainfluenza",
      "CoP_RSV_Influenza",
      "CoP_RSV_Rhinovirus",
      "CoP_RSV_Bocavirus",
      "CoP_RSV_Adenovirus",
      "CoP_RSV_Parechovirus",
      "CoP_RSV_Coxsackievirus",
      "CoP_RSV_Echovirus"
    ),
    .denominatorTableName = "obj4a_denominator",
    .cohortTableName = "obj4a_cohort_table",
    .outputFileName = "obj4a_prevalence.csv"
  )
)

# Objective 4 B ----
Objective4B <- R6::R6Class(
  classname = "Objective4B",
  inherit = Objective4,
  private = list(
    .cohortNames = c(
      "RSV_Infection_main_cohort",
      "CoP_RSV_Covid",
      "CoP_RSV_Metapvirus",
      "CoP_RSV_Parainfluenza",
      "CoP_RSV_Influenza",
      "CoP_RSV_Rhinovirus",
      "CoP_RSV_Bocavirus",
      "CoP_RSV_Adenovirus",
      "CoP_RSV_Parechovirus",
      "CoP_RSV_Coxsackievirus",
      "CoP_RSV_Echovirus"
    ),
    .denominatorTableName = "obj4b_denominator",
    .cohortTableName = "obj4b_cohort_table",
    .outputFileName = "obj4b_prevalence.csv",

    createCohorts = function() {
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
      id <- private$.cohortSet %>%
        dplyr::filter(.data$cohort_name == "RSV_Infection_main_cohort") %>%
        dplyr::pull(.data$cohort_definition_id)

      private$.cdm <- IncidencePrevalence::generateTargetDenominatorCohortSet(
        cdm = private$.cdm,
        name = "obj4b_denom",
        targetCohortTable = private$.cohortTableName,
        targetCohortId = id,
        cohortDateRange = c(as.Date("2013-01-01"), as.Date("2022-12-31")),
        overwrite = TRUE
      )

      private$.prevalence <- IncidencePrevalence::estimatePeriodPrevalence(
        cdm = private$.cdm,
        denominatorTable = "obj4b_denom",
        outcomeTable = private$.cohortTableName,
        interval = c("overall", "years"),
        minCellCount = private$.minCellCount
      )
    }
  )
)

# Objective 4A Lab ----
Objective4A_lab <- R6::R6Class(
  classname = "Objective4A_lab",
  inherit = Objective4A,
  private = list(
    .cohortNames = c(
      "CoP_RSV_Adenovirus_Lab",
      "CoP_RSV_Parechovirus_Lab ",
      "CoP_RSV_Echovirus_Lab",
      "CoP_RSV_Coxsackievirus_Lab ",
      "CoP_RSV_Bocavirus_Lab",
      "CoP_RSV_Metapvirus_Lab",
      "CoP_RSV_Rhinovirus_Lab",
      "CoP_RSV_Covid_Lab",
      "CoP_RSV_Parainfluenza_Lab",
      "CoP_RSV_Influenza_Lab"
    ),
    .denominatorTableName = "obj4a_denominator_lab",
    .cohortTableName = "obj4a_cohort_table_lab",
    .outputFileName = "obj4a_lab_prevalence.csv"
  )
)

# Objective 4B Lab ----
Objective4B_lab <- R6::R6Class(
  classname = "Objective4B_lab",
  inherit = Objective4B,
  private = list(
    .cohortNames = c(
      "Lab-confirmed_RSV_Infection",
      "CoP_RSV_Adenovirus_Lab",
      "CoP_RSV_Parechovirus_Lab",
      "CoP_RSV_Echovirus_Lab",
      "CoP_RSV_Coxsackievirus_Lab",
      "CoP_RSV_Bocavirus_Lab",
      "CoP_RSV_Metapvirus_Lab",
      "CoP_RSV_Rhinovirus_Lab",
      "CoP_RSV_Covid_Lab",
      "CoP_RSV_Parainfluenza_Lab",
      "CoP_RSV_Influenza_Lab"
    ),
    .denominatorTableName = "obj4b_denominator_lab",
    .cohortTableName = "obj4b_cohort_table_lab",
    .outputFileName = "obj4b_lab_prevalence.csv",

    computePrevalence = function() {
      id <- private$.cohortSet %>%
        dplyr::filter(.data$cohort_name == "Lab-confirmed_RSV_Infection") %>%
        dplyr::pull(.data$cohort_definition_id)

      private$.prevalence <- IncidencePrevalence::estimatePeriodPrevalence(
        cdm = private$.cdm,
        denominatorTable = private$.cohortTableName,
        denominatorCohortId = c(id),
        outcomeTable = private$.cohortTableName,
        interval = "overall",
        minCellCount = private$.minCellCount
      )
    }
  )
)
