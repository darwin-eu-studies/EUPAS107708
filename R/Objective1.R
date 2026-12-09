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

# Objective 1: To estimate the incidence of RSV-related hospitalisation in the general population,
# stratified by year and age groups, during the period from January 1, 2013, to December 31, 2022.

# Objective 1 ----
Objective1 <- R6::R6Class(
  classname = "Objective1",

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
      private$setup()
      private$defineDenominator()
      private$computeIncidence()
      private$teardown()
      private$export()
      return(invisible(self))
    }
  ),

  ## Private ----
  private = list(
    ### Fields ----
    .cdm = NULL,
    .cohortSet = NULL,
    .cohortNames = c(),

    .ageGroup = list(c(0,0), c(1,5), c(6,17), c(18,59), c(60,150), c(0,150)),
    .daysPriorHistory = 0,
    .logger = NULL,
    .minCellCount = 5,

    .denominatorTableName = "obj1a_denominator",
    .outcomeTableName = "obj1a_incidence",
    .outputFileName = "obj1a_incidence.csv",

    .incidence = NULL,

    ### Methods ----
    setup = function() {
      cohortSet <- private$.cohortSet %>%
        dplyr::filter(.data$cohort_name %in% private$.cohortNames)

      private$.cdm <- CDMConnector::generateCohortSet(
        cdm = private$.cdm,
        cohortSet = cohortSet,
        name = private$.outcomeTableName,
        overwrite = TRUE
      )
    },

    teardown = function() {},

    defineDenominator = function() {
      private$.cdm <- IncidencePrevalence::generateDenominatorCohortSet(
        cdm = private$.cdm,
        name = private$.denominatorTableName,
        cohortDateRange = c(as.Date("2013-01-01"), as.Date("2022-12-31")),
        ageGroup = private$.ageGroup,
        sex = c("Both"),
        daysPriorObservation = private$.daysPriorHistory,
        requirementInteractions = FALSE
      )
    },

    computeIncidence = function() {
      private$.incidence <- IncidencePrevalence::estimateIncidence(
        cdm = private$.cdm,
        denominatorTable = private$.denominatorTableName,
        outcomeTable = private$.outcomeTableName,
        interval = c("overall", "years"),
        repeatedEvents = TRUE,
        outcomeWashout = 365,
        completeDatabaseIntervals = FALSE,
        minCellCount = private$.minCellCount,
        includeOverallStrata = TRUE
      )
    },

    export = function() {
      if (!dir.exists(self$workDir)) {
        dir.create(self$workDir)
      }
      path <- file.path(self$workDir, private$.outputFileName)
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(private$.incidence, path)
    }
  ),

  ## Active ----
  active = list(
    cdm = function() return(private$.cdm),
    ageGroup = function() return(private$.ageGroup),
    daysPriorHistory = function() return(private$.daysPriorHistory),
    logger = function() return(private$.logger),
    minCellCount = function() return(private$.minCellCount),
    denominatorTableName = function() return(private$.denominatorTableName),
    outcomeTableName = function() return(private$.outcomeTableName),
    cohortNames = function() return(private$.cohortNames),
    incidence = function() return(private$.incidence)
  )
)

# Objective 1 A ----
Objective1A <- R6::R6Class(
  classname = "Objective1A",
  inherit = Objective1,

  ## Private ----
  private = list(
    ## Fields ----
    .denominatorTableName = "obj1a_denominator",
    .outcomeTableName = "obj1a_incidence",
    .cohortNames = c("RSV_Hosp..json")
  )
)

# Objective 1 B ----
Objective1B <- R6::R6Class(
  classname = "Objective1B",
  inherit = Objective1,

  ## Public ----
  public = list(
    run = function() {
      private$setup()
      private$defineDenominator()
      private$computeIncidence()
      private$computePrevalence()
      private$teardown()
      private$export()
      return(invisible(self))
    }
  ),

  ## Private ----
  private = list(
    ## Fields ----
    .denominatorTableName = "obj1b_denominator",
    .outcomeTableName = "obj1b_incidence",
    .cohortNames = c("RSV_Hosp..json", "Hosp._cohort"),
    .outputFileNameInc = "obj1b_incidence.csv",
    .outputFileNamePrev = "obj1b_prevalence.csv",
    .prevalence = NULL,

    computePrevalence = function() {
      idHosp <- private$.cohortSet %>% dplyr::filter(.data$cohort_name == "Hosp._cohort") %>%
        dplyr::pull(.data$cohort_definition_id)

      idRSV <- private$.cohortSet %>% dplyr::filter(.data$cohort_name == "RSV_Hosp..json") %>%
        dplyr::pull(.data$cohort_definition_id)

      private$.prevalence <- lapply(c(idHosp, idRSV), function(id) {
        private$.cdm <- IncidencePrevalence::generateTargetDenominatorCohortSet(
          cdm = private$.cdm,
          name = "obj1b_denom",
          targetCohortTable = private$.outcomeTableName,
          targetCohortId = id,
          cohortDateRange = c(as.Date("2013-01-01"), as.Date("2022-12-31")),
          ageGroup = private$.ageGroup,
          requirementInteractions = FALSE,
          overwrite = TRUE
        )

        IncidencePrevalence::estimatePeriodPrevalence(
          cdm = private$.cdm,
          denominatorTable = "obj1b_denom",
          outcomeTable = private$.outcomeTableName,
          outcomeCohortId = c(id),
          interval = c("years", "overall"),
          includeOverallStrata = TRUE,
          completeDatabaseIntervals = FALSE,
          minCellCount = private$.minCellCount
        )
      }) %>% dplyr::bind_rows()
    },

    computeIncidence = function() {
      private$.incidence <- IncidencePrevalence::estimateIncidence(
        cdm = private$.cdm,
        denominatorTable = private$.denominatorTableName,
        outcomeTable = private$.outcomeTableName,
        interval = c("overall", "years"),
        repeatedEvents = TRUE,
        outcomeWashout = 365,
        completeDatabaseIntervals = FALSE,
        minCellCount = private$.minCellCount
      )
    },

    export = function() {
      if (!dir.exists(self$workDir)) {
        dir.create(self$workDir)
      }
      path <- file.path(self$workDir, private$.outputFileNameInc)
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(private$.incidence, path)

      path <- file.path(self$workDir, private$.outputFileNamePrev)
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(private$.prevalence, path)
    }
  ),

  ## Active ----
  active = list(
    prevalence = function() return(private$.prevalence)
  )
)

# Objective 1 A Lab ----
Objective1A_lab <- R6::R6Class(
  classname = "Objective1A_lab",
  inherit = Objective1A,

  ## Private ----
  private = list(
    ### Fields ----
    .denominatorTableName = "obj1a_denominator_lab",
    .outcomeTableName = "obj1a_incidence_lab",
    .outputFileName = "obj1a_lab_incidence.csv",
    .cohortNames = c("Lab_RSV_Hosp..json")
  )
)

# Objective 1 B lab ----
Objective1B_lab <- R6::R6Class(
  classname = "Objective1B_lab",
  inherit = Objective1B,

  ## Private ----
  private = list(
    ### Fields ----
    .denominatorTableName = "obj1b_denominator_lab",
    .outcomeTableName = "obj1b_lab_incidence_lab",
    .outputFileNameInc = "obj1b_lab_incidence.csv",
    .outputFileNamePrev = "obj1b_lab_prevalence.csv",
    .cohortNames = c("Lab_RSV_Hosp..json", "Hosp._cohort"),

    computePrevalence = function() {
      idHosp <- private$.cohortSet %>% dplyr::filter(.data$cohort_name == "Hosp._cohort") %>%
        dplyr::pull(.data$cohort_definition_id)

      idRSV <- private$.cohortSet %>% dplyr::filter(.data$cohort_name == "Lab_RSV_Hosp..json") %>%
        dplyr::pull(.data$cohort_definition_id)

      private$.prevalence <- lapply(c(idHosp, idRSV), function(id) {
        private$.cdm <- IncidencePrevalence::generateTargetDenominatorCohortSet(
          cdm = private$.cdm,
          name = "obj1b_denom",
          targetCohortTable = private$.outcomeTableName,
          targetCohortId = id,
          cohortDateRange = c(as.Date("2013-01-01"), as.Date("2022-12-31")),
          ageGroup = private$.ageGroup,
          requirementInteractions = FALSE,
          overwrite = TRUE
        )

        IncidencePrevalence::estimatePeriodPrevalence(
          cdm = private$.cdm,
          denominatorTable = "obj1b_denom",
          outcomeTable = private$.outcomeTableName,
          outcomeCohortId = c(id),
          interval = c("years", "overall"),
          includeOverallStrata = TRUE,
          completeDatabaseIntervals = FALSE,
          minCellCount = private$.minCellCount
        )
      }) %>% dplyr::bind_rows()
    }
  )
)
