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

# Objective 2: To estimate the duration of RSV-related hospitalisation among patients diagnosed with RSV infection,
# stratified by year and age groups, between January 1, 2013, and December 31, 2022.

Objective2 <- R6::R6Class(
  classname = "Objective2",

  # Public ----
  public = list(
    ## Fields ----
    workDir = "./",

    ## Methods ----
    initialize = function(cdm, cohortSet, workDir, dbName) {
      private$.cdm <- cdm
      self$workDir <- workDir
      private$.cohortSet <- cohortSet
      private$.dbName <- dbName
      private$.logger <- log4r::logger(threshold = "INFO", appenders = log4r::file_appender(file = file.path(self$workDir, "log.txt")))
      self$validate()
    },

    validate = function() {
      assertions <- checkmate::makeAssertCollection()
      checkmate::assertClass(private$.cdm, classes = "cdm_reference")
      checkmate::reportAssertions(assertions)
      return(invisible(self))
    },

    run = function() {
      log4r::info(private$.logger, "Start estimate duration of hospitilization")
      log4r::info(private$.logger, "Creating cohorts")
      private$.cdm <- private$generateCohorts()
      log4r::info(private$.logger, "done")
      log4r::info(private$.logger, "Fetching relevant data from CDM")
      data <- private$fetchData()
      log4r::info(private$.logger, "done")
      log4r::info(private$.logger, "Compute durations of hospitilization per year, and age group")
      private$.estimates <- private$stratify(data)
      private$export()
    }
  ),

  # Private ----
  private = list(
    ## Fields ----
    .dbName = "",
    .cdm = NULL,
    .cohortSet = NULL,
    .cohortNames = c("RSV_Hosp..json"),
    .cohortTableName = "obj2_cohort_table",
    .logger = NULL,
    .ageGroups = list(
      "overal" = c(0, Inf),
      ">=60" = c(60, Inf),
      "18-59" = c(18, 59),
      "6-17" = c(6, 17),
      "1-5" = c(1, 5),
      "<1" = c(0, 0)
    ),

    .estimates = NULL,

    .outputFileNameAge = "obj2_estimatesByAge.csv",
    .outputFileNameYear = "obj2_estimatesByYear.csv",

    ## Methods ----
    finalize = function() {},

    computeStats = function(data) {
      if (nrow(data) > 0) {
        Qs <- quantile(data$durationHosp, probs = c(0.25, 0.75))
        minVal <- min(data$durationHosp, na.rm = TRUE)
        maxVal <- max(data$durationHosp, na.rm = TRUE)
        med <- stats::median(data$durationHosp, na.rm = TRUE)

        data.frame(
          min = minVal,
          q25 = Qs[1],
          median = med,
          q75 = Qs[2],
          max = maxVal,
          range = paste0(minVal, "-", maxVal)
        )
      } else {
        data.frame(
          min = 0,
          q25 = 0,
          median = 0,
          q75 = 0,
          max = 0,
          range = "0-0"
        )
      }
    },

    stratifyByAgeGroup = function(ageGroup, data) {
      data %>%
        dplyr::filter(.data$age >= ageGroup[1] & .data$age <= ageGroup[2]) %>%
        private$computeStats()
    },

    stratifyByIndexYear = function(year, data) {
      data %>%
        dplyr::filter(.data$indexYear == year) %>%
        private$computeStats()
    },

    stratify = function(data) {
      years <- seq(2013, 2022)

      byAgeRes <- lapply(private$.ageGroups, private$stratifyByAgeGroup, data = data) %>%
        dplyr::bind_rows() %>%
        dplyr::mutate(
          ageGroup = names(private$.ageGroups),
          database = private$.dbName
        )

      byYearRes <- lapply(years, private$stratifyByIndexYear, data = data) %>%
        dplyr::bind_rows() %>%
        dplyr::mutate(
          indexYear = years,
          database = private$.dbName
        )

      private$.estimates <- list(
        byAge = byAgeRes,
        byYear = byYearRes
      )
    },

    fetchData = function() {
      private$.cdm[[private$.cohortTableName]] %>%
        dplyr::inner_join(
          private$.cdm$visit_occurrence,
          by = c(
            dplyr::join_by(subject_id == person_id),
            dplyr::join_by(cohort_start_date == visit_start_date)
          )
        ) %>%
        dplyr::filter(.data$visit_concept_id %in% c(9201, 9203, 262)) %>%
        dplyr::inner_join(
          private$.cdm$person,
          by = dplyr::join_by(subject_id == person_id)) %>%
        dplyr::mutate(
          age = lubridate::year(visit_start_date) - year_of_birth,
          durationHosp = !!CDMConnector::datediff(
            start = "visit_start_date",
            end = "visit_end_date",
            interval = "day"
          ),
          indexYear = lubridate::year(.data$visit_start_date)) %>%
        dplyr::select("subject_id", "durationHosp", "indexYear", "age") %>%
        dplyr::group_by(.data$subject_id, .data$age, .data$indexYear) %>%
        dplyr::summarize(durationHosp = mean(.data$durationHosp)) %>%
        dplyr::collect()
    },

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

    export = function() {
      if (!dir.exists(self$workDir)) {
        dir.create(self$workDir)
      }
      path <- file.path(self$workDir, private$.outputFileNameAge)
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(private$.estimates[[1]], path)

      path <- file.path(self$workDir, private$.outputFileNameYear)
      log4r::info(logger = private$.logger, sprintf("Writing output to: %s", path))
      write.csv(private$.estimates[[2]], path)
    }
  ),

  # Active ----
  active = list(
    cdm = function() return(private$.cdm),
    logger = function() return(private$.logger)
  )
)

Objective2_lab <- R6::R6Class(
  classname = "Objective2_lab",
  inherit = Objective2,

  public = list(),
  private = list(
    .cohortNames = c("Lab_RSV_Hosp..json"),
    .cohortTableName = "obj2_cohort_table_lab",
    .outputFileNameAge = "obj2_lab_estimatesByAge.csv",
    .outputFileNameYear = "obj2_lab_estimatesByYear.csv"
  ),
  active = list()
)
