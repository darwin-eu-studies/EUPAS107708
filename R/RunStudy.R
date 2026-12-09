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

#' Main method to run the study
#'
#' @param conn db connection
#' @param cdmDatabaseSchema cdm schema
#' @param resultsDatabaseSchema schema where results are stored
#' @param dbName database name
#' @param tablePrefix table prefix
#' @param minCellCount minimum cell count
#'
#' @return none, it will write a zip file to disk
#' @export
runStudy <- function(conn,
                     cdmDatabaseSchema,
                     resultsDatabaseSchema,
                     dbName,
                     minCellCount = 5) {
  tryCatch({
    id <- round(as.double(Sys.time()) * 100)
    # Set folder location for temporary results.
    # The final result will be stored in zip file in the main directory -----
    outputDir <- glue::glue("Results_{dbName}")
    if (!dir.exists(outputDir)) {
      dir.create(outputDir)
    }

    # Create run dir
    runDir <- file.path(outputDir, glue::glue("run_{id}"))
    dir.create(runDir)

    # create logger
    log_file <- file.path(runDir, glue::glue("log.txt"))
    logger <- log4r::logger(threshold = "INFO", appenders = list(log4r::console_appender(), log4r::file_appender(log_file)))

    log4r::info(logger, "Create CDM object")
    # create cdm reference ----
    cdm <- CDMConnector::cdm_from_con(
      con = conn,
      cdm_schema = cdmDatabaseSchema,
      write_schema = resultsDatabaseSchema,
      cdm_name = dbName
    )

    cohortSet <- CDMConnector::readCohortSet(path = system.file(package = "P2C1011AgeSpecificRSV", "cohorts", "cohorts"))

    # load outcome cohorts
    log4r::info(logger, "Load cohort in database")

    # jobs
    jobs <- list(
      objective1a = Objective1A$new(cdm, cohortSet, runDir),
      objective1b = Objective1B$new(cdm, cohortSet, runDir),
      objective2 = Objective2$new(cdm, cohortSet, runDir, dbName),
      objective3 = Objective3$new(cdm, cohortSet, runDir),
      objective4a = Objective4A$new(cdm, cohortSet, runDir),
      objective4b = Objective4B$new(cdm, cohortSet, runDir),
      objective5 = Objective5$new(cdm, cohortSet, runDir),

      objective1a_lab = Objective1A_lab$new(cdm, cohortSet, runDir),
      objective1b_lab = Objective1B_lab$new(cdm, cohortSet, runDir),
      objective2_lab = Objective2_lab$new(cdm, cohortSet, runDir, dbName),
      objective3_lab = Objective3_lab$new(cdm, cohortSet, runDir),
      objective4a_lab = Objective4A_lab$new(cdm, cohortSet, runDir),
      objective4b_lab = Objective4B_lab$new(cdm, cohortSet, runDir),
      objective5_lab = Objective5_lab$new(cdm, cohortSet, runDir)
    )

    lapply(X = jobs, FUN = function(job) {
      tryCatch({
        job$workDir <- runDir
        job$run()
      }, error = function(e) {
        log4r::info(logger, sprintf("%s failed.", class(job)[[1]]))
        log4r::info(logger, e)
      })
    })

    # add metadata
    writeCSVFile(x = CDMConnector::snapshot(cdm), file = file.path(runDir, "dbinfo.csv"))

    # create a zip file of results
    log4r::info(logger, "Create zip file")
    zip::zip(zipfile = glue::glue("Results_{dbName}_P2C1011AgeSpecificRVS.zip"),
             files = list.files(runDir, full.names = TRUE))
    unlink(runDir)
  }, error = function(e) {
    log4r::info(logger, .systemInfo())
    log4r::error(logger, e)
  }, finally = {
    DBI::dbDisconnect(conn, shutdown = TRUE)
  })
}
