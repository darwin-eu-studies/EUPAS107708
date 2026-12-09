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

# *******************************************************
# -----------------INSTRUCTIONS -------------------------
# *******************************************************
#
# This CodeToRun.R is the code to open, edit and run the study for the RSV cohort.
#
# Below you will find 2 sections: the 1st is for installing the study package and its dependencies,
# the 2nd for running the package. In section 2, you will also need to update the code to use your
# site specific values. Please scroll down for specific instructions.
#
#
# *******************************************************
# SECTION 1: Installing
# *******************************************************
#
# 1. See the instructions at https://ohdsi.github.io/Hades/rSetup.html for configuring your R environment, including Java and RStudio.
#
# 2. In RStudio, create a new project by cloning https://github.com/darwin-eu-studies/EUPAS107708
#
# 3. Install renv package
install.packages("renv")
#
# 4. Build the local library. This may take a while:
renv::restore()
#
# 5. Build the R package in the Build menu  -> Install

# *******************************************************
# SECTION 2: Running the package -------------------------------------------------------------------------------
# *******************************************************
#
# Edit the variables below to the correct values for your environment:

library(EUPAS107708)
library(CDMConnector)
library(DBI)
library(dplyr)
library(here)
library(tidyr)
library(IncidencePrevalence)
library(DrugUtilisation)
library(PatientProfiles)
library(CodelistGenerator)
library(CohortSurvival)
library(log4r)
library(testthat)

# database metadata and connection details -----
# The name/ acronym for the database
# IMPORTANT: to use names SIDIAP, IMASIS and EBB for these databases.
dbName <- " "

# Database connection details -----
# In this study we also use the DBI package to connect to the database
# set up the dbConnect details below (see https://dbi.r-dbi.org/articles/dbi for
# more details)
# you may need to install another package for this
# eg for postgres
# conn <- dbConnect(
#   RPostgres::Postgres(),
#   dbname = server_dbi,
#   port = port,
#   host = host,
#   user = user,
#   password = password
# )
conn <- DBI::dbConnect("....")

# The name of the schema that contains the OMOP CDM with patient-level data
cdmDatabaseSchema <- "...."

# The name of the schema where results tables will be created
resultsDatabaseSchema <- "...."

# Name of table prefix to use in the result schema for tables created during the study.
# Notes:
# - if there is an existing table in your results schema with the same names it
#   will be overwritten
# - name must be lower case
tablePrefix <- ""

# minimum counts that can be displayed according to data governance
minimumCounts <- 5

runStudy(
  conn = conn,
  cdmDatabaseSchema = cdmDatabaseSchema,
  resultsDatabaseSchema = resultsDatabaseSchema,
  dbName = dbName,
  minCellCount = minimumCounts
)
