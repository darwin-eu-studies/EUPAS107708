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

ShinyApp <- R6::R6Class(
  classname = "ShinyApp",

  # Public ----
  public = list(
    ## Fields ----
    title = "P2-C1-11",

    ## Methods ----
    initialize = function(pathToDataFolder = "") {
      self$validate(pathToDataFolder)

      private$.pathToDataFolder <- pathToDataFolder
      private$.namespace <- "app"
    },

    validate = function(pathToDataFolder) {
      assertions <- checkmate::makeAssertCollection()
      checkmate::check_directory_exists(pathToDataFolder)
      checkmate::reportAssertions(assertions)
    },

    ui = function() {
      shinydashboard::dashboardPage(
        shinydashboard::dashboardHeader(title = self$title),
        shinydashboard::dashboardSidebar(
          shinydashboard::sidebarMenu(
            private$menu_about(),
            private$menu_objectives(),
            private$menu_metaInfo()
          )
        ),
        shinydashboard::dashboardBody(
          shinydashboard::tabItems(
            private$body_about(),
            private$body_objective1(),
            private$body_objective2(),
            private$body_objective3(),
            private$body_objective4(),
            private$body_objective5(),
            private$body_database(),
            private$body_logs()
          )
        )
      )
    },

    server = function(input, output, session) {
      private$server_objective1(output)
      private$server_objective2(output)
      private$server_objective3(output)
      private$server_objective4(output)
      private$server_objective5(output)
      private$server_database(output)
      private$server_logs(output)
    }
  ),

  # Private ----
  private = list(
    ## Fields ----
    .namespace = "",
    .pathToDataFolder = "",

    ## Menu items ----
    menu_about = function() {
      shinydashboard::menuItem(
        text = "About",
        tabName = "about",
        icon = shiny::icon(lib = "glyphicon", name = "info-sign"))
    },

    menu_objectives = function() {
      shinydashboard::menuItem(
        text = "Objectives",
        tabName = "objectives",
        icon = shiny::icon(lib = "glyphicon", name = "stats"),
        private$menu_objective1(),
        private$menu_objective2(),
        private$menu_objective3(),
        private$menu_objective4(),
        private$menu_objective5()
      )
    },

    menu_objective1 = function() {
      shinydashboard::menuSubItem(
        text = "Objective 1",
        tabName = "menu_obj_1"
      )
    },

    menu_objective2 = function() {
      shinydashboard::menuSubItem(
        text = "Objective 2",
        tabName = "menu_obj_2"
      )
    },

    menu_objective3 = function() {
      shinydashboard::menuSubItem(
        text = "Objective 3",
        tabName = "menu_obj_3"
      )
    },

    menu_objective4 = function() {
      shinydashboard::menuSubItem(
        text = "Objective 4",
        tabName = "menu_obj_4"
      )
    },

    menu_objective5 = function() {
      shinydashboard::menuSubItem(
        text = "Objective 5",
        tabName = "menu_obj_5"
      )
    },

    menu_metaInfo = function() {
      shinydashboard::menuItem(
        text = "Meta information",
        tabName = "metaInfo",
        private$menu_database(),
        private$menu_logs()
      )
    },

    menu_database = function() {
      shinydashboard::menuSubItem(
        text = "Database",
        tabName = "database"
      )
    },

    menu_logs = function() {
      shinydashboard::menuSubItem(
        text = "Logs",
        tabName = "logs"
      )
    },

    ## Body items ----
    body_about = function() {
      shinydashboard::tabItem(
        tabName = "about",
        shiny::div(
          shiny::h1("DARWIN EU® - Age-specific incidence rates of RSV-related disease in Europe "),
          shiny::strong("Rationale and Background"),
          shiny::p("Severe acute respiratory infection (SARI) caused by respiratory syncytial virus (RSV) has gained recognition as a global health problem with a high burden of disease. In children under 5 years, it is estimated that 3.6 million hospital admissions, and 101,400 deaths were attributable to RSV worldwide in 2019. RSV infection also represents a substantial health burden in older adults. It is estimated that 470,000 hospitalisations, and 33,000 in-hospital deaths in ≥60-year-old adults were attributable to RSV-related disease in high-income countries."),
          shiny::p("There have been substantial advances in the development of RSV vaccines, with several prophylactic candidates in late-phase clinical development. As of July 2023, the European Medicines Agency (EMA) has recommended granting a marketing authorisation for Arexvy and Abrysvo vaccines for use in the European Union. Arexvy is indicated for active immunisation for the prevention of lower respiratory tract disease caused by RSV virus in adults ≥ 60 years. Abrysvo is indicated for the prevention of lower respiratory tract disease caused by RSV through: (a) passive protection in infants from birth through 6 months of age following maternal immunisation during pregnancy, (b) active immunisation of adults ≥ 60 years. It is expected that more of these vaccines, using different platforms, will be approved by EMA in the coming year(s). Therefore, accurate information about RSV burden in high-risk groups is essential for decision-making to support the continuous assessment of their benefit/risk profile."),
          shiny::p("This study is expected to generate evidence that is complementary to the work carried out by European initiatives such as RESCEU; and PROMISE More importantly, the objective is to explore the feasibility of capturing adequate RSV-specific endpoints in the DARWIN EU® data sources (for example, availability of laboratory testing data) that may pave the way for effectiveness studies once the vaccines are being deployed and along their lifecycle, as part of the research agenda of the EU Vaccine Monitoring platform, a collaboration between EMA and the ECDC.")
        )
      )
    },

    body_objective1 = function() {
      shinydashboard::tabItem(
        tabName = "menu_obj_1",
        shiny::div(
          shiny::strong("Objective 1"),
          shiny::p("To estimate the incidence of RSV-related hospitalisation in the general population, stratified by year and age groups, during the period from January 1, 2013, to December 31, 2022.")
        ),
        shiny::h3("Incidence"),
        DT::DTOutput(outputId = "incidence")
      )
    },

    body_objective2 = function() {
      shinydashboard::tabItem(
        tabName = "menu_obj_2",
        shiny::div(
          shiny::strong("Objective 2"),
          shiny::p("To estimate the duration of RSV-related hospitalisation among patients diagnosed with RSV infection, stratified by year and age groups, between January 1, 2013, and December 31, 2022.")
        ),
        shiny::h3("By Age"),
        DT::DTOutput(outputId = "edhByAge"),
        shiny::h3("By Year"),
        DT::DTOutput(outputId = "edhByYear")
      )
    },

    body_objective3 = function() {
      shinydashboard::tabItem(
        tabName = "menu_obj_3",
        shiny::div(
          shiny::strong("Objective 3"),
          shiny::p("To estimate the prevalence of RSV-related intensive care unit (ICU) admissions among patients diagnosed with RSV infection, stratified by year and age groups, between January 1, 2013, and December 31, 2022.")
        ),
        shiny::h3("Prevalence"),
        DT::DTOutput(outputId = "prevalenceICU")
      )
    },

    body_objective4 = function() {
      shinydashboard::tabItem(
        tabName = "menu_obj_4",
        shiny::div(
          shiny::strong("Objective 4"),
          shiny::p("To estimate the prevalence of RSV co-infections with other common viral respiratory pathogens — such as Influenza Viruses, SARS-CoV-2, Parainfluenza Viruses, Adenoviruses, Metapneumovirus, Bocavirus, Rhinoviruses, Coxsackieviruses, Parechoviruses, and Echoviruses — in the general population, stratified by year and age groups, during the period from January 1, 2013, to December 31, 2022.")
        ),
        shiny::h3("Prevalence"),
        DT::DTOutput(outputId = "prevalence")
      )
    },

    body_objective5 = function() {
      shinydashboard::tabItem(
        tabName = "menu_obj_5",
        shiny::div(
          shiny::strong("Objective 5"),
          shiny::p("To estimate RSV-related mortality rates among patients diagnosed with RSV infection, stratified by year and age groups, between January 1, 2013, and December 31, 2022.")
        ),
        shiny::h3("Mortality"),
        DT::DTOutput(outputId = "mortality")
      )
    },

    body_database = function() {
      shinydashboard::tabItem(
        tabName = "database",
        DT::DTOutput(outputId = "database")
      )
    },

    body_logs = function() {
      shinydashboard::tabItem(
        tabName = "logs",
        shiny::htmlOutput(outputId = "logs")
      )
    },

    ## Back-end ----
    server_objective1 = function(output) {
      output$incidence <- DT::renderDT(read.csv(file.path(
        private$.pathToDataFolder, "incidence.csv"
      )), options = list(scrollX = TRUE))
    },

    server_objective2 = function(output) {
      output$edhByAge <- DT::renderDT(read.csv(file.path(
        private$.pathToDataFolder, "estimateDurationHospitilizationByAge.csv"
      )), options = list(scrollX = TRUE))

      output$edhByYear <- DT::renderDT(read.csv(file.path(
        private$.pathToDataFolder, "estimateDurationHospitilizationByYear.csv"
      )), options = list(scrollX = TRUE))
    },
    server_objective3 = function(output) {
      output$prevalenceICU <- DT::renderDT(read.csv(file.path(
        private$.pathToDataFolder, "prevalenceICU.csv"
      )), options = list(scrollX = TRUE))
    },

    server_objective4 = function(output) {
      output$prevalence <- DT::renderDT(read.csv(file.path(
        private$.pathToDataFolder, "prevalence.csv"
      )), options = list(scrollX = TRUE))
    },

    server_objective5 = function(output) {
      output$mortality <- DT::renderDT(
        read.csv(file.path(private$.pathToDataFolder, "mortality.csv")),
        options = list(scrollX = TRUE)
      )
    },

    server_database = function(output) {
      output$database <- DT::renderDT(
        read.csv(file.path(private$.pathToDataFolder, "dbinfo.csv")),
        options = list(scrollX = TRUE)
      )
    },

    server_logs = function(output) {
      output$logs <- shiny::renderUI(
        shiny::HTML(
          paste0(
            readLines(Sys.glob(file.path(private$.pathToDataFolder, "log*.txt"))),
            sep = "<br/>"
          )
        )
      )
    }
  ),

  # Active ----
  active = list(
    namespace = function() return(private$.namespace)
  )
)
