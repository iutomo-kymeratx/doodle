# The purpose of this script is to trigger a new DIA project on the 
# processing pipeline.
# Date: 6/28/2024
# Author: Immanuel Utomo
# Version:
# 0.1: First version
# 0.2: Added withProgress
# 0.3: Updated DIA-NN parameters + using a new speclib file created 7/8/24
# 0.4: Fixed a bug that crash the app when there is an error during validation
# 0.5: Improved validation
# 1.0: Project status
# 1.1: Add directory picker
# 1.2: Replace directory picker with textbox
# 1.3: Fixed a bug of missing fasta file

# How to use: When running from RStudio, click the "Source" button, enter the 
# project name + DIA-NN parameters and click submit.

library(httr)
library(shiny)
library(shinythemes)
library(shinyalert)
library(aws.signature)
library(DT)
library(jsonlite)
# library(shinyFiles)

# This function takes project name and call the lambda API to check status
check_project <- function(
    cur_project_name) {
  # Get temporary API tokens
  url <- 'http://169.254.169.254/latest/meta-data/iam/security-credentials/rstudio-workbench-prod'
  req <- GET(url)
  if(req$status_code != 200) {
    print("ERROR: Unable to get new API token")
    print(paste("Status code: ", req$status_code))
    print(req)
    rtrn <- list()
    rtrn$status_code <- req$status_code
    rtrn$message <- "ERROR: Unable to get new API token"
    return(rtrn)
  }
  
  print("Successfully retrieved API token.")
  req.content <- content(req, "text")
  req.content <- jsonlite::fromJSON(req.content)
  access_key <- req.content$AccessKeyId
  secret_key <- req.content$SecretAccessKey
  token <- req.content$Token
  
  # Create a new query
  data_json <- paste0('{"project_name":"', cur_project_name, '"}')
  curl_cmd <- paste0(
    "curl --request POST ",
    "--url https://o647so2ztpdl5c5q4nlqvkifbi0ijzyr.lambda-url.us-east-2.on.aws/ ",
    "--header 'Content-Type: application/json' ",
    "--user '",access_key, ":",secret_key,"' ",
    "--aws-sigv4 'aws:amz:us-east-2:lambda' ",
    "--header 'x-amz-security-token: ",token,"' ",
    "--data '", data_json, "'")
  lambda_response <- system(curl_cmd, intern = T)
  fromJSON(lambda_response[1])
}

# This function takes project info and call the lambda API to register a new project
create_project <- function(
    cur_project_name,
    cur_files,
    cur_t2_params,
    cur_t3_params,
    cur_t3.5_params,
    cur_t4_params) {
  # Get temporary API tokens
  url <- 'http://169.254.169.254/latest/meta-data/iam/security-credentials/rstudio-workbench-prod'
  req <- GET(url)
  if(req$status_code != 200) {
    print("ERROR: Unable to get new API token")
    print(paste("Status code: ", req$status_code))
    print(req)
    rtrn <- list()
    rtrn$status_code <- req$status_code
    rtrn$message <- "ERROR: Unable to get new API token"
    return(rtrn)
  }
  
  print("Successfully retrieved API token.")
  req.content <- content(req, "text")
  req.content <- jsonlite::fromJSON(req.content)
  access_key <- req.content$AccessKeyId
  secret_key <- req.content$SecretAccessKey
  token <- req.content$Token
  cur_file_list <- paste0(cur_files, collapse = '","')
  data_json <- paste0(
    '{"project_name": "',
    cur_project_name,
    '","file_list": ["',
    cur_file_list,
    '"],"skip_t0_t2_flag": false,"skip_t0_flag": false,',
    '"t3_with_failure_flag": true,"t4_with_failure_flag": true,',
    '"email": "iutomo@kymeratx.com",',
    '"fasta_name": "SwissProt_Complete-HUMAN_20190115.fasta",',
    '"speclib_name":"daniella-original.predicted.speclib",',
    '"diann_params": {"t2": "',
    cur_t2_params,
    '","t3": "',
    cur_t3_params,
    '","t3.5": "',
    cur_t3.5_params,
    '","t4": "',
    cur_t4_params,
    '"}}')
  
  curl_cmd <- paste0(
    "curl --request POST ",
    "--url https://64s5c3zxay3bh4v4prfblig6va0qgrmy.lambda-url.us-east-2.on.aws/ ",
    "--header 'Content-Type: application/json' ",
    "--user '",access_key, ":",secret_key,"' ",
    "--aws-sigv4 'aws:amz:us-east-2:lambda' ",
    "--header 'x-amz-security-token: ",token,"' ",
    "--data '",data_json,"'")
  lambda_response <- system(curl_cmd, intern = T)
  
  rtrn <- list(status_code = 200,
               message = "Success")
  if (lambda_response[1] == "Success") {
    return (rtrn)
  }
  
  rtrn$status_code <- 500
  rtrn$message <- lambda_response[1]
  return(rtrn)
}

ui <- fluidRow(
  column(
    12,
    navbarPage(
      theme = shinytheme("united"),
      title = "DIA Pipeline",
      tabPanel(
        title = "Project Submission",
        h4("Project"),
        textInput(inputId = "project_name_ti", 
                  label = "Project Name: "),
        tags$b("NOTE: Only letters, numbers, hyphen, and underscore are acceptable in project name."),
        br(), br(),
        # shinyDirButton(id = "input_dir_sdb", label = "Select raw files directory", title = "Upload"),
        textInput(inputId = "project_folder_path_ti", label = "Enter raw files location:", width = "600px"),
        actionButton(inputId = "project_folder_path_ab", label = "List raw files", icon = icon("ghost")),
        br(),
        textAreaInput(inputId = "file_names_tai", 
                      label = "Raw Files: ", 
                      width = "600px", 
                      rows = 10),
        tags$b("NOTE: 1 raw file name in each line. Only letters, numbers, period, hyphen, and underscore are acceptable in file names. Raw file must have a .raw extension."),
        
        br(), br(),
        
        h4("DIA-NN Parameters"),
        checkboxInput(inputId = "open_conditional_panel_diann_instructions_ci", label = "Show instruction"),
        conditionalPanel(
          condition = "input.open_conditional_panel_diann_instructions_ci",
          p(tags$ul(
            tags$li("Task 2: Convert mzML files to quant files."),
            tags$li("Task 3: Generate Empirical library."),
            tags$li("Task 3.5: Generate .quant file from each .mzML file using the new SPECTRAL library."),
            tags$li("Task 4: Generate DIA-NN output."),
          ),
          tags$b("Use the default DIA-NN parameters if you are not sure.")
          )
        ),
        textInput(inputId = "task2_param_ti", label = "Task 2: ", value = "--unimod4 --relaxed-prot-inf  --smart-profiling --peak-center --no-ifs-removal --mass-acc-ms1 4 --mass-acc 7 --window 7", width = "1000px"),
        textInput(inputId = "task3_param_ti", label = "Task 3: ", value = "--unimod4 --relaxed-prot-inf  --smart-profiling --peak-center --no-ifs-removal", width = "1000px"),
        textInput(inputId = "task3.5_param_ti", label = "Task 3.5: ", value = "--unimod4 --relaxed-prot-inf  --smart-profiling --peak-center --no-ifs-removal --mass-acc-ms1 4 --mass-acc 7 --window 7", width = "1000px"),
        textInput(inputId = "task4_param_ti", label = "Task 4: ", value = "--unimod4 --relaxed-prot-inf  --smart-profiling --peak-center --no-ifs-removal", width = "1000px"),
        actionButton(inputId = "submit_ab", label = "Submit", icon = icon("ghost")),
      ),
      tabPanel(
        title = "Project Status",
        h4("Project Status"),
        textInput(inputId = "project_status_project_name_ti", label = "Enter project name: "),
        # TODO: Create a drop down for project names instead of text input - req lambda that list the project
        actionButton(inputId = "project_status_refresh_check_ab", label = "Check"),
        
        br(), br(),
        
        textOutput(outputId = "project_status_to"),
        textOutput(outputId = "project_status_timestamp_to"),
        
        br(), br(),
        
        dataTableOutput(outputId = "project_status_files_dto"),
      ),
      navbarMenu(
        "Help",
        tabPanel(
          title = "How to",
          p(h4("Introduction"),
            "The DIA pipeline is hosted in AWS. This app allows a user to register a new project to start the pipeline process. It is important to complete this process prior to transferring file to NetApp."),
          p("The name of the project can only contains numbers, letters, period, hyphen, or underscore. All project names must be unique."),
          p("Enter the name of the raw files on a separate line. If a raw file is not registered, it will not be processed by the pipeline. The file extension must be .raw."),
          p("Once you register the new project, create a new folder under \\\\172.16.25.105\\Proteomics2\\dia_pipeline\\projects\\. The name of the folder must be the same as the project name."),
          p("The pipeline typically takes up to 4 hours to process 1 file. When the pipeline completes the process, it will copy all results to \\\\172.16.25.105\\Proteomics2\\dia_pipeline\\output\\[project_name]\\."),
        ),
      ),
    )
  ),
  br(), br(), br(),
  tags$footer(
    "DIA Pipeline v1.3", 
    align = "right", 
    class = "col-md-12 site-footer",
    style = "position:fixed;bottom: 0px;right: 0px")
)

server <- function(input, output, session) {
  # This reactive is used around the project status tab page 
  project_status_out <- reactiveValues(
    cur_dt = NULL,
    cur_timestamp = NULL, 
    cur_project_status = NULL
  )
  
  # This is a test event handler to be used for debugging
  observeEvent(input$project_folder_path_ab, {
    req(input$project_folder_path_ti)
    cur_path <- trimws(input$project_folder_path_ti)
    
    lookup_path <- ''
    if(grepl(pattern = '.*Proteomics2\\.*', x = cur_path)) {
      # if starts with ...\Proteomics2\ then it's Q drive
      parsed_path <- stringr::str_match(string = cur_path, pattern = '.*Proteomics2\\\\(.*)')
      if(!is.na(parsed_path[[2]])) {
        # Replace 2 backslashes with forward slash and append /mnt/P/
        lookup_path <- paste0(
          "/mnt/Q/",
          gsub(pattern = "\\\\", replacement = "/", x = parsed_path[[2]])
        )
      }
    } else if(grepl(pattern = '.*Proteomics\\.*', x = cur_path)) {
      # if starts with ...\Proteomics\ then it's P drive
      parsed_path <- stringr::str_match(string = cur_path, pattern = '.*Proteomics\\\\(.*)')
      if(!is.na(parsed_path[[2]])) {
        # Replace 2 backslashes with forward slash and append /mnt/)/
        lookup_path <- paste0(
          "/mnt/P/",
          gsub(pattern = "\\\\", replacement = "/", x = parsed_path[[2]])
        )
      }
    } else if(grepl(pattern = 'Q:\\\\.*', x = cur_path)) {
      # If already starts with Q, convert it to Linux path - Q:\2024Data
      parsed_path <- stringr::str_match(string = cur_path, pattern = 'Q:\\\\(.*)')
      if(!is.na(parsed_path[[2]])) {
        # Replace 2 backslashes with forward slash and append /mnt/Q/
        lookup_path <- paste0(
          "/mnt/Q/",
          gsub(pattern = "\\\\", replacement = "/", x = parsed_path[[2]])
        )
      }
    } else if(grepl(pattern = 'P:\\\\.*', x = cur_path)) {
      # If already starts with P, convert it to Linux path
      parsed_path <- stringr::str_match(string = cur_path, pattern = 'P:\\\\(.*)')
      if(!is.na(parsed_path[[2]])) {
        # Replace 2 backslashes with forward slash and append /mnt/)/
        lookup_path <- paste0(
          "/mnt/P/",
          gsub(pattern = "\\\\", replacement = "/", x = parsed_path[[2]])
        )
      }
    }
    
    if (lookup_path == "") {
      shinyalert(
        "Oops!", 
        "Unrecognized folder path.", 
        type = "error", 
        html = TRUE)
      return()
    }
    
    # Get the list of raw files in this path
    raw_files <- list.files(path = lookup_path, pattern = ".*raw$")
    updateTextAreaInput(
      session = session,
      inputId = "file_names_tai",
      value = paste0(raw_files, collapse = "\n"))
  })
  
  # This event handler change check button to refresh if its already checked before
  observe({
    if(is.null(project_status_out$cur_dt)) {
      updateActionButton(
        session = session, 
        inputId = "project_status_refresh_check_ab", 
        label = "Check", 
        icon = icon("search"))
    } else {
      updateActionButton(
        session = session, 
        inputId = "project_status_refresh_check_ab", 
        label = "Refresh", 
        icon = icon("refresh"))
    }
  })
  
  # Triggered by check/refresh button
  observeEvent(input$project_status_refresh_check_ab, {
    # If project name textbox is empty, then do nothing 
    if(input$project_status_project_name_ti == "") {
      shinyalert(
        "Oops!", 
        "Please enter a project name.", 
        type = "error", 
        html = TRUE)
      return()
    }
    
    withProgress(
      min = 0, 
      max = 10, 
      value = 0, 
      message = "Please wait...", 
      expr = {
        # Call the API
        api_result <- check_project(input$project_status_project_name_ti)
        print(api_result)
        setProgress(value = 5)
        
        # Show alert if the lambda returns an error
        if(api_result$status == "Error") {
          shinyalert(
            "Oops!", 
            "Project name is invalid.", 
            type = "error", 
            html = TRUE)
        } else {
          setProgress(value = 6)
          project_status_out$cur_dt <- api_result$file
          setProgress(value = 7)
          project_status_out$cur_project_status <- api_result$status
          setProgress(value = 8)
          project_status_out$cur_timestamp <- date()
          setProgress(value = 10)
        }
      })
  })
  
  # Event handler for project status
  output$project_status_to <- renderText({
    req(project_status_out$cur_project_status)
    paste0("Status: ", project_status_out$cur_project_status)
  })
  
  # Event handler for timestamp
  output$project_status_timestamp_to <- renderText({
    req(project_status_out$cur_timestamp)
    paste0("Time checked: ", project_status_out$cur_timestamp)
  })
  
  # Event handler for file data table
  output$project_status_files_dto <- renderDataTable({
    req(project_status_out$cur_dt)
    cur_dt <- project_status_out$cur_dt
    names(cur_dt) <- c("Phase", "File Name", "Status")
    cur_dt
  }, options = list(
    order = list(list(2, 'asc'))
  ))
  
  # Triggered by submit button
  observeEvent(input$submit_ab, {
    validation_error <- FALSE
    withProgress(
      min = 0, 
      max = 10, 
      value = 0, 
      message = "Please wait while project is registered ...", 
      expr = {
        check_project_name_exists <- input$project_name_ti != ""
        check_file_names_exists <- input$file_names_tai != ""
        check_t2_param_exists <- input$task2_param_ti != ""
        check_t3_param_exists <- input$task3_param_ti != ""
        check_t3.5_param_exists <- input$task3.5_param_ti != ""
        check_t4_param_exists <- input$task4_param_ti != ""
        error_message <- c()
        setProgress(value = 2)
        cur_project_name <- trimws(input$project_name_ti)
        raw_file_list <- c()
        
        # Start validation
        if(!check_project_name_exists) {
          error_message <- c(error_message, "Project name is missing")
        } else {
          if (grepl(pattern = "\\s|,|&|\\?|\\+|:|/|;|=|@|\\$", cur_project_name)) {
            error_message <- c(error_message, "Project name contains unsafe character. Use only letters, numbers, hyphen, underscore, and period.")
          }
        }
        if(!check_file_names_exists) {
          error_message <- c(error_message, "Enter at least 1 raw file name")
        } else {
          # Check if all file names have .raw extension and follow correct
          # naming convention
          correct_naming_convention <- TRUE
          for (x in stringr::str_split(string = input$file_names_tai, pattern = "\n")[[1]]) {
            cur_raw_file <- trimws(x)
            if (grepl(pattern = "\\s|,|&|\\?|\\+|:|/|;|=|@|\\$", cur_raw_file)) {
              error_message <- c(error_message, "One or more raw file name contains unsafe character. Use only letters, numbers, hyphen, underscore, and period.")
              correct_naming_convention <- FALSE
              break()
            }
          }
          for (x in stringr::str_split(string = input$file_names_tai, pattern = "\n")[[1]]) {
            cur_raw_file <- trimws(x)
            if (cur_raw_file == "") {
              # Skip the empty one
              next()
            }
            if (!endsWith(cur_raw_file, ".raw")) {
              error_message <- c(error_message, "One or more raw file name does not ends with .raw. This pipeline only accepts .raw files.")
              correct_naming_convention <- FALSE
              break()
            }
          }
          if (correct_naming_convention) {
            for (x in stringr::str_split(string = input$file_names_tai, pattern = "\n")[[1]]) {
              cur_raw_file <- trimws(x)
              if (cur_raw_file != "") {
                # Only add to the list if it is a valid name (empty string won't be added) 
                raw_file_list <- c(raw_file_list, cur_raw_file)
              }
            }
          }
        }
        if(!check_t2_param_exists) {
          error_message <- c(error_message, "Task 2 parameter is missing")
        }
        if(!check_t3_param_exists) {
          error_message <- c(error_message, "Task 3 parameter is missing")
        }
        if(!check_t3.5_param_exists) {
          error_message <- c(error_message, "Task 3.5 parameter is missing")
        }
        if(!check_t4_param_exists) {
          error_message <- c(error_message, "Task 4 parameter is missing")
        }
        if(length(error_message) != 0) {
          # At least 1 validation error was found
          error_message.output <- paste("<ul><li>", paste(error_message, sep = "</li><li>"), "</li></ul>")
          shinyalert("Oops!", error_message.output, type = "error", html = TRUE)
          validation_error <- TRUE
          return()
        }
        
        setProgress(value = 5)
        
        # Good to call the curl command
        print("Create DIA project")
        
        api_result <- create_project(
          cur_project_name = cur_project_name, 
          cur_files = raw_file_list, 
          cur_t2_params = input$task2_param_ti, 
          cur_t3_params = input$task3_param_ti, 
          cur_t3.5_params = input$task3.5_param_ti, 
          cur_t4_params = input$task4_param_ti)
        
        setProgress(value = 8)
        
        print(api_result)
      })
    
    # Present shinyAlert if there was no validation error
    # and curl was executed.
    if(!validation_error) {
      if(api_result$status_code == 200) {
        shinyalert("Success!", paste0("Project is now registered. Please transfer your raw data to \\\\172.16.25.105\\Proteomics2\\dia_pipeline\\projects\\", input$project_name_ti), type = "success")
      } else {
        shinyalert("Oops!", api_result$message, type = "error")
      }
    }
  })
}

shinyApp(ui = ui, server = server)
