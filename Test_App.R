# app.R
library(shiny)
library(shinydashboard)
library(shinycssloaders)
library(shinyjs)
library(DT)
library(dplyr)
library(patchwork)
source("Habitual_Intake_Calculation_functions.R")
# ---------- NOTE ----------
# Ensure your original functions (calc.BMR.all, bmr.cal, goldberg_outlier_baseR,
# dist.fit, zero_count, normality_transform, calc_habitual_gamma,
# calc_habitual_nrc, habitual_intake_two_part, etc.) are available in the global
# environment (source your script above these app definitions if necessary).
# --------------------------

# -----------------------
# UI (from your design)
# -----------------------
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = span(icon("chart-line"), "Habitual Intake Calculator"),
    titleWidth = 400,
    tags$li(
      class = "dropdown",
      actionButton(
        inputId = "open_guide",
        label = NULL,
        icon = icon("circle-question"),
        style = "background-color: transparent; border: none; color: white; font-size: 20px; margin-right: 15px;"
      )
    )
  ),
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "tabs",
      menuItem("Upload Data", tabName = "upload", icon = icon("upload")),
      menuItem("Map Columns, Levels & Units", tabName = "mapcols", icon = icon("columns")),
      menuItem("Outlier Detection", tabName = "goldberg", icon = icon("filter")),
      menuItem("Habitual Intake", tabName = "habitual", icon = icon("chart-line")),
      menuItem("Report (Download)", tabName = "report", icon = icon("file-alt"))
    )
  ),
  dashboardBody(
    shinyjs::useShinyjs(),
    tags$head(
      tags$style(HTML("
        .box { border-radius: 12px !important; box-shadow: 0 2px 8px rgba(0,0,0,0.1); }
        .content-wrapper { background-color: #f8f9fa; }
        h4 { font-weight: 600; }
      "))
    ),
    tabItems(
      tabItem(tabName = "upload",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = TRUE,
                    title = "Step 1: Upload Your Data",
                    fileInput("datafile", "Select CSV File", accept = ".csv"),
                    helpText("Upload your dataset for habitual intake estimation."),
                    verbatimTextOutput("file_info")
                )
              ),
              fluidRow(
                box(width = 12, status = "info", solidHeader = TRUE,
                    title = "Step 2: Column-wise Summary",
                    DTOutput("datasummary") %>% withSpinner()
                )
              )
      ),
      tabItem(tabName = "mapcols",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = TRUE,
                    title = "Step 3: Map Dataset Columns",
                    uiOutput("col_mapping_ui"),
                    br(),
                    actionButton("confirm_mapping", "Confirm Mapping", icon = icon("check"))
                )
              ),
              fluidRow(
                box(width = 12, status = "info", solidHeader = TRUE,
                    title = "Step 4: Map Levels and Units",
                    uiOutput("sex_level_ui"),
                    hr(),
                    uiOutput("unit_conversion_ui"),
                    hr(),
                    uiOutput("pal_mapping_ui"),
                    br(),
                    actionButton("apply_units", "Apply Unit Mappings", icon = icon("exchange-alt"))
                )
              )
      ),
      tabItem(tabName = "goldberg",
              fluidRow(
                box(width = 12, status = "warning", solidHeader = TRUE,
                    title = "Step 5: Goldberg Cut-off & BMR Calculation",
                    radioButtons("apply_goldberg", "Would you like to apply Goldberg Cutoff?",
                                 choices = c("Yes","No"), inline = TRUE),
                    conditionalPanel(
                      condition = "input.apply_goldberg == 'Yes'",
                      selectInput("bmr_method", "Select BMR Calculation Method",
                                  choices = c(
                                    "Harris–Benedict (1919)" = "HB",
                                    "Revised Harris–Benedict (1984)" = "HBR",
                                    "Mifflin–St Jeor (1990)" = "MSJ",
                                    "Schofield (1985; weight only)" = "Sch1",
                                    "Schofield (1985; weight + height)" = "Sch2",
                                    "Schofield (EFSA 2013)" = "EFSASchR",
                                    "Henry (Oxford, 2005; Tropical Asian)" = "Henry"
                                  )),
                      actionButton("run_goldberg", "Run Goldberg Cutoff", icon = icon("play")),
                      br(), br(),
                      h4("Detected Outliers Summary:"),
                      DTOutput("goldberg_summary_table") %>% withSpinner(color="#0dc5c1")
                    )
                )
              ),conditionalPanel(
                condition = "input.apply_goldberg == 'Yes'",
              fluidRow(
                box(width = 12, status = "danger", solidHeader = TRUE,
                    title = "Step 6:  Outlier Removal",
                    DTOutput("goldberg_summary") %>% withSpinner(),
                    hr(),
                    radioButtons("remove_outliers", "Remove Outliers After Goldberg?",
                                 choices = c("Yes","No"), inline = TRUE),
                    # 🟢 Only show Apply Removal button when "Yes" is selected
                    conditionalPanel(
                      condition = "input.remove_outliers == 'Yes'",
                      actionButton("apply_remove", "Apply Removal", icon = icon("trash")),
                      br()
                    ),
                    br(),
                    strong("Old Data Dimension:"),
                    verbatimTextOutput("old_dim"),
                    strong("Current Data Dimension:"),
                    verbatimTextOutput("current_dim")
                )
              )
            )
      ),tabItem(tabName = "habitual",
              fluidRow(
                box(width = 12, status = "success", solidHeader = TRUE,
                    title = "Step 7: Habitual Intake Estimation",
                    
                    h4("Zero Check"),
                    verbatimTextOutput("zero_check") %>% withSpinner(),
                    
                    hr(),
                    actionButton("run_habitual", "Run Habitual Intake Calculation", icon = icon("cogs")),
                    
                    h4("Descriptive Summary of Original Nutrient Data"),
                    verbatimTextOutput("habitual_descriptive_summary") %>% withSpinner(),
                    
                    hr(),
                    h4("Distribution Fit Summary"),
                    verbatimTextOutput("dist_summary") %>% withSpinner(),
                    plotOutput("dist_plot", height = "320px") %>% withSpinner(),
                    
                    hr(),
                    h4("Normality Transformation (for NRC Method)"),
                    verbatimTextOutput("normality_summary") %>% withSpinner(),
                    plotOutput("normality_plot", height = "800px") %>% withSpinner(),
                    
                    hr(),
                    h4("Habitual Intake Summary Output"),
                    verbatimTextOutput("habitual_summary") %>% withSpinner()
                )
              )
      ),
      tabItem(tabName = "report",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = TRUE,
                    title = "Download Final Estimated Habitual Intake",
                    helpText("Download the final estimated habitual intake data (depending on the method used)."),
                    uiOutput("report_download_ui"),
                    br(),
                    tableOutput("report_preview")
                )
              )
      )
      
    ),
    div(
      class = "app-footer",
      style = "display: flex; justify-content: space-between; width: 100%;",
      
      # LEFT SIDE
      HTML("
    <div>
      <b>Tool developed by:</b> Mr. Rajesh Majumder (Statistician)
      <a href='https://rajeshmajumderblog.netlify.app/' target='_blank'>Profile</a><br>
      © 2025 | Division of Epidemiology & Biostatistics, St. John's Research Institute, Bengaluru, India<br>
      Contact: 
      <a href='mailto:rajeshnbp9051@gmail.com'>rajeshnbp9051@gmail.com</a> / 
      <a href='mailto:rajesh.majumder@sjri.res.in'>rajesh.majumder@sjri.res.in</a> 
    </div>
  "),
      
      # RIGHT SIDE
      HTML("
    <div style='text-align: right;'>
      <b>Concept developed by:</b> Ms. Smitha Joseph (Statistician)
       <a href='https://www.researchgate.net/profile/Smitha-Joseph-6' target='_blank'>Profile</a><br>
            © 2025 | Division of Epidemiology & Biostatistics, St. John's Research Institute, Bengaluru, India<br>
      Contact: 
      <a href='mailto:smitha.j@sjri.res.in'>smitha.j@sjri.res.in</a>
    </div>
  ")
    )
    
  )

)

# -----------------------
# SERVER
# -----------------------
server <- function(input, output, session) {
  
  # Reactive: uploaded dataframe
  rv <- reactiveValues(df = NULL,df_mapped=NULL,df_BMR=NULL,df_cleaned=NULL, mapped = NULL, goldberg_result = NULL, habitual_result = NULL)
  
  observeEvent(input$open_guide, {
    showModal(modalDialog(
      title = tagList(icon("info-circle"), "How to Use the Habitual Intake Estimation Tool"),
      easyClose = TRUE,
      size = "l",
      footer = modalButton("Close"),
      HTML("
  <div style='line-height:1.8'>
    <p>
      This tool guides you through a systematic workflow to estimate <b>habitual nutrient intake</b> from dietary recall data.
      Please follow the steps below carefully.
    </p>

    <ol>
      <li>
        <b>Step 1: Upload Your Data</b> – Upload your dietary recall dataset in CSV format.
        <ul>
          <li>The file should contain columns such as: <b>ID</b>, <b>Recall number</b>, <b>Age</b>, <b>Sex</b>, and one or more <b>Nutrient</b> columns.</li>
          <li>After uploading, a data summary (number of rows, columns, and variable types) will appear for review.</li>
          <li>Ensure your file is clean (no missing headers, correct formats).</li>
        </ul>
      </li>

      <li>
        <b>Step 2: Column-wise Summary</b> – The app automatically display the column summary for your uploaded data.
        <ul>
          <li>Includes column type, number of missing values, number of unique elements and the samples.</li>
          <li>Review this to ensure your data looks correct before proceeding.</li>
        </ul>
      </li>

      <li>
        <b>Step 3: Map Columns, Levels & Units</b> – Specify which columns represent each key variable.
        <ul>
          <li>Map your ID column, Recall number, Age, Sex, and select the nutrient variable to analyze.</li>
          <li>Confirm levels for categorical variables like Sex (e.g., Male/Female) and units for nutrients if prompted.</li>
          <li>After confirming mappings, click <b>Apply Mapping</b> to proceed.</li>
        </ul>
      </li>

      <li>
        <b>Step 4: Conversion (if applicable)</b> – If your nutrient units differ from standard references, apply a conversion.
        <ul>
          <li>The app provides automatic or manual conversion options depending on the nutrient type.</li>
          <li>This step ensures comparability across different datasets or reference standards.</li>
        </ul>
      </li>

      <li>
        <b>Step 5: Outlier Detection (Goldberg Cutoff)</b> – Detect implausible reporters based on reported energy intake and estimated basal metabolic rate (BMR).
        <ul>
          <li>Select whether you want to apply the <b>Goldberg Cutoff</b>.</li>
          <li>If you choose <b>'Yes'</b>, the system identifies and lists potential outliers. You can then decide whether to remove them.</li>
          <li>If you choose <b>'No'</b>, you can directly proceed to the Habitual Intake Calculation step.</li>
          <li>Once outlier handling is completed, the Habitual Intake tab will unlock automatically.</li>
        </ul>
      </li>

      <li>
        <b>Step 6: Habitual Intake Calculation</b> – Estimate habitual (usual) nutrient intake using statistical models.
        <ul>
          <li>Click <b>Run Habitual Intake Calculation</b> to perform the analysis.</li>
          <li>The app uses multiple different methods (e.g., Gamma, NRC, Mixture Distribution Method) depending on the data characteristics(numbers of zero intake).</li>
          <li>A summary of estimated habitual intake values (mean, median, SD, percentiles) is displayed after computation.</li>
        </ul>
      </li>

      <li>
        <b>Step 7: Report & Download</b> – Review and export your results.
        <ul>
          <li>Download complete per-person habitual intake results calculated by each method.</li>
          <li>Reports can be exported in CSV format.</li>
        </ul>
      </li>
    </ol>
  </div>
")
    ))
  })
  
  
  
  # 1) Read uploaded file
  observeEvent(input$datafile, {
    req(input$datafile)
    tryCatch({
      df <- read.csv(input$datafile$datapath, stringsAsFactors = FALSE)
      rv$df <- df
      rv$mapped <- NULL
      rv$goldberg_result <- NULL
      rv$habitual_result <- NULL
    }, error = function(e) {
      showNotification(paste("Error reading file:", e$message), type = "error")
    })
  })
  
  output$file_info <- renderText({
    if (is.null(rv$df)) return("No file loaded.")
    paste0("Data loaded: ", nrow(rv$df), " rows x ", ncol(rv$df), " columns")
  })
  
  # 2) Column wise summary (simple)
  output$datasummary <- renderDT({
    req(rv$df)
    df <- rv$df
    summary_tbl <- data.frame(
      Column = names(df),
      Type = sapply(df, function(x) class(x)[1]),
      N_missing = sapply(df, function(x) sum(is.na(x))),
      Unique = sapply(df, function(x) length(unique(na.omit(x)))),
      Sample = sapply(df, function(x) {
        vals <- na.omit(unique(as.character(head(x, 5))))
        paste(vals, collapse = ", ")
      }),
      stringsAsFactors = FALSE
    )
    datatable(summary_tbl, options = list(pageLength = 25, scrollX = TRUE))
  })
  
  # 3) Column mapping UI
  output$col_mapping_ui <- renderUI({
    req(rv$df)
    cols <- names(rv$df)
    fluidRow(
      column(4, selectInput("map_id", "ID column", choices = c("", cols), selected = cols[1])),
      column(4, selectInput("map_recall", "Recall No. column", choices = c("", cols))),
      column(4, selectInput("map_age", "Age column", choices = c("", cols))),
      column(4, selectInput("map_sex", "Sex column", choices = c("", cols))),
      column(4, selectInput("map_height", "Height column (optional)", choices = c("none", cols), selected = "none")),
      column(4, selectInput("map_weight", "Weight column (optional)", choices = c("none", cols), selected = "none")),
      column(4, selectInput("map_pal", "PAL column (optional)", choices = c("none", cols), selected = "none")),
      column(4, selectInput("map_energy", "Energy column (optional)", choices = c("none", cols), selected = "none")),
      column(4, selectInput("map_nutrient", "Nutrient column (target)", choices = c("", cols)))
    )
  })
  
  # Confirm mapping: store mappings (basic checking)
  observeEvent(input$confirm_mapping, {
    req(rv$df)
    # minimal checks
    if (is.null(input$map_id) || input$map_id == "") {
      showNotification("Please map ID column.", type = "error"); return()
    }
    if (is.null(input$map_recall) || input$map_recall == "") {
      showNotification("Please map Recall column.", type = "error"); return()
    }
    if (is.null(input$map_age) || input$map_age == "") {
      showNotification("Please map Age column.", type = "error"); return()
    }
    if (is.null(input$map_sex) || input$map_sex == "") {
      showNotification("Please map Sex column.", type = "error"); return()
    }
    if (is.null(input$map_nutrient) || input$map_nutrient == "") {
      showNotification("Please map Nutrient column.", type = "error"); return()
    }
    
    rv$mapped <- list(
      id = input$map_id,
      recall = input$map_recall,
      age = input$map_age,
      sex = input$map_sex,
      height = if (input$map_height == "none") NULL else input$map_height,
      weight = if (input$map_weight == "none") NULL else input$map_weight,
      pal = if (input$map_pal == "none") NULL else input$map_pal,
      energy = if (input$map_energy == "none") NULL else input$map_energy,
      nutrient = input$map_nutrient
    )
    showNotification("Mapping confirmed.", type = "message")
  })
  
  # 4) Show sex level mapping UI + unit conversion UI + PAL mapping if necessary
  output$sex_level_ui <- renderUI({
    req(rv$mapped, rv$df)
    sexcol <- rv$mapped$sex
    vals <- unique(na.omit(rv$df[[sexcol]]))
    # provide mapping input if not already factor with two known levels
    fluidRow(
      column(12, verbatimTextOutput("sex_levels_text")),
      column(6, selectInput("sex_level_male", "Which value denotes 'male'?", choices = vals)),
      column(6, selectInput("sex_level_female", "Which value denotes 'female'?", choices = vals))
    )
  })
  
  output$sex_levels_text <- renderText({
    req(rv$mapped, rv$df)
    paste("Unique values in sex column:", paste(unique(na.omit(rv$df[[rv$mapped$sex]])), collapse = " | "))
  })
  
  output$unit_conversion_ui <- renderUI({
    req(rv$mapped)
    
    # Always show age conversion
    ui_list <- list(
      column(12, h4("Units mapping / conversions (select if conversion required)")),
      column(4, checkboxInput("age_months", "Age is in months (convert to years)?", value = FALSE))
    )
    
    # Add optional conversions only if those columns are mapped
    if (!is.null(rv$mapped$height) && rv$mapped$height != "none") {
      ui_list <- append(ui_list, list(
        column(4, checkboxInput("height_meters", "Height is in meters (convert to cm)?", value = FALSE))
      ))
    }
    if (!is.null(rv$mapped$weight) && rv$mapped$weight != "none") {
      ui_list <- append(ui_list, list(
        column(4, checkboxInput("weight_g", "Weight is in grams (convert to kg)?", value = FALSE))
      ))
    }
    if (!is.null(rv$mapped$energy) && rv$mapped$energy != "none") {
      ui_list <- append(ui_list, list(
        column(4, checkboxInput("energy_kj", "Energy is in kJ (convert to kcal)?", value = FALSE))
      ))
    }
    
    do.call(fluidRow, ui_list)
  })
  
  output$pal_mapping_ui <- renderUI({
    req(rv$mapped, rv$df)
    # If PAL not mapped or set to "none", don't show anything
    if (is.null(rv$mapped$pal) || rv$mapped$pal == "none") {
      return(NULL)
    }
    
    palcol <- rv$mapped$pal
    pal_vals_raw <- rv$df[[palcol]]
    pal_na_om <- na.omit(pal_vals_raw)
    
    # helper: decide if PAL should be treated as continuous numeric
    pal_is_continuous <- function(x) {
      if (length(x) == 0) return(FALSE)
      # if any non-integer values (decimal parts) -> continuous
      if (any(abs(x - round(x, 0)) > 1e-9)) return(TRUE)
      
      # if many distinct values -> continuous (e.g., measured on a fine scale)
      if (length(unique(x)) > 6) return(TRUE)
      
      # check if numeric values fall in plausible continuous PAL range (0.5 - 3.0)
      if (all(x >= 0.5 & x <= 3.0)) {
        # still if only integers and small set, probably coded categories -> treat as categorical
        return(FALSE)
      } else {
        # numeric but out-of-range -> probably not continuous PAL (treat as categorical)
        return(FALSE)
      }
    }
    
    # If column is numeric, test whether continuous or coded categories
    if (is.numeric(pal_na_om)) {
      is_cont <- pal_is_continuous(as.numeric(pal_na_om))
      if (is_cont) {
        return(helpText("PAL column appears numeric/continuous — will be used directly as PAL numeric (pal_num)."))
      } else {
        # treat numeric codes as categorical values and show mapping UI
        u <- sort(unique(pal_na_om))
        items <- lapply(seq_along(u), function(i) {
          selectInput(
            paste0("pal_map_", i),
            label = paste0("Map '", u[i], "' to PAL category"),
            choices = c("low", "moderate", "vigorous"),
            selected = "moderate"
          )
        })
        tagList(
          helpText("PAL column is numeric but appears to be category codes — map each unique code to a PAL category:"),
          do.call(tagList, items)
        )
      }
    } else {
      # non-numeric: categorical labels (text/factors) — map each unique value
      u <- unique(na.omit(as.character(pal_vals_raw)))
      items <- lapply(seq_along(u), function(i) {
        selectInput(
          paste0("pal_map_", i),
          label = paste0("Map '", u[i], "' to PAL category"),
          choices = c("low", "moderate", "vigorous"),
          selected = "moderate"
        )
      })
      tagList(
        helpText("PAL column appears categorical — map each unique value to a PAL category:"),
        do.call(tagList, items)
      )
    }
  })
  
  # Apply unit / sex mapping
  observeEvent(input$apply_units, {
    req(rv$mapped, rv$df)
    df <- rv$df
    
    # Age conversion months -> years
    if (isTRUE(input$age_months)) {
      df[[rv$mapped$age]] <- as.numeric(df[[rv$mapped$age]]) / 12
    }
    
    # Height meters -> cm
    if (!is.null(rv$mapped$height) && isTRUE(input$height_meters)) {
      df[[rv$mapped$height]] <- as.numeric(df[[rv$mapped$height]]) * 100
    }
    
    # Weight grams -> kg
    if (!is.null(rv$mapped$weight) && isTRUE(input$weight_g)) {
      df[[rv$mapped$weight]] <- as.numeric(df[[rv$mapped$weight]]) / 1000
    }
    
    # Energy kJ -> kcal (1 kcal = 4.184 kJ) so kcal = kJ / 4.184
    if (!is.null(rv$mapped$energy) && isTRUE(input$energy_kj)) {
      df[[rv$mapped$energy]] <- as.numeric(df[[rv$mapped$energy]]) / 4.184
    }
    
    # ---- Sex mapping (robust for factor/character/numeric) ----
    male_val <- input$sex_level_male
    female_val <- input$sex_level_female
    
    if (!is.null(male_val) && !is.null(female_val)) {
      # Always coerce to character safely first
      sex_vals <- as.character(df[[rv$mapped$sex]])
      
      # Normalize case (in case of "M" vs "m" etc.)
      sex_vals_clean <- trimws(tolower(sex_vals))
      male_val_clean <- trimws(tolower(as.character(male_val)))
      female_val_clean <- trimws(tolower(as.character(female_val)))
      
      # Replace matching values
      sex_vals_clean[sex_vals_clean == male_val_clean] <- "male"
      sex_vals_clean[sex_vals_clean == female_val_clean] <- "female"
      
      # Assign back as factor with correct levels
      df[[rv$mapped$sex]] <- factor(sex_vals_clean, levels = c("male", "female"))
    }
    
    
    # PAL mapping (if categorical)
    if (!is.null(rv$mapped$pal)) {
      palcol <- rv$mapped$pal
      pal_raw <- rv[[ "df" ]][[palcol]]  # use original df variable before overwriting
      # we already converted df <- rv$df at top of apply_units
      pal_vals <- df[[palcol]]
      pal_na_om <- na.omit(pal_vals)

      pal_is_continuous <- function(x) {
        if (length(x) == 0) return(FALSE)
        if (!is.numeric(x)) return(FALSE)
        # decimals => continuous
        if (any(abs(x - round(x, 0)) > 1e-9)) return(TRUE)
        # many distinct values => continuous
        if (length(unique(x)) > 6) return(TRUE)
        # plausible continuous PAL range with decimal values absent -> still likely coded categories (return FALSE)
        if (all(x >= 0.5 & x <= 3.0)) return(FALSE)
        return(FALSE)
      }

      if (is.numeric(pal_na_om) && pal_is_continuous(as.numeric(pal_na_om))) {
        # keep numeric PAL as pal_num column (used directly in BMR calc)
        # ensure numeric
        df[[paste0(palcol, "_pal_num")]] <- as.numeric(df[[palcol]])
        # remove any previous pal_cat column if exists
        if (paste0(palcol, "_pal_cat") %in% names(df)) df[[paste0(palcol, "_pal_cat")]] <- NULL
      } else {
        # treat as categorical (either text OR numeric-coded categories)
        # build mapping from inputs pal_map_1..N according to unique values order shown in UI
        u <- unique(na.omit(df[[palcol]]))
        # Ensure same order as UI used (the UI used the order of unique(na.omit(...)))
        u_char <- as.character(u)
        mapped_vals <- character(length(u))
        for (i in seq_along(u)) {
          sel <- input[[paste0("pal_map_", i)]]
          # if mapping not provided, default to 'moderate'
          if (is.null(sel) || !(sel %in% c("low","moderate","vigorous"))) sel <- "moderate"
          mapped_vals[i] <- sel
          # replace in df
          df[[palcol]][as.character(df[[palcol]]) == as.character(u[i])] <- sel
        }
        # create a dedicated pal_cat column (factor with standard levels)
        df[[paste0(palcol, "_pal_cat")]] <- factor(tolower(as.character(df[[palcol]])),
                                                 levels = c("low","moderate","vigorous"))
        # remove any pal_num column if existed
        if (paste0(palcol, "_pal_num") %in% names(df)) df[[paste0(palcol, "_pal_num")]] <- NULL
      }
    }
    
    rv$df_mapped <- df
    showNotification("Unit and level mappings applied to data.", type = "message")
  })
  
  
  observeEvent(input$apply_goldberg, {
    req(rv$mapped, rv$df_mapped)

    if (input$apply_goldberg == "No") {
      showNotification("⏩ Skipping Goldberg cutoff as selected. Proceeding to Habitual Intake.", type = "message")

      # Just pass the mapped data as cleaned data
      rv$df_cleaned <- rv$df_mapped

      # Automatically switch to Habitual Intake tab
      updateTabItems(session, "tabs", "habitual")

      return()  # Stop here
    }
  })
  
  # 5) Goldberg - run on request
  observeEvent(input$run_goldberg, {
    req(rv$mapped, rv$df_mapped)
    
    # --- Check missing essential columns ---
    missing_cols <- c()
    if (is.null(rv$mapped$energy) || rv$mapped$energy == "none") missing_cols <- c(missing_cols, "Energy Intake")
    if (is.null(rv$mapped$height) || rv$mapped$height == "none") missing_cols <- c(missing_cols, "Height")
    if (is.null(rv$mapped$weight) || rv$mapped$weight == "none") missing_cols <- c(missing_cols, "Weight")
    
    # --- If any missing, skip Goldberg and show message ---
    if (length(missing_cols) > 0) {
      rv$goldberg_result <- NULL
      rv$goldberg_message <- paste0(
        "⚠️ Goldberg cut-off is not applicable because the following columns are missing: ",
        paste(missing_cols, collapse = ", "),
        ". Please map Energy Intake, Height, and Weight to apply Goldberg filter."
      )
      showNotification(rv$goldberg_message, type = "warning")
      return()
    }
    
    # --- Check if BMR method selected ---
    if (is.null(input$bmr_method)) {
      showNotification("Select a BMR method first.", type = "error")
      return()
    }
    
    df <- rv$df_mapped
    method_choice <- input$bmr_method
    
    # --- Run BMR calculation ---
    tryCatch({
      bmr_out <- bmr.cal(
        data = df,
        ID = rv$mapped$id,
        recallNo = rv$mapped$recall,
        weight = rv$mapped$weight,
        height = rv$mapped$height,
        age.in.years = rv$mapped$age,
        sex = rv$mapped$sex,
        method = method_choice
      )
      # Merge back into df
      df_BMR <- merge(
        df, bmr_out,
        by.x = c(rv$mapped$id, rv$mapped$recall),
        by.y = c(rv$mapped$id, rv$mapped$recall),
        all.x = TRUE
      )
    }, error = function(e) {
      showNotification(paste("BMR calculation error:", e$message), type = "error")
      return()
    })
    
    # --- Run Goldberg cut-off ---
    tryCatch({
      if (is.null(rv$mapped$pal)) {
        gr <- goldberg_outlier_baseR(
          data = df_BMR,
          id_col = rv$mapped$id,
          recall = rv$mapped$recall,
          ei_col = rv$mapped$energy,
          bmr_col = "BMR",
          age_col = rv$mapped$age,
          sex_col = rv$mapped$sex
        )
      } else if (is.numeric(df[[rv$mapped$pal]])) {
        gr <- goldberg_outlier_baseR(
          data = df_BMR,
          id_col = rv$mapped$id,
          recall = rv$mapped$recall,
          ei_col = rv$mapped$energy,
          bmr_col = "BMR",
          age_col = rv$mapped$age,
          pal_num = rv$mapped$pal,
          sex_col = rv$mapped$sex
        )
      } else {
        gr <- goldberg_outlier_baseR(
          data = df_BMR,
          id_col = rv$mapped$id,
          recall = rv$mapped$recall,
          ei_col = rv$mapped$energy,
          bmr_col = "BMR",
          age_col = rv$mapped$age,
          pal_cat = rv$mapped$pal,
          sex_col = rv$mapped$sex
        )
      }
      rv$df_BMR= df_BMR
      rv$goldberg_result <- gr
      rv$goldberg_message <- NULL
      showNotification("Goldberg cut-off completed.", type = "message")
    }, error = function(e) {
      showNotification(paste("Goldberg error:", e$message), type = "error")
    })
  })
  
  # --- Show Goldberg summary (or message if not applicable) ---
  output$goldberg_summary <- renderUI({
    if (!is.null(rv$goldberg_message)) {
      box(
        title = "Goldberg Cut-off",
        status = "warning",
        solidHeader = TRUE,
        width = 12,
        p(rv$goldberg_message, style = "color:#d9534f; font-weight:bold;")
      )
    } else if (!is.null(rv$goldberg_result)) {
      box(
        title = "Goldberg Cut-off Summary",
        status = "primary",
        solidHeader = TRUE,
        width = 12,
        DTOutput("goldberg_summary_table")
      )
    } else {
      box(
        title = "Goldberg Cut-off",
        status = "info",
        solidHeader = TRUE,
        width = 12,
        p("Goldberg cut-off not yet run.")
      )
    }
  })
  
  output$goldberg_summary_table <- renderDT({
    req(rv$goldberg_result)
    gr <- rv$goldberg_result
    summary_data <- NULL
    if (!is.null(gr$summary_table)) {
      summary_data <- gr$summary_table
    } else if (!is.null(gr$summary)) {
      summary_data <- gr$summary
    }
    
    if (is.null(summary_data) || nrow(summary_data) == 0) {
      datatable(data.frame(Message = "No summary available"), options = list(dom = 't'))
    } else {
      datatable(summary_data, options = list(pageLength = 10, scrollX = TRUE))
    }
  })
  
  
  observeEvent(input$remove_outliers, {
    req(rv$df_mapped, rv$df_BMR,rv$mapped)

    if (input$remove_outliers == "No") {
      rv$df_cleaned <- rv$df_mapped
      rv$current_dim_text <- paste0(
        "No removal performed.\nCurrent data: ",
        nrow(rv$df_cleaned), " rows × ", ncol(rv$df_cleaned), " columns.")


      # # Automatically switch to Habitual Intake tab
      # updateTabItems(session, "tabs", "habitual")
      # 
      # return()  # Stop here
    }
  })
  
  
  # --- Apply remove outliers if chosen ---
  observeEvent(input$apply_remove, {
    req(rv$goldberg_result, rv$df_mapped, rv$df_BMR,rv$mapped)
    if (input$remove_outliers == "Yes") {
      outids <- rv$goldberg_result$outlier_IDs$All_outliers
      if (length(outids) == 0) {
        showNotification("No outlier IDs found.", type = "message")
      } else {
        before_dim <- dim(rv$df_mapped)
        rv$df_cleaned <- rv$df_mapped[!(rv$df_mapped[[rv$mapped$id]] %in% outids), , drop = FALSE]
        after_dim <- dim(rv$df_cleaned)
        rv$current_dim_text <- paste0(
          length(outids), " IDs removed.\n",
          "Data reduced from ", before_dim[1], " → ", after_dim[1], " rows (",
          after_dim[2], " columns)."
        )
      }
    }
  })
  
  # --- Display dimensions ---
  output$old_dim <- renderText({
    if (!is.null(rv$df_BMR)) {
      paste0(nrow(rv$df_BMR), " rows × ", ncol(rv$df_BMR), " columns.")
    } else if (!is.null(rv$df)) {
      paste0(nrow(rv$df), " rows × ", ncol(rv$df), " columns.")
    } else {
      "No data loaded yet."
    }
  })
  
  output$current_dim <- renderText({
    if (is.null(rv$df_cleaned)) return("No data loaded yet.")
    
    if (input$remove_outliers == "No") {
      return("No outliers removed. Using original data.")
    }
    
    isolate({
      if (!is.null(rv$current_dim_text)) {
        rv$current_dim_text
      } else {
        paste0("Current data: ", nrow(rv$df_cleaned), " rows × ", ncol(rv$df_cleaned), " columns.")
      }
    })
  })
  
  # 9) Zero count check (same as before)
  output$zero_check <- renderText({
    req(rv$mapped, rv$df_cleaned)
    nutr <- rv$mapped$nutrient
    zres <- tryCatch({
      zero_count(rv$df_cleaned[[nutr]])
    }, error = function(e) {
      list(Variable = nutr, Total_N = NA, Total_NA = NA, Per_NA = NA, Total_Zero = NA, Per_Zero = NA)
    })
    paste0("Zero-check for '", nutr, "':\n",
           "N total: ", zres$Total_N, "\n",
           "Missing: ", zres$Total_NA, " (", zres$Per_NA, "%)\n",
           "Zeros: ", zres$Total_Zero, " (", zres$Per_Zero, "%)")
  })
  
  # 10) Run habitual pipeline
  # observeEvent(input$run_habitual, {
  #   req(rv$mapped, rv$df_cleaned)
  #   nutr <- rv$mapped$nutrient
  #   df <- rv$df_cleaned
  #   
  #   zres <- tryCatch(zero_count(df[[nutr]]), error = function(e) NULL)
  #   per_zero <- if (!is.null(zres)) zres$Per_Zero else NA
  #   
  #   # ---- Logic for model selection ----
  #   if (is.na(per_zero)) {
  #     showNotification("Zero count could not be calculated.", type = "error")
  #     return()
  #   }
  #   
  #   if (per_zero > 60) {
  #     showNotification(
  #       paste0("⚠️ Nutrient has ", round(per_zero, 2), "% zeros — Habitual Intake cannot be calculated."),
  #       type = "error"
  #     )
  #     rv$habitual_result <- NULL
  #     return()
  #   }
  #   
  #   else if (per_zero > 5 && per_zero <= 60) {
  #     showNotification(
  #       paste0("Nutrient has ", round(per_zero, 2), "% zeros — running Mixture distribution method."),
  #       type = "message"
  #     )
  #     
  #     res <- tryCatch({
  #       habitual_intake_two_part(
  #         data = df,
  #         id_col = rv$mapped$id,
  #         recall_col = rv$mapped$recall,
  #         nutrient_col = nutr
  #       )
  #     }, error = function(e) {
  #       showNotification(paste("Mixture distribution method error:", e$message), type = "error"); NULL
  #     })
  #     
  #     if (!is.null(res)) {
  #       rv$habitual_result <- list(method = "ISUF", result = res)
  #     }
  #   }
  #   
  #   else if (per_zero <= 5) {
  #     showNotification("Performing Distribution Fit, Normality Transform, NRC & Gamma methods.", type = "message")
  #     
  #     dist_summary <- tryCatch({
  #       dist.fit(data = df, var = nutr, roundoff = 3)
  #     }, error = function(e) {
  #       showNotification(paste("dist.fit error:", e$message), type = "error"); NULL
  #     })
  #     
  #     normal_res <- tryCatch({
  #       normality_transform(data = df, id = rv$mapped$id, recallNo = rv$mapped$recall, var = nutr)
  #     }, error = function(e) {
  #       showNotification(paste("normality_transform error:", e$message), type = "error"); NULL
  #     })
  #     
  #     nrc_res <- NULL
  #     if (!is.null(normal_res) && !is.null(normal_res$transformed_data)) {
  #       tryCatch({
  #         nrc_res <- calc_habitual_nrc(
  #           data = merge(df, normal_res$transformed_data,
  #                        by = c(rv$mapped$id, rv$mapped$recall), all.x = TRUE),
  #           id_col = rv$mapped$id,
  #           Recall = rv$mapped$recall,
  #           intake_col = "best_x"
  #         )
  #         Th <- nrc_res$Thabitual_data
  #         Th$Original <- normal_res$back_transform(Th$Thabitual)
  #         nrc_res$Thabitual_data <- Th
  #       }, error = function(e) {
  #         showNotification(paste("NRC error:", e$message), type = "error")
  #       })
  #     }
  #     if(per_zero <= 5 && per_zero > 0){
  #       df2<- df
  #       df2[[nutr]]= df2[[nutr]]+ (mean(df2[[nutr]])/10000)    ## Adding small value to the Nutrient column
  #       df= df2
  #     }
  #     
  #     gamma_res <- tryCatch({
  #       calc_habitual_gamma(
  #         data = df,
  #         id_col = rv$mapped$id,
  #         recall_col = rv$mapped$recall,
  #         intake_col = nutr
  #       )
  #     }, error = function(e) {
  #       showNotification(paste("Gamma method error:", e$message), type = "error"); NULL
  #     })
  #     
  #     rv$habitual_result <- list(
  #       method = "mixed",
  #       dist_summary = dist_summary,
  #       normal_res = normal_res,
  #       nrc_res = nrc_res,
  #       gamma_res = gamma_res
  #     )
  #   }
  # })
  observeEvent(input$run_habitual, {
    req(rv$mapped, rv$df_cleaned)
    nutr <- rv$mapped$nutrient
    df <- rv$df_cleaned
    
    # ---- Zero-count calculation ----
    zres <- tryCatch(zero_count(df[[nutr]]), error = function(e) NULL)
    per_zero <- if (!is.null(zres)) zres$Per_Zero else NA
    
    # ---- NEW: Apply tiny positive constant BEFORE any modeling ----
    # (no change in logic, just moved from later to here)
    if (!is.na(per_zero) && per_zero > 0 && per_zero <= 5) {
      tiny_val <- mean(df[[nutr]], na.rm = TRUE) / 10000
      df[[nutr]] <- df[[nutr]] + tiny_val
    }
    # ---------------------------------------------------------------
    
    # ---- Logic for model selection ----
    if (is.na(per_zero)) {
      showNotification("Zero count could not be calculated.", type = "error")
      return()
    }
    
    if (per_zero > 60) {
      showNotification(
        paste0("⚠️ Nutrient has ", round(per_zero, 2), "% zeros — Habitual Intake cannot be calculated."),
        type = "error"
      )
      rv$habitual_result <- NULL
      return()
    }
    
    else if (per_zero > 5 && per_zero <= 60) {
      showNotification(
        paste0("Nutrient has ", round(per_zero, 2), "% zeros — running Mixture distribution method."),
        type = "message"
      )
      
      res <- tryCatch({
        habitual_intake_two_part(
          data = df,
          id_col = rv$mapped$id,
          recall_col = rv$mapped$recall,
          nutrient_col = nutr
        )
      }, error = function(e) {
        showNotification(paste("Mixture distribution method error:", e$message), type = "error"); NULL
      })
      
      if (!is.null(res)) {
        rv$habitual_result <- list(method = "ISUF", result = res)
      }
    }
    
    else if (per_zero <= 5) {
      showNotification("Performing Distribution Fit, Normality Transform, NRC & Gamma methods.", type = "message")
      
      dist_summary <- tryCatch({
        dist.fit(data = df, var = nutr, roundoff = 3)
      }, error = function(e) {
        showNotification(paste("dist.fit error:", e$message), type = "error"); NULL
      })
      
      normal_res <- tryCatch({
        normality_transform(data = df, id = rv$mapped$id, recallNo = rv$mapped$recall, var = nutr)
      }, error = function(e) {
        showNotification(paste("normality_transform error:", e$message), type = "error"); NULL
      })
      
      nrc_res <- NULL
      if (!is.null(normal_res) && !is.null(normal_res$transformed_data)) {
        tryCatch({
          nrc_res <- calc_habitual_nrc(
            data = merge(df, normal_res$transformed_data,
                         by = c(rv$mapped$id, rv$mapped$recall), all.x = TRUE),
            id_col = rv$mapped$id,
            Recall = rv$mapped$recall,
            intake_col = "best_x"
          )
          Th <- nrc_res$Thabitual_data
          Th$Original <- normal_res$back_transform(Th$Thabitual)
          nrc_res$Thabitual_data <- Th
        }, error = function(e) {
          showNotification(paste("NRC error:", e$message), type = "error")
        })
      }
      
      # ---- REMOVED FROM HERE (now moved to top) ----
      # if(per_zero <= 5 && per_zero > 0){
      #   df2<- df
      #   df2[[nutr]]= df2[[nutr]]+ (mean(df2[[nutr]])/10000)
      #   df= df2
      # }
      # ------------------------------------------------
      
      gamma_res <- tryCatch({
        calc_habitual_gamma(
          data = df,
          id_col = rv$mapped$id,
          recall_col = rv$mapped$recall,
          intake_col = nutr
        )
      }, error = function(e) {
        showNotification(paste("Gamma method error:", e$message), type = "error"); NULL
      })
      
      rv$habitual_result <- list(
        method = "mixed",
        dist_summary = dist_summary,
        normal_res = normal_res,
        nrc_res = nrc_res,
        gamma_res = gamma_res
      )
    }
  })
  
  
  
  
   
  # Descriptive Summary of the Original Nutrient.
  output$habitual_descriptive_summary <- renderPrint({
    req(rv$df_cleaned, rv$mapped$nutrient,rv$habitual_result)
    if (!is.null(rv$habitual_result)){
      print(summary(rv$df_cleaned[[rv$mapped$nutrient]]))
    }
  })
  
  # Distribution fit summary
  output$dist_summary <- renderPrint({
    req(rv$habitual_result)
    if (rv$habitual_result$method == "ISUF") {
      cat("Mixture distribution method chosen — distribution summary not applicable.")
    } else if (!is.null(rv$habitual_result$dist_summary)) {
      print(rv$habitual_result$dist_summary)
    } else {
      cat("No valid distribution summary available.")
    }
  })
  
  # Distribution plot (robust lognormal-safe handling)
  output$dist_plot <- renderPlot({
    req(rv$habitual_result, rv$df_cleaned, rv$mapped)
    
    if (rv$habitual_result$method == "ISUF") {
      plot.new()
      text(0.5, 0.5, "No distribution plot for Mixture distribution method.")
      return()
    }
    
    tryCatch({
      nutr <- rv$mapped$nutrient
      df <- rv$df_cleaned
      
      if (is.null(df[[nutr]]) || !is.numeric(df[[nutr]])) {
        plot.new()
        text(0.5, 0.5, "Nutrient column missing or not numeric.")
        return()
      }
      
      # --- Robust log-normal handling ---
      data_vec <- df[[nutr]]
      positive_vals <- data_vec[data_vec > 0]
      
      # If insufficient positive data, fallback to normal-only fit
      if (length(positive_vals) < 10) {
        plot.new()
        text(0.5, 0.5, "⚠️ Insufficient positive values for log-normal fit.\nOnly normal distribution will be used.")
        return()
      }
      
      # Run dist.fit normally
      dist.fit(data = df, var = nutr, roundoff = 3)
      
    }, error = function(e) {
      plot.new()
      text(0.5, 0.5, paste("dist.fit error:", e$message))
    })
  })
  
  # Normality transformation summary
  output$normality_summary <- renderPrint({
    req(rv$habitual_result)
    if (!is.null(rv$habitual_result$normal_res)) {
      cat("Normality Transformation Summary (for NRC method):\n")
      print(data.frame(rv$habitual_result$normal_res$summary))
    } else {
      cat("No transformation applied (Mixture distribution method or error in transform).")
    }
  })
  
  # Normality transformation plot
  output$normality_plot <- renderPlot({
    req(rv$habitual_result)
    
    # Ensure the patchwork library is active
    require(patchwork)
    
    if (!is.null(rv$habitual_result$normal_res)) {
      normal_res <- rv$habitual_result$normal_res
      tryCatch({
        normal_res$plots$Combined_plot+plot_annotation(
           title = "Normality Transformation (Original vs Transformed)",
           subtitle = "Top: Histograms | Bottom: QQ Plots"
         )

      }, error = function(e) {
        plot.new()
        text(0.5, 0.5, paste("Transform plot error:", e$message))
      })
      
    } else {
      plot.new()
      text(0.5, 0.5, "No transformed data available.")
    }
  })
  
  
  # Habitual summary instead of full table
  output$habitual_summary <- renderPrint({
    req(rv$habitual_result)
    res <- rv$habitual_result
    
    cat("=== Habitual Intake Summary ===\n\n")
    
    if (res$method == "ISUF") {
      df <- res$result$DataFinal
      names(df)= c("ID","freNutrient","No_of_recalls","Prob.of.positive.Intake","Habitual.Intake.for.Positive.Intake","Total.Habitual.Intake")
      cat("Method: Mixture distribution method\n\n")
      print(summary(df))
      
    } else {
      if (!is.null(res$gamma_res)) {
        cat("Method: Gamma\n")
        print(summary(res$gamma_res$habitual_data$Ghabitual))
        cat("\n-----------------------------------\n")
      }
      if (!is.null(res$nrc_res)) {
        cat("Method: NRC (Back-transformed)\n")
        print(summary(res$nrc_res$Thabitual_data$Original))
      }
    }
  })
  
  # ---- Report / Download Section ----
  output$report_download_ui <- renderUI({
    req(rv$habitual_result)
    res <- rv$habitual_result
    
    ui_list <- list()
    
    # ISUF method
    if (res$method == "ISUF" && !is.null(res$result$DataFinal)) {
      ui_list <- append(ui_list, list(
        h4("Download Mixture Distribution Method Results"),
        # tags$p(
        #   style = "font-size: 14px; color: #555; margin-top: -5px;",
        #   "Reference: Joseph S, Ghosh S, Swaminathan S and Thomas T (2025) Estimation of habitual
        #   intake of infrequently consumed nutrients using the mixture distribution method.
        #   Front. Nutr. 12:1631495. doi: 10.3389/fnut.2025.1631495"
        # ),
        downloadButton("download_isuf", "Download Mixture distribution Method Habitual Data (.csv)")
      ))
    }
    
    # Gamma method
    if (!is.null(res$gamma_res) && !is.null(res$gamma_res$habitual_data)) {
      ui_list <- append(ui_list, list(
        h4("Download Gamma Method Results"),
        downloadButton("download_gamma", "Download Gamma Habitual Data (.csv)")
      ))
    }
    
    # NRC method
    if (!is.null(res$nrc_res) && !is.null(res$nrc_res$Thabitual_data)) {
      ui_list <- append(ui_list, list(
        h4("Download NRC Method Results"),
        downloadButton("download_nrc", "Download NRC Habitual Data (.csv)")
      ))
    }
    
    # If no results available
    if (length(ui_list) == 0) {
      ui_list <- list(helpText("No final habitual intake data available for download."))
    }
    
    do.call(tagList, ui_list)
  })
  
  
  
  
  # ---- Download Handlers ----
  # ISUF download
  output$download_isuf <- downloadHandler(
    filename = function() paste0("Habitual_Intake_MDM_", Sys.Date(), ".csv"),
    content = function(file) {
      write.csv(rv$habitual_result$result$DataFinal, file, row.names = FALSE)
    }
  )
  
  # NRC download
  output$download_nrc <- downloadHandler(
    filename = function() paste0("Habitual_Intake_NRC_", Sys.Date(), ".csv"),
    content = function(file) {
      write.csv(rv$habitual_result$nrc_res$Thabitual_data[!duplicated(rv$habitual_result$nrc_res$Thabitual_data[[rv$mapped$id]]),c(1,3,5)], file, row.names = FALSE)
    }
  )
  
  # Gamma download
  output$download_gamma <- downloadHandler(
    filename = function() paste0("Habitual_Intake_Gamma_", Sys.Date(), ".csv"),
    content = function(file) {
      write.csv(rv$habitual_result$gamma_res$summary_by_ID, file, row.names = FALSE)
    }
  )

  
  # ---- Optional: Small Preview Table ----
  output$report_preview <- renderTable({
    req(rv$habitual_result)
    res <- rv$habitual_result
    
    if (res$method == "ISUF" && !is.null(res$result$DataFinal)) {
      df <- res$result$DataFinal
      names(df) <- c("ID", "freNutrient", "No_of_recalls", 
                     "Prob.of.positive.Intake", 
                     "Habitual.Intake.for.Positive.Intake", 
                     "Total.Habitual.Intake")
      head(df[, c(1, 4, 5, 6)], 5)
      
    } else if (res$method == "mixed") {
      gamma_available <- !is.null(res$gamma_res) && !is.null(res$gamma_res$summary_by_ID)
      nrc_available   <- !is.null(res$nrc_res) && !is.null(res$nrc_res$Thabitual_data)
      
      id_col <- rv$mapped$id
      
      gamma_df <- if (gamma_available) {
        tmp <- res$gamma_res$summary_by_ID[, c(1, 3)]
        names(tmp) <- c(id_col, "Gamma_Habitual_Intake")
        tmp
      } else NULL
      
      nrc_df <- if (nrc_available) {
        tmp <- res$nrc_res$Thabitual_data[, c(1, 5)]
        names(tmp) <- c(id_col, "NRC_Habitual_Intake")
        tmp
      } else NULL
      
      if (gamma_available && nrc_available) {
        merged_df <- merge(gamma_df, nrc_df[!duplicated(nrc_df[[id_col]]),], by = rv$mapped$id, all.x = TRUE)
      } else if (gamma_available) {
        merged_df <- gamma_df
      } else if (nrc_available) {
        merged_df <- nrc_df
      } else {
        return(data.frame(Message = "No habitual intake results available."))
      }
      
      head(merged_df, 5)
    }
  })
  
  
} # end server

# Run the app
shinyApp(ui, server)
