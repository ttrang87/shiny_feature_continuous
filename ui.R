# Application layout: tabs and controls; no model fitting or data mutation.
# ========================================================================

ui <- fluidPage(
  useShinyjs(),
  tags$head(tags$script(src = "predictor-selection.js", defer = NA)),

  tags$head(tags$style(HTML("\
    .causal-graph-card {\
      margin-top: 14px;\
      padding: 14px;\
      border: 1px solid #dce4ef;\
      border-radius: 12px;\
      background: linear-gradient(180deg, #ffffff 0%, #f7f9fc 100%);\
      box-shadow: 0 8px 24px rgba(33, 71, 133, 0.08);\
      overflow: hidden;\
    }\
    .causal-graph-card .visNetwork {\
      border: 1px solid #e5eaf1;\
      border-radius: 8px;\
      background: #ffffff;\
    }\
    .graph-legend {\
      display: flex;\
      flex-wrap: wrap;\
      gap: 16px;\
      margin: 4px 0 10px;\
      color: #536174;\
      font-size: 13px;\
    }\
    .graph-legend-dot {\
      display: inline-block;\
      width: 11px;\
      height: 11px;\
      margin-right: 6px;\
      border-radius: 50%;\
      background: #72a7d7;\
    }\
    .graph-legend-dot.outcome {\
      border-radius: 2px;\
      background: #e6b42c;\
      transform: rotate(45deg);\
    }\
    .graph-legend-line {\
      display: inline-block;\
      width: 18px;\
      margin: 0 6px 3px 0;\
      border-top: 3px solid #d18d00;\
    }\
    .graph-toolbar {\
      display: flex;\
      align-items: center;\
      justify-content: space-between;\
      gap: 16px;\
      margin: 8px 0 4px;\
      padding: 10px 14px;\
      border-radius: 8px;\
      background: #f3f6fa;\
      color: #536174;\
    }\
  "))),

  titlePanel("Feature Selection Explorer"),

  tabsetPanel(
    id = "main_tabs",

    tabPanel("Upload & Select Outcome",
             sidebarLayout(
               sidebarPanel(
                 div(
                   style = "background-color: #214785; padding: 10px 12px; margin: -10px 0px 8px 0px;",
                   h4(
                     style = "margin: 0; font-weight: bold; color: white;",
                     "STEP 1: Upload Data"
                   )
                 ),
                 radioButtons(
                   "upload_mode",
                   "Mode:",
                   choices = c("Single File (Auto Split)" = "single",
                               "Separate Train & Test Files" = "dual"),
                   selected = "single"
                 ),

                 conditionalPanel(
                   condition = "input.upload_mode == 'single'",
                   fileInput("file", "Data File (.csv / .tsv)",
                             accept = c(".csv", ".tsv")),
                   actionButton("load_example", "Load Example", 
                                class = "btn btn-default", 
                                style = "width: 100%; margin-top: -20px; margin-bottom: 10px; background-color: #6c757d; color: white;"),

                   helpText("Data will be split using the ratio in Model Evaluation tab.")
                 ),

                 conditionalPanel(
                   condition = "input.upload_mode == 'dual'",
                   fileInput("file_train", "Upload Training Data (.csv / .tsv)",
                             accept = c(".csv", ".tsv")),
                   fileInput("file_test", "Upload Test Data (.csv / .tsv)",
                             accept = c(".csv", ".tsv")),
                   helpText("Files must share the same columns."),
                 ),

                 div(
                   style = "background-color: #214785; padding: 10px 12px; margin: -4px 0px 8px 0px;",
                   h4(
                     style = "margin: 0; font-weight: bold; color: white;",
                     "STEP 2: Select Outcome & Predictors"
                   )
                 ),
                 # Outcome: selectizeInput (choices populated server-side)
                 selectizeInput(
                   "target_col",
                   "Select Outcome Column",
                   choices = NULL,
                   options = list(
                     placeholder = 'Search or select an outcome column...',
                     maxOptions = 1000
                   )
                 ),

                 survival_outcome_controls(),

                 # Report the native change fired by updatePickerInput as well as picker clicks.
                 htmltools::tagQuery(pickerInput(
                   "predictors",
                   "Select Predictor Columns",
                   choices = NULL,
                   multiple = TRUE,
                   options = list(
                     `actions-box` = TRUE,
                     `live-search` = TRUE,
                     size = 8,
                     `selected-text-format` = "count > 3",
                     `count-selected-text` = "{0} selected",
                     `container` = 'body'
                   )
                 ))$find("select")$addAttrs(
                   onchange = paste0(
                     "Shiny.setInputValue(this.id, ",
                     "Array.from(this.selectedOptions, option => option.value));"
                   )
                 )$allTags(),

                 htmltools::tagQuery(textAreaInput(
                   "predictor_text",
                   "Paste Predictor Columns",
                   value = "",
                   rows = 4,
                   placeholder = "Paste column names separated by commas, semicolons, tabs, or new lines."
                 ))$find("textarea")$addAttrs(
                   spellcheck = "false"
                 )$allTags(),

                 uiOutput("predictor_text_validation"),

                 actionButton("open_column_mapper", "Map Column Values",
                              class = "btn btn-info",
                              style = "width: 100%; margin-top: 8px; margin-bottom: 10px; background-color:#e6b42c; border:none"),

                 br(),
                 div(
                   style = "background-color: #214785; padding: 10px 12px; margin: 4px 0px 14px 0px;",
                   h4(
                     style = "margin: 0; font-weight: bold; color: white;",
                     "STEP 3: Preprocessing Data"
                   )
                 ),
                 checkboxInput("already_preprocessed", "Already preprocessed — skip preprocessing", FALSE),
                 conditionalPanel(
                   condition = "!input.already_preprocessed",
                 wellPanel(
                   style = "background-color: #f9f9f9; border: 1px solid #ddd;",

                   sliderInput(
                     "na_threshold",
                     "NA Dropping Threshold:",
                     min = 0,
                     max = 1,
                     value = 0.25,
                     step = 0.05
                   ),
                   helpText("Columns with NA proportion above this threshold will be dropped."),

                   selectInput(
                     "impute_method",
                     "Imputation Method:",
                     choices = c(
                       "MICE - Predictive Mean Matching (pmm)" = "pmm",
                       "MICE - Regression Trees (cart)" = "cart",
                       "MICE - Random Forest (rf)" = "rf",
                       "MICE - Weighted PMM (midastouch)" = "midastouch",
                       "MICE - Random Sample" = "sample"
                     ),
                     selected = "cart"
                   ),

                   helpText(
                     icon("info-circle"),
                     "MICE fits on training predictors and applies to both sets."
                   )
                 ),

                 actionButton(
                   "apply_predictors",
                   "Pre-process Data",
                   class = "btn btn-secondary",
                   style = "width: 100%; background-color:#e6b42c; color: white;"
                 )
                 ),
                 conditionalPanel(
                   condition = "input.upload_mode == 'single'",
                   shinyjs::disabled(downloadButton(
                     "download_preprocessed_data", "Download Processed CSV",
                     style = "width: 100%; margin-top: 10px;"
                   ))
                 ),
                 conditionalPanel("!input.already_preprocessed",
                                  helpText("Available after Pre-process Data finishes.")),
                 conditionalPanel("input.already_preprocessed",
                                  helpText("Select your outcome and predictors, then click Run Algorithms. Uploaded values are used as provided.")),
                 br(), br(),

                 # Feature Selection Parameters Section
                 div(
                   style = "background-color: #214785; padding: 10px 12px; margin: -10px 0px 14px 0px;",
                   h4(
                     style = "margin: 0; font-weight: bold; color: white;",
                     "STEP 4: Algorithm Parameters"
                   )
                 ),

                 wellPanel(
                   style = "background-color: #f0f8ff; border: 1px solid #0066cc;",

                   h6(strong("RFCI")),
                   numericInput("causal_alpha", "Independence-test significance level:",
                                value = 0.05, min = 0.001, max = 0.5, step = 0.01),
                helpText("GES uses SEM-BIC. GFCI uses the built-in Tetrad hybrid search with SEM-BIC and Fisher Z."),
                   dag_gnn_parameters(),

                 ),

                 br(),
                 actionButton("run", "Run Algorithms", 
                              class = "btn btn-primary",
                              style = "width: 100%;")
               ),
               mainPanel(
                 uiOutput("data_summary_boxes"),
                 br(),

                 h4("Data Preview"),
                 conditionalPanel(
                   condition = "input.upload_mode == 'dual'",
                   div(style = "display: flex; flex-wrap: wrap; gap: 8px; margin-bottom: 8px;",
                       shinyjs::disabled(downloadButton("download_preprocessed_train", "Download Processed Train CSV")),
                       shinyjs::disabled(downloadButton("download_preprocessed_test", "Download Processed Test CSV")))
                 ),
                 conditionalPanel(
                   condition = "output.show_python_downloads === 'yes'",
                   div(style = "display: flex; flex-wrap: wrap; gap: 8px; margin-bottom: 8px;",
                       conditionalPanel("input.upload_mode == 'single'",
                                        shinyjs::disabled(downloadButton("download_preview_processed", "Download Processed CSV"))),
                       shinyjs::disabled(downloadButton("download_model_train", "Download Training CSV (Python)")),
                       shinyjs::disabled(downloadButton("download_model_test", "Download Test CSV (Python)")))
                 ),
                 textOutput("processed_split_download_note"),
                 conditionalPanel(
                   condition = "input.upload_mode == 'dual'",
                   tabsetPanel(
                     id = "data_preview_tabs",
                     tabPanel("Processed Training Data", 
                              br(), 
                              actionButton("recover_data_dual", "↻ Recover", 
                                           class = "btn btn-warning", 
                                           style = "margin-bottom: 4px; background-color: #6c757d; border:none"),
                              withSpinner(DTOutput("train_preview"), type = 6)),
                     tabPanel("Uploaded Training Data", 
                              br(), 
                              withSpinner(DTOutput("uploaded_train_preview"), type = 6)),
                     tabPanel("Test Data", 
                              br(), 
                              withSpinner(DTOutput("test_preview"), type = 6))
                   )
                 ),

                 conditionalPanel(
                   condition = "input.upload_mode == 'single'",
                   tabsetPanel(
                     id = "single_data_tabs",
                     tabPanel("Processed Data", 
                              br(), 
                              actionButton("recover_data", "↻ Recover", 
                                           class = "btn btn-warning", 
                                           style = "margin-bottom: 10px; background-color: #6c757d; border:none"),
                              withSpinner(DTOutput("data_preview"), type = 6)),
                     tabPanel("Uploaded Data", 
                              br(), 
                              withSpinner(DTOutput("uploaded_data_preview"), type = 6))
                   )
                 ),
                 br(),
                 uiOutput("nav_buttons")
               )
             )
    ),

    tabPanel("RFCI",
             h3("RFCI causal graph"),
             helpText("Full graph arranged in layers outward from the outcome."),
             div(class = "graph-toolbar",
                 span("Drag any node to reposition it; it will stay where you place it. Drag empty space to pan.")),
             div(class = "graph-legend",
                 span(span(class = "graph-legend-dot outcome"), "Outcome"),
                 span(span(class = "graph-legend-dot"), "Predictor"),
                 span(span(class = "graph-legend-line"), "Direct outcome connection")),
             div(class = "causal-graph-card",
                 visNetwork::visNetworkOutput("rfci_graph", height = "820px")),
             br(), uiOutput("nav_buttons")
    ),


    tabPanel("GES",
             h3("GES causal graph"),
             helpText("Full graph arranged in layers outward from the outcome."),
             div(class = "graph-toolbar",
                 span("Drag any node to reposition it; it will stay where you place it. Drag empty space to pan.")),
             div(class = "graph-legend",
                 span(span(class = "graph-legend-dot outcome"), "Outcome"),
                 span(span(class = "graph-legend-dot"), "Predictor"),
                 span(span(class = "graph-legend-line"), "Direct outcome connection")),
             div(class = "causal-graph-card",
                 visNetwork::visNetworkOutput("ges_graph", height = "820px")),
             br(), uiOutput("nav_buttons")
    ),


    tabPanel("GFCI",
             h3("GFCI causal graph"),
             helpText("Full graph arranged in layers outward from the outcome."),
             div(class = "graph-toolbar",
                 span("Drag any node to reposition it; it will stay where you place it. Drag empty space to pan.")),
             div(class = "graph-legend",
                 span(span(class = "graph-legend-dot outcome"), "Outcome"),
                 span(span(class = "graph-legend-dot"), "Predictor"),
                 span(span(class = "graph-legend-line"), "Direct outcome connection")),
             div(class = "causal-graph-card",
                 visNetwork::visNetworkOutput("gfci_graph", height = "820px")),
             br(), uiOutput("nav_buttons")
    ),


    dag_gnn_tab(),

    tabPanel("Final Selection",
             h3("Features directly connected to the outcome"),
             helpText("'Yes' means the method found a direct connection to the outcome. A dash means the DAG-GNN result is unavailable."),
             downloadButton("download_final_table", "Download Final Table",
                            style = "margin-bottom: 10px;"),
             DTOutput("final_table"),
             br(),
             uiOutput("nav_buttons")
    ),

    model_evaluation_tab()

  )

)

# Register handlers in the calling Shiny session; never share user state globally.
register_ui <- function(envir) {
  evalq({
    # Tutorial content and help observers.
    # ========================================================================

    # Tutorial System
    tutorial_played <- reactiveVal(0)

    output$tutorial_help_text <- renderUI({
      if (tutorial_played() == 0) {
        h3(HTML("<b>← Click on a topic to the left to view a tutorial video</b>"), 
           style="text-align:center; color: #666; padding: 100px 20px;")
      } else {
        NULL
      }
    })

    # Tutorial button observers
    observeEvent(input$tutorial_upload, {
      tutorial_played(1)
      output$tutorial_video <- renderUI({
        HTML('<iframe width="100%" height="400px" src="//www.youtube.com/embed/tCDiMafvAYg?rel=0&autoplay=1&mute=1" frameborder="0" allowfullscreen></iframe>')
      })
      output$tutorial_info_text <- renderUI({
        div(
          p(strong("Mode Selection:")),
          p("• Single File Mode: Upload one file, split ratio adjustable in Model Evaluation tab (default 0.8 = 80% training, 20% testing, randomly selected)"),
          p("• Dual File Mode: Upload separate training and testing files, uses all data from each file"),
          br(),
          p(strong("Example Data:")),
          p("Gene expression features predicting gender of cancer cell lines from Cancer Cell Line Encyclopedia (CCLE) [PMID: 31068700]"),
          br(),
          p(strong("Supported Formats:")),
          p("CSV, TSV files")
        )
      })
    })

    observeEvent(input$tutorial_select, {
      tutorial_played(1)
      output$tutorial_video <- renderUI({
        HTML('<iframe width="100%" height="400px" src="//www.youtube.com/embed/a5rtQ5Yrd10?rel=0&autoplay=1&mute=1" frameborder="0" allowfullscreen></iframe>')
      })
      output$tutorial_info_text <- renderUI({
        div(
          p(strong("Outcome Column:")),
          p("Select the numeric outcome you want to predict, such as age."),
          br(),
          p(strong("Predictor Columns:")),
          p("Select multiple features to use for prediction"),
          br(),
          p(strong("Note:")),
          p("Use 'Map Column Values' when a column needs recoding.")
        )
      })
    })

    observeEvent(input$tutorial_map, {
      tutorial_played(1)
      output$tutorial_video <- renderUI({
        HTML('<iframe width="100%" height="400px" src="//www.youtube.com/embed/en17Loq4N3w?rel=0&autoplay=1&mute=1" frameborder="0" allowfullscreen></iframe>')
      })
      output$tutorial_info_text <- renderUI({
        div(
          p(strong("Mapping Methods:")),
          p(strong("1. Value-to-Value Mapping")),
          p("Map specific categorical values to 0 or 1"),
          p(strong("2. Threshold (Greater Than)")),
          p("Values > threshold → 1, others → 0"),
          p(strong("3. Threshold (Less Than)")),
          p("Values < threshold → 1, others → 0"),
          p(strong("4. Threshold (Greater or Equal)")),
          p("Values ≥ threshold → 1, others → 0"),
          p(strong("5. Threshold (Less or Equal)")),
          p("Values ≤ threshold → 1, others → 0"),
          p(strong("6. Range Mapping")),
          p("Map continuous ranges to binary values"),
          br(),
          p(strong("Use Cases:")),
          p("• Convert a non-binary outcome to 0/1"),
          p("• Convert categorical/factor variables to numerical")
        )
      })
    })

    observeEvent(input$tutorial_preprocess, {
      tutorial_played(1)
      output$tutorial_video <- renderUI({
        HTML('<iframe width="100%" height="400px" src="//www.youtube.com/embed/tAULlwPzJys?rel=0&autoplay=1&mute=1" frameborder="0" allowfullscreen></iframe>')
      })
      output$tutorial_info_text <- renderUI({
        div(
          p(strong("NA Dropping Threshold:")),
          p("Features with NA proportion ≥ threshold will be dropped (default 0.25 = 25%)"),
          br(),
          p(strong("Imputation Methods:")),
          p(strong("MICE Package:")),
          p("• pmm (Predictive Mean Matching)"),
          p("• cart (Regression Trees) - default"),
          p("• rf (Random Forest)"),
          p("• midastouch (Weighted PMM)"),
          p("• sample (Random Sample)"),
          br(),
          p(strong("Process:")),
          p("1. Drop high-NA columns"),
          p("2. Impute remaining missing values"),
          p("3. Click 'Pre-process Data' to apply")
        )
      })
    })

    observeEvent(input$tutorial_params, {
      tutorial_played(1)
      output$tutorial_video <- renderUI({
        HTML('<iframe width="100%" height="400px" src="//www.youtube.com/embed/PxcRFqNNntE?rel=0&autoplay=1&mute=1" frameborder="0" allowfullscreen></iframe>')
      })
      output$tutorial_info_text <- renderUI({
        div(
          p(strong("RFCI and GFCI:")),
          p("Set the independence-test significance level (default 0.05)."),
          p(strong("GES:")),
          p("Uses the SEM-BIC graph score."),
          p("All three methods use numeric training data. The final tab lists nodes directly connected to the outcome.")
        )
      })
    })

    observeEvent(input$tutorial_results, {
      tutorial_played(1)
      output$tutorial_video <- renderUI({
        HTML('<iframe width="100%" height="400px" src="//www.youtube.com/embed/c6d1THCVg3w?rel=0&autoplay=1&mute=1" frameborder="0" allowfullscreen></iframe>')
      })
      output$tutorial_info_text <- renderUI({
        div(
          p(strong("RFCI, GES, and GFCI:")),
                  p("Each tab shows the full graph in a spacious top-to-bottom hierarchy."),
          p("Final Selection lists predictors directly connected to the outcome in each graph."),
          p("These connections are candidates for prediction, not proof of a causal effect.")
        )
      })
    })


    observeEvent(input$tutorial_roc_shap, {
      tutorial_played(1)
      output$tutorial_video <- renderUI({ NULL })
      output$tutorial_info_text <- renderUI({
        div(p(strong("Model Evaluation")), p("Survival RF and Xsurv use original follow-up and death status. Test C-index measures risk ranking; risk-group curves show observed test survival."))
      })
    })

    observeEvent(input$tutorial_custom, {
      tutorial_played(1)
      output$tutorial_video <- renderUI({ NULL })
      output$tutorial_info_text <- renderUI({
        div(p(strong("Model Evaluation")), p("Train survival RF or Xsurv-XGBoost using the available feature sets. Calculate Levine and BioAge mortality comparators from original clinical inputs on the same split. All use test C-index and observed test survival curves."))
      })
    })

    observeEvent(input$tutorial_model_params, {
      tutorial_played(1)
      output$tutorial_video <- renderUI({ NULL })
      output$tutorial_info_text <- renderUI({
        div(p(strong("Model Evaluation")), p("RF defaults to 100 trees. Xsurv uses five-fold training CV to select up to 100 boosting rounds, then fits all training rows; learning rate defaults to 0.05. Separate files keep their supplied training/test split."))
      })
    })

    # Previous/next tab actions.
    # ========================================================================

    # --- Navigation buttons ---
    tabs <- c("Upload & Select Outcome", "RFCI", "GES", "GFCI", "DAG-GNN", "Final Selection", "Model Evaluation")


    observeEvent(input$prevTab, {
      current <- match(input$main_tabs, tabs)
      if(current > 1) updateTabsetPanel(session, "main_tabs", selected = tabs[current - 1])
    })

    observeEvent(input$nextTab, {
      current <- match(input$main_tabs, tabs)
      if(current < length(tabs)) updateTabsetPanel(session, "main_tabs", selected = tabs[current + 1])
    })
  }, envir = envir)
}
