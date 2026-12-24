# DATA PREPARATION: column mapping, preprocessing, uploads and previews.

# column_mapper_module.R
# Reusable namespaced modal UI for mapping column values.

# UI Module
columnMapperUI <- function(id) {
  ns <- NS(id)
  tagList()  # No UI needed in main page, modal will be created dynamically
}

# Server Module
columnMapperServer <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Store current column being mapped
    current_column <- reactiveVal(NULL)
    column_unique_values <- reactiveVal(NULL)
    column_mappings <- reactiveVal(list())  # Store all mappings
    
    # Function to show mapping modal
    showMappingModal <- function(col_name) {
      req(data(), col_name)
      
      df <- data()
      
      # Check if column exists
      if (!col_name %in% names(df)) {
        shinyalert("Error", paste("Column", col_name, "not found"), type = "error")
        return()
      }
      
      col_data <- df[[col_name]]
      unique_vals <- sort(unique(na.omit(col_data)))
      is_numeric_col <- is.numeric(col_data)
      
      current_column(col_name)
      column_unique_values(unique_vals)
      
      # Determine available methods based on column type
      if (is_numeric_col) {
        method_choices <- c(
          "Value-to-Value Mapping" = "value_map",
          "Threshold (Greater Than)" = "threshold_gt",
          "Threshold (Less Than)" = "threshold_lt",
          "Threshold (Greater or Equal)" = "threshold_gte",
          "Threshold (Less or Equal)" = "threshold_lte",
          "Range Mapping" = "range"
        )
      } else {
        # For categorical, only show value mapping
        method_choices <- c("Value-to-Value Mapping" = "value_map")
      }
      
      # STEP 1: Method selection modal
      showModal(modalDialog(
        title = paste("Map Values for:", col_name),
        size = "m",
        
        div(
          style = "background-color: #f0f8ff; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
          strong(paste("Column Type:", if(is_numeric_col) "Numeric" else "Categorical")),
          br(),
          strong(paste("Found", length(unique_vals), "unique values")),
          br(),
          helpText("Choose how to map this column's values:")
        ),
        
        # Mapping method selection
        radioButtons(
          ns("mapping_method"),
          "Mapping Method:",
          choices = method_choices,
          selected = "value_map"
        ),
        
        footer = tagList(
          actionButton(ns("next_to_inputs"), "Next", class = "btn btn-primary"),
          modalButton("Cancel")
        )
      ))
    }
    
    # Step 2: Show input fields after clicking Next
    observeEvent(input$next_to_inputs, {
      req(current_column(), input$mapping_method, column_unique_values())
      
      col_name <- current_column()
      method <- input$mapping_method
      unique_vals <- column_unique_values()
      
      # Determine if numeric for median calculation
      df <- data()
      is_numeric_col <- is.numeric(df[[col_name]])
      
      # Build the appropriate UI based on method
      if (method == "value_map") {
        # Value-to-value mapping inputs
        input_ui <- div(
          h5("Map Each Value:"),
          helpText("Specify what number each unique value should become:"),
          div(
            style = "max-height: 400px; overflow-y: auto;",
            lapply(seq_along(unique_vals), function(i) {
              val <- unique_vals[i]
              div(
                style = "margin: 10px 0; padding: 10px; border: 1px solid #ddd; border-radius: 5px; background-color: #fafafa;",
                fluidRow(
                  column(5, 
                         strong(style = "font-size: 16px;", as.character(val)),
                         style = "padding-top: 7px;"
                  ),
                  column(1,
                         div(style = "text-align: center; padding-top: 7px; font-size: 18px;", "→")
                  ),
                  column(6,
                         numericInput(
                           ns(paste0("map_", i)),
                           NULL,
                           value = i - 1,
                           step = 1,
                           width = "100%"
                         )
                  )
                )
              )
            })
          )
        )
        
      } else if (method == "threshold_gt") {
        input_ui <- div(
          numericInput(
            ns("threshold_value"),
            "Threshold Value:",
            value = if(is_numeric_col) median(unique_vals, na.rm = TRUE) else 0,
            step = if(is_numeric_col && all(unique_vals == floor(unique_vals))) 1 else 0.1
          ),
          fluidRow(
            column(6,
                   div(
                     style = "padding: 10px; background-color: #e8f5e9; border-radius: 5px;",
                     strong("Values > threshold"),
                     numericInput(ns("map_above"), "Map to:", value = 1, width = "100%")
                   )
            ),
            column(6,
                   div(
                     style = "padding: 10px; background-color: #fff3e0; border-radius: 5px;",
                     strong("Values ≤ threshold"),
                     numericInput(ns("map_below"), "Map to:", value = 0, width = "100%")
                   )
            )
          )
        )
        
      } else if (method == "threshold_lt") {
        input_ui <- div(
          numericInput(
            ns("threshold_value"),
            "Threshold Value:",
            value = if(is_numeric_col) median(unique_vals, na.rm = TRUE) else 0,
            step = if(is_numeric_col && all(unique_vals == floor(unique_vals))) 1 else 0.1
          ),
          fluidRow(
            column(6,
                   div(
                     style = "padding: 10px; background-color: #e8f5e9; border-radius: 5px;",
                     strong("Values < threshold"),
                     numericInput(ns("map_above"), "Map to:", value = 1, width = "100%")
                   )
            ),
            column(6,
                   div(
                     style = "padding: 10px; background-color: #fff3e0; border-radius: 5px;",
                     strong("Values ≥ threshold"),
                     numericInput(ns("map_below"), "Map to:", value = 0, width = "100%")
                   )
            )
          )
        )
        
      } else if (method == "threshold_gte") {
        input_ui <- div(
          numericInput(
            ns("threshold_value"),
            "Threshold Value:",
            value = if(is_numeric_col) median(unique_vals, na.rm = TRUE) else 0,
            step = if(is_numeric_col && all(unique_vals == floor(unique_vals))) 1 else 0.1
          ),
          fluidRow(
            column(6,
                   div(
                     style = "padding: 10px; background-color: #e8f5e9; border-radius: 5px;",
                     strong("Values ≥ threshold"),
                     numericInput(ns("map_above"), "Map to:", value = 1, width = "100%")
                   )
            ),
            column(6,
                   div(
                     style = "padding: 10px; background-color: #fff3e0; border-radius: 5px;",
                     strong("Values < threshold"),
                     numericInput(ns("map_below"), "Map to:", value = 0, width = "100%")
                   )
            )
          )
        )
        
      } else if (method == "threshold_lte") {
        input_ui <- div(
          numericInput(
            ns("threshold_value"),
            "Threshold Value:",
            value = if(is_numeric_col) median(unique_vals, na.rm = TRUE) else 0,
            step = if(is_numeric_col && all(unique_vals == floor(unique_vals))) 1 else 0.1
          ),
          fluidRow(
            column(6,
                   div(
                     style = "padding: 10px; background-color: #e8f5e9; border-radius: 5px;",
                     strong("Values ≤ threshold"),
                     numericInput(ns("map_above"), "Map to:", value = 1, width = "100%")
                   )
            ),
            column(6,
                   div(
                     style = "padding: 10px; background-color: #fff3e0; border-radius: 5px;",
                     strong("Values > threshold"),
                     numericInput(ns("map_below"), "Map to:", value = 0, width = "100%")
                   )
            )
          )
        )
        
      } else if (method == "range") {
        input_ui <- div(
          h5("Define Range:"),
          fluidRow(
            column(6,
                   numericInput(ns("range_low"), "Lower Bound:", 
                                value = if(is_numeric_col) min(unique_vals, na.rm = TRUE) else 0)
            ),
            column(6,
                   numericInput(ns("range_high"), "Upper Bound:", 
                                value = if(is_numeric_col) max(unique_vals, na.rm = TRUE) else 1)
            )
          ),
          br(),
          fluidRow(
            column(6,
                   div(
                     style = "padding: 10px; background-color: #e8f5e9; border-radius: 5px;",
                     strong("Values in range [low, high]"),
                     numericInput(ns("map_in_range"), "Map to:", value = 1, width = "100%")
                   )
            ),
            column(6,
                   div(
                     style = "padding: 10px; background-color: #fff3e0; border-radius: 5px;",
                     strong("Values outside range"),
                     numericInput(ns("map_out_range"), "Map to:", value = 0, width = "100%")
                   )
            )
          )
        )
      }
      
      # Show new modal with inputs
      showModal(modalDialog(
        title = paste("Configure Mapping -", col_name),
        size = "l",
        
        div(
          style = "background-color: #e3f2fd; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
          strong(paste("Method:", switch(method,
                                         "value_map" = "Value-to-Value Mapping",
                                         "threshold_gt" = "Threshold (Greater Than)",
                                         "threshold_lt" = "Threshold (Less Than)",
                                         "threshold_gte" = "Threshold (Greater or Equal)",
                                         "threshold_lte" = "Threshold (Less or Equal)",
                                         "range" = "Range Mapping")))
        ),
        
        input_ui,
        
        footer = tagList(
          actionButton(ns("back_to_method"), "Back", class = "btn btn-default"),
          actionButton(ns("apply_mapping"), "Apply Mapping", class = "btn btn-success"),
          modalButton("Cancel")
        )
      ))
    })
    
    # Back button: return to method selection
    observeEvent(input$back_to_method, {
      showMappingModal(current_column())
    })
    
  
    
    observeEvent(input$apply_mapping, {
      req(current_column(), data())
      
      df <- data()
      col_name <- current_column()
      
      # Apply the mapping based on method
      mapped_df <- apply_column_mapping(
        df,
        col_name,
        input$mapping_method,
        column_unique_values(),
        input,
        ns
      )
      
      # Update ONLY the specific column, not entire dataframe
      df[[col_name]] <- mapped_df[[col_name]]
      
      # Store the mapping info
      mappings <- column_mappings()
      mappings[[col_name]] <- list(
        method = input$mapping_method,
        details = get_mapping_details(input$mapping_method, column_unique_values(), input, ns)
      )
      column_mappings(mappings)
      
      # Update the data
      data(df)
      
      removeModal()
      shinyalert("Success!", 
                 paste("Column", col_name, "has been mapped successfully."), 
                 type = "success", timer = 2000)
    })
    
    # Return functions and reactive values
    list(
      showModal = showMappingModal,
      mappings = column_mappings,
      data = data
    )
  })
}

# Helper function to create mapping preview
create_mapping_preview <- function(col_data, method, unique_vals, input, ns) {
  if (method == "value_map") {
    # Value-to-value mapping
    mapping <- sapply(seq_along(unique_vals), function(i) {
      val <- input[[paste0("map_", i)]]
      if (is.null(val)) return(i - 1)
      return(val)
    })
    
    data.frame(
      Original = as.character(unique_vals),
      Mapped = mapping,
      Count = sapply(unique_vals, function(v) sum(col_data == v, na.rm = TRUE)),
      stringsAsFactors = FALSE
    )
    
  } else if (method %in% c("threshold_gt", "threshold_lt", "threshold_gte", "threshold_lte")) {
    # Threshold mapping
    threshold <- input$threshold_value
    map_above <- input$map_above
    map_below <- input$map_below
    
    if (is.null(threshold)) threshold <- median(unique_vals, na.rm = TRUE)
    if (is.null(map_above)) map_above <- 1
    if (is.null(map_below)) map_below <- 0
    
    conditions <- switch(method,
                         "threshold_gt" = col_data > threshold,
                         "threshold_lt" = col_data < threshold,
                         "threshold_gte" = col_data >= threshold,
                         "threshold_lte" = col_data <= threshold)
    
    data.frame(
      Condition = c(
        paste(switch(method,
                     "threshold_gt" = ">",
                     "threshold_lt" = "<",
                     "threshold_gte" = "≥",
                     "threshold_lte" = "≤"), threshold),
        "Other"
      ),
      Mapped = c(map_above, map_below),
      Count = c(sum(conditions, na.rm = TRUE), sum(!conditions, na.rm = TRUE)),
      stringsAsFactors = FALSE
    )
    
  } else if (method == "range") {
    # Range mapping
    low <- input$range_low
    high <- input$range_high
    
    if (is.null(low)) low <- min(unique_vals, na.rm = TRUE)
    if (is.null(high)) high <- max(unique_vals, na.rm = TRUE)
    
    in_range <- col_data >= low & col_data <= high
    
    data.frame(
      Condition = c(paste0("[", low, ", ", high, "]"), "Outside range"),
      Mapped = c(input$map_in_range %||% 1, input$map_out_range %||% 0),
      Count = c(sum(in_range, na.rm = TRUE), sum(!in_range, na.rm = TRUE)),
      stringsAsFactors = FALSE
    )
  }
}

# Helper function to apply mapping
apply_column_mapping <- function(df, col_name, method, unique_vals, input, ns) {
  col_data <- df[[col_name]]
  
  if (method == "value_map") {
    # Create mapping vector
    mapping <- setNames(
      sapply(seq_along(unique_vals), function(i) {
        val <- input[[paste0("map_", i)]]
        if (is.null(val)) return(i - 1)
        return(val)
      }),
      as.character(unique_vals)
    )
    
    # Apply mapping
    df[[col_name]] <- as.numeric(unname(mapping[as.character(col_data)]))
    
  } else if (method == "threshold_gt") {
    df[[col_name]] <- ifelse(col_data > input$threshold_value, 
                             input$map_above, input$map_below)
    
  } else if (method == "threshold_lt") {
    df[[col_name]] <- ifelse(col_data < input$threshold_value, 
                             input$map_above, input$map_below)
    
  } else if (method == "threshold_gte") {
    df[[col_name]] <- ifelse(col_data >= input$threshold_value, 
                             input$map_above, input$map_below)
    
  } else if (method == "threshold_lte") {
    df[[col_name]] <- ifelse(col_data <= input$threshold_value, 
                             input$map_above, input$map_below)
    
  } else if (method == "range") {
    in_range <- col_data >= input$range_low & col_data <= input$range_high
    df[[col_name]] <- ifelse(in_range, input$map_in_range, input$map_out_range)
  }
  
  cat("\n=== DEBUG: After mapping column:", col_name, "===\n")
  cat("Class:", class(df[[col_name]]), "\n")
  cat("Type:", typeof(df[[col_name]]), "\n")
  cat("Is numeric:", is.numeric(df[[col_name]]), "\n")
  cat("First 10 values:", head(df[[col_name]], 10), "\n")
  cat("Unique values:", unique(df[[col_name]]), "\n")
  
  return(df)
}

# Helper function to get mapping details for storage
get_mapping_details <- function(method, unique_vals, input, ns) {
  if (method == "value_map") {
    mapping <- setNames(
      sapply(seq_along(unique_vals), function(i) {
        val <- input[[paste0("map_", i)]]
        if (is.null(val)) return(i - 1)
        return(val)
      }),
      as.character(unique_vals)
    )
    return(list(type = "value_map", mapping = mapping))
    
  } else if (method %in% c("threshold_gt", "threshold_lt", "threshold_gte", "threshold_lte")) {
    return(list(
      type = method,
      threshold = input$threshold_value,
      map_above = input$map_above,
      map_below = input$map_below
    ))
    
  } else if (method == "range") {
    return(list(
      type = "range",
      low = input$range_low,
      high = input$range_high,
      map_in = input$map_in_range,
      map_out = input$map_out_range
    ))
  }
}

# Helper for NULL coalescing
`%||%` <- function(a, b) if (is.null(a)) b else a


mice_methods <- c("pmm", "cart", "rf", "midastouch", "sample")
imputation_outcomes <- c("martingale_residual", "time", "status", "permth_int", "permth_exm",
                         "mortstat", "followup_months", "death_event", "death_within_10_years")
imputation_outcome_columns <- function(data) {
  names(data)[tolower(names(data)) %in% imputation_outcomes]
}

process_dataset <- function(df, predictors, target_col, na_threshold = 0.7,
                            impute_method = "cart", test_df, excluded = character()) {
  if (!impute_method %in% mice_methods) stop("Choose a MICE imputation method.")
  excluded <- c(target_col, excluded, evaluation_metadata(df), evaluation_metadata(test_df),
                imputation_outcome_columns(df), imputation_outcome_columns(test_df))
  candidates <- setdiff(intersect(predictors, intersect(names(df), names(test_df))), excluded)
  predictors <- candidates[vapply(candidates, function(name) {
    x <- df[[name]]
    (is.numeric(x) || is.logical(x) || is.character(x) || is.factor(x)) &&
      mean(is.na(x)) <= na_threshold && length(unique(x[!is.na(x)])) > 1L
  }, logical(1))]
  if (!length(predictors)) stop("No usable training predictors remain after preprocessing.")

  train_x <- df[, predictors, drop = FALSE]
  test_x <- test_df[, predictors, drop = FALSE]
  for (name in predictors) {
    x <- train_x[[name]]
    if (is.numeric(x) || is.logical(x)) {
      y <- test_x[[name]]
      if (!is.numeric(y) && !is.logical(y)) stop("Test predictor must be numeric: ", name)
      if (is.logical(x)) train_x[[name]] <- as.integer(x)
      if (is.logical(y)) test_x[[name]] <- as.integer(y)
    } else {
      train_x[[name]] <- factor(x)
      test_x[[name]] <- factor(test_x[[name]], levels = levels(train_x[[name]]))
      if (any(is.na(test_x[[name]]) & !is.na(test_df[[name]]))) {
        stop("Test predictor has categories absent from training: ", name)
      }
    }
  }

  x <- rbind(train_x, test_x)
  held_out <- seq_len(nrow(x)) > nrow(train_x)
  missing <- is.na(x)
  if (any(missing)) {
    if (length(missing) > 2e6) {
      stop("This dataset is too large for interactive MICE. Select fewer predictors or upload complete data.")
    }
    if (ncol(x) == 1L) {
      # With no auxiliary predictors, sample from observed training values.
      x[missing[, 1], 1] <- mice::mice.impute.sample(x[[1]], !held_out & !missing[, 1],
                                                     wy = missing[, 1])
    } else {
      initial <- x
      for (name in predictors) {
        donor <- train_x[[name]][which(!is.na(train_x[[name]]))[1L]]
        initial[[name]][is.na(initial[[name]])] <- donor
      }
      # Exclude held-out rows from model fitting and initialize from training donors.
      rf_backend <- if (identical(impute_method, "rf") &&
                        !requireNamespace("ranger", quietly = TRUE)) "randomForest" else "ranger"
      fit <- mice::mice(x, method = impute_method, ignore = held_out, data.init = initial,
                        m = 1, printFlag = FALSE, remove.constant = FALSE,
                        remove.collinear = FALSE, rfPackage = rf_backend)
      x <- mice::complete(fit)
    }
  }

  train_rows <- which(stats::complete.cases(x[!held_out, , drop = FALSE]) &
                      is.finite(df[[target_col]]))
  test_rows <- which(stats::complete.cases(x[held_out, , drop = FALSE]) &
                     is.finite(test_df[[target_col]]))
  for (name in predictors) {
    values <- x[[name]]
    if (is.numeric(values)) {
      train_rows <- train_rows[is.finite(values[train_rows])]
      test_rows <- test_rows[is.finite(values[nrow(df) + test_rows])]
    }
  }
  if (!length(train_rows) || !length(test_rows)) stop("No complete rows remain in training or test.")
  df[, predictors] <- x[!held_out, , drop = FALSE]
  test_df[, predictors] <- x[held_out, , drop = FALSE]
  list(df = df[train_rows, , drop = FALSE], test = test_df[test_rows, , drop = FALSE],
       train_rows = train_rows, test_rows = test_rows, keep_cols = predictors,
       removed_rows = nrow(x) - length(train_rows) - length(test_rows))
}

# Register handlers in the calling Shiny session; never share user state globally.
register_processed_upload <- function(envir) {
  evalq({
    processed_upload_active <- reactiveVal(FALSE)
    last_preprocess <- reactiveVal(NULL)

    # Trust saved processed uploads. Publish selections without calling
    # process_dataset(), filtering rows/columns, imputing, or scanning values.
    observeEvent(list(input$already_preprocessed, input$target_col, input$predictors,
                      data_loading(), processed_data(), processed_train(),
                      processed_test(), upload_mode()), {
      if (!isTRUE(input$already_preprocessed)) {
        if (isTRUE(processed_upload_active())) {
          applied_predictors(character(0))
          preprocessed_export(NULL)
          processed_upload_active(FALSE)
        }
        return()
      }
      processed_upload_active(TRUE)
      if (isTRUE(data_loading()) || is.null(input$target_col) ||
          !length(input$predictors)) {
        applied_predictors(character(0))
        preprocessed_export(NULL)
        return()
      }
      if (identical(upload_mode(), "dual")) {
        req(processed_train(), processed_test())
        snapshot <- list(mode = "dual", train = processed_train(), test = processed_test())
      } else {
        req(processed_data())
        snapshot <- list(mode = "single", data = processed_data())
        previous <- last_preprocess()
        if (!is.null(previous) && identical(previous$output, list(train = snapshot$data))) {
          snapshot <- previous$snapshot
        }
      }
      upload_data <- if (identical(snapshot$mode, "dual")) snapshot$train else snapshot$data
      applied_predictors(setdiff(intersect(names(upload_data), input$predictors),
                                 c(input$target_col, evaluation_metadata(upload_data),
                                   imputation_outcome_columns(upload_data))))
      preprocessed_export(snapshot)
    }, priority = -100)
  }, envir = envir)
}

register_data <- function(envir) {
  evalq({
    # Upload, example data, recovery, previews, and train/test schema checks.

    preview_rows <- 100L
    upload_chunk_rows <- 5000L
    preprocessed_export <- reactiveVal(NULL)
    register_processed_upload(envir)

    export_columns <- function(df, target_col, predictors) {
      # Keep participant and cycle identifiers in the CSV without adding
      # them to the model's predictor selection.
      columns <- unique(c(evaluation_metadata(df),
                          imputation_outcome_columns(df),
                          intersect(c(input$rsf_time, input$rsf_event), names(df)),
                          intersect(c("age", "RIDAGEYR", "race"), names(df)),
                          target_col, predictors))
      df[, columns, drop = FALSE]
    }

    observe({
      snapshot <- preprocessed_export()
      for (id in c("download_preview_processed", "download_model_train", "download_model_test")) {
        if (is.null(snapshot)) shinyjs::disable(id) else shinyjs::enable(id)
      }
      if (identical(snapshot$mode, "dual")) {
        shinyjs::disable("download_preprocessed_data")
        shinyjs::enable("download_preprocessed_train")
        shinyjs::enable("download_preprocessed_test")
      } else if (identical(snapshot$mode, "single")) {
        shinyjs::enable("download_preprocessed_data")
        shinyjs::disable("download_preprocessed_train")
        shinyjs::disable("download_preprocessed_test")
      } else {
        shinyjs::disable("download_preprocessed_data")
        shinyjs::disable("download_preprocessed_train")
        shinyjs::disable("download_preprocessed_test")
      }
    })

    output$download_preprocessed_data <- downloadHandler(
      filename = function() paste0("continuous_preprocessed_", Sys.Date(), ".csv"),
      content = function(file) {
        snapshot <- preprocessed_export()
        req(snapshot, identical(snapshot$mode, "single"))
        utils::write.csv(snapshot$data, file, row.names = FALSE, na = "NA")
      }
    )
    processed_dual_download_data <- reactive({
      snapshot <- preprocessed_export()
      req(snapshot, identical(snapshot$mode, "dual"))
      train <- snapshot$train
      test <- snapshot$test
      if (setequal(names(train), names(test))) test <- test[, names(train), drop = FALSE]
      list(train = train, test = test)
    })

    output$download_preprocessed_train <- downloadHandler(
      filename = function() paste0("continuous_preprocessed_train_", Sys.Date(), ".csv"),
      content = function(file) {
        utils::write.csv(processed_dual_download_data()$train, file, row.names = FALSE,
                         na = "NA", fileEncoding = "UTF-8")
      }
    )
    output$download_preprocessed_test <- downloadHandler(
      filename = function() paste0("continuous_preprocessed_test_", Sys.Date(), ".csv"),
      content = function(file) {
        utils::write.csv(processed_dual_download_data()$test, file, row.names = FALSE,
                         na = "NA", fileEncoding = "UTF-8")
      }
    )

    model_download_data <- reactive({
      snapshot <- preprocessed_export()
      req(snapshot, input$target_col, length(applied_predictors()) > 0)
      frames <- processed_regression_export(snapshot, input$target_col, applied_predictors(),
                                            training_proportion = input$split_ratio)
      if (identical(snapshot$mode, "dual") && has_bioage_ids(snapshot$train) &&
          has_bioage_ids(snapshot$test)) {
        frames$train$sampleID <- snapshot$train$sampleID
        frames$test$sampleID <- snapshot$test$sampleID
      }
      frames
    })
    output$download_preview_processed <- downloadHandler(
      filename = function() paste0("continuous_processed_", Sys.Date(), ".csv"),
      content = function(file) {
        snapshot <- preprocessed_export()
        req(snapshot)
        data <- if (identical(snapshot$mode, "dual")) snapshot$train else snapshot$data
        utils::write.csv(data, file, row.names = FALSE, na = "NA", fileEncoding = "UTF-8")
      }
    )
    output$download_model_train <- downloadHandler(
      filename = function() "training.csv",
      content = function(file) {
        utils::write.csv(model_download_data()$train, file, row.names = FALSE,
                          na = "NA", fileEncoding = "UTF-8")
      }
    )
    output$download_model_test <- downloadHandler(
      filename = function() "testing.csv",
      content = function(file) {
        utils::write.csv(model_download_data()$test, file, row.names = FALSE,
                          na = "NA", fileEncoding = "UTF-8")
      }
    )
    bioage_dual_exports <- reactive({
      identical(upload_mode(), "dual") &&
        has_bioage_ids(processed_train()) && has_bioage_ids(processed_test())
    })
    output$show_python_downloads <- renderText({
      show <- identical(upload_mode(), "single") ||
        (identical(preprocessed_export()$mode, "dual") && !bioage_dual_exports())
      if (show) "yes" else "no"
    })
    outputOptions(output, "show_python_downloads", suspendWhenHidden = FALSE)

    output$processed_split_download_note <- renderText({
      snapshot <- preprocessed_export()
      req(snapshot)
      if (bioage_dual_exports()) {
        return(sprintf(
          "Training: %s rows. Test: %s rows. To re-upload the processed pair, select the same predictors and check Already preprocessed.",
          format(nrow(snapshot$train), big.mark = ","), format(nrow(snapshot$test), big.mark = ",")
        ))
      }
      frames <- model_download_data()
      if (identical(snapshot$mode, "dual")) {
        sprintf("Training: %s rows; testing: %s rows. Uses your uploaded split. Training CSV is ready for Python.",
                 nrow(frames$train), nrow(frames$test))
      } else {
        sprintf("Training: %s rows; testing: %s rows. Split within age groups using the training proportion in Model Evaluation (currently %g%%). Training CSV is ready for Python.",
                 nrow(frames$train), nrow(frames$test), 100 * input$split_ratio)
      }
    })

    preview_table <- function(df, total_rows = nrow(df), loading = FALSE) {
      shown <- utils::head(df, preview_rows)
      caption <- if (loading) {
        sprintf(
          "Showing the first %s rows now. The remaining rows are loading in the background.",
          format(nrow(shown), big.mark = ",")
        )
      } else if (total_rows > preview_rows) {
        sprintf(
          "Previewing the first %s of %s rows. The full dataset remains loaded for analysis.",
          format(preview_rows, big.mark = ","),
          format(total_rows, big.mark = ",")
        )
      } else {
        sprintf("Previewing all %s loaded rows.", format(total_rows, big.mark = ","))
      }

      datatable(
        shown,
        caption = htmltools::tags$caption(
          style = "caption-side: top; text-align: left; padding-bottom: 8px;",
          caption
        ),
        options = list(
          scrollX = TRUE,
          pageLength = 10,
          lengthMenu = c(10, 25, 50, 100),
          deferRender = TRUE
        )
      )
    }

    read_upload_chunk <- function(connection, extension, first, column_names = NULL,
                                  rows = upload_chunk_rows) {
      reader <- if (extension == "csv") utils::read.csv else utils::read.delim
      arguments <- list(
        file = connection,
        header = first,
        nrows = rows,
        stringsAsFactors = FALSE
      )
      if (!first) arguments$col.names <- column_names
      do.call(reader, arguments)
    }

    publish_loaded_data <- function(df, destination) {
      logical_columns <- vapply(df, is.logical, logical(1))
      if (any(logical_columns)) {
        df[, logical_columns] <- lapply(df[, logical_columns, drop = FALSE], as.integer)
      }

      if (destination == "single") {
        data_uploaded_original(df)
        data_raw(df)
        processed_data(df)
        data_reactive(df)
        train_raw(NULL)
        test_raw(NULL)
        processed_train(NULL)
        processed_test(NULL)
        target_mapping(NULL)
        applied_predictors(character(0))
      } else if (destination == "train") {
        data_uploaded_original(df)
        train_raw(df)
        processed_train(df)
        data_reactive(df)
      } else {
        test_raw(df)
        processed_test(df)
      }
    }

    start_progressive_upload <- function(file_info, destination) {
      extension <- tolower(tools::file_ext(file_info$name))
      if (!extension %in% c("csv", "tsv")) {
        shinyalert("Invalid file", "Please upload a .csv or .tsv file.", type = "error")
        return(invisible(FALSE))
      }

      if (isTRUE(data_loading())) {
        shinyalert(
          "Upload Still Running",
          "Please wait for the current dataset to finish loading before uploading another file.",
          type = "info"
        )
        return(invisible(FALSE))
      }

      token <- data_load_token() + 1L
      preprocessed_export(NULL)
      data_load_token(token)
      data_loading(TRUE)
      data_load_rows(0L)

      # Remove the previously completed dataset immediately so no analysis
      # can accidentally reuse it while the replacement file is loading.
      if (destination == "single") {
        data_uploaded_original(NULL)
        data_raw(NULL)
        processed_data(NULL)
        data_reactive(NULL)
        train_raw(NULL)
        test_raw(NULL)
        processed_train(NULL)
        processed_test(NULL)
      } else if (destination == "train") {
        data_uploaded_original(NULL)
        train_raw(NULL)
        processed_train(NULL)
      } else {
        test_raw(NULL)
        processed_test(NULL)
      }
      applied_predictors(character(0))
      rv$selection <- NULL
      rv$evaluation <- NULL
      rv$split_data <- NULL

      if (destination == "test") {
        test_upload_preview_data(NULL)
      } else {
        upload_preview_data(NULL)
      }

      connection <- file(file_info$datapath, open = "rt")
      job <- new.env(parent = emptyenv())
      job$connection <- connection
      job$extension <- extension
      job$destination <- destination
      job$token <- token
      job$chunks <- list()
      job$column_names <- NULL
      job$closed <- FALSE

      close_job <- function() {
        if (!isTRUE(job$closed)) {
          try(close(job$connection), silent = TRUE)
          job$closed <- TRUE
        }
      }

      session$onSessionEnded(close_job)

      fail_job <- function(error) {
        close_job()
        if (!session$isClosed() && identical(isolate(data_load_token()), job$token)) {
          data_loading(FALSE)
          shinyalert(
            "Upload Error",
            conditionMessage(error),
            type = "error",
            session = session
          )
        }
      }

      finish_job <- function() {
        close_job()
        if (session$isClosed()) return(invisible(NULL))
        if (!identical(isolate(data_load_token()), job$token)) return(invisible(NULL))

        full_data <- do.call(rbind, job$chunks)
        rownames(full_data) <- NULL
        publish_loaded_data(full_data, job$destination)
        data_loading(FALSE)
        data_load_rows(nrow(full_data))

        if (job$destination == "single") {
          updateSelectizeInput(
            session, "target_col", choices = names(full_data), server = TRUE
          )
          updatePickerInput(
            session, "predictors",
            choices = setdiff(names(full_data), isolate(input$target_col)),
            selected = character(0)
          )
          target_unique_values(NULL)
        } else if (job$destination == "train") {
          if (!is.null(isolate(test_raw()))) isolate(validate_dual_upload())
        } else if (!is.null(isolate(train_raw()))) {
          isolate(validate_dual_upload())
        }

        showNotification(
          sprintf("Loaded %s rows.", format(nrow(full_data), big.mark = ",")),
          type = "message",
          duration = 4,
          session = session
        )
      }

      read_next <- NULL
      read_next <- function(first = FALSE) {
        if (session$isClosed()) {
          close_job()
          return(invisible(NULL))
        }

        if (!identical(isolate(data_load_token()), job$token)) {
          close_job()
          return(invisible(NULL))
        }

        tryCatch({
          chunk <- read_upload_chunk(
            job$connection,
            job$extension,
            first = first,
            column_names = job$column_names,
            rows = if (first) preview_rows else upload_chunk_rows
          )

          if (nrow(chunk) == 0L) {
            finish_job()
            return(invisible(NULL))
          }

          if (first) {
            job$column_names <- names(chunk)
            if (job$destination == "test") {
              test_upload_preview_data(chunk)
            } else {
              upload_preview_data(chunk)
            }

            if (job$destination %in% c("single", "train")) {
              updateSelectizeInput(
                session, "target_col", choices = names(chunk), server = TRUE
              )
              updatePickerInput(
                session, "predictors",
                choices = setdiff(names(chunk), isolate(input$target_col)),
                selected = character(0)
              )
            }
          }

          job$chunks[[length(job$chunks) + 1L]] <- chunk
          data_load_rows(isolate(data_load_rows()) + nrow(chunk))
          later::later(
            function() {
              if (session$isClosed()) {
                close_job()
              } else {
                shiny::withReactiveDomain(session, read_next(FALSE))
              }
            },
            delay = 0.01
          )
        }, error = fail_job)
      }

      read_next(TRUE)
      invisible(TRUE)
    }

    # Validate column names entered in the predictor editor.
    parse_predictor_text <- function(value) {
      if (is.null(value) || !nzchar(trimws(value))) return(character(0))

      cleaned <- trimws(value)
      cleaned <- sub("^c\\s*\\(", "", cleaned)
      cleaned <- sub("\\)\\s*$", "", cleaned)
      names <- trimws(unlist(strsplit(cleaned, "[,;\t\r\n]+")))
      names <- gsub("^[`'\"]|[`'\"]$", "", names)
      unique(names[nzchar(names)])
    }

    available_predictor_columns <- reactive({
      df <- if (upload_mode() == "dual" && !is.null(processed_train())) {
        processed_train()
      } else if (!is.null(processed_data())) {
        processed_data()
      } else if (upload_mode() == "dual") {
        train_raw()
      } else {
        data_raw()
      }

      if (is.null(df)) df <- upload_preview_data()

      if (is.null(df)) return(character(0))
      setdiff(names(df), c(input$target_col %||% character(0), evaluation_metadata(df)))
    })

    output$predictor_text_validation <- renderUI({
      requested <- parse_predictor_text(input$predictor_text)
      if (length(requested) == 0) return(NULL)

      outcome <- intersect(requested, input$target_col)
      invalid <- setdiff(requested, c(available_predictor_columns(), outcome))
      if (length(outcome) || length(invalid)) {
        return(tagList(
          if (length(outcome)) div(
            class = "text-warning",
            style = "font-size: 12px; margin-top: -8px; margin-bottom: 8px;",
            paste0(paste(outcome, collapse = ", "), " is the selected outcome, so it is excluded from predictors.")
          ),
          if (length(invalid)) div(
            class = "text-danger",
            style = "font-size: 12px; margin-bottom: 8px;",
            strong("Unavailable predictors: "), paste(invalid, collapse = ", ")
          )
        ))
      }
      # Wait for the picker to report the selected columns before confirming.
      if (!setequal(requested, as.character(input$predictors))) return(NULL)
      div(
        class = "text-success",
        style = "font-size: 12px; margin-top: -8px; margin-bottom: 8px;",
        sprintf("%d valid predictor%s selected.", length(requested),
                if (length(requested) == 1L) "" else "s")
      )
    })

    # Continuous outcome summary shown on the first tab. It updates whenever
    # the selected outcome or processed values change.
    outcome_summary <- reactive({
      req(input$target_col)
      df <- if (upload_mode() == "dual" && !is.null(processed_train())) processed_train() else processed_data()
      req(df, input$target_col %in% names(df))

      original <- df[[input$target_col]]
      y <- suppressWarnings(as.numeric(as.character(original)))
      invalid <- sum(!is.na(original) & is.na(y))
      y <- y[is.finite(y)]
      list(
        target = input$target_col,
        values = y,
        invalid = invalid,
        missing = length(original) - length(y)
      )
    })

    output$data_summary_boxes <- renderUI({
      if (isTRUE(input$already_preprocessed) && !isTRUE(data_loading())) {
        return(div(class = "alert alert-success",
                   "Using your preprocessed data as provided. Select the outcome and predictors, then run the algorithms."))
      }
      if (isTRUE(data_loading())) {
        return(div(
          class = "alert alert-info",
          style = "padding: 8px 12px; margin-bottom: 10px;",
          strong("Loading full dataset... "),
          span(sprintf("%s rows loaded. Preview is available below.",
                       format(data_load_rows(), big.mark = ",")))
        ))
      }

      info <- outcome_summary()
      y <- info$values
      unique_count <- length(unique(y))
      status <- if (info$invalid > 0 || length(y) == 0) {
        list(class = "alert-danger", text = "The outcome must contain numeric values.")
      } else if (unique_count < 3 || !is.finite(stats::sd(y)) || stats::sd(y) == 0) {
        list(class = "alert-danger", text = "Continuous analysis requires at least three distinct outcome values with nonzero variation.")
      } else {
        list(class = "alert-success", text = "The continuous outcome is ready for analysis.")
      }

      div(
        class = paste("alert", status$class),
        style = "padding: 8px 12px; margin-bottom: 10px;",
        div(
          style = "display: flex; flex-wrap: wrap; gap: 8px 24px; align-items: baseline;",
          strong("Continuous Outcome"),
          span(sprintf("Valid: %d", length(y))),
          span(sprintf("Distinct: %d", unique_count)),
          if (length(y)) span(sprintf("Range: %.2f to %.2f", min(y), max(y))),
          if (length(y)) span(sprintf("Median: %.2f", stats::median(y)))
        ),
        div(style = "font-size: 12px; margin-top: 4px;", status$text)
      )
    })

    # ========================================================================

    # --- Upload data ---
    observeEvent(input$file, {
      req(input$file, input$upload_mode == "single")
      start_progressive_upload(input$file, "single")
    })

    # --- Load Example Data ---
    observeEvent(input$load_example, {
      req(input$upload_mode == "single")
      preprocessed_export(NULL)

      df <- read.delim("data/CCLE_0119.tsv", header = TRUE, sep = "\t", stringsAsFactors = FALSE)

      logi_cols <- sapply(df, is.logical)
      if (any(logi_cols)) df[, logi_cols] <- lapply(df[, logi_cols, drop = FALSE], as.integer)

      data_uploaded_original(df) 
      data_raw(df)
      processed_data(df)
      data_reactive(df)
      train_raw(NULL)
      test_raw(NULL)
      processed_train(NULL)
      processed_test(NULL)
      target_mapping(NULL)
      applied_predictors(character(0))

      # Keep the original CCLE example, but choose a numeric column as the
      # continuous outcome.
      numeric_columns <- names(df)[vapply(df, is.numeric, logical(1))]
      example_outcome <- if ("chr10p11" %in% numeric_columns) "chr10p11" else numeric_columns[[1]]
      updateSelectizeInput(session, "target_col", choices = names(df),
                           selected = example_outcome, server = TRUE)

      target_unique_values(NULL)

      all_cols <- names(df)
      exclude_cols <- unique(c("Genesets", "sex", "Xycopynumber", "type_refined", example_outcome))

      updatePickerInput(
        session = session,
        inputId = "predictors", 
        choices = setdiff(all_cols, exclude_cols),
        selected = character(0)
      )

      shinyalert("Example Loaded", 
                 paste0("CCLE loaded with ", nrow(df), " rows and ", ncol(df),
                        " columns. Choose the predictors to use."),
                 type = "success", timer = 3000)
    })

    #Orginal data tab
    output$uploaded_data_preview <- renderDT({
      df <- upload_preview_data()
      if (is.null(df)) df <- data_uploaded_original()
      req(df)
      loading <- isTRUE(data_loading())
      full_rows <- if (loading) {
        isolate(data_load_rows())
      } else if (!is.null(data_uploaded_original())) {
        nrow(data_uploaded_original())
      } else {
        nrow(df)
      }
      preview_table(df, full_rows, loading)
    }, server = TRUE)

    #Processed data tab
    output$data_preview <- renderDT({
      # Force dependency on trigger
      data_preview_trigger()

      df <- processed_data()
      if (is.null(df) && isTRUE(data_loading())) df <- upload_preview_data()
      req(df)

      loading <- isTRUE(data_loading())
      full_rows <- if (loading) isolate(data_load_rows()) else nrow(df)
      preview_table(df, full_rows, loading)
    }, server = TRUE)


    # Reset to original
    observeEvent(input$recover_data, {
      req(data_uploaded_original())
      preprocessed_export(NULL)

      original_df <- data_uploaded_original()

      data_raw(original_df)
      processed_data(original_df)
      data_reactive(original_df)
      target_mapping(NULL)
      applied_predictors(character(0))

      # Reset UI selections
      updatePickerInput(session, "predictors", 
                        choices = setdiff(names(original_df), input$target_col), 
                        selected = character(0))

      shinyalert("Data Recovered", 
                 "Data has been reset to original upload. All processing cleared.", 
                 type = "success")
    })

    # Uploaded training data preview for dual mode (reuses same data source)
    output$uploaded_train_preview <- renderDT({
      req(upload_mode() == "dual")
      df <- upload_preview_data()
      if (is.null(df)) df <- data_uploaded_original()
      req(df)
      loading <- isTRUE(data_loading())
      full_rows <- if (loading) {
        isolate(data_load_rows())
      } else if (!is.null(data_uploaded_original())) {
        nrow(data_uploaded_original())
      } else {
        nrow(df)
      }
      preview_table(df, full_rows, loading)
    }, server = TRUE)

    # Recover data for dual mode (shares logic with single mode)
    observeEvent(input$recover_data_dual, {
      req(data_uploaded_original(), upload_mode() == "dual")
      preprocessed_export(NULL)

      original_train <- data_uploaded_original()

      # These are the same operations as single mode
      train_raw(original_train)
      processed_train(original_train)
      data_raw(original_train)
      processed_data(original_train)
      data_reactive(original_train)
      target_mapping(NULL)
      applied_predictors(character(0))

      updatePickerInput(session, "predictors", 
                        choices = setdiff(names(original_train), input$target_col), 
                        selected = character(0))

      shinyalert("Training Data Recovered", 
                 "Training data has been reset to original upload. All processing cleared.", 
                 type = "success")
    })
    # Track upload mode changes
    observeEvent(input$upload_mode, {
      preprocessed_export(NULL)
      data_load_token(data_load_token() + 1L)
      data_loading(FALSE)
      data_load_rows(0L)
      upload_preview_data(NULL)
      test_upload_preview_data(NULL)
      upload_mode(input$upload_mode)
      data_raw(NULL)
      train_raw(NULL)
      test_raw(NULL)
      processed_data(NULL)
      processed_train(NULL)
      processed_test(NULL)
      target_mapping(NULL)
      applied_predictors(character(0))
    })

    # Train file upload handler
    observeEvent(input$file_train, {
      req(input$file_train, input$upload_mode == "dual")
      start_progressive_upload(input$file_train, "train")
    })

    # Test file upload handler
    observeEvent(input$file_test, {
      req(input$file_test, input$upload_mode == "dual")
      start_progressive_upload(input$file_test, "test")
    })

    # Validation function for dual upload
    validate_dual_upload <- function() {
      train_df <- train_raw()
      test_df <- test_raw()

      # Check column match
      expected_test_columns <- names(train_df)
      if (!setequal(expected_test_columns, names(test_df))) {
        shinyalert("Column Mismatch", 
                   "Train and test files must share the same columns.",
                   type = "error")
        return()
      }

      # Reorder test to match train
      test_df <- test_df[, expected_test_columns, drop = FALSE]
      test_raw(test_df)

      processed_train(train_df)
      processed_test(test_df)

      # Check ratio
      actual_ratio <- nrow(train_df) / (nrow(train_df) + nrow(test_df))

      # Set raw data references WITHOUT mapping yet
      data_uploaded_original(train_df)
      data_raw(train_df)

      # Update UI - NOW ACCEPT ALL COLUMNS
      bioage <- has_bioage_ids(train_df)
      choices <- setdiff(names(train_df), evaluation_metadata(train_df))
      updateSelectizeInput(session, "target_col", choices = choices,
                           selected = if (bioage) "age",
                           server = TRUE)
      predictor_choices <- if (bioage) setdiff(choices, "age") else choices
      updatePickerInput(session, "predictors",
                        choices = predictor_choices,
                        selected = character(0))

      # No warning - just clear it
      output$ratio_warning <- renderUI(NULL)

      shinyalert("Success", 
                 sprintf("Train: %d rows | Test: %d rows | Actual Ratio: %.2f", 
                         nrow(train_df), nrow(test_df), actual_ratio),
                 type = "success", timer = 3000)
    }
    # Train preview table
    output$train_preview <- renderDT({
      df <- processed_train()
      if (is.null(df) && isTRUE(data_loading())) df <- upload_preview_data()
      req(df)
      loading <- isTRUE(data_loading())
      snapshot <- preprocessed_export()
      if (!loading && identical(snapshot$mode, "dual")) {
        df <- processed_dual_download_data()$train
      }
      full_rows <- if (loading) isolate(data_load_rows()) else nrow(df)
      preview_table(df, full_rows, loading)
    }, server = TRUE)

    # Test preview table
    output$test_preview <- renderDT({
      df <- processed_test()
      if (is.null(df) && isTRUE(data_loading())) df <- test_upload_preview_data()
      req(df)
      loading <- isTRUE(data_loading())
      snapshot <- preprocessed_export()
      if (!loading && identical(snapshot$mode, "dual")) {
        df <- processed_dual_download_data()$test
      }
      full_rows <- if (loading) isolate(data_load_rows()) else nrow(df)
      preview_table(df, full_rows, loading)
    }, server = TRUE)

    # Target mapping and column-mapper integration; updates session data.
    # ========================================================================

    # --- When target column selected, show unique values ---
    observeEvent(input$target_col, {
      req(input$target_col)

      df <- if (upload_mode() == "dual" && !is.null(train_raw())) {
        train_raw()
      } else {
        data_raw()
      }

      req(df)

      if (input$target_col %in% names(df)) {
        if (isTRUE(input$already_preprocessed)) {
          updatePickerInput(session, "predictors",
                            choices = setdiff(names(df), c(input$target_col, evaluation_metadata(df))),
                            selected = input$predictors)
          target_mapping(NULL)
          return()
        }
        col <- df[[input$target_col]]
        unique_vals <- sort(unique(na.omit(col)))

        # Store unique values
        target_unique_values(unique_vals)

        # Update predictor choices (exclude target)
        current_selection <- input$predictors
        updatePickerInput(
          session,
          "predictors",
          choices = setdiff(names(df), c(input$target_col, evaluation_metadata(df))),
          selected = current_selection
        )

        # Reset when target changes
        target_mapping(NULL)
        applied_predictors(character(0))
      }
    }, ignoreNULL = FALSE)

    # --- Render UI for selecting positive class ---
    output$target_value_selector_ui <- renderUI({
      req(input$target_col, target_unique_values())

      unique_vals <- target_unique_values()

      if (length(unique_vals) == 0) {
        return(div(
          style = "color: red; margin-top: 10px;",
          "Error: Outcome column has no non-NA values."
        ))
      }

      if (length(unique_vals) == 1) {
        return(div(
          style = "color: orange; margin-top: 10px;",
          icon("exclamation-triangle"),
          " Warning: Outcome has only 1 unique value. Cannot create binary classification."
        ))
      }

      # Check if column is numeric
      df <- if (upload_mode() == "dual" && !is.null(train_raw())) {
        train_raw()
      } else {
        data_raw()
      }

      is_numeric_col <- is.numeric(df[[input$target_col]])

      tagList(
        div(
          style = "background-color: #f0f8ff; padding: 10px; border-radius: 5px; margin-top: 10px;",
          strong(paste("Found", length(unique_vals), "unique values in outcome column")),
          br(),
          helpText("Choose how to create binary mapping:")
        ),

        # Radio buttons to choose mapping method
        radioButtons(
          "mapping_method",
          "Mapping Method:",
          choices = if (is_numeric_col) {
            c("Select Specific Value" = "value",
              "Threshold (Greater Than)" = "threshold_gt",
              "Threshold (Less Than)" = "threshold_lt",
              "Threshold (Greater Than or Equal)" = "threshold_gte",
              "Threshold (Less Than or Equal)" = "threshold_lte")
          } else {
            c("Select Specific Value" = "value")
          },
          selected = "value"
        ),

        # Show selector for specific value method
        conditionalPanel(
          condition = "input.mapping_method == 'value'",
          selectInput(
            "positive_class_value",
            "Select Positive Class (mapped to 1):",
            choices = as.character(unique_vals),  # Convert to character
            selected = as.character(unique_vals[1])
          ),
          helpText("All other values will be mapped to 0.")
        ),

        # Show numeric input for threshold methods (only if numeric)
        if (is_numeric_col) {
          tagList(
            conditionalPanel(
              condition = "input.mapping_method == 'threshold_gt'",
              numericInput(
                "threshold_value",
                "Threshold Value:",
                value = median(unique_vals, na.rm = TRUE),
                step = if (all(unique_vals == floor(unique_vals))) 1 else 0.1
              ),
              helpText("Values GREATER THAN this threshold → 1, others → 0")
            ),

            conditionalPanel(
              condition = "input.mapping_method == 'threshold_lt'",
              numericInput(
                "threshold_value",
                "Threshold Value:",
                value = median(unique_vals, na.rm = TRUE),
                step = if (all(unique_vals == floor(unique_vals))) 1 else 0.1
              ),
              helpText("Values LESS THAN this threshold → 1, others → 0")
            ),

            conditionalPanel(
              condition = "input.mapping_method == 'threshold_gte'",
              numericInput(
                "threshold_value",
                "Threshold Value:",
                value = median(unique_vals, na.rm = TRUE),
                step = if (all(unique_vals == floor(unique_vals))) 1 else 0.1
              ),
              helpText("Values GREATER THAN OR EQUAL to this threshold → 1, others → 0")
            ),

            conditionalPanel(
              condition = "input.mapping_method == 'threshold_lte'",
              numericInput(
                "threshold_value",
                "Threshold Value:",
                value = median(unique_vals, na.rm = TRUE),
                step = if (all(unique_vals == floor(unique_vals))) 1 else 0.1
              ),
              helpText("Values LESS THAN OR EQUAL to this threshold → 1, others → 0")
            )
          )
        } else {
          NULL  # Don't show threshold options for non-numeric
        },

        actionButton(
          "apply_target_mapping",
          "Apply Outcome Mapping",
          class = "btn btn-info",
          style = "width: 100%; margin-top: 5px; margin-bottom: 15px;"
        )
      )
    })
    # --- Apply target mapping when user confirms ---
    observeEvent(input$apply_target_mapping, {
      preprocessed_export(NULL)
      req(input$target_col, input$mapping_method)

      # Validate inputs based on method
      if (input$mapping_method == "value") {
        req(input$positive_class_value)
      } else {
        req(input$threshold_value)
      }

      disable("apply_target_mapping")
      on.exit(enable("apply_target_mapping"), add = TRUE)

      # Binary mapping function - now handles both methods
      apply_binary_mapping <- function(df, target_col, method, value = NULL, threshold = NULL) {
        if (is.null(df) || is.null(target_col) || !(target_col %in% names(df))) return(df)

        col <- df[[target_col]]
        original_col <- col  # Keep original for mapping display

        if (method == "value") {
          # Method 1: Specific value selection
          col_char <- as.character(col)
          positive_char <- as.character(value)
          df[[target_col]] <- ifelse(col_char == positive_char, 1, 0)

          # Create mapping info
          unique_vals <- sort(unique(na.omit(as.character(original_col))))
          mapping <- setNames(
            ifelse(unique_vals == positive_char, 1, 0),
            unique_vals
          )
          mapping_desc <- paste0("Value '", value, "' = 1, all others = 0")

        } else if (method == "threshold_gt") {
          # Method 2: Greater than threshold
          df[[target_col]] <- ifelse(col > threshold, 1, 0)
          mapping_desc <- paste0("Values > ", threshold, " = 1, others = 0")
          mapping <- list(rule = mapping_desc, threshold = threshold, method = "greater_than")

        } else if (method == "threshold_lt") {
          # Method 3: Less than threshold
          df[[target_col]] <- ifelse(col < threshold, 1, 0)
          mapping_desc <- paste0("Values < ", threshold, " = 1, others = 0")
          mapping <- list(rule = mapping_desc, threshold = threshold, method = "less_than")

        } else if (method == "threshold_gte") {
          # Method 4: Greater than or equal
          df[[target_col]] <- ifelse(col >= threshold, 1, 0)
          mapping_desc <- paste0("Values >= ", threshold, " = 1, others = 0")
          mapping <- list(rule = mapping_desc, threshold = threshold, method = "greater_equal")

        } else if (method == "threshold_lte") {
          # Method 5: Less than or equal
          df[[target_col]] <- ifelse(col <= threshold, 1, 0)
          mapping_desc <- paste0("Values <= ", threshold, " = 1, others = 0")
          mapping <- list(rule = mapping_desc, threshold = threshold, method = "less_equal")
        }

        attr(df, "target_mapping") <- mapping
        attr(df, "mapping_description") <- mapping_desc
        return(df)
      }

      # Apply to dataset(s)
      if (upload_mode() == "dual" && !is.null(train_raw()) && !is.null(test_raw())) {
        train_df <- train_raw()
        test_df <- test_raw()

        if (input$mapping_method == "value") {
          mapped_train <- apply_binary_mapping(train_df, input$target_col, 
                                               method = "value", 
                                               value = input$positive_class_value)
          mapped_test <- apply_binary_mapping(test_df, input$target_col, 
                                              method = "value", 
                                              value = input$positive_class_value)
        } else {
          mapped_train <- apply_binary_mapping(train_df, input$target_col, 
                                               method = input$mapping_method, 
                                               threshold = input$threshold_value)
          mapped_test <- apply_binary_mapping(test_df, input$target_col, 
                                              method = input$mapping_method, 
                                              threshold = input$threshold_value)
        }

        mapping <- attr(mapped_train, "target_mapping")
        mapping_desc <- attr(mapped_train, "mapping_description")

        processed_train(mapped_train)
        processed_test(mapped_test)
        processed_data(mapped_train)
        target_mapping(mapping)

      } else if (!is.null(data_raw())) {
        df <- data_raw()

        if (input$mapping_method == "value") {
          mapped_df <- apply_binary_mapping(df, input$target_col, 
                                            method = "value", 
                                            value = input$positive_class_value)
        } else {
          mapped_df <- apply_binary_mapping(df, input$target_col, 
                                            method = input$mapping_method, 
                                            threshold = input$threshold_value)
        }

        mapping_desc <- attr(mapped_df, "mapping_description")

        processed_data(mapped_df)
        target_mapping(attr(mapped_df, "target_mapping"))
      }

      # Show distribution
      mapped_col <- processed_data()[[input$target_col]]
      n_positive <- sum(mapped_col == 1, na.rm = TRUE)
      n_negative <- sum(mapped_col == 0, na.rm = TRUE)

      shinyalert(
        "Outcome Mapping Applied",
        paste0(
          mapping_desc, "\n\n",
          "Positive class (1): n=", n_positive, "\n",
          "Negative class (0): n=", n_negative
        ),
        type = "success"
      )
    })
    # --- Show target mapping ---
    output$target_mapping_ui <- renderUI({
      mapping <- target_mapping()
      if (is.null(mapping)) return(NULL)
      tagList(
        h5("Outcome Value Mapping:"),
        verbatimTextOutput("mapping_text")
      )
    })

    output$mapping_text <- renderText({
      mapping <- target_mapping()
      if (is.list(mapping) && !is.null(mapping$rule)) {
        # Threshold-based mapping
        return(mapping$rule)
      } else {
        # Value-based mapping
        paste(names(mapping), "→", mapping, collapse = "\n")
      }
    })
    # Sync mapper data changes back to processed_data
    observe({
      req(mapper$data())
      preprocessed_export(NULL)

      df <- mapper$data()

      # DON'T convert all columns - only update the data reference
      processed_data(df)
      data_reactive(df)

      # Also update train/test if in dual mode
      if (upload_mode() == "dual") {
        if (!is.null(train_raw())) {
          processed_train(df)  # Assuming mapper works on train data
        }
      }
    })
    # Open column mapper with column selection
    observeEvent(input$open_column_mapper, {
      if (isTRUE(data_loading())) {
        shinyalert(
          "Data Still Loading",
          sprintf("Please wait. %s rows have loaded so far.",
                  format(data_load_rows(), big.mark = ",")),
          type = "info"
        )
        return()
      }
      req(processed_data())

      df <- processed_data()
      all_cols <- names(df)

      # Show modal to select which column to map
      showModal(modalDialog(
        title = "Select Column to Map",
        size = "m",

        selectInput(
          "column_to_map",
          "Choose a column:",
          choices = all_cols,
          selected = NULL
        ),

        footer = tagList(
          actionButton("confirm_column_selection", "Next", class = "btn btn-primary"),
          modalButton("Cancel")
        )
      ))
    })

    # When user confirms column selection, open the mapper
    observeEvent(input$confirm_column_selection, {
      req(input$column_to_map)

      removeModal()  # Close the column selection modal

      # Small delay to ensure first modal is closed
      Sys.sleep(0.1)

      # Open the mapping modal for the selected column
      mapper$showModal(input$column_to_map)
    })

    # Preprocess action: validate UI choices, call core helper, publish processed data.
    # ========================================================================

    # --- Apply Predictors ---
    observeEvent(input$apply_predictors, {
      if (isTRUE(input$already_preprocessed)) return()
      preprocessed_export(NULL)
      if (isTRUE(data_loading())) {
        shinyalert(
          "Data Still Loading",
          sprintf(
            "Preprocessing will be available after the full dataset loads. %s rows have loaded so far.",
            format(data_load_rows(), big.mark = ",")
          ),
          type = "info"
        )
        return()
      }

      req(input$target_col)

      df <- if (upload_mode() == "dual" && !is.null(processed_train())) {
        processed_train()
      } else if (!is.null(processed_data())) {
        processed_data()
      } else if (upload_mode() == "dual" && !is.null(train_raw())) {
        train_raw()
      } else {
        data_raw()
      }

      req(df)

      original_outcome <- df[[input$target_col]]
      numeric_outcome <- suppressWarnings(as.numeric(as.character(original_outcome)))
      invalid_outcome <- any(!is.na(original_outcome) & is.na(numeric_outcome))
      valid_outcome <- numeric_outcome[is.finite(numeric_outcome)]

      if (invalid_outcome || length(unique(valid_outcome)) < 3 ||
          !is.finite(stats::sd(valid_outcome)) || stats::sd(valid_outcome) == 0) {
        shinyalert(
          title = "Outcome Not Ready",
          text = "Select a numeric outcome with at least three distinct values and nonzero variation.",
          type = "error",
          showConfirmButton = TRUE
        )
        return()
      }

      if (is.null(input$predictors) || length(input$predictors) == 0) {
        shinyalert("No predictors selected", "Select at least one predictor before applying.", type = "warning")
        return()
      }

      pred_cols <- intersect(names(df), input$predictors)
      target_col <- input$target_col
      split_ratio <- input$split_ratio %||% 0.8


      disable("apply_predictors")
      on.exit(enable("apply_predictors"), add = TRUE)
      dual <- identical(upload_mode(), "dual")
      current <- if (dual) list(train = processed_train(), test = processed_test()) else
        list(train = processed_data())
      previous <- last_preprocess()
      source <- if (!is.null(previous) && identical(previous$output, current)) previous$source else current

      result <- tryCatch({
        train <- source$train
        train[[target_col]] <- suppressWarnings(as.numeric(as.character(train[[target_col]])))
        if (dual) {
          test <- source$test
          test[[target_col]] <- suppressWarnings(as.numeric(as.character(test[[target_col]])))
        } else {
          train <- train[is.finite(train[[target_col]]), , drop = FALSE]
          indices <- regression_split_indices(train[[target_col]], split_ratio, 123,
                                                chronological_age(train, target_col))
          test <- train[indices$test, , drop = FALSE]
          train <- train[indices$train, , drop = FALSE]
        }
        result <- process_dataset(train, pred_cols, target_col, input$na_threshold,
                                  input$impute_method, test, c(input$rsf_time, input$rsf_event))
        kept <- result$keep_cols
        train <- export_columns(result$df, target_col, kept)
        test <- export_columns(result$test, target_col, kept)
        if (dual) {
          list(mode = "dual", train = train, test = test, kept = kept,
               removed_rows = result$removed_rows)
        } else {
          rows <- c(indices$train[result$train_rows], indices$test[result$test_rows])
          order_rows <- order(rows)
          list(mode = "single", data = rbind(train, test)[order_rows, , drop = FALSE],
               train_rows = which(order_rows <= nrow(train)),
               test_rows = which(order_rows > nrow(train)),
               split_ratio = split_ratio, kept = kept, removed_rows = result$removed_rows)
        }
      }, error = function(e) {
        shinyalert("Preprocessing Error", conditionMessage(e), type = "error")
        NULL
      })
      if (is.null(result)) return()

      removed_rows <- result$removed_rows
      available_cols <- result$kept
      result$removed_rows <- result$kept <- NULL
      if (dual) {
        processed_train(result$train)
        processed_test(result$test)
        processed_data(result$train)
        last_preprocess(list(source = source, output = list(train = result$train, test = result$test)))
      } else {
        processed_data(result$data)
        last_preprocess(list(source = source, output = list(train = result$data), snapshot = result))
      }
      applied_predictors(available_cols)
      preprocessed_export(result)

      # Force reload table
      data_preview_trigger(data_preview_trigger() + 1)

      # Update picker with columns that actually exist in processed data
      updatePickerInput(
        session,
        "predictors",
        choices = available_cols,  # ← FIXED: Use processed data columns
        selected = applied_predictors()  # ← FIXED: Select only the columns that survived preprocessing
      )

      kept <- length(applied_predictors())
      dropped <- setdiff(pred_cols, applied_predictors())
      msg <- paste0("Applied ", kept, " predictor(s). Table refreshed.")
      if (length(dropped) > 0) {
        shown_dropped <- paste(utils::head(dropped, 10L), collapse = ", ")
        if (length(dropped) > 10L) shown_dropped <- paste0(shown_dropped, ", ...")
        msg <- paste0(
          msg, "\nDropped ", length(dropped), " predictor(s): ", shown_dropped
        )
      }
      if (removed_rows > 0L) {
        msg <- paste0(msg, "\nRemoved ", format(removed_rows, big.mark = ","),
                      " row(s) still incomplete after imputation.")
      }
      shinyalert("Applied", msg, type = "success")

    })
  }, envir = envir)
}
