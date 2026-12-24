# Outcome mapping is kept with upload setup.
survival_outcome_controls <- function() {
  shiny::tags$details(shiny::tags$summary("Survival outcome fields"),
    shiny::conditionalPanel("input.upload_mode == 'single'",
      shiny::numericInput("split_ratio", "Training proportion", .8, .5, .95, .01)),
    shiny::selectInput("rsf_time", "Follow-up", character()),
    shiny::selectInput("rsf_event", "Death status (1 = death, 0 = censored)", character()),
    shiny::selectInput("rsf_time_unit", "Time unit", c("Months", "Years", "Days")))
}
model_evaluation_tab <- function() {
  shiny::tabPanel("Model Evaluation", shiny::h3("Model evaluation"),
    shiny::radioButtons("evaluation_mode", "Prediction mode",
      choices = c("Survival" = "survival", "Continuous" = "continuous"),
      selected = "survival", inline = TRUE),
    shiny::conditionalPanel("input.evaluation_mode == 'survival'",
    shiny::fluidRow(
      shiny::column(3,
        shiny::wellPanel(
          shiny::h4("Survival RF"),
          shiny::numericInput("rsf_trees", "Trees", 100, 20, 2000, 20),
          shiny::numericInput("rsf_depth", "Maximum tree depth (0 = no cap)", 4, 0, 100, 1),
          shiny::h4("Xsurv"),
          shiny::numericInput("xsurv_rounds", "Maximum rounds", 100, 10, 2000, 10),
          shiny::actionButton("evaluate_models", "Evaluate", class="btn-primary"),
          shiny::textOutput("evaluation_status")),
        shiny::wellPanel(
          shiny::h4("Additional test files"),
          shiny::fileInput("extra_test_files", "Test CSV files", multiple=TRUE, accept=".csv"),
          shiny::helpText("Use complete files with the same predictor units and outcome columns. Existing models are reused."),
          shiny::textOutput("extra_test_status")),
        shiny::wellPanel(
          shiny::h4("Custom feature set"),
          shiny::textInput("custom_set_name", "Set name"),
          shinyWidgets::pickerInput("custom_set_features", "Predictor columns",
            choices=character(), multiple=TRUE,
            options=list(`actions-box`=TRUE, `live-search`=TRUE, size=10,
              `selected-text-format`="count > 3", `count-selected-text`="{0} selected",
              container="body")),
          shiny::actionButton("train_custom_set", "Train custom set", class="btn-primary"),
          shiny::textOutput("custom_set_status"))),
      shiny::column(9,
        shiny::wellPanel(shiny::h4("Test C-index"),
          shiny::tags$style(shiny::HTML("
            table.evaluation-cindex-table th:first-child,
            table.evaluation-cindex-table td:first-child { text-align: left; min-width: 8rem; }
            table.evaluation-cindex-table td:not(:first-child) { font-variant-numeric: tabular-nums; }
            table.evaluation-cindex-table th.evaluation-score-shaded { background-color: #e9f1f8; }
            table.evaluation-cindex-table td.evaluation-score-shaded { background-color: #f0f6fb; }
            table.evaluation-cindex-table tbody tr.odd td.evaluation-score-shaded { background-color: #e8f0f8; }
            table.evaluation-cindex-table tbody tr:first-child td { font-weight: 600; }
          ")),
          shiny::helpText("Click a C-index value for SHAP. N = test participants. Deaths = recorded deaths."),
          DT::DTOutput("evaluation_cindex")),
        shiny::wellPanel(shiny::h4("Risk analysis"),
          shiny::helpText("Xsurv assigns groups by tree leaves. Other models use the nearest score center. Curves show observed test survival."),
          DT::DTOutput("evaluation_charts"))))),
    shiny::conditionalPanel("input.evaluation_mode == 'continuous'",
      shiny::helpText("UI preview. Continuous model training will be connected in the next step."),
      shiny::fluidRow(
        shiny::column(3,
          shiny::wellPanel(
            shiny::h4("Random Forest regression"),
            shiny::numericInput("regression_trees", "Trees", 100, 20, 2000, 20),
            shiny::numericInput("regression_depth", "Maximum tree depth (0 = no cap)", 4, 0, 100, 1),
            shiny::h4("XGBoost regression"),
            shiny::numericInput("regression_rounds", "Maximum rounds", 100, 10, 2000, 10),
            shinyjs::disabled(shiny::actionButton("evaluate_regression", "Evaluate",
                                                  class = "btn-primary"))),
          shiny::wellPanel(
            shiny::h4("Additional test files"),
            shiny::fileInput("regression_extra_test_files", "Test CSV files",
              multiple = TRUE, accept = ".csv"),
            shiny::helpText("Select multiple files together. Evaluation will be available when continuous training is connected.")),
          shiny::wellPanel(
            shiny::h4("Custom feature set"),
            shiny::textInput("regression_custom_name", "Set name"),
            shinyWidgets::pickerInput("regression_custom_features", "Predictor columns",
              choices = character(), multiple = TRUE,
              options = list(`actions-box` = TRUE, `live-search` = TRUE, size = 10,
                             container = "body")),
            shinyjs::disabled(shiny::actionButton("train_regression_custom", "Train custom set",
                                                  class = "btn-primary")))),
        shiny::column(9,
          shiny::div(style = "margin-bottom: 20px;",
            shiny::h4("Continuous outcome"),
            shiny::p("Uses the numeric outcome selected on Upload & Select Outcome.")),
          shiny::div(style = "margin-bottom: 20px;",
            shiny::tabsetPanel(id = "regression_metric_tabs",
              shiny::tabPanel("MAE", shiny::br(), DT::DTOutput("regression_mae")),
              shiny::tabPanel("RMSE", shiny::br(), DT::DTOutput("regression_rmse")),
              shiny::tabPanel("R-squared", shiny::br(), DT::DTOutput("regression_r2")),
              shiny::tabPanel("Pearson r", shiny::br(), DT::DTOutput("regression_pearson")))),
          shiny::div(shiny::h4("SHAP"),
            shiny::helpText("Click a metric cell to view SHAP once continuous training is connected."),
            shiny::plotOutput("regression_shap_plot", height = "400px"))))))
}

register_model_evaluation <- function(envir) {
  evalq({
    fit_cache <- new.env(parent=emptyenv())
    cache_revision <- reactiveVal(0L)
    custom_sets <- reactiveVal(list())
    rsf_message <- reactiveVal("Not trained.")
    xsurv_message <- reactiveVal("Not trained.")
    baseline_message <- reactiveVal("Not calculated.")
    custom_message <- reactiveVal("")
    selected_chart <- reactiveVal(NULL)
    rsf_context <- reactive({
      snapshot <- preprocessed_export()
      req(snapshot, input$target_col, length(applied_predictors()) > 0)
      if (!is.null(snapshot$split_ratio)) {
        current_ratio <- if (is.null(input$split_ratio)) 0.8 else input$split_ratio
        req(isTRUE(all.equal(snapshot$split_ratio, current_ratio)))
      }
      split <- prepare_snapshot_split(snapshot, input$target_col, applied_predictors(),
                                      input$split_ratio)
      sets <- list()
      if (identical(rv$split_snapshot,snapshot) && identical(rv$split_data,split)) {
        labels <- c(rfci="RFCI",ges="GES",gfci="GFCI")
        for (key in names(labels)) {
          features <- rv$selection[[key]]$features
          if (length(features)) sets[[labels[[key]]]] <- features
        }
        if (length(sets)==3L) {
          overlap <- Reduce(intersect,sets)
          if (length(overlap)) sets$Overlap <- overlap
        }
      }
      dag <- dag_gnn_result()
      if (!is.null(dag) && identical(dag$outcome,input$target_col) && length(dag$features))
        sets[["DAG-GNN"]] <- dag$features
      if (length(sets)) sets[["All selected"]] <- unique(unlist(sets, use.names = FALSE))
      list(snapshot=snapshot,split=split,sets=sets)
    })
    evaluation_sets <- reactive(c(rsf_context()$sets,custom_sets()))
    evaluation_frames <- reactive({
      context <- rsf_context()
      rsf_full_frames(context$snapshot,context$split)
    })
    # Original patient ages/demographics avoid grouping on scaled predictors.
    evaluation_original <- reactive({
      frames <- evaluation_frames(); context <- rsf_context()
      original_train <- data_uploaded_original()
      original_test <- if (identical(context$snapshot$mode,"dual")) test_raw() else original_train
      list(train=baseline_original_rows(frames$train,original_train),
           test=baseline_original_rows(frames$test,original_test))
    })
    evaluation_data <- reactive({
      frames <- evaluation_frames()
      req(input$rsf_time,input$rsf_event)
      list(frames=frames,
        outcomes=list(train=rsf_outcome(frames$train,input$rsf_time,input$rsf_event,"Training"),
                      test=rsf_outcome(frames$test,input$rsf_time,input$rsf_event,"Test")),
        groups=evaluation_groups(evaluation_original()$test))
    })
    observeEvent(rsf_context(), {
      frames <- evaluation_frames(); columns <- intersect(names(frames$train),names(frames$test))
      choose <- function(id,preferred) {
        old <- isolate(input[[id]]); found <- intersect(preferred,columns)
        selected <- if (length(old) && old %in% columns) old else if(length(found)) found[1] else ""
        updateSelectInput(session,id,choices=c("Choose column"="",stats::setNames(columns,columns)),selected=selected)
      }
      choose("rsf_time",c("time","followup_months","PERMTH_EXM","permth_exm"))
      choose("rsf_event",c("status","death_event","MORTSTAT"))
    })
    observeEvent(list(evaluation_frames(),input$rsf_time,input$rsf_event), {
      frames <- evaluation_frames()
      columns <- intersect(names(frames$train),names(frames$test))
      blocked <- union(rsf_forbidden_predictors(frames$train,input$target_col,input$rsf_time,input$rsf_event),
                       rsf_forbidden_predictors(frames$test,input$target_col,input$rsf_time,input$rsf_event))
      columns <- setdiff(columns,blocked)
      columns <- columns[vapply(columns,function(field)
        is.numeric(frames$train[[field]]) && is.numeric(frames$test[[field]]),logical(1))]
      shinyWidgets::updatePickerInput(session,"custom_set_features",choices=columns,
        selected=intersect(isolate(input$custom_set_features),columns))
    })
    add_custom_set <- function() {
      name <- trimws(input$custom_set_name)
      if (length(name)!=1L || !nzchar(name) || nchar(name)>60) stop("Enter a set name (1-60 characters).")
      features <- sort(unique(as.character(input$custom_set_features))); frames <- evaluation_frames()
      survival_predictor_frames(frames$train,frames$test,features,input$target_col,input$rsf_time,input$rsf_event)
      label <- paste0("Custom: ",name); sets <- custom_sets(); sets[[label]] <- features
      custom_sets(sets)
      label
    }
    output$custom_set_status <- renderText(custom_message())

    model_requests <- reactive({
      data <- evaluation_data(); sets <- evaluation_sets()
      methods <- names(sets)
      parameters <- list(RF=rsf_parameters(trees=input$rsf_trees,depth=input$rsf_depth),
                         Xsurv=xsurv_parameters(rounds=input$xsurv_rounds))
      requests <- list()
      for (algorithm in names(parameters)) for (method in methods) {
        features <- sort(unique(sets[[method]]))
        key <- evaluation_fit_key(algorithm,parameters[[algorithm]],features,data$frames,
          data$outcomes,data$groups,input$target_col)
        requests[[length(requests)+1L]] <- list(algorithm=algorithm,method=method,
          label=paste0(algorithm,": ",method),features=features,parameters=parameters[[algorithm]],key=key)
      }
      requests
    })
    train_requested <- function(algorithm, methods=NULL) {
      message <- if(algorithm=="RF") rsf_message else xsurv_message
      message("Training...")
      tryCatch({
        requests <- Filter(function(r)r$algorithm==algorithm,model_requests())
        if (!is.null(methods)) requests <- Filter(function(r)r$method %in% methods,requests)
        if (!length(requests)) stop("Run feature selection first, or enter a custom set.")
        data <- evaluation_data(); trained <- reused <- 0L
        withProgress(message=paste("Training",algorithm),value=0,{
          for(request in requests) {
            setProgress(detail=request$method)
            result <- evaluation_cached_fit(fit_cache,request$key,function() {
              fitter <- if(algorithm=="RF") fit_survival_rf else fit_survival_xsurv
              fit <- fitter(data$frames$train,data$frames$test,request$features,input$target_col,
                input$rsf_time,input$rsf_event,request$parameters)
              list(fit=fit,scores=evaluation_scores(fit,data$outcomes$test,data$groups))
            })
            if(result$reused) reused <- reused+1L else trained <- trained+1L
            cache_revision(isolate(cache_revision())+1L); incProgress(1/length(requests))
          }
        })
        message(paste0(trained," trained; ",reused," reused."))
      },error=function(e) { message(conditionMessage(e));showNotification(conditionMessage(e),type="error",duration=NULL) })
    }
    baseline_spec <- reactive({
      original <- evaluation_original(); data <- evaluation_data()
      for(field in c(input$rsf_time,input$rsf_event)) {
        original$train[[field]] <- data$frames$train[[field]]
        original$test[[field]] <- data$frames$test[[field]]
      }
      list(frames=original,time=input$rsf_time,event=input$rsf_event,unit=input$rsf_time_unit)
    })
    baseline_key <- reactive(digest::digest(list("mortality_baselines_v1",baseline_spec()),algo="xxhash64"))
    evaluate_baselines <- function() {
      baseline_message("Calculating...")
      tryCatch({
        spec <- baseline_spec(); data <- evaluation_data()
        result <- evaluation_cached_fit(fit_cache,baseline_key(),function() {
          fits <- calculate_mortality_baselines(spec$frames$train,spec$frames$test,spec$time,spec$event,spec$unit)
          lapply(fits,function(fit)list(fit=fit,scores=evaluation_scores(fit,data$outcomes$test,data$groups)))
        })
        cache_revision(isolate(cache_revision())+1L)
        warnings <- result$value[[2]]$fit$warnings
        baseline_message(if(length(warnings)) paste(warnings,collapse="; ") else if(result$reused) "Reused both comparators." else "Calculated both comparators.")
      },error=function(e) { baseline_message(conditionMessage(e));showNotification(conditionMessage(e),type="error",duration=NULL) })
    }
    observeEvent(input$evaluate_models, {
      train_requested("RF")
      train_requested("Xsurv")
      evaluate_baselines()
    })
    output$evaluation_status <- renderText({
      if (identical(rsf_message(),"Not trained.") && identical(xsurv_message(),"Not trained.") &&
          identical(baseline_message(),"Not calculated.")) return("")
      paste("RF:",rsf_message(),"| Xsurv:",xsurv_message(),"|",baseline_message())
    })
    observeEvent(input$train_custom_set, {
      custom_message("Training...")
      tryCatch({
        label <- add_custom_set()
        # Request only this set. Other fits and comparators are untouched.
        train_requested("RF",label)
        train_requested("Xsurv",label)
        custom_message(paste("RF:",rsf_message(),"| Xsurv:",xsurv_message()))
      },error=function(e) {
        custom_message(conditionMessage(e));showNotification(conditionMessage(e),type="error")
      })
    })
    model_entries <- reactive({
      cache_revision()
      lapply(model_requests(),function(request) {
        value <- if(exists(request$key,envir=fit_cache,inherits=FALSE)) get(request$key,envir=fit_cache) else list(fit=NULL,scores=NULL)
        c(request,value)
      })
    })
    evaluation_entries <- reactive({
      entries <- model_entries()
      key <- baseline_key()
      baselines <- if(exists(key,envir=fit_cache,inherits=FALSE)) get(key,envir=fit_cache) else
        stats::setNames(list(list(fit=NULL),list(fit=NULL)),c("Levine Clinical PhenoAge","BioAge modified PhenoAge"))
      for(label in names(baselines)) entries[[length(entries)+1L]] <- c(list(label=label,key=paste0(key,label)),baselines[[label]])
      entries
    })

    extra_projection_cache <- new.env(parent=emptyenv())
    extra_test_uploads <- reactive({
      files <- input$extra_test_files
      if (is.null(files) || !nrow(files)) return(list())
      labels <- make.unique(as.character(files$name))
      lapply(seq_len(nrow(files)), function(i) tryCatch({
        data <- utils::read.csv(files$datapath[i],check.names=FALSE)
        if (anyDuplicated(names(data))) stop("Duplicate column names.")
        list(label=labels[i],test=data)
      }, error=function(e) list(label=labels[i],error=conditionMessage(e))))
    })
    evaluation_batches <- reactive({
      primary <- evaluation_data()
      batches <- list(list(label="", entries=evaluation_entries(),
        outcome=primary$outcomes$test,groups=primary$groups,
        frames=evaluation_frames(),original=evaluation_original()))
      for (upload in extra_test_uploads()) {
        batch <- tryCatch({
          if (!is.null(upload$error)) stop(upload$error)
          test <- upload$test
          outcome <- rsf_outcome(test,input$rsf_time,input$rsf_event,"Extra test")
          errors <- character()
          entries <- lapply(evaluation_entries(),function(entry) {
            key <- digest::digest(list(entry$key,test,input$rsf_time,input$rsf_event),algo="xxhash64")
            projected <- if (is.null(entry$fit)) entry else tryCatch(evaluation_cached_fit(extra_projection_cache,key,function() {
              train <- if (is.null(entry$algorithm)) evaluation_original()$train else evaluation_frames()$train
              evaluation_project(entry,train,test,input$target_col,input$rsf_time,input$rsf_event)
            })$value,error=function(e) {
              errors <<- c(errors,paste(entry$label,conditionMessage(e),sep=": "))
              entry$fit <- NULL; entry$scores <- NULL; entry
            })
            projected$label <- entry$label
            projected$key <- paste0(key,":",upload$label)
            projected
          })
          list(label=upload$label,entries=entries,outcome=outcome,groups=evaluation_groups(test),
            frames=list(train=evaluation_frames()$train,test=test),
            original=list(train=evaluation_original()$train,test=test),model_errors=unique(errors))
        },error=function(e) list(label=upload$label,error=conditionMessage(e)))
        batches[[length(batches)+1L]] <- batch
      }
      batches
    })
    output$extra_test_status <- renderText({
      batches <- evaluation_batches()[-1L]
      messages <- unlist(lapply(batches,function(b) {
        errors <- c(b$error,b$model_errors)
        if (length(errors)) paste(b$label,paste(errors,collapse="; "),sep=": ")
      }))
      paste(messages,collapse="\n")
    })
    combined_evaluation_table <- function(charts=FALSE,shap=FALSE) {
      tables <- lapply(evaluation_batches(),function(batch) {
        if (!is.null(batch$error)) return(NULL)
        table <- evaluation_table(batch$entries,batch$outcome,batch$groups,charts,shap)
        if (nzchar(batch$label)) table$Group <- paste(batch$label,table$Group,sep=" | ")
        table
      })
      do.call(rbind,tables)
    }

    shap_cache <- new.env(parent = emptyenv())
    selected_shap <- reactiveVal(NULL)
    observeEvent(input$evaluation_shap_cell, {
      for (batch in evaluation_batches()) {
      if (!is.null(batch$error)) next
      groups <- batch$groups
      for (entry in batch$entries) for (group in names(groups)) {
        token <- evaluation_chart_token(entry, group)
        if (!identical(token, input$evaluation_shap_cell) ||
            is.null(entry$fit) || !isTRUE(is.finite(entry$scores[[group]]))) next
        label <- paste(c(entry$label,if(nzchar(batch$label)) batch$label,group), collapse = " | ")
        selected_shap(NULL)
        showModal(shiny::modalDialog(title = paste("SHAP", label, sep = " | "),
          size = "l", easyClose = TRUE, shiny::textOutput("shap_status"),
          shinycssloaders::withSpinner(shiny::plotOutput("shap_plot", height = "460px"), type = 6),
          footer = shiny::modalButton("Close")))
        tryCatch({
          result <- evaluation_cached_fit(shap_cache, token, function() {
            frames <- if (is.null(entry$algorithm)) batch$original else batch$frames
            withProgress(message = "Calculating SHAP", value = 0.5,
              survival_shap(entry$fit, entry$algorithm, frames$train, frames$test, groups[[group]]))
          })
          selected_shap(list(label = label, explanation = result$value))
        }, error = function(e) selected_shap(list(error = conditionMessage(e))))
        return()
      }
      }
      showNotification("Click a current C-index score to calculate SHAP.", type = "message")
    })
    output$shap_status <- renderText({
      selection <- selected_shap()
      req(selection)
      if (is.null(selection$error)) paste(nrow(selection$explanation$values), "test patients.")
    })
    output$shap_plot <- renderPlot({
      selection <- selected_shap()
      req(selection)
      validate(need(is.null(selection$error), selection$error))
      print(survival_shap_plot(selection$explanation, selection$label))
    })

    output$evaluation_cindex <- DT::renderDT({
      evaluation_datatable(combined_evaluation_table(shap=TRUE), shap = TRUE)
    },server=FALSE)
    output$evaluation_charts <- DT::renderDT({
      evaluation_datatable(combined_evaluation_table(charts=TRUE),TRUE)
    },server=FALSE)
    observeEvent(input$evaluation_chart_cell, {
      found <- NULL
      for(batch in evaluation_batches()) {
      if (!is.null(batch$error)) next
      for(entry in batch$entries) for(group in names(batch$groups)) {
        token <- evaluation_chart_token(entry,group)
        if(identical(token,input$evaluation_chart_cell) && !is.null(entry$fit)) found <- list(key=entry$key,group=group,label=entry$label,batch=batch$label)
      }
      }
      if(is.null(found)) {showNotification("Chart changed. Click the current table cell.",type="message");return()}
      selected_chart(found)
      showModal(shiny::modalDialog(title=paste(c(found$label,if(nzchar(found$batch)) found$batch,found$group),collapse=" | "),size="l",easyClose=TRUE,
        shiny::plotOutput("evaluation_km",height="520px"),shiny::tableOutput("evaluation_group_counts"),
        shiny::tags$small("N = test participants. Deaths = recorded deaths during follow-up; no fixed time horizon."),
        footer=shiny::modalButton("Close")))
    })
    chart_data <- reactive({
      selection <- selected_chart();req(selection)
      batches <- Filter(function(b) identical(b$label,selection$batch),evaluation_batches())
      req(length(batches)==1L)
      batch <- batches[[1L]]
      entries <- Filter(function(e)identical(e$key,selection$key)&&identical(e$label,selection$label)&&!is.null(e$fit),batch$entries)
      validate(need(length(entries)>0,"Settings changed. Click the current Chart cell."))
      evaluation_chart_data(entries[[1]]$fit,batch$outcome,batch$groups[[selection$group]])
    })
    output$evaluation_group_counts <- renderTable(chart_data()$counts,rownames=FALSE,digits=0)
    output$evaluation_km <- renderPlot({
      print(evaluation_km_plot(chart_data(),input$rsf_time_unit))
    })
  },envir=envir)
}
