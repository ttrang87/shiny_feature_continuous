# Package loading and app-wide configuration. No user data belongs here.

# Tetrad needs Java 21+. On this Windows machine the Oracle launcher appears
# earlier on PATH than the installed JDK 21, so prefer the JDK for this R
# process only. This does not change system environment settings.
if (.Platform$OS.type == "windows") {
  jdk21 <- "C:/Program Files/Java/jdk-21"
  if (file.exists(file.path(jdk21, "bin", "java.exe"))) {
    Sys.setenv(JAVA_HOME = jdk21,
               PATH = paste(file.path(jdk21, "bin"), Sys.getenv("PATH"),
                            sep = .Platform$path.sep))
  }
}
# GFCI runs through Tetrad/Java. causalDisco reads java.heap.size or
# JAVA_HEAP_SIZE before rJava initializes (not java.parameters). Setting both
# makes the requested heap explicit across local and deployed R sessions.
options(java.heap.size = "6g")
Sys.setenv(JAVA_HEAP_SIZE = "6g")
# ========================================================================

library(shiny)
library(DT)

library(shinyjs)
library(mice)
library(shinyWidgets)
library(shinyalert)
library(shinycssloaders)

# Allow uploads up to 200 MiB.
options(shiny.maxRequestSize = 200 * 1024^2)

# Register handlers in the calling Shiny session; never share user state globally.
register_setup <- function(envir) {
  evalq({
    # Per-session state. NULL means not run; character(0) means a valid empty selection.
    # Loaded inside server(), so users never share reactive values.
    # ========================================================================

    # --- Store data and mappings ---
    data_raw <- reactiveVal(NULL)
    data_uploaded_original <- reactiveVal(NULL)
    train_raw <- reactiveVal(NULL)
    test_raw <- reactiveVal(NULL)
    processed_data <- reactiveVal(NULL)
    processed_train <- reactiveVal(NULL)
    processed_test <- reactiveVal(NULL)
    upload_mode <- reactiveVal("single")
    target_mapping <- reactiveVal(NULL)
    applied_predictors <- reactiveVal(character(0)) # store currently applied predictor set
    target_unique_values <- reactiveVal(NULL)
    # Reactive value to hold data for mapper
    data_reactive <- reactiveVal(NULL)
    data_preview_trigger <- reactiveVal(0)

    # Progressive upload state. The preview is available before the full
    # dataset is published to preprocessing and modelling handlers.
    data_loading <- reactiveVal(FALSE)

    data_load_rows <- reactiveVal(0L)

    data_load_token <- reactiveVal(0L)

    upload_preview_data <- reactiveVal(NULL)

    test_upload_preview_data <- reactiveVal(NULL)

    # Initialize column mapper module
    mapper <- columnMapperServer("mapper", data_reactive)
    rv <- reactiveValues(
      selection = NULL,
      split_data = NULL,
      split_snapshot = NULL
    )
  }, envir = envir)
}
