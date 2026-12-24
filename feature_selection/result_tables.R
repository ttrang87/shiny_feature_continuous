# Graph display and the direct-neighbor summary for continuous outcomes.

continuous_feature_summary <- function(selection) {
  methods <- c(rfci = "RFCI", ges = "GES", gfci = "GFCI")
  if ("dag_gnn" %in% names(selection)) methods <- c(methods, dag_gnn = "DAG-GNN")
  features <- sort(unique(as.character(unlist(lapply(selection[names(methods)], `[[`, "features"),
                                               use.names = FALSE))))
  result <- data.frame(Feature = features, stringsAsFactors = FALSE)
  for (method in names(methods)) {
    # Direction and endpoint marks are useful when building the selection, but
    # the final summary only needs to say whether a feature is directly linked
    # to the outcome by each method.
    neighbors <- unique(as.character(selection[[method]]$neighbors$Feature))
    result[[methods[[method]]]] <- if (method == "dag_gnn" && is.null(selection[[method]])) {
      rep("—", length(features))
    } else ifelse(features %in% neighbors, "Yes", "")
  }
  result$Selected_By <- rowSums(as.matrix(result[, unname(methods), drop = FALSE]) == "Yes")
  result[order(-result$Selected_By, result$Feature), , drop = FALSE]
}

causal_graph_widget <- function(result, outcome_col, full_graph = TRUE) {
  # Include every learned node and edge, including isolated nodes. Deriving
  # node ids from the edge list as well makes the display resilient to graph
  # backends that return incomplete node metadata.
  edges <- as.data.frame(result$edges, stringsAsFactors = FALSE)
  if (!all(c("from", "edge", "to") %in% names(edges))) {
    edges <- data.frame(from = character(), edge = character(), to = character())
  } else {
    edges <- edges[, c("from", "edge", "to"), drop = FALSE]
    edges[] <- lapply(edges, as.character)
    edges <- edges[stats::complete.cases(edges[, c("from", "to")]) &
                     nzchar(trimws(edges$from)) & nzchar(trimws(edges$to)), , drop = FALSE]
  }

  # Dense causal graphs are difficult to read and manipulate. Start with the
  # outcome's direct connections; the UI provides an opt-in full-network view.
  if (!isTRUE(full_graph) && nrow(edges)) {
    edges <- edges[edges$from == outcome_col | edges$to == outcome_col, , drop = FALSE]
  }
  node_ids <- unique(c(as.character(result$nodes), edges$from, edges$to, outcome_col))
  if (!isTRUE(full_graph)) {
    node_ids <- unique(c(edges$from, edges$to, outcome_col))
  }
  node_ids <- node_ids[!is.na(node_ids) & nzchar(trimws(node_ids))]
  nodes <- data.frame(id = node_ids, stringsAsFactors = FALSE)

  # Root the hierarchy at the outcome and place each node on its shortest
  # undirected-distance layer. This keeps cycles and uncertain directions from
  # producing an arbitrary or compressed hierarchy.
  levels <- stats::setNames(rep(NA_integer_, length(node_ids)), node_ids)
  if (outcome_col %in% node_ids) levels[[outcome_col]] <- 0L
  frontier <- outcome_col
  while (length(frontier)) {
    next_nodes <- unique(unlist(lapply(frontier, function(node) {
      c(edges$to[edges$from == node], edges$from[edges$to == node])
    }), use.names = FALSE))
    next_nodes <- intersect(next_nodes, names(levels)[is.na(levels)])
    if (!length(next_nodes)) break
    levels[next_nodes] <- levels[[frontier[[1]]]] + 1L
    frontier <- next_nodes
  }
  outer_level <- if (any(!is.na(levels))) max(levels, na.rm = TRUE) + 1L else 0L
  levels[is.na(levels)] <- outer_level
  nodes$level <- unname(levels[nodes$id])
  nodes$label <- nodes$id
  nodes$color <- ifelse(nodes$id == outcome_col, "#e6b42c", "#72a7d7")
  nodes$shape <- ifelse(nodes$id == outcome_col, "diamond", "dot")
  nodes$size <- ifelse(nodes$id == outcome_col, 30, 17)
  nodes$borderWidth <- ifelse(nodes$id == outcome_col, 3, 1.5)
  nodes$title <- ifelse(nodes$id == outcome_col,
                        paste0("Outcome: ", nodes$id),
                        paste0("Predictor: ", nodes$id))

  if (nrow(edges)) {
    # Definite arrowheads are drawn; labels retain the package's exact
    # PAG/CPDAG marks, including uncertain circle endpoints.
    edge_marks <- edges$edge
    edges$arrows <- ifelse(edge_marks == "-->", "to",
                     ifelse(edge_marks == "<--", "from",
                     ifelse(edge_marks == "<->", "to,from",
                     ifelse(edge_marks == "o->", "to",
                     ifelse(edge_marks == "<-o", "from", "")))))
    # Keep endpoint marks available on hover without painting text over every
    # edge. The full labels were the main source of visual clutter.
    edges$title <- paste(edges$from, edge_marks, edges$to)
    touches_outcome <- edges$from == outcome_col | edges$to == outcome_col
    edges$color <- ifelse(touches_outcome, "#d18d00", "#94a3b8")
    edges$width <- ifelse(touches_outcome, 3, 1.25)
    edges$dashes <- grepl("o", edge_marks, fixed = TRUE)
  }
  visNetwork::visNetwork(nodes, edges, width = "100%", height = "820px") |>
    visNetwork::visNodes(font = list(size = 14, face = "Inter, Arial, sans-serif",
                                     color = "#172033"),
                         shadow = list(enabled = TRUE, size = 5, x = 1, y = 2)) |>
    visNetwork::visEdges(smooth = list(enabled = TRUE,
                                       type = "cubicBezier",
                                       forceDirection = "vertical",
                                       roundness = 0.35)) |>
    visNetwork::visOptions(highlightNearest = list(enabled = TRUE, degree = 1,
                                                    hover = TRUE),
                           nodesIdSelection = list(enabled = TRUE,
                                                   useLabels = TRUE,
                                                   main = "Find a node")) |>
    visNetwork::visInteraction(navigationButtons = TRUE, zoomView = TRUE,
                               dragView = TRUE, dragNodes = TRUE,
                               hover = TRUE, multiselect = TRUE,
                               keyboard = list(enabled = TRUE,
                                               bindToWindow = FALSE)) |>
    visNetwork::visHierarchicalLayout(
      direction = "UD",
      sortMethod = "directed",
      levelSeparation = 190,
      nodeSpacing = 190,
      treeSpacing = 280,
      blockShifting = TRUE,
      edgeMinimization = TRUE,
      parentCentralization = TRUE
    ) |>
    # With physics disabled, dragged nodes remain where the user leaves them.
    visNetwork::visPhysics(enabled = FALSE)
}

register_results <- function(envir) {
  evalq({
    output$rfci_graph <- visNetwork::renderVisNetwork({
      req(rv$selection)
      causal_graph_widget(rv$selection$rfci, input$target_col)
    })
    output$ges_graph <- visNetwork::renderVisNetwork({
      req(rv$selection)
      causal_graph_widget(rv$selection$ges, input$target_col)
    })
    output$gfci_graph <- visNetwork::renderVisNetwork({
      req(rv$selection)
      causal_graph_widget(rv$selection$gfci, input$target_col)
    })

    # htmlwidgets are initially measured while their Bootstrap tab is hidden.
    # Re-fit the active graph after the tab becomes visible so nodes cannot end
    # up outside a zero-width/zero-height canvas.
    observeEvent(list(input$main_tabs, rv$selection), {
      graph_id <- switch(input$main_tabs,
                         "RFCI" = "rfci_graph",
                         "GES" = "ges_graph",
                         "GFCI" = "gfci_graph",
                         NULL)
      if (is.null(graph_id) || is.null(rv$selection)) return()
      session$onFlushed(function() {
        visNetwork::visNetworkProxy(graph_id, session = session) |>
          visNetwork::visFit(animation = list(
            duration = 450, easingFunction = "easeInOutQuad"
          ))
      }, once = TRUE)
    }, ignoreInit = TRUE)

    feature_summary <- reactive({
      req(rv$selection)
      continuous_feature_summary(c(rv$selection, list(dag_gnn = dag_gnn_result())))
    })
    output$final_table <- renderDT({
      datatable(feature_summary(), rownames = FALSE,
                colnames = c("Feature", "RFCI", "GES", "GFCI", "DAG-GNN", "Selected by"),
                options = list(pageLength = 20, scrollX = FALSE,
                               autoWidth = TRUE,
                               columnDefs = list(
                                 list(className = "dt-center", targets = 1:5)
                               )))
    })
    output$download_final_table <- downloadHandler(
      filename = function() paste0("continuous_feature_selection_", Sys.Date(), ".csv"),
      content = function(file) write.csv(feature_summary(), file, row.names = FALSE)
    )
  }, envir = envir)
}
