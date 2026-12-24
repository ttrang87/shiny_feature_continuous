# Presentation/caching only. Survival fitting and metric formulas live in the
# existing backend modules and are unchanged by the compact evaluation UI.
evaluation_groups <- function(test) {
  age <- chronological_age(test)
  rows <- list(Overall=seq_len(nrow(test)),
    `18-34`=which(is.finite(age)&age>=18&age<35),
    `35-49`=which(is.finite(age)&age>=35&age<50),
    `50-64`=which(is.finite(age)&age>=50&age<65),
    `65+`=which(is.finite(age)&age>=65))
  sex_field <- intersect(c("gender","sex","RIAGENDR"),names(test))
  if(length(sex_field)) {
    sex <- tolower(as.character(test[[sex_field[1]]]))
    rows$Male <- which(sex %in% c("1","male","m"))
    rows$Female <- which(sex %in% c("2","female","f"))
  }
  if(is_bioage_data(test)) {
    rows[["Non-Hispanic White"]] <- which(test$race==1)
    rows[["Non-Hispanic Black"]] <- which(test$race==2)
    rows[["Hispanic and other"]] <- which(test$race==3)
  } else if("RIDRETH1" %in% names(test)) {
    rows[["Non-Hispanic White"]] <- which(test$RIDRETH1==3)
    rows[["Non-Hispanic Black"]] <- which(test$RIDRETH1==4)
    rows[["Hispanic and other"]] <- which(test$RIDRETH1 %in% c(1,2,5))
  }
  rows
}

evaluation_fit_key <- function(algorithm,parameters,features,frames,outcomes,groups,target) {
  # Names of other feature sets are intentionally absent. Adding a custom set
  # cannot invalidate completed fits. Sort features so identical sets share a fit.
  features <- sort(unique(features))
  digest::digest(list(version=1L,algorithm=algorithm,parameters=parameters,
    target=target,train=frames$train[,features,drop=FALSE],
    test=frames$test[,features,drop=FALSE],outcomes=outcomes,groups=groups),algo="xxhash64")
}

evaluation_cached_fit <- function(cache,key,fit) {
  if(exists(key,envir=cache,inherits=FALSE))
    return(list(value=get(key,envir=cache,inherits=FALSE),reused=TRUE))
  value <- fit()
  assign(key,value,envir=cache)
  list(value=value,reused=FALSE)
}

evaluation_scores <- function(fit,outcome,groups) {
  vapply(groups,function(rows) {
    if(length(rows)<2L) return(NA_real_)
    rsf_cindex(outcome[rows,,drop=FALSE],fit$risk[rows])
  },numeric(1))
}

evaluation_chart_token <- function(entry,group) {
  digest::digest(list(entry$key,entry$label,group),algo="xxhash64")
}

evaluation_table <- function(entries,outcome,groups,charts=FALSE,shap=FALSE) {
  table <- data.frame(Group=names(groups),
    N=vapply(groups,length,integer(1)),
    Deaths=vapply(groups,function(rows)sum(outcome$event[rows]),numeric(1)),check.names=FALSE)
  for(entry in entries) {
    cells <- rep("\u2014",length(groups))
    if(!is.null(entry$fit)) {
      if(charts) {
        for(i in seq_along(groups)) if(length(groups[[i]]) && !is.null(entry$fit$groups)) {
          token <- evaluation_chart_token(entry,names(groups)[i])
          cells[i] <- paste0('<a href="#" onclick="Shiny.setInputValue(\'evaluation_chart_cell\',\'',token,
            '\',{priority:\'event\'});return false;">Chart</a>')
        }
        if (!is.null(entry$fit$group_error))
          cells[] <- paste0('<span title="',htmltools::htmlEscape(entry$fit$group_error,attribute=TRUE),'">\u2014</span>')
      } else {
        score <- entry$scores
        cells[is.finite(score)] <- sprintf("%.4f",score[is.finite(score)])
        if (shap) for (i in which(is.finite(score))) {
          token <- evaluation_chart_token(entry, names(groups)[i])
          cells[i] <- sprintf('<button type="button" class="btn btn-link btn-xs evaluation-shap-cell" title="Show SHAP" onclick="Shiny.setInputValue(\'evaluation_shap_cell\',\'%s\',{priority:\'event\'});">%s</button>',
                              token, cells[i])
        }
      }
    }
    table[[entry$label]] <- cells
  }
  table
}

evaluation_chart_data <- function(fit,outcome,rows) {
  if(!length(rows)) stop("This group has no test patients.")
  if(is.null(fit$groups)) stop(if(!is.null(fit$group_error))fit$group_error else "Risk groups are unavailable.")
  data <- data.frame(outcome[rows,,drop=FALSE],risk_group=fit$groups[rows])
  list(km=survival::survfit(survival::Surv(time,event)~risk_group,data=data),
    counts=data.frame(Risk=levels(data$risk_group),
      N=as.integer(table(data$risk_group)),
      Deaths=vapply(levels(data$risk_group),function(g)as.integer(sum(data$event[data$risk_group==g])),integer(1))))
}

# Same Kaplan-Meier estimates, using the palette and clean style in Xsurv's README.
evaluation_km_plot <- function(chart,time_unit) {
  fit <- chart$km
  sizes <- if(is.null(fit$strata)) length(fit$time) else as.integer(fit$strata)
  labels <- if(is.null(fit$strata)) chart$counts$Risk[chart$counts$N > 0L] else sub("^risk_group=","",names(fit$strata))
  end <- cumsum(sizes); start <- c(1L,head(end,-1L)+1L)
  curves <- do.call(rbind,lapply(seq_along(sizes),function(i) {
    rows <- seq.int(start[i],end[i])
    data.frame(time=c(0,fit$time[rows]),survival=c(1,fit$surv[rows]),
      risk=labels[i],censored=c(FALSE,fit$n.censor[rows]>0))
  }))
  curves$risk <- factor(curves$risk,levels=c("High","Medium","Low"))
  last_time <- max(curves$time)
  ticks <- pretty(c(0,last_time),n=5)
  ticks <- if(last_time > 0) c(0,ticks[ticks > 0 & ticks < last_time*.95],last_time) else 0
  base_theme <- ggplot2::theme_classic(base_size=15)
  legend_position <- if (package_version(getNamespaceVersion("ggplot2")) >= "3.5.0")
    ggplot2::theme(legend.position="inside",legend.position.inside=c(.82,.86)) else
    ggplot2::theme(legend.position=c(.82,.86))
  ggplot2::ggplot(curves,ggplot2::aes(x=time,y=survival,color=risk))+
    ggplot2::geom_step(linewidth=1.25)+
    ggplot2::geom_point(data=curves[curves$censored,,drop=FALSE],shape=3,size=1.5,
      stroke=.5,show.legend=FALSE)+
    ggplot2::scale_color_manual(values=c(High="coral",Medium="burlywood1",Low="cadetblue1"),
      labels=c(High="High risk",Medium="Medium risk",Low="Low risk"),drop=TRUE)+
    ggplot2::scale_x_continuous(breaks=ticks)+
    ggplot2::scale_y_continuous(limits=c(0,1),breaks=seq(0,1,.25))+
    ggplot2::labs(x=paste0("Follow-up (",tolower(time_unit),")"),y="Survival probability",color=NULL)+
    base_theme+legend_position+
    ggplot2::theme(legend.background=ggplot2::element_rect(fill="white",color=NA),
      axis.text=ggplot2::element_text(color="black"),plot.margin=ggplot2::margin(15,20,10,10))
}

evaluation_datatable <- function(table,charts=FALSE,shap=FALSE) {
  if (!charts) {
    shaded <- which(seq_len(ncol(table)) >= 4L & seq_len(ncol(table)) %% 2L == 0L) - 1L
    columns <- list(list(targets="_all", className="dt-right"))
    if (length(shaded))
      columns <- c(list(list(targets=shaded, className="dt-right evaluation-score-shaded")), columns)
    return(DT::datatable(table, rownames=FALSE, escape=if(shap) 1:3 else TRUE,
      colnames=if(shap) htmltools::htmlEscape(names(table)) else names(table),
      class="compact stripe hover evaluation-cindex-table",
      options=list(dom="t", paging=FALSE, ordering=FALSE, scrollX=TRUE,
        columnDefs=columns)))
  }
  # Only generated Chart links are HTML. Escape custom column names and labels.
  if(charts) table$Group <- htmltools::htmlEscape(table$Group)
  widget <- DT::datatable(table,rownames=FALSE,escape=!charts,
    colnames=if(charts)htmltools::htmlEscape(names(table)) else names(table),
    options=list(dom="t",paging=FALSE,ordering=FALSE,scrollX=TRUE,
      autoWidth=TRUE,columnDefs=list(list(className="dt-left",targets="_all"))))
  # Model columns alternate in color; metadata columns retain their normal style.
  if(ncol(table)>3L) {
    shaded <- names(table)[seq.int(4L,ncol(table),by=2L)]
    widget <- DT::formatStyle(widget,shaded,backgroundColor="#eaf1f8")
  }
  widget
}

parse_custom_features <- function(value) {
  if(is.null(value)||!nzchar(trimws(value)))return(character())
  value <- sub("^c\\s*\\(","",trimws(value));value<-sub("\\)\\s*$","",value)
  fields <- trimws(unlist(strsplit(value,"[,;\t\r\n]+")))
  fields <- gsub("^[`'\"]|[`'\"]$","",fields)
  sort(unique(fields[nzchar(fields)]))
}

# Project an existing fit only; extra test files never enter fitting or CV.
evaluation_project <- function(entry, train, test, target, time_col, event_col) {
  fit <- entry$fit
  if (is.null(fit)) return(entry)
  outcome <- rsf_outcome(test, time_col, event_col, "Extra test")
  if (!is.null(entry$algorithm)) {
    x <- survival_predictor_frames(train, test, fit$features, target, time_col, event_col)
    risk <- if (entry$algorithm == "RF")
      as.numeric(predict(fit$model, newdata=x$test, perf.type="none", nthread=2L)$predicted) else
      as.numeric(predict(fit$model, as.matrix(x$test), outputmargin=TRUE))
    grouping <- tryCatch(list(groups=if (entry$algorithm == "Xsurv")
      xsurv_test_groups(fit$model, x$train, x$test) else rsf_risk_groups(risk, fit$cutoffs),
      group_error=NULL), error=function(e) list(groups=NULL, group_error=conditionMessage(e)))
  } else {
    values <- function(data) {
      data <- mortality_baseline_inputs(data)
      if (isTRUE(fit$shap_log_crp)) data$crp <- log(data$crp)
      x <- as.matrix(data[,names(fit$shap_weights),drop=FALSE])
      if (any(!is.finite(x))) stop("Comparator inputs must be complete and in original clinical units.")
      as.numeric(x %*% fit$shap_weights)
    }
    # Recover the fitted constant from the saved training linear predictor.
    constant <- fit$train_risk - values(train)
    if (any(!is.finite(constant)) || diff(range(constant)) > 1e-6)
      stop("Saved comparator coefficients do not match its training scores.")
    risk <- values(test) + mean(constant)
    grouping <- tryCatch(list(groups=rsf_risk_groups(exp(risk),fit$cutoffs),group_error=NULL),
      error=function(e) list(groups=NULL,group_error=conditionMessage(e)))
  }
  fit$risk <- risk
  fit$groups <- grouping$groups
  fit$group_error <- grouping$group_error
  fit$test_n <- nrow(test)
  entry$fit <- fit
  entry$scores <- evaluation_scores(fit,outcome,evaluation_groups(test))
  entry
}
