source(if(file.exists('PostprocessingEvolution.R')) 'PostprocessingEvolution.R' else if(file.exists('inst/Shiny/PostprocessingEvolution.R')) 'inst/Shiny/PostprocessingEvolution.R' else system.file('Shiny','PostprocessingEvolution.R',package='FORGE4FLAME'))
# Independent scenario imports and compact, room-aligned comparisons.
pp_import_scenarios <- function(configs, cache_root, progress=function(...) NULL) {
  if(!'baseline' %in% names(configs) || length(configs)<2L)
    stop('Select a baseline folder and add at least one comparison scenario.')
  paths <- vapply(configs,function(x) normalizePath(x$path,mustWork=TRUE),character(1))
  if(anyDuplicated(paths)) stop('Each scenario, including the baseline, must use a different folder.')
  labels <- vapply(configs,`[[`,character(1),'label')
  if(anyDuplicated(labels)) stop('Scenario names must be unique.')
  result <- lapply(seq_along(configs),function(i) {
    config <- configs[[i]]
    store <- pp_import(paths[[i]],cache_root=cache_root,model_file=config$model_file,
      progress=function(done,total,label) progress(paste0(config$label,': ',done,'/',total,' — ',label)))
    list(label=config$label,store=store)
  })
  setNames(result,names(configs))
}
pp_scenario_rooms <- function(datasets) {
  maps <- lapply(datasets,function(dataset) {
    d <- dataset$store$mapping
    d <- d[!is.na(d$ID) & d$ID>=0 & !is.na(d$Name) & !is.na(d$CanvasID),,drop=FALSE]
    d$Key <- vapply(seq_len(nrow(d)),function(i)
      digest::digest(list(as.character(d$CanvasID[i]),as.character(d$Name[i])),algo='xxhash64'),character(1))
    # Repeated names on the same floor cannot be matched safely.
    d[!duplicated(d$Key) & !duplicated(d$Key,fromLast=TRUE),,drop=FALSE]
  })
  eligible <- names(maps)[vapply(maps,function(d) length(intersect(d$Key,maps$baseline$Key))>0,logical(1))]
  common <- if('baseline' %in% eligible) Reduce(intersect,lapply(maps[eligible],`[[`,'Key')) else character()
  catalog <- maps$baseline[maps$baseline$Key %in% common,,drop=FALSE]
  catalog$Label <- if(nrow(catalog)) paste0(catalog$Name,' (',catalog$CanvasID,')') else character()
  excluded <- vapply(datasets,function(d) nrow(d$store$mapping),integer(1))-length(common)
  names(excluded) <- vapply(datasets,`[[`,character(1),'label')
  list(maps=maps,catalog=catalog,excluded=excluded,incompatible=setdiff(names(maps),eligible))
}
pp_scenario_curve_label <- function(key, dataset, run=NULL) {
  if(key=='baseline') return('Baseline')
  if(is.null(run)) dataset$label else paste0(dataset$label,' — ',pp_outcome_run_label(run))
}
pp_scenario_results <- function(datasets, scenarios='All', seeds='All', rooms='All',
                                measure='peak', facet=FALSE, page=1L, separate_seeds=FALSE) {
  keys <- setdiff(names(datasets),'baseline')
  if(!'All' %in% scenarios) keys <- intersect(keys,scenarios)
  if(!length(keys)) stop('Select at least one loaded comparison scenario.')
  datasets <- datasets[c('baseline',keys)]
  room_info <- pp_scenario_rooms(datasets)
  catalog <- room_info$catalog
  if(!'All' %in% rooms) catalog <- catalog[catalog$Key %in% rooms,,drop=FALSE]
  if(!nrow(catalog)) stop('No unambiguous rooms shared by the selected scenarios and baseline. Check room names, floors and room mappings.')
  pages <- if(facet) ceiling(nrow(catalog)/6) else 1L
  page <- max(1L,min(pages,as.integer(page)))
  groups <- if(facet) {
    selected <- head(seq_len(nrow(catalog))[seq_len(nrow(catalog))>(page-1L)*6],6)
    setNames(lapply(catalog$Key[selected],identity),catalog$Label[selected])
  } else list('Selected room average'=catalog$Key)
  values <- curves <- individuals <- peaks <- references <- comparisons <- list()
  messages <- vapply(room_info$incompatible,function(key)
    paste(datasets[[key]]$label,'No unambiguous room mapping shared with baseline; scenario omitted.',sep=': '),character(1))
  datasets <- datasets[setdiff(names(datasets),room_info$incompatible)]
  for(room_label in names(groups)) {
    group <- groups[[room_label]]
    means <- list()
    for(key in names(datasets)) {
      dataset <- datasets[[key]];store <- dataset$store
      selected_runs <- NULL
      if(key!='baseline' && !'All' %in% seeds) {
        selected_runs <- vapply(Filter(function(r) paste(key,r$run_id,sep=':') %in% seeds,store$runs),`[[`,character(1),'Folder')
        if(!length(selected_runs)) next
      }
      mapping <- room_info$maps[[key]]
      ids <- as.character(mapping$ID[match(group,mapping$Key)])
      annotate <- function(d) {
        d$Scenario <- rep(dataset$label,nrow(d));d$Dataset <- rep(key,nrow(d));d$Room <- rep(room_label,nrow(d));d
      }
      safe <- function(expr) tryCatch(expr,error=function(e) {
        messages <<- c(messages,paste(dataset$label,room_label,conditionMessage(e),sep=': '));NULL
      })
      current <- safe(pp_outcomes(store,selected_runs,ids))
      if(!is.null(current)) {
        values[[paste(room_label,key)]] <- annotate(current)
        p <- current[current$Measure==measure & is.finite(current$Value),,drop=FALSE]
        labels <- setNames(vapply(store$runs,function(r) pp_scenario_curve_label(key,dataset,r),character(1)),
                           vapply(store$runs,`[[`,character(1),'Folder'))
        p$Curve <- unname(labels[p$Folder])
        if(key!='baseline') peaks[[paste(room_label,key)]] <- annotate(p)
      }
      if(separate_seeds && key!='baseline') {
        d <- safe(pp_outcome_seed_curves(store,selected_runs,ids,measure,outcomes=current))
        if(!is.null(d) && nrow(d)) {
          d$Curve <- paste0(dataset$label,' — ',d$Curve)
          individuals[[paste(room_label,key)]] <- annotate(d)
        }
      }
      mean <- safe(pp_mean_outcome(store,selected_runs,measure,rooms=ids,outcomes=current))
      if(!is.null(mean)) means[[key]] <- mean
    }
    if(!'baseline' %in% names(means)) {
      # Scenario curves remain inspectable even if the baseline lacks this channel.
      for(key in names(means)) {
        d <- means[[key]]$curve;d$Curve <- pp_scenario_curve_label(key,datasets[[key]])
        d$Dataset <- key;d$Room <- room_label
        curves[[paste(room_label,key)]] <- d
      }
      next
    }
    # Exclude incompatible scenarios before choosing the common sampling grid.
    compatible <- 'baseline'
    for(key in setdiff(names(means),'baseline')) {
      problem <- tryCatch({pp_compare_outcomes(means$baseline$reference,means[[key]]$reference,measure);NULL},
        error=function(e) conditionMessage(e))
      if(is.null(problem)) compatible <- c(compatible,key) else
        messages <- c(messages,paste(datasets[[key]]$label,room_label,problem,sep=': '))
    }
    means <- means[compatible]
    if(measure=='peak') {
      common_times <- Reduce(intersect,lapply(means,function(m) m$curve$Time))
      if(!length(common_times)) {
        messages <- c(messages,paste(room_label,'No common aerosol sample times across baseline and scenarios.'));next
      }
      means <- lapply(means,function(m) {
        m$curve <- m$curve[m$curve$Time %in% common_times,,drop=FALSE]
        m$reference$Value <- max(m$curve$Value)
        m$reference$Peak_time <- m$curve$Time[which.max(m$curve$Value)]
        m$reference$Samples_start <- min(common_times);m$reference$Samples_end <- max(common_times)
        m
      })
    }
    for(key in names(means)) {
      d <- means[[key]]$curve;d$Curve <- pp_scenario_curve_label(key,datasets[[key]])
      d$Dataset <- key;d$Room <- room_label
      curves[[paste(room_label,key)]] <- d
      if(key=='baseline') {
        b <- means[[key]]$reference;b$Room <- room_label;b$Curve <- 'Baseline'
        references[[room_label]] <- b
      } else {
        d <- pp_compare_outcomes(means$baseline$reference,means[[key]]$reference,measure)
        d$Scenario <- datasets[[key]]$label;d$Dataset <- key;d$Room <- room_label
        comparisons[[paste(room_label,key)]] <- d
      }
    }
  }
  list(values=pp_bind(values),curves=pp_bind(curves),individuals=pp_bind(individuals),
    peaks=pp_bind(peaks),references=pp_bind(references),comparisons=pp_bind(comparisons),
    messages=unique(messages),page=page,pages=pages,rooms=nrow(catalog),excluded=room_info$excluded)
}

# Snapshot prevalence on a shared physical-time grid. Aggregate in DuckDB before
# transferring to R; a seed with no usable agent log is never a zero trajectory.
pp_scenario_epidemic <- function(datasets,seeds='All',rooms='All',agents='All',
                                 interval=3600,facet_room=FALSE,facet_agent=FALSE,page=1L,progress=function(...)NULL) {
  info <- pp_scenario_rooms(datasets)
  catalog <- info$catalog
  if(!'All' %in% rooms) catalog <- catalog[catalog$Key %in% rooms,,drop=FALSE]
  if(!nrow(catalog)) stop('No matched rooms for epidemiological comparison.')
  pages <- if(facet_room) ceiling(nrow(catalog)/6) else 1L
  page <- max(1L,min(pages,as.integer(page)))
  if(facet_room) catalog <- catalog[seq_len(nrow(catalog)) %in% seq((page-1L)*6+1L,page*6),,drop=FALSE]
  messages <- paste('Unmatched or ambiguous rooms excluded:',paste(names(info$excluded),info$excluded,collapse=', '))
  runs <- list()
  for(key in names(datasets)) {
    store <- datasets[[key]]$store
    selected <- Filter(function(r) key=='baseline' || 'All' %in% seeds || paste(key,r$run_id,sep=':') %in% seeds,store$runs)
    available <- pp_runs(store,vapply(selected,`[[`,character(1),'Folder'),'agents')
    if(!length(selected)) next
    available <- Filter(function(r) r$Folder %in% vapply(selected,`[[`,character(1),'Folder'),available)
    if(key %in% info$incompatible) available <- list()
    if(length(available)<length(selected)) messages <- c(messages,paste(datasets[[key]]$label,
      length(selected)-length(available),'seed(s) omitted: unavailable agent data or room mapping.'))
    for(r in available) {
      bounds <- r$bounds[r$bounds$metric=='agents',,drop=FALSE]
      step <- as.numeric(store$model$starting$step)
      if(nrow(bounds)!=1L || !all(is.finite(c(bounds$lo,bounds$hi,step))) || step<=0) next
      runs[[paste(key,r$run_id)]] <- list(key=key,run=r,step=step,lo=bounds$lo*step,hi=bounds$hi*step)
    }
  }
  if(!length(runs)) stop('No available agent trajectories for these scenarios.')
  lo <- max(vapply(runs,`[[`,numeric(1),'lo')); hi <- min(vapply(runs,`[[`,numeric(1),'hi'))
  if(hi<lo) stop('Agent trajectories have no common observation interval.')
  native_step <- max(vapply(runs,`[[`,numeric(1),'step'))
  if(identical(interval,'auto')) interval <- native_step*max(1,ceiling((hi-lo)/(native_step*1999)))
  if(identical(interval,0) || identical(interval,0L)) interval <- native_step
  if(length(interval)!=1 || !is.finite(interval) || interval<=0) stop('Invalid time interval.')
  if((hi-lo)/interval>20000) stop('Too many time points; choose a coarser interval.')
  times <- unique(c(seq(lo,hi,by=interval),hi))
  states <- c('S','E','I','R','D')
  all_agents <- unique(unlist(lapply(datasets,function(d)names(d$store$model$agents))))
  selected_agents <- if('All' %in% agents) all_agents else intersect(all_agents,agents)
  if(!length(selected_agents)) stop('Select at least one available agent type.')
  room_labels <- if(facet_room) catalog$Label else 'Selected rooms (total)'
  agent_labels <- if(facet_agent) selected_agents else 'Selected agents (total)'
  if(length(times)*length(room_labels)*length(agent_labels)*length(states)*length(datasets)>2e6)
    stop('Too many comparison points; select fewer rooms/agents or a coarser interval.')
  accumulators <- list()
  for(run_index in seq_along(runs)) {
    item <- runs[[run_index]]
    progress(run_index-1L,length(runs),paste(datasets[[item$key]]$label,item$run$Folder,sep=' / '))
    key <- item$key;dataset <- datasets[[key]];store <- dataset$store
    map <- info$maps[[key]]; ids <- map$ID[match(catalog$Key,map$Key)]
    own_agents <- intersect(selected_agents,names(store$model$agents))
    absent_agents <- setdiff(selected_agents,own_agents)
    if(length(absent_agents)) messages <- c(messages,paste(dataset$label,'agent types not present:',paste(absent_agents,collapse=', ')))
    if(!length(own_agents)) {messages <- c(messages,paste(dataset$label,'has none of the selected agent types; omitted.'));next}
    # The same room/agent dimensions are completed per seed, only within coverage.
    room_sql <- if(facet_room) 'CAST(h.room_id AS VARCHAR)' else pp_quote(room_labels)
    agent_sql <- if(facet_agent) 'h.agent_type' else pp_quote(agent_labels)
    # Count interval starts (+1) and ends (-1), instead of joining every
    # requested time to every history row. Work scales with recorded changes.
    sql <- paste0('WITH selected AS (SELECT h.time*',item$step,' AS Start,
      h.next_time*',item$step,' AS Finish,',room_sql,' AS Room,',agent_sql,' AS Agent,
      h.disease_state AS State FROM simulation_log h WHERE h.y<>10000
      AND h.time*',item$step,'<=',hi,' AND (h.next_time*',item$step,'>',lo,' OR h.next_time IS NULL)
      AND h.room_id IN (',paste(pp_quote(as.character(ids)),collapse=','),')
      AND h.agent_type IN (',paste(pp_quote(own_agents),collapse=','),')),
      changes AS (SELECT Start AS Time,Room,Agent,State,1 AS Delta FROM selected
      UNION ALL SELECT Finish AS Time,Room,Agent,State,-1 AS Delta FROM selected WHERE Finish<=',hi,')
      SELECT Time,Room,Agent,State,sum(Delta) AS Delta FROM changes
      GROUP BY Time,Room,Agent,State HAVING sum(Delta)<>0 ORDER BY Time')
    d <- tryCatch(pp_sql(item$run$path,sql),error=function(e) {
      messages <<- c(messages,paste(dataset$label,item$run$Folder,conditionMessage(e),sep=': '));NULL
    })
    if(is.null(d)) next
    if(facet_room) d$Room <- catalog$Label[match(d$Room,as.character(ids))]
    acc <- accumulators[[key]]
    if(is.null(acc)) {
      groups <- expand.grid(Room=room_labels,Agent=if(facet_agent)own_agents else agent_labels,State=states,stringsAsFactors=FALSE)
      groups$Group <- seq_len(nrow(groups))
      grid <- expand.grid(Time=times,Room=room_labels,Agent=if(facet_agent)own_agents else agent_labels,State=states,stringsAsFactors=FALSE)
      acc <- list(groups=groups,grid=grid,N=0L,Mean=numeric(nrow(grid)),M2=numeric(nrow(grid)))
    }
    values <- numeric(nrow(acc$grid))
    d <- merge(d,acc$groups,by=c('Room','Agent','State'))
    for(index in split(seq_len(nrow(d)),d$Group)) {
      events <- d[index,,drop=FALSE];events <- events[order(events$Time),,drop=FALSE]
      values[seq_along(times)+(events$Group[1]-1L)*length(times)] <-
        c(0,cumsum(events$Delta))[findInterval(times,events$Time)+1L]
    }
    # Welford updates retain only the mean and second moment, not every seed grid.
    acc$N <- acc$N+1L
    delta <- values-acc$Mean
    acc$Mean <- acc$Mean+delta/acc$N
    acc$M2 <- acc$M2+delta*(values-acc$Mean)
    accumulators[[key]] <- acc
  }
  progress(length(runs),length(runs),'Preparing plots')
  mean <- pp_bind(lapply(names(accumulators),function(key) {
    acc <- accumulators[[key]];d <- acc$grid
    d$Dataset <- key;d$Scenario <- datasets[[key]]$label
    d$Mean <- acc$Mean;d$SD <- if(acc$N>1L) sqrt(pmax(0,acc$M2/(acc$N-1L))) else NA_real_
    d$N <- acc$N;d
  }))
  if(!nrow(mean)) stop(paste('No available curves.',paste(unique(messages),collapse=' ')))
  if(any(mean$N<2)) messages <- c(messages,'SD bands are unavailable where fewer than two seeds contribute.')
  list(mean=as.data.frame(mean),messages=unique(messages),start=lo,end=hi,interval=interval,page=page,pages=pages)
}

pp_epidemic_difference <- function(data) {
  by <- c('Time','Room','Agent','State')
  baseline <- data[data$Dataset=='baseline',c(by,'Mean'),drop=FALSE]
  names(baseline)[names(baseline)=='Mean'] <- 'Baseline_mean'
  if(!nrow(baseline)) stop('Baseline agent data are unavailable; cannot calculate differences.')
  d <- merge(data,baseline,by=by)
  if(!nrow(d)) stop('No matching baseline curves for these rooms and agent types.')
  d$Mean <- d$Mean-d$Baseline_mean
  d
}

pp_first_peak <- function(time,value,kind='local') {
  order <- order(time);time <- time[order];value <- value[order]
  if(!length(value) || !any(is.finite(value)) || max(value,na.rm=TRUE)<=0)
    return(c(Time=NA_real_,Value=NA_real_))
  if(kind=='maximum') {i <- which.max(value);return(c(Time=time[i],Value=value[i]))}
  # Plateaus are one peak: first point of a rise followed by a decline.
  # Endpoints without both neighbours cannot establish a local peak.
  runs <- rle(value);starts <- cumsum(c(1L,head(runs$lengths,-1L)))
  v <- runs$values
  if(length(v)<3L) return(c(Time=NA_real_,Value=NA_real_))
  middle <- seq.int(2L,length(v)-1L)
  peaks <- middle[v[middle]>v[middle-1L] & v[middle]>v[middle+1L]]
  if(!length(peaks)) return(c(Time=NA_real_,Value=NA_real_))
  i <- starts[peaks[1L]];c(Time=time[i],Value=value[i])
}
# Time columns are in seconds; `state` NULL keeps every state in the supplied frames.
pp_epidemic_peaks <- function(result,kind='local',separate=FALSE,divisor=1,state='I') {
  d <- if(separate) result$per_run else result$mean
  if(!is.null(state)) d <- d[d$State %in% state,,drop=FALSE]
  if(!nrow(d)) return(data.frame())
  value <- if(separate) 'Value' else 'Mean'
  by <- c('Dataset','Room','Agent',if(separate)'Folder')
  groups <- split(d,interaction(d[by],drop=TRUE))
  peaks <- pp_bind(lapply(groups,function(x) {
    peak <- pp_first_peak(x$Time,x[[value]],kind)
    out <- data.frame(Dataset=x$Dataset[1],Scenario=x$Scenario[1],Room=x$Room[1],Agent=x$Agent[1],
      Peak_time_seconds=unname(peak['Time']),Peak_time=unname(peak['Time'])/divisor,Peak_value=unname(peak['Value']))
    if(separate) out$Folder <- x$Folder[1] else out$Seeds <- min(x$N)
    out
  }))
  if(separate || !any(peaks$Dataset=='baseline')) return(peaks)
  baseline <- peaks[peaks$Dataset=='baseline',c('Room','Agent','Peak_time_seconds')]
  names(baseline)[3] <- 'Baseline_peak_seconds'
  peaks <- merge(peaks,baseline,by=c('Room','Agent'),all.x=TRUE,sort=FALSE)
  peaks$Delay_seconds <- peaks$Peak_time_seconds-peaks$Baseline_peak_seconds
  peaks
}

pp_comparison_server <- function(input, output, session, cache_root=tempdir(), volumes=F4FgetVolumes(exclude='')) {
  dir.create(cache_root,recursive=TRUE,showWarnings=FALSE)
  cache <- tempfile('scenario-comparison-',tmpdir=cache_root)
  dir.create(cache)
  paths <- reactiveValues(baseline=NULL,scenario=NULL)
  queue <- reactiveVal(list())
  active <- reactiveVal(NULL)
  status <- reactiveVal('Select a baseline folder and add one or more comparison scenarios.')
  serial <- 0L;job <- NULL;progress_file <- NULL
  stop_job <- function() {
    if(!is.null(job) && job$is_alive()) {
      job$kill();job$wait(timeout=5000)
      if(job$is_alive()) stop('Comparison import could not be stopped; its cache has been retained.')
    }
    job <<- NULL
    if(!is.null(progress_file)) unlink(c(progress_file,paste0(progress_file,'.tmp')))
    progress_file <<- NULL
    shinyjs::enable('comparison_load')
  }
  session$onSessionEnded(function() {stop_job();unlink(cache,recursive=TRUE)})
  shinyDirChoose(input,'comparison_baseline_dir',roots=volumes,session=session)
  shinyDirChoose(input,'comparison_scenario_dir',roots=volumes,session=session)
  observeEvent(input$comparison_baseline_dir, {
    req(is.list(input$comparison_baseline_dir))
    path <- parseDirPath(volumes,input$comparison_baseline_dir)
    if(length(path)==1L && nzchar(path)) paths$baseline <- path
  },ignoreInit=TRUE)
  observeEvent(input$comparison_scenario_dir, {
    req(is.list(input$comparison_scenario_dir))
    path <- parseDirPath(volumes,input$comparison_scenario_dir)
    if(length(path)==1L && nzchar(path)) paths$scenario <- path
  },ignoreInit=TRUE)
  output$comparison_baseline_path <- renderText(paths$baseline)
  output$comparison_scenario_path <- renderText(paths$scenario)
  model_picker <- function(path,id) {
    req(path)
    files <- basename(pp_model_files(path))
    tagList(selectInput(id,'Model RDS',choices=c('Automatic (single RDS)'='',setNames(files,files))),
      helpText(if(length(files)==1L) paste('Detected:',files) else if(!length(files))
        'No model RDS found in this folder.' else 'Select the model RDS before adding/loading this folder.'))
  }
  output$comparison_baseline_model <- renderUI(model_picker(paths$baseline,'comparison_baseline_model_file'))
  output$comparison_scenario_model <- renderUI(model_picker(paths$scenario,'comparison_scenario_model_file'))
  observeEvent(input$comparison_add, {
    path <- req(paths$scenario)
    if(!dir.exists(path)) {showNotification('Select an existing scenario folder.',type='error');return()}
    path <- normalizePath(path)
    name <- trimws(input$comparison_name)
    if(!length(name) || !nzchar(name)) name <- basename(path)
    entries <- queue()
    if(name=='Baseline' || any(vapply(entries,function(x) x$label==name || x$path==path,logical(1)))) {
      showNotification('Choose a unique scenario name and folder. Baseline is reserved.',type='error');return()
    }
    serial <<- serial+1L
    entries[[paste0('scenario',serial)]] <- list(label=name,path=path,model_file=input$comparison_scenario_model_file)
    queue(entries)
    updateTextInput(session,'comparison_name',value='')
  })
  observeEvent(queue(), {
    entries <- queue()
    updateSelectInput(session,'comparison_remove_id',choices=setNames(as.character(names(entries)),vapply(entries,`[[`,character(1),'label')))
  },ignoreNULL=FALSE)
  observeEvent(input$comparison_remove, {
    entries <- queue();entries[[req(input$comparison_remove_id)]] <- NULL;queue(entries)
  })
  output$comparison_queue <- DT::renderDataTable({
    entries <- queue()
    DT::datatable(data.frame(Scenario=vapply(entries,`[[`,character(1),'label'),
      Folder=vapply(entries,`[[`,character(1),'path')),rownames=FALSE,options=list(dom='t',paging=FALSE,scrollX=TRUE))
  })
  output$comparison_status <- renderText(status())
  install <- function(datasets) {
    active(datasets)
    status(paste('Ready:',datasets$baseline$label,'and',length(datasets)-1L,'comparison scenarios loaded.'))
    for(dataset in datasets) {
      absent <- sum(vapply(dataset$store$runs,function(r)sum(!r$availability$available),integer(1)))
      if(absent) showNotification(paste(dataset$label,':',absent,'simulation files unavailable; affected measures will be omitted.'),type='warning',duration=NULL)
      for(message in dataset$store$warnings) showNotification(paste(dataset$label,message,sep=': '),type='warning',duration=NULL)
    }
  }
  observeEvent(input$comparison_cancel, {
    stop_job();status('Comparison import cancelled. Previously loaded scenarios remain available.')
  })
  observeEvent(input$comparison_load, {
    if(is.null(paths$baseline) || !length(queue())) {
      showNotification('Select a baseline folder and add at least one scenario.',type='warning');return()
    }
    configs <- c(list(baseline=list(label='Baseline',path=paths$baseline,model_file=input$comparison_baseline_model_file)),queue())
    stop_job();shinyjs::disable('comparison_load');status('Importing baseline and comparison scenarios...')
    failed <- function(e) {
      status(paste('Comparison import failed:',conditionMessage(e)))
      showNotification(conditionMessage(e),type='error',duration=NULL)
    }
    if(isTRUE(getOption('FORGE4FLAME.postproc.sync',FALSE))) {
      tryCatch(install(pp_import_scenarios(configs,cache)),error=failed)
      shinyjs::enable('comparison_load');return()
    }
    progress_file <<- tempfile('comparison-progress-')
    helpers <- system.file('Shiny','Rfunctions.R',package='FORGE4FLAME')
    if(file.exists('inst/Shiny/PostprocessingComparison.R')) helpers <- normalizePath('inst/Shiny/Rfunctions.R')
    job <<- tryCatch(callr::r_bg(function(configs,cache,helpers,progress_file) {
      source(helpers)
      source(file.path(dirname(helpers),'PostprocessingStore.R'))
      source(file.path(dirname(helpers),'PostprocessingComparison.R'))
      pp_import_scenarios(configs,cache,progress=function(message) {
        tmp <- paste0(progress_file,'.tmp');saveRDS(message,tmp);file.rename(tmp,progress_file)
      })
    },args=list(configs=configs,cache=cache,helpers=helpers,progress_file=progress_file),
      libpath=.libPaths(),supervise=TRUE),error=function(e) {failed(e);stop_job();NULL})
  })
  observe({
    invalidateLater(300,session)
    if(is.null(job)) return()
    if(!is.null(progress_file) && file.exists(progress_file)) {
      message <- tryCatch(readRDS(progress_file),error=function(e)NULL)
      if(!is.null(message)) status(message)
    }
    if(!job$is_alive()) {
      tryCatch(install(job$get_result()),error=function(e) {
        status(paste('Comparison import failed:',conditionMessage(e)))
        showNotification(conditionMessage(e),type='error',duration=NULL)
      })
      stop_job()
    }
  })
  observeEvent(active(), {
    datasets <- active();keys <- setdiff(names(datasets),'baseline')
    updateSelectizeInput(session,'comparison_scenarios',choices=c('All',setNames(keys,vapply(datasets[keys],`[[`,character(1),'label'))),selected='All')
  })
  selected_datasets <- reactive({
    datasets <- req(active())
    choices <- req(input$comparison_scenarios)
    keys <- setdiff(names(datasets),'baseline')
    if(!'All' %in% choices) keys <- intersect(keys,choices)
    req(length(keys)>0)
    datasets[c('baseline',keys)]
  })
  observeEvent(selected_datasets(), {
    datasets <- selected_datasets()
    catalog <- pp_scenario_rooms(datasets)$catalog
    updateSelectizeInput(session,'outcome_rooms',choices=c('All',setNames(catalog$Key,catalog$Label)),selected='All')
    choices <- unlist(lapply(setdiff(names(datasets),'baseline'),function(key) {
      dataset <- datasets[[key]]
      setNames(vapply(dataset$store$runs,function(r) paste(key,r$run_id,sep=':'),character(1)),
        vapply(dataset$store$runs,function(r) pp_scenario_curve_label(key,dataset,r),character(1)))
    }))
    updateSelectizeInput(session,'outcome_runs',choices=c('All',choices),selected='All')
    updateNumericInput(session,'outcome_room_page',value=1)
    agent_types <- unique(unlist(lapply(datasets,function(d)names(d$store$model$agents))))
    updateSelectizeInput(session,'comparisonEvol_agentType',choices=c('All',agent_types),selected='All')
    updateSelectizeInput(session,'comparisonEvol_room',choices=c('All',setNames(catalog$Key,catalog$Label)),selected='All')
    updateSelectizeInput(session,'comparisonEvol_floor',choices=c('All',unique(catalog$CanvasID)),selected='All')
    updateSelectizeInput(session,'comparisonEvol_simulation',choices=c('All',choices),selected='All')
    states <- unique(unlist(lapply(datasets,function(d)strsplit(postproc_disease_name(d$store$model),'')[[1]])))
    updateSelectizeInput(session,'comparisonEvol_states',choices=c('All',states),selected='All')

  })
  observeEvent(input$comparisonEvol_reset, {
    for(id in c('agentType','room','floor','states','simulation')) updateSelectizeInput(session,paste0('comparisonEvol_',id),selected='All')
    updateSelectInput(session,'comparisonEvol_metric',selected='disease_states')
    updateSelectInput(session,'comparisonEvol_granularity',selected='day')
    updateSelectInput(session,'comparisonEvol_measureType',selected='all_states')
    updateRadioButtons(session,'comparisonEvol_aggregateMode',selected='mean_sd')
    updateRadioButtons(session,'comparisonEvol_plotType',selected='line')
    updateCheckboxGroupInput(session,'comparisonEvol_options',selected='legend')
    for(id in c('normalize','facetAgent','facetState','facetRoom','cumulative','difference')) updateCheckboxInput(session,paste0('comparisonEvol_',id),value=FALSE)
    updateCheckboxInput(session,'comparisonEvol_showRibbon',value=TRUE)
    updateSliderInput(session,'comparisonEvol_alpha',value=.3)
  })
  evolution_frames <- reactive({
    filters <- list(sims=req(input$comparisonEvol_simulation),rooms=req(input$comparisonEvol_room),
      agents=req(input$comparisonEvol_agentType),floors=req(input$comparisonEvol_floor),states=req(input$comparisonEvol_states))
    withProgress(message='Reading scenario aggregates',value=0,{
      tryCatch(pp_evolution_frames(selected_datasets(),filters,metric=req(input$comparisonEvol_metric),
        granularity=req(input$comparisonEvol_granularity),measure=req(input$comparisonEvol_measureType),
        facet_agent=isTRUE(input$comparisonEvol_facetAgent),facet_room=isTRUE(input$comparisonEvol_facetRoom),
        normalize=isTRUE(input$comparisonEvol_normalize),cumulative=isTRUE(input$comparisonEvol_cumulative),
        progress=function(done,total,label)setProgress(value=done/total,detail=label)),
        error=function(e)shiny::validate(shiny::need(FALSE,conditionMessage(e))))
    })
  })
  peak_option <- function(name,default) {
    value <- input[[paste0('comparison_peak_',name)]]
    if(is.null(value)) default else value
  }
  # Peaks are read with their own granularity and measure; the evolution tab only supplies the filters.
  peak_frames <- reactive({
    datasets <- selected_datasets()
    measure <- peak_option('type','prevalence')
    granularity <- peak_option('granularity',req(input$comparisonEvol_granularity))
    rooms <- req(input$comparisonEvol_room)
    if(peak_option('facet_room',FALSE) && 'All' %in% rooms) rooms <- pp_scenario_rooms(datasets)$catalog$Key
    filters <- list(sims=req(input$comparisonEvol_simulation),rooms=rooms,
      agents=req(input$comparisonEvol_agentType),floors=req(input$comparisonEvol_floor))
    # New infections enter E when the model has it, otherwise I.
    entry <- unique(vapply(datasets,function(d) if('E' %in% strsplit(postproc_disease_name(d$store$model),'')[[1]]) 'E' else 'I',character(1)))
    shiny::validate(shiny::need(measure!='incidence' || length(entry)==1L,
      'New infections need scenarios with the same disease model (with or without Exposed).'))
    filters$states <- if(measure=='incidence') entry else 'I'
    frames <- tryCatch(pp_evolution_frames(datasets,filters,metric='disease_states',granularity=granularity,
        measure=if(measure=='incidence') 'state_changes' else 'all_states',
        facet_agent=isTRUE(input$comparisonEvol_facetAgent)),
      error=function(e)shiny::validate(shiny::need(FALSE,conditionMessage(e))))
    per_run <- frames$per_run
    mean <- frames$statistics
    per_run$Time <- per_run$Time_seconds;mean$Time <- mean$Time_seconds
    step <- as.numeric(datasets[[1]]$store$model$starting$step)
    list(mean=mean,per_run=per_run,measure=measure,granularity=granularity,
      divisor=switch(granularity,step=step,minute=60,hour=3600,day=86400,week=604800,month=2592000),
      messages=frames$messages)
  })
  # Kept for the Disease States curves; peaks no longer depend on it.
  epidemic <- reactive({
    shiny::validate(shiny::need(identical(input$comparisonEvol_metric,'disease_states'),'Select Disease States to compare infected peaks.'))
    d <- evolution_frames()$statistics
    d$Time <- d$Time_seconds
    list(mean=d,messages=evolution_frames()$messages)
  })
  epidemic_peaks <- reactive(pp_epidemic_peaks(peak_frames(),req(input$comparison_peak_kind),
    separate=peak_option('separate_seeds',FALSE),divisor=peak_frames()$divisor,state=NULL))
  scenario_colours <- reactive({
    datasets <- req(active());keys <- setdiff(names(datasets),'baseline')
    colours()[c('Baseline',vapply(datasets[keys],`[[`,character(1),'label'))]
  })
  epidemic_plot <- reactive({
    tryCatch(pp_evolution_plot(evolution_frames(),metric=input$comparisonEvol_metric,
      granularity=input$comparisonEvol_granularity,mode=input$comparisonEvol_aggregateMode,
      plot_type=input$comparisonEvol_plotType,options=input$comparisonEvol_options,
      ribbon=isTRUE(input$comparisonEvol_showRibbon),alpha=input$comparisonEvol_alpha,
      facet_agent=isTRUE(input$comparisonEvol_facetAgent),facet_state=isTRUE(input$comparisonEvol_facetState),
      normalize=isTRUE(input$comparisonEvol_normalize),cumulative=isTRUE(input$comparisonEvol_cumulative),
      difference=isTRUE(input$comparisonEvol_difference),colours=scenario_colours()),
      error=function(e)shiny::validate(shiny::need(FALSE,conditionMessage(e))))
  })
  output$ComparisonEvolutionPlot <- plotly::renderPlotly(plotly::ggplotly(epidemic_plot()))
  output$ComparisonEvolutionSummary <- DT::renderDataTable({
    frames <- evolution_frames()
    d <- if(isTRUE(input$comparisonEvol_difference)) frames$difference else if(identical(input$comparisonEvol_aggregateMode,'individual')) frames$per_time_summary else frames$summary
    d$Dataset <- NULL
    DT::datatable(d,rownames=FALSE,options=list(scrollX=TRUE,pageLength=10))
  })
  output$comparisonEvol_status <- renderText(paste(evolution_frames()$messages,collapse=' | '))
  output$comparisonEvol_download <- downloadHandler(filename=function()'comparison-dataframes.zip',content=function(file) {
    frames <- evolution_frames();dir <- tempfile('comparison-frames-');dir.create(dir)
    on.exit(unlink(dir,recursive=TRUE))
    for(name in c('per_run','statistics','difference','summary','per_time_summary')) utils::write.csv(frames[[name]],file.path(dir,paste0(name,'.csv')),row.names=FALSE)
    zip::zipr(file,list.files(dir,full.names=TRUE))
  })
  output$comparison_peak_table <- DT::renderDataTable({
    d <- epidemic_peaks();d$Dataset <- NULL
    DT::datatable(d,rownames=FALSE,options=list(scrollX=TRUE,pageLength=10))
  })
  output$comparison_peak_status <- renderText({
    d <- epidemic_peaks()
    paste(sum(!is.finite(d$Peak_time_seconds)),'curves have no identifiable peak in the observed interval.',
      if(!peak_option('separate_seeds',FALSE)) 'Positive delay means a later peak than the baseline; negative means earlier. Unavailable peaks are left blank.')
  })
  output$comparison_peak_plot <- plotly::renderPlotly({
    d <- epidemic_peaks();frames <- peak_frames()
    d <- d[is.finite(d$Peak_time_seconds),,drop=FALSE]
    shiny::validate(shiny::need(nrow(d)>0,'No peak identified. Try the maximum option or a finer time granularity.'))
    incidence <- identical(frames$measure,'incidence')
    unit <- switch(frames$granularity,step='steps',minute='minutes',hour='hours',day='days',week='weeks',month='months')
    p <- ggplot(d,aes(Peak_time,Peak_value,colour=Scenario))+geom_point(size=3,alpha=.8)+
      scale_colour_manual(values=scenario_colours())+theme_fancy()+
      labs(x=paste0('Time of peak (',unit,')'),colour='Scenario',
        y=if(incidence) paste0('Peak new infections per ',sub('s$','',unit)) else 'Peak infected agents')
    dims <- c(if(peak_option('facet_room',FALSE) && length(unique(d$Room))>1) 'Room',
      if(isTRUE(input$comparisonEvol_facetAgent) && length(unique(d$Agent))>1) 'Agent')
    if(length(dims)) p <- p+facet_wrap(stats::as.formula(paste('~',paste(dims,collapse='+'))),ncol=2,scales='free_y')
    plotly::ggplotly(p)
  })
  metric <- reactive(switch(req(input$outcome_measure),peak='peak',prevented='infections',reduction=req(input$outcome_reduction_measure)))
  facets <- reactive(identical(input$outcome_room_view,'facet'))
  separate <- reactive(identical(input$outcome_seed_view,'separate'))
  results <- reactive({
    page <- input$outcome_room_page
    if(length(page)!=1L || !is.finite(page)) page <- 1L
    tryCatch(pp_scenario_results(selected_datasets(),seeds=req(input$outcome_runs),rooms=req(input$outcome_rooms),
      measure=metric(),facet=facets(),page=page,separate_seeds=separate()),
      error=function(e) shiny::validate(shiny::need(FALSE,conditionMessage(e))))
  })
  colours <- reactive({
    datasets <- req(active())
    labels <- unlist(lapply(setdiff(names(datasets),'baseline'),function(key) {
      dataset <- datasets[[key]]
      c(dataset$label,vapply(dataset$store$runs,function(r) pp_scenario_curve_label(key,dataset,r),character(1)))
    }),use.names=FALSE)
    c(setNames(grDevices::hcl.colors(length(labels),'Dark 3'),labels),Baseline='#FFFFFF')
  })
  output$outcome_baseline_status <- renderText(paste('Baseline:',req(active())$baseline$store$directory))
  output$outcome_availability <- renderText({
    r <- results();v <- r$values
    missing <- if(nrow(v)) sum(v$Measure==metric() & !is.finite(v$Value)) else 0L
    paste('Room page',r$page,'of',r$pages,';',r$rooms,'matched rooms.',missing,'unavailable run/room measures.',
      'Unmatched or ambiguous rooms excluded:',paste(names(r$excluded),r$excluded,collapse=', '),
      paste(r$messages,collapse=' | '),
      if(identical(input$outcome_measure,'reduction') && nrow(r$comparisons) && any(!is.finite(r$comparisons$Reduction_percent)))
        'Some reductions are undefined because their baseline is zero.' else '')
  })
  output$outcome_values <- DT::renderDataTable({
    d <- results()$values;d$Dataset <- NULL
    DT::datatable(d,rownames=FALSE,options=list(pageLength=10,scrollX=TRUE))
  })
  output$outcome_summary <- DT::renderDataTable({
    d <- results()$comparisons;d$Dataset <- NULL
    DT::datatable(d,rownames=FALSE,options=list(dom='tip',pageLength=10,scrollX=TRUE))
  })
  curve_plot <- reactive({
    r <- results()
    d <- if(separate()) {
      b <- r$curves
      if(nrow(b)) b <- b[b$Dataset=='baseline',,drop=FALSE]
      pp_bind(list(r$individuals,b))
    } else r$curves
    shiny::validate(shiny::need(nrow(d)>0,'No available curves for this selection.'))
    d$Kind <- ifelse(d$Dataset=='baseline','Baseline','Comparison')
    p <- ggplot(d,aes(Time,Value,colour=Curve,linetype=Kind,group=Curve)) +
      scale_colour_manual(values=colours()) +
      scale_linetype_manual(values=c(Baseline='dashed',Comparison='solid'),guide='none') + theme_fancy() +
      labs(x='Time (seconds)',y=if(metric()=='peak') 'Concentration (room average)' else 'Cumulative newly infected agents per room',colour='Scenario / simulation')
    p <- if(metric()=='peak') p+geom_line(linewidth=if(separate()) .8 else 1.2)+geom_point(size=2) else p+geom_step(linewidth=if(separate()) .8 else 1.2)
    if(facets()) p <- p+facet_wrap(~Room,ncol=2)
    p
  })
  peak_plot <- reactive({
    r <- results();d <- r$peaks
    shiny::validate(shiny::need(nrow(d)>0,'No available peak concentrations for the selected comparison scenarios.'))
    p <- ggplot(d,aes(Peak_time,Value,colour=Curve)) + geom_point(size=3) +
      scale_colour_manual(values=colours()) + theme_fancy() +
      labs(x='Time of peak (seconds)',y='Peak concentration (simulation units)',colour='Scenario / simulation')
    if(nrow(r$references)) p <- p+geom_hline(data=r$references,aes(yintercept=Value,colour=Curve),linetype='dashed',show.legend=TRUE)
    if(facets()) p <- p+facet_wrap(~Room,ncol=2)
    p
  })
  output$comparison_virus_change_plot <- plotly::renderPlotly({
    req(metric()=='peak')
    d <- results()$curves
    shiny::validate(shiny::need(nrow(d)>0,'No concentration curves available.'))
    b <- d[d$Dataset=='baseline',c('Time','Room','Value')]
    names(b)[3] <- 'Baseline_value'
    d <- merge(d[d$Dataset!='baseline',,drop=FALSE],b,by=c('Time','Room'))
    shiny::validate(shiny::need(nrow(d)>0,'No matched baseline concentration samples.'))
    d$Reduction <- ifelse(d$Baseline_value==0,NA_real_,100*(d$Baseline_value-d$Value)/d$Baseline_value)
    shiny::validate(shiny::need(any(is.finite(d$Reduction)),'Percentage change is undefined: baseline concentrations are zero.'))
    p <- ggplot(d,aes(Time,Reduction,colour=Curve,group=Curve))+geom_line(linewidth=1.2)+geom_point(size=2)+
      geom_hline(yintercept=0,colour='#BBBBBB')+scale_colour_manual(values=scenario_colours())+theme_fancy()+
      labs(x='Elapsed time (seconds)',y='Concentration reduction relative to baseline (%)',colour='Scenario')
    if(facets()) p <- p+facet_wrap(~Room,ncol=2)
    plotly::ggplotly(p)
  })
  output$outcome_curve_plot <- plotly::renderPlotly(plotly::ggplotly(curve_plot()))
  output$outcome_plot <- plotly::renderPlotly({
    if(req(input$outcome_measure)=='peak') return(plotly::ggplotly(peak_plot()))
    d <- results()$comparisons
    shiny::validate(shiny::need(nrow(d)>0,'No comparable scenarios for this selection.'))
    d$Value <- if(input$outcome_measure=='reduction') d$Reduction_percent else d$Difference
    d <- d[is.finite(d$Value),,drop=FALSE]
    shiny::validate(shiny::need(nrow(d)>0,'Percentage reduction is undefined for a zero baseline.'))
    p <- ggplot(d,aes(Scenario,Value,fill=Scenario)) + geom_col(width=.6,alpha=.8) +
      geom_hline(yintercept=0,colour='#BBBBBB') + scale_fill_manual(values=colours()) + theme_fancy() +
      labs(x='Comparison scenario',y=if(input$outcome_measure=='reduction') 'Reduction (%)' else 'Infections prevented per room (difference in means)')
    if(facets()) p <- p+facet_wrap(~Room,ncol=2)
    plotly::ggplotly(p)
  })
  list(stop=stop_job,active=active,status=status,paths=paths,queue=queue,results=results,
    colours=colours,peak_plot=peak_plot,curve_plot=curve_plot,cache=cache,
    epidemic=epidemic,epidemic_plot=epidemic_plot,epidemic_peaks=epidemic_peaks,evolution_frames=evolution_frames)
}
