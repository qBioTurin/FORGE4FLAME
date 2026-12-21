# Scenario design operates on an immutable copy of the editable model. JSON
# conversion is deliberately identical to the existing simulator export.
sa_catalog <- function(model) {
  entries <- list()
  add <- function(path, label, value, part=NULL, token=NULL, lower=0, upper=Inf, integer=FALSE, choices=NULL) {
    kind <- if(tolower(as.character(value)) %in% c('true','false')) 'boolean' else
      if(!is.na(suppressWarnings(as.numeric(value)))) 'numeric' else 'category'
    id <- paste0('p',length(entries)+1L)
    entries[[id]] <<- list(id=id,path=path,label=label,current=as.character(value),
      kind=kind,part=part,token=token,lower=lower,upper=upper,integer=integer,choices=choices)
  }
  scalar <- function(path,label,value,lower=0,upper=Inf,integer=FALSE) {
    if(length(value)==1L && !is.na(value)) add(path,label,value,lower=lower,upper=upper,integer=integer)
  }
  records <- model$disease
  if(!is.null(records$disease_model_name) || !is.null(records$Name)) records <- list(records)
  for(i in seq_along(records)) {
    record <- records[[i]]
    if(!is.list(record)) next
    prefix <- if(length(model$disease$disease_model_name) || length(model$disease$Name)) list('disease') else list('disease',i)
    for(field in names(record)) {
      value <- record[[field]]
      if(field %in% c('name','Name','disease_model_name') || grepl('_dist$',field)) next
      label <- paste('Disease',i,field,sep=' / ')
      if(grepl('_time$',field) && length(value)==1 && grepl(';',value,fixed=TRUE)) {
        parts <- strsplit(value,'; *')[[1]]
        for(j in seq_along(parts)) {
          pair <- strsplit(parts[j],' *= *')[[1]]
          if(length(pair)==2) add(c(prefix,list(field)),paste(label,pair[1],sep=' / '),pair[2],part=j,
            lower=if(tolower(pair[1])=='sd') 0 else .Machine$double.eps)
        }
      } else scalar(c(prefix,list(field)),label,value,
        lower=if(grepl('_time$',field)) .Machine$double.eps else 0,
        upper=if(field %in% c('proportion','virus_severity')) 1 else Inf)
    }
  }
  for(field in names(model$virus_parameters)) scalar(list('virus_parameters',field),
    paste('Virus',field,sep=' / '),model$virus_parameters[[field]])
  for(group in c('rooms_whatif','agents_whatif')) {
    rows <- model[[group]]
    if(!is.data.frame(rows)) next
    for(i in seq_len(nrow(rows))) {
      label <- paste(group,i,rows$Measure[i],rows$Type[i],sep=' / ')
      for(field in c('From','To')) scalar(list(group,field,i),paste(label,field,sep=' / '),rows[[field]][i],
        lower=1,upper=as.numeric(model$starting$simulation_days),integer=TRUE)
      parts <- strsplit(rows$Parameters[i],'; *')[[1]]
      for(j in seq_along(parts)) {
        pair <- strsplit(parts[j],': *')[[1]]
        if(length(pair)!=2) next
        key <- pair[1]; value <- pair[2]
        path <- list(group,'Parameters',i)
        if(grepl('Dist',key,fixed=TRUE)) {
          tokens <- strsplit(value,', *')[[1]]
          # Distribution family stays fixed; expose only its active arguments.
          active <- if(tokens[1] %in% c('No swab','No quarantine')) integer() else if(tokens[1] %in% c('Deterministic','Exponential')) 2L else 2:3
          for(k in intersect(active,seq_along(tokens))) add(path,paste(label,key,paste0('parameter ',k-1),sep=' / '),tokens[k],part=j,token=k,
            lower=if(k==3 && tokens[1]=='Truncated Positive Normal') 0 else if(grepl('Days',key,fixed=TRUE) && k==2) 1 else .Machine$double.eps)
        } else {
          upper <- if(key %in% c('Fraction','Efficacy','Sensitivity','Specificity','First','Second')) 1 else
            if(key %in% c('Sterilisation','Air')) 100 else Inf
          choices <- if(key=='Type' && rows$Measure[i]=='Mask') c('No mask','Surgical mask','FFP2 mask') else
            if(key=='Q.Room') unique(paste(model$roomsINcanvas$type,model$roomsINcanvas$area,sep='-')) else NULL
          add(path,paste(label,key,sep=' / '),value,part=j,upper=upper,choices=choices)
        }
      }
    }
  }
  entries
}

sa_spec <- function(entry, mode, values='', min=0, max=1, mean=0.5, sd=0.1) {
  fail <- function(msg) stop(paste(entry$label,msg),call.=FALSE)
  if(mode=='values') {
    v <- unique(trimws(strsplit(values,',',fixed=TRUE)[[1]]))
    if(!length(v) || any(!nzchar(v))) fail('requires a non-empty comma-separated vector.')
    if(entry$kind=='numeric') {
      v <- suppressWarnings(as.numeric(v))
      if(any(!is.finite(v))) fail('requires finite numeric values (use decimal points).')
    } else if(entry$kind=='boolean') {
      if(any(!tolower(v) %in% c('true','false'))) fail('accepts only true and false.')
      v <- tolower(v)=='true'
    } else if(any(grepl('[;:]',v))) fail('values cannot contain semicolons or colons.')
    if(length(entry$choices) && any(!v %in% entry$choices)) fail(paste('accepts:',paste(entry$choices,collapse=', ')))
  } else {
    if(!mode %in% c('uniform','loguniform','normal') || entry$kind!='numeric') fail('requires explicit values.')
    if(length(min)!=1 || length(max)!=1 || !all(is.finite(c(min,max))) || min>=max) fail('requires finite min < max.')
    if(mode=='loguniform' && min<=0) fail('requires min > 0 for log-uniform sampling.')
    if(mode=='normal' && (length(mean)!=1 || length(sd)!=1 || !all(is.finite(c(mean,sd))) || sd<=0)) fail('requires a finite mean and sd > 0.')
    if(entry$integer) fail('requires an explicit vector of integer values.')
    v <- c(min,max)
  }
  if(entry$kind=='numeric' && (any(v<entry$lower | v>entry$upper) || (entry$integer && any(v!=floor(v)))))
    fail(paste0('must be ',if(entry$integer) 'integer ' else '', 'within [',entry$lower,', ',entry$upper,'].'))
  list(mode=mode,values=if(mode=='values') v else NULL,min=min,max=max,mean=mean,sd=sd)
}

sa_design <- function(specs, n=100, seed=1, full=FALSE) {
  if(!length(specs)) stop('Configure at least one parameter.',call.=FALSE)
  discrete <- vapply(specs,function(s)s$mode=='values',logical(1))
  total <- if(all(discrete)) prod(vapply(specs,function(s)length(s$values),integer(1))) else Inf
  if(full && !all(discrete)) stop('All combinations requires explicit values for every parameter.',call.=FALSE)
  if(full) n <- total
  if(length(n)!=1 || !is.finite(n) || n<1 || n!=floor(n) || n>10000) stop('Choose between 1 and 10,000 scenarios.',call.=FALSE)
  if(length(seed)!=1 || !is.finite(seed) || seed<0 || seed>.Machine$integer.max || seed!=floor(seed)) stop('Invalid sampling seed.',call.=FALSE)
  old <- if(exists('.Random.seed',.GlobalEnv,inherits=FALSE)) get('.Random.seed',.GlobalEnv) else NULL
  on.exit(if(is.null(old)) {if(exists('.Random.seed',.GlobalEnv,inherits=FALSE)) rm('.Random.seed',envir=.GlobalEnv)} else assign('.Random.seed',old,.GlobalEnv))
  set.seed(seed)
  if(all(discrete)) {
    if(n>total) stop(paste('Only',total,'distinct combinations are available.'),call.=FALSE)
    # Mixed-radix indices avoid materializing the full Cartesian product.
    if(total>2^53) stop('Too many discrete combinations; reduce the value vectors.',call.=FALSE)
    index <- if(full) seq_len(n)-1 else sample.int(total,n)-1
    result <- lapply(specs,function(s) {v <- s$values[(index %% length(s$values))+1]; index <<- floor(index/length(s$values)); v})
  } else result <- lapply(specs,function(s) switch(s$mode,
    values=s$values[sample.int(length(s$values),n,replace=TRUE)],
    uniform=runif(n,s$min,s$max),
    loguniform=exp(runif(n,log(s$min),log(s$max))),
    normal={
      a <- pnorm(s$min,s$mean,s$sd); b <- pnorm(s$max,s$mean,s$sd)
      if(!is.finite(b-a) || b-a<1e-12) stop('Normal distribution has negligible mass inside the range; adjust mean or sd.',call.=FALSE)
      pmax(s$min,pmin(s$max,qnorm(runif(n,a,b),s$mean,s$sd)))
    }))
  as.data.frame(result,check.names=FALSE,stringsAsFactors=FALSE)
}

sa_get <- function(x,path) {
  for(key in path) x <- x[[key]]
  x
}
sa_set <- function(x,path,value) {
  key <- path[[1]]
  if(length(path)==1L) x[[key]] <- value else x[[key]] <- sa_set(x[[key]],path[-1],value)
  x
}

sa_apply <- function(model,catalog,values) {
  for(id in names(values)) {
    e <- catalog[[id]]; value <- values[[id]]
    old <- sa_get(model,e$path)
    if(!is.null(e$part)) {
      parts <- strsplit(old,'; *')[[1]]
      sep <- if(e$path[[1]]=='disease') ' = ' else ': '
      pair <- strsplit(parts[e$part],if(sep==' = ') ' *= *' else ': *')[[1]]
      if(!is.null(e$token)) {
        tokens <- strsplit(pair[2],', *')[[1]]; tokens[e$token] <- as.character(value)
        value <- paste(tokens,collapse=', ')
      }
      parts[e$part] <- paste(pair[1],as.character(value),sep=sep)
      model <- sa_set(model,e$path,paste(parts,collapse='; '))
    } else model <- sa_set(model,e$path,if(is.character(old)) as.character(value) else value)
  }
  sa_validate(model)
  model
}

sa_validate <- function(model) {
  records <- model$disease
  if(!is.null(records$disease_model_name) || !is.null(records$Name)) records <- list(records)
  proportions <- unlist(lapply(records,function(x)x$proportion))
  if(length(proportions) && abs(sum(as.numeric(proportions))-1)>0.01) stop('Risk-class proportions must sum to 1.',call.=FALSE)
  for(record in records) for(field in names(record)[grepl('_time$',names(record))]) {
    if(identical(record[[sub('_time$','_dist',field)]],'Uniform')) {
      parts <- strsplit(record[[field]],'; *')[[1]]
      v <- as.numeric(sub('.*= *','',parts))
      if(length(v)!=2 || any(!is.finite(v)) || v[1]>=v[2]) stop('Disease uniform distribution requires a < b.',call.=FALSE)
    }
  }
  for(group in c('rooms_whatif','agents_whatif')) {
    rows <- model[[group]]
    if(!is.data.frame(rows) || !nrow(rows)) next
    if(any(rows$From>rows$To)) stop('What-if From must not exceed To.',call.=FALSE)
    for(text in rows$Parameters) {
      parts <- strsplit(text,'; *')[[1]]
      pairs <- strsplit(parts,': *')
      p <- setNames(vapply(pairs,function(x)x[2],character(1)),vapply(pairs,`[`,character(1),1))
      if(all(c('Sterilisation','Air') %in% names(p)) && as.numeric(p['Sterilisation'])==0 && as.numeric(p['Air'])<100)
        stop('Ventilation with no sterilisation requires Air = 100.',call.=FALSE)
      for(key in names(p)[grepl('Dist',names(p),fixed=TRUE)]) {
        v <- strsplit(p[[key]],', *')[[1]]
        if(v[1]=='Uniform' && as.numeric(v[2])>=as.numeric(v[3])) stop('What-if uniform distribution requires a < b.',call.=FALSE)
      }
    }
  }
  invisible(TRUE)
}

sa_export_model <- function(model) {
  out <- FromToMatrices.generation(model)
  model$rooms_whatif <- out$RoomsMeasuresFromTo
  model$agents_whatif <- out$AgentMeasuresFromTo
  model$initial_infected <- out$initial_infected
  model$outside_contagion$percentage_infected <- as.character(model$outside_contagion$percentage_infected)
  model$floorsBG <- NULL
  model
}

sa_root <- function() file.path("FLAMEGPU-FORGE4FLAME", "resources", "f4f")

sa_valid_name <- function(name) {
  is.character(name) && length(name)==1L && !is.na(name) &&
    grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$",name)
}

sa_is_link <- function(path) {
  target <- Sys.readlink(path)
  !is.na(target) && nzchar(target)
}

sa_batches <- function(root=sa_root()) {
  if(!dir.exists(root)) return(character())
  dirs <- list.dirs(root,recursive=FALSE,full.names=TRUE)
  basename(dirs[vapply(dirs,function(dir)
    sa_valid_name(basename(dir)) && !sa_is_link(dir) &&
      file.exists(file.path(dir,"scenarios.csv")) &&
      file.exists(file.path(dir,"design.json")),logical(1))])
}

sa_write_scenarios <- function(g,dir,include_rds=FALSE,progress=function() {}) {
  for(i in seq_len(nrow(g$design))) {
    model <- sa_apply(g$model,g$catalog,g$design[i,,drop=FALSE])
    scenario <- sprintf("scenario_%05d",i)
    scenario_dir <- file.path(dir,scenario)
    if(!dir.create(scenario_dir)) stop("Cannot create scenario directory: ",scenario_dir,call.=FALSE)
    jsonlite::write_json(sa_export_model(model),file.path(scenario_dir,paste0(scenario,".json")))
    if(include_rds) saveRDS(model,file.path(scenario_dir,"model.RDs"))
    progress()
  }
  d <- g$design
  names(d) <- vapply(g$catalog[names(d)],`[[`,character(1),"label")
  utils::write.csv(cbind(File=sprintf("scenario_%05d.json",seq_len(nrow(d))),d),
    file.path(dir,"scenarios.csv"),row.names=FALSE)
  jsonlite::write_json(list(seed=g$seed,strategy=g$strategy,candidates=g$candidates,
    valid=nrow(g$design),discarded_from_to=g$discarded,parameters=g$catalog[names(g$specs)],
    rules=g$specs),file.path(dir,"design.json"),pretty=TRUE)
}

sa_save_batch <- function(g,name,root=sa_root(),progress=function() {}) {
  if(!sa_valid_name(name)) stop("Use a batch name containing only letters, numbers, '.', '_' or '-', starting with a letter or number.",call.=FALSE)
  if(!dir.exists(root) && !dir.create(root,recursive=TRUE))
    stop("Cannot create sensitivity directory: ",root,call.=FALSE)
  target <- file.path(root,name)
  if(sa_is_link(target)) stop("Cannot replace a symbolic link: ",target,call.=FALSE)
  if(file.exists(target) && !name %in% sa_batches(root))
    stop("A non-sensitivity model already uses this name: ",name,call.=FALSE)
  stage <- tempfile(".sensitivity-",tmpdir=root)
  if(!dir.create(stage)) stop("Cannot create a temporary scenario directory.",call.=FALSE)
  on.exit(if(dir.exists(stage)) unlink(stage,recursive=TRUE),add=TRUE)
  sa_write_scenarios(g,stage,include_rds=TRUE,progress=progress)
  backup <- NULL
  if(dir.exists(target)) {
    backup <- tempfile(".sensitivity-backup-",tmpdir=root)
    if(!file.rename(target,backup)) stop("Cannot replace sensitivity batch: ",name,call.=FALSE)
  }
  if(!file.rename(stage,target)) {
    if(!is.null(backup) && !file.rename(backup,target))
      stop("Cannot save batch or restore its backup: ",backup,call.=FALSE)
    stop("Cannot save sensitivity batch: ",name,call.=FALSE)
  }
  if(!is.null(backup) && unlink(backup,recursive=TRUE)!=0)
    stop("Batch saved, but its previous version could not be removed: ",backup,call.=FALSE)
  invisible(target)
}

sa_scenarios <- function(name,root=sa_root()) {
  if(!sa_valid_name(name) || !name %in% sa_batches(root))
    stop("Select an existing sensitivity batch.",call.=FALSE)
  dir <- file.path(root,name)
  design <- utils::read.csv(file.path(dir,"scenarios.csv"),check.names=FALSE,stringsAsFactors=FALSE)
  files <- design[["File"]]
  if(is.null(files) || !length(files) || anyNA(files) || anyDuplicated(files) ||
     any(!grepl("^scenario_[0-9]{5}\\.json$",files)))
    stop("Invalid sensitivity scenario list.",call.=FALSE)
  scenarios <- sub("\\.json$","",files)
  if(any(!vapply(seq_along(files),function(i) {
    scenario_dir <- file.path(dir,scenarios[i])
    !sa_is_link(scenario_dir) && file.exists(file.path(scenario_dir,files[i])) &&
      file.exists(file.path(scenario_dir,"model.RDs"))
  },logical(1))))
    stop("One or more sensitivity scenario files are missing.",call.=FALSE)
  scenarios
}

sa_run_commands <- function(name,results_dir=NULL) {
  if(!sa_valid_name(name)) stop("Invalid sensitivity batch name.",call.=FALSE)
  script <- "./abm_sensitivity_emsemble.sh"
  command <- paste(script,"-expdir",shQuote(name),"-subdir ON")
  if(!is.null(results_dir)) command <- paste(command,"-resdir",shQuote(results_dir))
  paste0("if ! timeout 15s ",script," --f4f-sensitivity-api-version | grep -qx 1; then ",
    "echo 'Sensitivity ensemble script is outdated or unavailable; update the FLAMEGPU installation or image.' >&2; exit 1; fi; ",
    command)
}

# Pair schedule endpoints by table and row, never by display label alone.
sa_time_pair <- function(catalog, id) {
  e <- catalog[[id]]
  if(is.null(e) || length(e$path)!=3L ||
     !e$path[[1]] %in% c('rooms_whatif','agents_whatif') ||
     !e$path[[2]] %in% c('From','To')) return(character())
  ids <- vapply(c('From','To'),function(field) {
    matches <- names(catalog)[vapply(catalog,function(other)
      identical(other$path,list(e$path[[1]],field,e$path[[3]])),logical(1))]
    if(length(matches)!=1L) stop('Incomplete what-if time interval.',call.=FALSE)
    matches
  },character(1))
  ids
}

sa_filter_intervals <- function(model,catalog,design) {
  valid <- rep(TRUE,nrow(design))
  for(id in names(catalog)) {
    e <- catalog[[id]]
    if(length(e$path)!=3L || !identical(e$path[[2]],'From')) next
    pair <- sa_time_pair(catalog,id)
    if(!length(pair)) next
    endpoint <- function(id) if(id %in% names(design)) design[[id]] else sa_get(model,catalog[[id]]$path)
    valid <- valid & endpoint(pair[['From']]) <= endpoint(pair[['To']])
  }
  if(anyNA(valid)) stop('Missing From/To values in the model.',call.=FALSE)
  list(design=design[valid,,drop=FALSE],candidates=nrow(design),discarded=sum(!valid))
}

sa_server <- function(input,output,session,model_snapshot) {
  snapshot <- shiny::reactiveVal(NULL); catalog <- shiny::reactiveVal(list()); specs <- shiny::reactiveVal(list())
  generated <- shiny::reactiveVal(NULL); status <- shiny::reactiveVal('Save the model and selected what-if settings, then load parameters.')
  attempt <- function(expr) tryCatch(expr,error=function(e) {status(conditionMessage(e)); shiny::showNotification(conditionMessage(e),type='error'); NULL})
  shiny::observeEvent(input$sa_load,attempt({
    model <- model_snapshot()
    if(!length(model$disease)) stop('Save the selected disease model first.')
    c <- sa_catalog(model)
    snapshot(model); catalog(c); specs(list()); generated(NULL)
    # Both endpoints share one editor, so expose one interval entry per measure.
    choices <- vapply(c,function(e) {
      pair <- sa_time_pair(c,e$id)
      if(length(pair) && e$id==pair[['To']]) return(NA_character_)
      if(length(pair)) sub(' / From$',' / From / To',e$label) else e$label
    },character(1))
    choices <- choices[!is.na(choices)]
    shiny::updateSelectInput(session,'sa_parameter',choices=setNames(names(choices),choices))
    status(paste(length(c),'parameters loaded. Parameters without a rule retain their current value.'))
  }))
  output$sa_editor <- shiny::renderUI({
    e <- catalog()[[input$sa_parameter]]; shiny::req(e)
    pair <- sa_time_pair(catalog(),e$id)
    if(length(pair)) {
      values <- function(id) {
        rule <- specs()[[id]]
        if(is.null(rule)) catalog()[[id]]$current else paste(rule$values,collapse=', ')
      }
      return(shiny::tagList(
        shiny::helpText('Time interval in days. Configure From and To together; scenarios with From > To will be discarded. From = To is allowed.'),
        shiny::fluidRow(
          shiny::column(6,shiny::textInput('sa_from_values','From — values',values(pair[['From']]))),
          shiny::column(6,shiny::textInput('sa_to_values','To — values',values(pair[['To']])))),
        shiny::actionButton('sa_save','Save interval rules',icon=shiny::icon('save')),
        shiny::actionButton('sa_remove','Keep saved interval',icon=shiny::icon('undo'))))
    }
    s <- specs()[[e$id]]
    current_number <- suppressWarnings(as.numeric(e$current))
    if(!is.finite(current_number)) current_number <- 0
    modes <- if(e$kind=='numeric' && !e$integer) c('Explicit values'='values','Uniform'='uniform','Log-uniform'='loguniform','Truncated normal'='normal') else c('Explicit values'='values')
    shiny::tagList(shiny::helpText(paste('Current:',e$current,'—',e$kind)),
      if(length(e$choices)) shiny::helpText(paste('Available values:',paste(e$choices,collapse=', '))),
      if(e$kind=='numeric') shiny::helpText(paste0('Allowed range: [',e$lower,', ',e$upper,']',if(e$integer) ' (integers)' else '')),
      shiny::selectInput('sa_mode','Values / sampling distribution',modes,selected=if(is.null(s)) 'values' else s$mode),
      shiny::conditionalPanel("input.sa_mode == 'values'",shiny::textInput('sa_values','Comma-separated values (decimal point)',
        value=if(!is.null(s) && s$mode=='values') paste(s$values,collapse=', ') else if(e$kind=='boolean') 'true, false' else e$current)),
      shiny::conditionalPanel("input.sa_mode != 'values'",
        shiny::numericInput('sa_min','Minimum',if(is.null(s)) max(e$lower,current_number*0.8) else s$min),
        shiny::numericInput('sa_max','Maximum',if(is.null(s)) min(e$upper,max(1,current_number*1.2)) else s$max)),
      shiny::conditionalPanel("input.sa_mode == 'normal'",
        shiny::numericInput('sa_mean','Mean',if(is.null(s)) current_number else s$mean),
        shiny::numericInput('sa_sd','Standard deviation',if(is.null(s)) 0.1 else s$sd)),
      shiny::actionButton('sa_save','Save parameter rule',icon=shiny::icon('save')),
      shiny::actionButton('sa_remove','Keep current value',icon=shiny::icon('undo')))
  })
  shiny::observeEvent(input$sa_save,attempt({
    e <- catalog()[[input$sa_parameter]]; shiny::req(e)
    pair <- sa_time_pair(catalog(),e$id)
    rules <- specs()
    if(length(pair)) {
      rules[[pair[['From']]]] <- sa_spec(catalog()[[pair[['From']]]],'values',input$sa_from_values)
      rules[[pair[['To']]]] <- sa_spec(catalog()[[pair[['To']]]],'values',input$sa_to_values)
    } else rules[[e$id]] <- sa_spec(e,input$sa_mode,input$sa_values,input$sa_min,input$sa_max,input$sa_mean,input$sa_sd)
    # Keep paired endpoints adjacent regardless of the order rules were edited.
    rules <- rules[intersect(names(catalog()),names(rules))]
    specs(rules); generated(NULL); status('Parameter rules saved.')
  }))
  shiny::observeEvent(input$sa_remove,{
    rules <- specs(); pair <- sa_time_pair(catalog(),input$sa_parameter)
    ids <- if(length(pair)) pair else input$sa_parameter
    rules[ids] <- NULL
    specs(rules); generated(NULL)
  })
  output$sa_rules <- DT::renderDT({
    rules <- specs()
    if(!length(rules)) return(data.frame())
    data.frame(Parameter=vapply(catalog()[names(rules)],`[[`,character(1),'label'),
      Mode=vapply(rules,`[[`,character(1),'mode'),
      Values=vapply(rules,function(s) if(s$mode=='values') paste(s$values,collapse=', ') else
        paste0('[',s$min,', ',s$max,']',if(s$mode=='normal') paste0(' mean=',s$mean,' sd=',s$sd) else ''),character(1)))
  },rownames=FALSE,options=list(order=list()))
  output$sa_count <- shiny::renderText({
    rules <- specs()
    if(!length(rules)) return('No varying parameters configured.')
    if(any(vapply(rules,function(s)s$mode!='values',logical(1)))) return('Continuous ranges: choose the total number of sampled scenarios.')
    paste('Candidate combinations before From/To validation:',format(prod(vapply(rules,function(s)length(s$values),integer(1))),scientific=FALSE))
  })
  shiny::observeEvent(input$sa_generate,attempt({
    if(!sa_valid_name(input$sa_name))
      stop("Enter a batch name using letters, numbers, '.', '_' or '-', starting with a letter or number.",call.=FALSE)
    shiny::showModal(shiny::modalDialog(
      title = "Simulation counts",
      shiny::textInput("sa_generate_nrun", "Number of simulations per scenario:",
        value = if(is.null(input$nrun)) "" else input$nrun),
      shiny::textInput("sa_generate_prun", "Number of parallel simulations:",
        value = if(is.null(input$prun)) "" else input$prun),
      shiny::helpText("Parallel simulations cannot exceed the number of simulations; higher values will be reduced."),
      footer = shiny::tagList(
        htmltools::tagAppendAttributes(shiny::modalButton("Cancel"), id = "sa_generate_cancel"),
        shiny::actionButton("sa_generate_confirm", "Generate scenarios", icon = shiny::icon("cogs")))
    ))
  }))
  shiny::observeEvent(input$sa_generate_confirm,attempt({
    if(!sa_valid_name(input$sa_name))
      stop("Enter a batch name using letters, numbers, '.', '_' or '-', starting with a letter or number.",call.=FALSE)
    nrun <- suppressWarnings(as.integer(input$sa_generate_nrun))
    prun <- suppressWarnings(as.integer(input$sa_generate_prun))
    if(length(nrun)!=1L || length(prun)!=1L || is.na(nrun) || is.na(prun) ||
       !grepl("^[0-9]+$",input$sa_generate_nrun) || !grepl("^[0-9]+$",input$sa_generate_prun) || nrun<1L || prun<1L)
      stop("Enter positive whole numbers for both simulation counts.",call.=FALSE)
    prun <- min(prun,nrun)
    shiny::updateTextInput(session,"nrun",value=as.character(nrun))
    shiny::updateTextInput(session,"prun",value=as.character(prun))
    shiny::removeModal()
    generated(NULL)
    model <- snapshot()
    model$starting$nrun <- nrun
    model$starting$prun <- prun
    design <- sa_design(specs(),input$sa_n,input$sa_seed,identical(input$sa_strategy,'full'))
    filtered <- sa_filter_intervals(model,catalog(),design)
    design <- filtered$design
    if(!nrow(design)) stop(paste('No valid scenarios:',filtered$discarded,'discarded because From > To. Adjust the interval values.'),call.=FALSE)
    for(i in seq_len(nrow(design))) tryCatch(sa_apply(model,catalog(),design[i,,drop=FALSE]),
      error=function(e)stop(paste('Scenario',i,':',conditionMessage(e)),call.=FALSE))
    g <- list(model=model,catalog=catalog(),specs=specs(),design=design,seed=input$sa_seed,strategy=input$sa_strategy,
      candidates=filtered$candidates,discarded=filtered$discarded,name=input$sa_name)
    shiny::withProgress(message="Saving scenarios",value=0,{
      sa_save_batch(g,input$sa_name,progress=function() shiny::incProgress(1/nrow(design)))
    })
    generated(g)
    status(paste(nrow(design),'valid scenarios ready out of',filtered$candidates,'candidates;',
      filtered$discarded,'discarded because From > To. Saved batch:',input$sa_name))
  }))
  output$sa_status <- shiny::renderText(status())
  output$sa_preview <- DT::renderDT({
    g <- generated(); shiny::req(g)
    d <- g$design; names(d) <- vapply(g$catalog[names(d)],`[[`,character(1),'label')
    cbind(Scenario=seq_len(nrow(d)),d)
  },rownames=FALSE)
  output$sa_download_ui <- shiny::renderUI({
    shiny::req(generated())
    shiny::downloadButton('sa_download','Download scenario JSONs (.zip)',
      icon=shiny::icon('download'))
  })
  output$sa_download <- shiny::downloadHandler(filename=function()paste0('sensitivity-',Sys.Date(),'.zip'),content=function(file) {
    g <- generated(); shiny::req(g)
    dir <- tempfile('sensitivity-'); dir.create(dir); on.exit(unlink(dir,recursive=TRUE))
    shiny::withProgress(message='Writing scenarios',value=0,{
      sa_write_scenarios(g,dir,progress=function() shiny::incProgress(1/nrow(g$design)))
    })
    zip::zipr(file,list.files(dir,full.names=TRUE))
  })
  invisible(list(catalog=catalog,specs=specs,generated=generated,status=status))
}
