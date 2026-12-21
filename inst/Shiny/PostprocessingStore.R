# Persistent, immutable per-run stores. No Shiny state or live DB handles cross processes.
pp_version <- 5L
pp_quote <- function(x) paste0("'", gsub("'", "''", as.character(x), fixed = TRUE), "'")
pp_ident <- function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"')
pp_connect <- function(path, read_only = TRUE) {
  duckdb_home <- file.path(tempdir(),"duckdb-home")
  dir.create(duckdb_home,recursive=TRUE,showWarnings=FALSE)
  driver <- duckdb::duckdb(home=duckdb_home,allow_extensions=FALSE,
    config=list(memory_limit="512MB",threads="2",
      autoinstall_known_extensions="false",autoload_known_extensions="false"))
  DBI::dbConnect(driver, dbdir=path, read_only=read_only)
}
pp_sql <- function(path, sql, cache=TRUE) {
  key <- file.path(dirname(path),paste0(basename(path),"-",digest::digest(sql,algo="xxhash64"),".rds"))
  if(cache && file.exists(key)) {
    result <- tryCatch(readRDS(key),error=function(e)NULL)
    if(!is.null(result)) return(result)
  }
  con <- pp_connect(path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  result <- DBI::dbGetQuery(con, sql)
  # Only compact query results are persisted; positions and frame values bypass this.
  if(cache && as.numeric(object.size(result)) <= 16*1024^2) {
    tmp <- tempfile("query-",tmpdir=dirname(path))
    on.exit(unlink(tmp),add=TRUE)
    saveRDS(result,tmp)
    file.rename(tmp,key)
  }
  result
}
pp_files <- function() list(
  agents = c(file = "AGENT_POSITION_AND_STATUS.csv", time="DOUBLE", id="BIGINT", agent_type="INTEGER", x="DOUBLE", y="DOUBLE", z="DOUBLE", disease_state="INTEGER", room_id="INTEGER"),
  aerosol = c(file="AEROSOL.csv", time="DOUBLE", virus_concentration="DOUBLE", room_id="INTEGER"),
  contacts = c(file="CONTACT.csv", time="DOUBLE", agent_id1="BIGINT", agent_id2="BIGINT", room_id="INTEGER"),
  contact_matrix = c(file="CONTACTS_MATRIX.csv", time="DOUBLE", type1="INTEGER", type2="INTEGER", contacts="DOUBLE"),
  counters = c(file="counters.csv", Day="DOUBLE", "Agents births"="DOUBLE", "Agents deaths"="DOUBLE", "Agents in quarantine"="DOUBLE", "Number of swabs"="DOUBLE", "Number of agents infected \noutside the environment"="DOUBLE"))
pp_find_file <- function(directory,filename) {
  entries <- list.files(directory,all.files=TRUE,no..=TRUE,full.names=TRUE)
  entries <- entries[!dir.exists(entries)]
  matches <- entries[tolower(basename(entries))==tolower(filename)]
  if(length(matches)>1L) stop("Ambiguous files differing only by case in ",directory,": ",
    paste(basename(matches),collapse=", "))
  if(length(matches)) matches[[1]] else file.path(directory,filename)
}
pp_run_files <- function(folder,filenames) {
  vapply(filenames,function(filename) pp_find_file(folder,filename),character(1),USE.NAMES=FALSE)
}
pp_fingerprint <- function(files) {
  info <- file.info(files)
  digest::digest(list(files, info$size, as.numeric(info$mtime)), algo="xxhash64")
}
pp_import_run <- function(folder, destination, model, mapping) {
  con <- pp_connect(destination, FALSE)
  on.exit(DBI::dbDisconnect(con, shutdown=TRUE))
  DBI::dbBegin(con)
  specs <- pp_files()
  available <- setNames(logical(length(specs)), names(specs))
  reasons <- setNames(rep("File not found",length(specs)),names(specs))
  for (name in names(specs)) {
    spec <- specs[[name]]; file <- pp_find_file(folder,spec[[1]]); schema <- spec[-1]
    DBI::dbExecute(con, paste0("CREATE TABLE ", name, " (", paste(pp_ident(names(schema)), schema, collapse=","), ")"))
    if (!file.exists(file)) next
    if (file.info(file)$size == 0) {reasons[[name]] <- "Empty file without a schema";next}
    first <- utils::read.csv(file,header=FALSE,nrows=1,check.names=FALSE,stringsAsFactors=FALSE)
    if(ncol(first)!=length(schema)) stop("Unexpected CSV column count: ",file)
    # Native simulator logs have no header, whereas counters and exported CSVs do.
    has_header <- is.na(suppressWarnings(as.numeric(first[[1]][1])))
    # Positional schema accommodates historical headers but validates width/types.
    cols <- paste0(pp_quote(names(schema)), ":", pp_quote(unname(schema)), collapse=",")
    DBI::dbExecute(con, paste0("INSERT INTO ", name, " SELECT * FROM read_csv(",
      pp_quote(file), ", header=",tolower(as.character(has_header)),", columns={", cols, "}, auto_detect=false)"))
    available[[name]] <- TRUE
    reasons[[name]] <- ""
  }
  duplicates <- 0L
  if (available[['agents']]) {
    bad <- DBI::dbGetQuery(con, "SELECT count(*) n FROM agents WHERE time IS NULL OR id IS NULL OR time < 0")$n
    if (bad > 0) stop("Invalid agent identifiers/times in ", folder)
    duplicates <- DBI::dbGetQuery(con, "SELECT count(*) n FROM (SELECT id,time FROM agents GROUP BY id,time HAVING count(*) > 1)")$n

  }
  rooms <- mapping[!is.na(mapping$ID) & mapping$ID >= 0, c('ID','CanvasID','Name','type','area')]
  rooms <- unique(rooms)
  if (anyDuplicated(rooms$ID)) stop("Ambiguous room mapping")
  rooms$RoomID <- if(nrow(rooms)) paste0(rooms$Name, " (", rooms$type, " - ", rooms$area, ")") else character()
  DBI::dbWriteTable(con, "rooms", rooms)
  agents <- model$agents
  ordered <- c(Filter(function(a) length(a$entry_type)==1L && as.character(a$entry_type)=="Time window", agents),
               Filter(function(a) length(a$entry_type)==1L && as.character(a$entry_type)=="Daily Rate", agents))
  if (!length(ordered)) ordered <- agents # historical project schema
  DBI::dbWriteTable(con, "agent_types", data.frame(code=seq_along(ordered)-1L, agent_type=names(ordered)))
  floors <- model$floors
  DBI::dbWriteTable(con, "floors", data.frame(y=(floors$Order-1)*10, CanvasID=floors$Name, Order=floors$Order))
  # Preserve source event order; a timestep can contain exit/entry and motion events.
  # Snapshot metrics and animation use the last observation in each agent/timestep.
  fields <- c('agent_type','x','y','z','disease_state','room_id')
  filled <- paste0("last_value(", fields, " IGNORE NULLS) OVER w AS ", fields, collapse=",")
  DBI::dbExecute(con, paste0("CREATE TABLE agent_events AS SELECT *,
    disease_state IS DISTINCT FROM lag(disease_state,1,disease_state) OVER (PARTITION BY id ORDER BY time,event_order) AS state_changed
    FROM (SELECT time,id,rowid event_order,",filled,
    " FROM agents WINDOW w AS (PARTITION BY id ORDER BY time,rowid
    ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)) ORDER BY time,event_order"))
  DBI::dbExecute(con,"CREATE TABLE agent_history AS SELECT *,lead(time) OVER
    (PARTITION BY id ORDER BY time) next_time FROM (SELECT * FROM agent_events
    QUALIFY row_number() OVER (PARTITION BY id,time ORDER BY event_order DESC)=1) ORDER BY time,id")
  for(view in c(simulation_log="agent_history",simulation_events="agent_events")) {
    name <- if(view=="agent_history") "simulation_log" else "simulation_events"
    DBI::dbExecute(con,paste0("CREATE VIEW ",name," AS SELECT h.* EXCLUDE(agent_type,disease_state),
      coalesce(a.agent_type,cast(h.agent_type AS VARCHAR)) AS agent_type,
      CASE h.disease_state WHEN 0 THEN 'S' WHEN 1 THEN 'E' WHEN 2 THEN 'I' WHEN 3 THEN 'R' WHEN 4 THEN 'D' END AS disease_state,
      CASE WHEN h.y=10000 THEN 'Outside' ELSE f.CanvasID END AS CanvasID, f.\"Order\",
      r.RoomID FROM ",view," h LEFT JOIN agent_types a ON h.agent_type=a.code
      LEFT JOIN floors f ON h.y=f.y LEFT JOIN rooms r ON h.room_id=r.ID"))
  }
  # Preserve raw endpoint IDs: do not assume they are agent TYPE codes.
  DBI::dbExecute(con, "CREATE TABLE contact_events AS SELECT * EXCLUDE(previous_time) FROM
    (SELECT *,lag(time) OVER (PARTITION BY room_id,agent_id1,agent_id2 ORDER BY time) previous_time
    FROM contacts) WHERE previous_time IS NULL OR time-previous_time<>1")
  DBI::dbExecute(con, "CREATE TABLE aerosol_steps AS SELECT room_id,time,sum(virus_concentration) metric_value,
    count(virus_concentration) samples FROM aerosol GROUP BY room_id,time ORDER BY time,room_id")
  DBI::dbExecute(con, "CREATE TABLE contact_steps AS SELECT room_id,time,count(*) metric_value
    FROM contact_events GROUP BY room_id,time ORDER BY time,room_id")
  DBI::dbExecute(con, "CREATE TABLE aerosol_cumulative AS SELECT *,sum(metric_value) OVER
    (PARTITION BY room_id ORDER BY time) cumulative FROM aerosol_steps")
  DBI::dbExecute(con, "CREATE TABLE contact_cumulative AS SELECT *,sum(metric_value) OVER
    (PARTITION BY room_id ORDER BY time) cumulative FROM contact_steps")
  DBI::dbExecute(con, "CREATE TABLE evolution AS SELECT time,agent_type,disease_state,count(*) Number
    FROM simulation_log GROUP BY time,agent_type,disease_state")
  tables <- c(agents="agents", aerosol="aerosol", contacts="contacts")
  bounds <- lapply(names(tables), function(n) {
    d <- DBI::dbGetQuery(con,paste0("SELECT min(time) lo,max(time) hi,count(*) n_rows FROM ",tables[[n]]))
    data.frame(metric=n,available=available[[n]],d)
  })
  bounds <- do.call(rbind,bounds)
  # An empty contact log means zero only over a known observed run interval.
  observed <- bounds[bounds$metric %in% c('agents','aerosol') & bounds$n_rows > 0,]
  if (nrow(observed)) {
    idx <- bounds$metric=='contacts' & bounds$available & bounds$n_rows==0
    bounds$lo[idx] <- min(observed$lo); bounds$hi[idx] <- max(observed$hi)
  }
  DBI::dbWriteTable(con,"bounds",bounds)
  DBI::dbWriteTable(con,"availability",data.frame(metric=names(available),available=unname(available),reason=unname(reasons)))
  DBI::dbWriteTable(con,"diagnostics",data.frame(duplicate_agent_steps=as.numeric(duplicates)))
  DBI::dbCommit(con)
  invisible(TRUE)
}
pp_model_files <- function(directory) {
  files <- list.files(directory, pattern='\\.[Rr][Dd][Ss]$', full.names=TRUE)
  files[!dir.exists(files)]
}

pp_directory_browser <- function(input, session, id, roots, on_select, restricted=FALSE) {
  shinyFiles::shinyDirChoose(input, id, roots=roots, session=session, allowDirCreate=!restricted)
  shiny::observeEvent(input[[id]], {
    shiny::req(is.list(input[[id]]))
    path <- tryCatch({
      path <- shinyFiles::parseDirPath(roots,input[[id]])
      if(length(path)!=1L || is.na(path) || !nzchar(path)) stop("Select an existing results folder.")
      if(restricted) {
        root <- normalizePath(roots[["Results"]],mustWork=TRUE)
        path <- normalizePath(path,mustWork=TRUE)
        if(!identical(path,root) && !startsWith(path,paste0(root,.Platform$file.sep)))
          stop("Select a folder inside the shared results directory.")
        if(!dir.exists(path)) stop("Select an existing results folder.")
      }
      path
    },error=function(e) {
      shiny::showNotification(conditionMessage(e),type="error")
      NULL
    })
    if(!is.null(path)) on_select(path)
  },ignoreInit=TRUE)
}

pp_import <- function(directory, cache_root=tools::R_user_dir('FORGE4FLAME','cache'), progress=function(...) NULL, model_file=NULL) {
  directory <- normalizePath(directory, mustWork=TRUE)
  models <- pp_model_files(directory)
  if(length(model_file) && nzchar(model_file)) models <- models[basename(models)==model_file]
  if (!length(models)) stop('No model RDS found. Place the model RDS in the selected results folder, then load again.')
  if (length(models)!=1L) stop('Multiple RDS files found. Select the model in the Model RDS field before loading.')
  model <- readRDS(models[[1]])
  if(!is.list(model) || !all(c('starting','agents','floors','roomsINcanvas','disease') %in% names(model)))
    stop('The selected RDS is not a simulation model: ',basename(models[[1]]))
  mapfile <- pp_find_file(directory,'rooms_mapping.txt')
  source_fingerprint <- pp_fingerprint(c(models,mapfile))
  notices <- character()
  if(file.exists(mapfile) && file.info(mapfile)$size>0) {
    raw <- utils::read.table(mapfile,col.names=c('ID','x','y','z'))
    mapping <- withCallingHandlers(postproc_room_mapping(model,raw),warning=function(w) {
      notices <<- c(notices,conditionMessage(w));invokeRestart("muffleWarning")
    })
  } else {
    raw <- NULL
    mapping <- model$roomsINcanvas
    mapping$canvasRoomID <- mapping$ID
    mapping$ID <- rep(NA_integer_,nrow(mapping))
    notices <- c(notices,"rooms_mapping.txt unavailable: room-specific statistics and filters are omitted. Global statistics remain available.")
  }
  source_key <- digest::digest(list(pp_version,model,raw),algo='xxhash64')
  cache <- file.path(cache_root,digest::digest(directory,algo='xxhash64'))
  dir.create(cache,recursive=TRUE,showWarnings=FALSE)
  folders <- list.dirs(directory,recursive=FALSE,full.names=TRUE)
  specs <- pp_files(); filenames <- vapply(specs,`[[`,character(1),1)
  folders <- folders[vapply(folders,function(f) {
    run_files <- pp_run_files(f,c(filenames,'run_metadata.json'))
    any(file.exists(run_files)) || grepl('^seed[0-9]+$',basename(f),ignore.case=TRUE)
  },logical(1))]
  if (!length(folders)) stop('No simulation folders found.')
  runs <- vector('list',length(folders)); imported <- 0L
  for (i in seq_along(folders)) {
    f <- folders[[i]]; files <- pp_run_files(f,c(filenames,'run_metadata.json'))
    fingerprint <- pp_fingerprint(files)
    key <- digest::digest(list(source_key,f,fingerprint),algo='xxhash64')
    path <- file.path(cache,paste0(key,'.duckdb'))
    reused <- file.exists(path)
    progress(i-1L,length(folders),basename(f))
    if (!reused) {
      tmp <- tempfile('import-',tmpdir=cache,fileext='.duckdb')
      tryCatch({
        pp_import_run(f,tmp,model,mapping)
        if (!identical(fingerprint,pp_fingerprint(files))) stop('Files changed during import: ',f)
        if (!file.rename(tmp,path)) stop('Unable to publish imported run.')
      },error=function(e) {unlink(c(tmp,paste0(tmp,'.wal')));stop(e)})
      imported <- imported+1L
    }
    bounds <- pp_sql(path,'SELECT * FROM bounds')
    metadata_file <- pp_find_file(f,'run_metadata.json')
    metadata <- if(file.exists(metadata_file)) jsonlite::fromJSON(metadata_file,bigint_as_char=TRUE) else list()
    seed <- if(length(metadata$seed)==1L) as.character(metadata$seed) else
      if(grepl('^seed[0-9]+$',basename(f),ignore.case=TRUE)) sub('^seed','',basename(f),ignore.case=TRUE) else NA_character_
    runs[[i]] <- list(seed=seed,run_id=digest::digest(f,algo='xxhash64'),Folder=basename(f),path=path,
      fingerprint=fingerprint,reused=reused,bounds=bounds,
      availability=pp_sql(path,'SELECT * FROM availability'))
  }
  if(!identical(source_fingerprint,pp_fingerprint(c(models,mapfile))) ||
     any(vapply(seq_along(folders),function(i) !identical(runs[[i]]$fingerprint,
       pp_fingerprint(pp_run_files(folders[[i]],c(filenames,'run_metadata.json')))),logical(1))))
    stop('Results changed during import. Retry after the simulations finish writing.')
  progress(length(folders),length(folders),'Ready')
  list(directory=directory,cache=cache,model=model,model_path=models[[1]],mapping=mapping,runs=runs,
       warnings=notices,
       version=digest::digest(vapply(runs,`[[`,character(1),'fingerprint')),imported=imported)
}
# Resolve rooms once per run. Unmapped recorded rooms remain usable with All.
pp_outcome_room_ids <- function(run, rooms=NULL) {
  ids <- as.character(pp_sql(run$path,'SELECT ID FROM rooms WHERE ID>=0
    UNION SELECT room_id AS ID FROM aerosol WHERE room_id>=0
    UNION SELECT room_id AS ID FROM agents WHERE room_id>=0')$ID)
  if(length(rooms) && !'All' %in% rooms) ids <- intersect(ids,as.character(rooms))
  ids
}
pp_outcome_aerosol_sql <- function(ids) {
  paste0('SELECT time,avg(room_value) AS metric_value FROM (
    SELECT time,room_id,avg(virus_concentration) AS room_value FROM aerosol
    WHERE room_id IN (',paste(pp_quote(ids),collapse=','),')
    GROUP BY time,room_id) GROUP BY time ORDER BY time')
}
pp_outcome_infections_sql <- function(ids) {
  paste0('SELECT time,count(*)/',length(ids),'.0 AS metric_value FROM (
    SELECT *,row_number() OVER (PARTITION BY id ORDER BY time,event_order) infection_number FROM (
      SELECT id,time,event_order,room_id,disease_state,first_value(disease_state) OVER
      (PARTITION BY id ORDER BY time,event_order) initial_state,lag(disease_state) OVER
      (PARTITION BY id ORDER BY time,event_order) previous_state FROM agent_events)
    WHERE initial_state=0 AND previous_state=0 AND disease_state IN (1,2))
    WHERE infection_number=1 AND room_id IN (',paste(pp_quote(ids),collapse=','),')
    GROUP BY time ORDER BY time')
}
# Compact scenario outcomes: one row per run and measure, never raw trajectories in R.
pp_outcomes <- function(store, selected=NULL, rooms=NULL) {
  step <- as.numeric(store$model$starting$step)
  pp_bind(lapply(pp_runs(store,selected),function(run) {
    room_ids <- pp_outcome_room_ids(run,rooms)
    rows <- lapply(c(peak='aerosol',infections='agents'),function(metric) {
      bounds <- run$bounds[run$bounds$metric==metric,]
      available <- any(run$availability$metric==metric & run$availability$available) &&
        nrow(bounds)==1L && is.finite(bounds$lo) && is.finite(bounds$hi) && length(room_ids)>0
      value <- NA_real_
      peak_time <- NA_real_
      if(available) {
        sql <- if(metric=='aerosol') paste0('SELECT metric_value,time FROM (',
          pp_outcome_aerosol_sql(room_ids),') WHERE metric_value IS NOT NULL ORDER BY metric_value DESC,time ASC LIMIT 1') else paste0('SELECT coalesce(sum(metric_value),0) AS metric_value FROM (',
          pp_outcome_infections_sql(room_ids),')')
        result <- pp_sql(run$path,sql)
        if(nrow(result)) {
          value <- as.numeric(result$metric_value)
          if(metric=='aerosol') peak_time <- as.numeric(result$time)*step
        }
      }
      coverage <- bounds
      # Aerosol output can be sparse (first positive concentration varies by seed).
      # Use the agent log's enclosing simulation interval when it is available.
      if(metric=='aerosol' && available) {
        agents <- run$bounds[run$bounds$metric=='agents',]
        if(nrow(agents)==1L && is.finite(agents$lo) && is.finite(agents$hi) &&
           agents$lo<=bounds$lo && agents$hi>=bounds$hi) coverage <- agents
      }
      data.frame(Folder=run$Folder,Seed=run$seed,
        Selected_rooms=length(room_ids),Measure=if(metric=='aerosol') 'peak' else 'infections',Value=value,Peak_time=peak_time,
        Start=if(available) coverage$lo*step else NA_real_,
        End=if(available) coverage$hi*step else NA_real_,
        Samples_start=if(available) bounds$lo*step else NA_real_,
        Samples_end=if(available) bounds$hi*step else NA_real_,
        Source=store$directory,Disease=postproc_disease_name(store$model),
        stringsAsFactors=FALSE)
    })
    pp_bind(rows)
  }))
}
pp_mean_outcome <- function(store, selected=NULL, measure='peak', sample_times=NULL, rooms=NULL, outcomes=NULL) {
  if(is.null(outcomes)) outcomes <- pp_outcomes(store,selected,rooms)
  valid <- outcomes[outcomes$Measure==measure & is.finite(outcomes$Value),,drop=FALSE]
  if(!nrow(valid)) stop('No available data for this mean curve.')
  if(nrow(unique(valid[c('Start','End')]))!=1L)
    stop('Mean curves require the same simulation start and end time.')
  step <- as.numeric(store$model$starting$step)
  curves <- lapply(pp_runs(store,valid$Folder),function(run) {
    ids <- pp_outcome_room_ids(run,rooms)
    if(measure=='peak') {
      d <- pp_sql(run$path,pp_outcome_aerosol_sql(ids))
      d <- d[is.finite(d$metric_value),]
    } else {
      d <- pp_sql(run$path,pp_outcome_infections_sql(ids))
      d$metric_value <- cumsum(as.numeric(d$metric_value))
    }
    d$time <- d$time*step
    d
  })
  if(measure=='peak') {
    times <- sort(Reduce(intersect,lapply(curves,`[[`,'time')))
    if(!is.null(sample_times)) times <- intersect(times,sample_times)
    if(!length(times)) stop('No common aerosol sample times across the available simulations.')
    values <- lapply(curves,function(d) d$metric_value[match(times,d$time)])
  } else {
    times <- sort(unique(c(valid$Start,valid$End,unlist(lapply(curves,`[[`,'time')))))
    values <- lapply(curves,function(d) c(0,d$metric_value)[findInterval(times,d$time)+1L])
  }
  curve <- data.frame(Time=times,Value=Reduce(`+`,values)/length(values),Runs=length(values))
  reference <- valid[1,,drop=FALSE]
  reference$Folder <- 'Mean curve';reference$Seed <- NA_character_
  reference$Value <- if(measure=='peak') max(curve$Value) else tail(curve$Value,1)
  reference$Peak_time <- if(measure=='peak') curve$Time[which.max(curve$Value)] else NA_real_
  reference$Samples_start <- min(times);reference$Samples_end <- max(times)
  reference$Runs <- nrow(valid)
  list(curve=curve,reference=reference)
}
pp_outcome_run_label <- function(run) {
  if(length(run$seed)==1L && !is.na(run$seed)) paste0('Seed ',run$seed,' (',run$Folder,')') else paste0('Run: ',run$Folder)
}
pp_outcome_seed_curves <- function(store, selected=NULL, rooms='All', measure='peak', outcomes=NULL) {
  if(is.null(outcomes)) outcomes <- pp_outcomes(store,selected,rooms)
  valid <- outcomes[outcomes$Measure==measure & is.finite(outcomes$Value),,drop=FALSE]
  if(!nrow(valid)) return(data.frame())
  step <- as.numeric(store$model$starting$step)
  pp_bind(lapply(pp_runs(store,valid$Folder),function(run) {
    ids <- pp_outcome_room_ids(run,rooms)
    if(measure=='peak') {
      d <- pp_sql(run$path,pp_outcome_aerosol_sql(ids))
      d <- d[is.finite(d$metric_value),,drop=FALSE]
      times <- d$time*step;values <- d$metric_value
    } else {
      d <- pp_sql(run$path,pp_outcome_infections_sql(ids))
      bounds <- valid[valid$Folder==run$Folder,]
      times <- sort(unique(c(bounds$Start,bounds$End,d$time*step)))
      values <- c(0,cumsum(as.numeric(d$metric_value)))[findInterval(times,d$time*step)+1L]
    }
    data.frame(Time=times,Value=values,Curve=rep(pp_outcome_run_label(run),length(times)),
      Folder=rep(run$Folder,length(times)),stringsAsFactors=FALSE)
  }))
}
pp_outcome_room_panels <- function(store, selected=NULL, rooms='All', measure='peak', page=1L, page_size=6L, separate_seeds=FALSE) {
  ids <- if('All' %in% rooms) unique(unlist(lapply(store$runs,pp_outcome_room_ids))) else unique(as.character(rooms))
  ids <- ids[order(suppressWarnings(as.numeric(ids)),ids)]
  pages <- max(1L,ceiling(length(ids)/page_size))
  page <- max(1L,min(pages,as.integer(page)))
  shown <- head(ids[seq_along(ids)>(page-1L)*page_size],page_size)
  values <- curves <- peaks <- comparisons <- seed_curves <- list(); messages <- character()
  for(id in shown) {
    mapping <- store$mapping[!is.na(store$mapping$ID) & as.character(store$mapping$ID)==id,,drop=FALSE]
    label <- if(nrow(mapping)) paste0(mapping$Name[1],' (',mapping$CanvasID[1],'; ID ',id,')') else paste('Room ID',id)
    annotate <- function(d) {d$Room <- rep(label,nrow(d));d}
    safe <- function(expr) tryCatch(expr,error=function(e) {
      messages <<- c(messages,paste0(label,': ',conditionMessage(e)));NULL
    })
    current <- safe(pp_outcomes(store,selected,rooms=id))
    if(!is.null(current)) {
      values[[id]] <- annotate(current)
      p <- current[current$Measure==measure & is.finite(current$Value),,drop=FALSE]
      p$Scenario <- rep('Comparison',nrow(p));peaks[[paste0(id,'current')]] <- annotate(p)
    }
    if(separate_seeds) {
      individual <- safe(pp_outcome_seed_curves(store,selected,rooms=id,measure=measure))
      if(!is.null(individual)) seed_curves[[id]] <- annotate(individual)
    }
    baseline <- safe(pp_mean_outcome(store,measure=measure,rooms=id))
    if(is.null(baseline)) next
    b <- baseline$curve;b$Curve <- 'Baseline: all simulations';curves[[paste0(id,'baseline')]] <- annotate(b)
    b <- baseline$reference;b$Scenario <- 'Baseline curve peak';peaks[[paste0(id,'baseline')]] <- annotate(b)
    comparison <- safe(pp_mean_outcome(store,selected,measure,sample_times=baseline$curve$Time,rooms=id))
    if(is.null(comparison)) next
    d <- comparison$curve;d$Curve <- 'Selected simulations';curves[[paste0(id,'current')]] <- annotate(d)
    d <- safe(pp_compare_outcomes(baseline$reference,comparison$reference,measure))
    if(!is.null(d)) comparisons[[id]] <- annotate(d)
  }
  list(values=pp_bind(values),curves=pp_bind(curves),seed_curves=pp_bind(seed_curves),peaks=pp_bind(peaks),
    comparisons=pp_bind(comparisons),messages=unique(messages),page=page,pages=pages,
    total_rooms=length(ids),shown_rooms=length(shown))
}
pp_compare_outcomes <- function(baseline, current, measure) {
  b <- baseline[baseline$Measure==measure & is.finite(baseline$Value),,drop=FALSE]
  c <- current[current$Measure==measure & is.finite(current$Value),,drop=FALSE]
  if(!nrow(b) || !nrow(c)) stop('This measure requires available data in both baseline and comparison.')
  intervals <- unique(rbind(b[c('Start','End')],c[c('Start','End')]))
  if(nrow(intervals)!=1L) stop('Observed time intervals differ. Comparisons require the same start and end time for all included runs.')
  if(measure=='infections' && length(unique(c(b$Disease,c$Disease)))!=1L)
    stop('Infection comparisons require the same disease model.')
  reference <- mean(b$Value)
  data.frame(Measure=measure,Baseline_runs=if('Runs' %in% names(b)) sum(b$Runs) else nrow(b),
    Comparison_runs=if('Runs' %in% names(c)) sum(c$Runs) else nrow(c),
    Baseline_reference=reference,Comparison_reference=mean(c$Value),
    Difference=reference-mean(c$Value),
    Reduction_percent=if(reference==0) NA_real_ else 100*(reference-mean(c$Value))/reference)
}
pp_runs <- function(store, selected=NULL, metric=NULL) {
  runs <- store$runs
  if (length(selected) && !'All' %in% selected) runs <- Filter(function(r) r$Folder %in% selected,runs)
  if (!is.null(metric)) runs <- Filter(function(r) any(r$availability$metric==metric & r$availability$available),runs)
  runs
}
pp_bind <- function(x) as.data.frame(dplyr::bind_rows(x))
pp_query <- function(store, sql, selected=NULL, metric=NULL) {
  pp_bind(lapply(pp_runs(store,selected,metric), function(r) {
    d <- pp_sql(r$path,sql); d$Folder <- rep(r$Folder,nrow(d)); d
  }))
}
pp_condition <- function(column, values) {
  if (!length(values) || 'All' %in% values) return('TRUE')
  paste0(pp_ident(column),' IN (',paste(pp_quote(values),collapse=','),')')
}
pp_where <- function(filters, states=TRUE) {
  parts <- c(pp_condition('RoomID',filters$rooms),pp_condition('CanvasID',filters$floors),
    pp_condition('agent_type',filters$agents))
  if (states) parts <- c(parts,pp_condition('disease_state',filters$states))
  paste(parts,collapse=' AND ')
}
pp_bucket <- function(step,granularity) {
  divisor <- switch(granularity,step=step,minute=60,hour=3600,day=86400,week=604800,month=2592000,step)
  if (!is.finite(step) || step<=0) stop('Invalid simulation step')
  paste0('floor(time*',format(step,scientific=FALSE),'/',format(divisor,scientific=FALSE),')')
}
pp_complete <- function(data, run, metric, bucket_factor, dimensions, metric_value) {
  bounds <- run$bounds[run$bounds$metric==metric,]
  if (!nrow(bounds) || !is.finite(bounds$lo) || !is.finite(bounds$hi)) return(data)
  ticks <- seq(floor(bounds$lo*bucket_factor),floor(bounds$hi*bucket_factor))
  n <- length(ticks)*prod(lengths(dimensions))
  if (n>2e6) stop('Too many plot points. Select a coarser time interval or fewer facets.')
  grid <- do.call(expand.grid,c(list(time_granular=ticks),dimensions,stringsAsFactors=FALSE))
  out <- merge(grid,data,all.x=TRUE,by=names(grid))
  out[[metric_value]][is.na(out[[metric_value]])] <- 0
  out$Folder <- run$Folder
  out
}
pp_factor <- function(store,granularity) {
  step <- as.numeric(store$model$starting$step)
  step/switch(granularity,step=step,minute=60,hour=3600,day=86400,week=604800,month=2592000,step)
}
pp_disease <- function(store,filters,granularity='day',measure='all_states',facet_agent=FALSE,normalize=FALSE,facet_room=NULL,cumulative=FALSE) {
  has_room <- if(is.null(facet_room)) length(filters$rooms)>1L && !'All' %in% filters$rooms else isTRUE(facet_room)
  facet_agent <- facet_agent && length(filters$agents)>0 && !'All' %in% filters$agents
  dims <- c('disease_state',if(facet_agent)'agent_type',if(has_room)'RoomID')
  states <- unique(strsplit(postproc_disease_name(store$model),'')[[1]])
  if (length(filters$states) && !'All' %in% filters$states) states <- intersect(states,filters$states)
  dimensions <- list(disease_state=states)
  if (facet_agent) dimensions$agent_type <- filters$agents
  if (has_room) dimensions$RoomID <- filters$rooms
  bucket <- pp_bucket(as.numeric(store$model$starting$step),granularity)
  parts <- lapply(pp_runs(store,filters$sims,'agents'),function(run) {
    base <- paste0('SELECT *,',bucket,' time_granular FROM simulation_events WHERE ',pp_where(filters,FALSE))
    if (measure=='state_changes') base <- paste0('SELECT * FROM (',base,') WHERE state_changed')
    if (measure=='final_state') base <- paste0('SELECT * FROM (',base,') QUALIFY row_number() OVER (PARTITION BY id,time_granular',
      if(has_room)',RoomID',' ORDER BY time DESC,event_order DESC)=1')
    columns <- paste(c('time_granular',dims),collapse=',')
    query <- paste0('SELECT ',columns,',count(*) Count FROM (SELECT DISTINCT id,',columns,
      if(measure=='state_changes')',time,event_order',' FROM (',base,') WHERE ',pp_condition('disease_state',filters$states),
      ') GROUP BY ',columns)
    d <- pp_sql(run$path,query)
    pp_complete(d,run,'agents',pp_factor(store,granularity),dimensions,'Count')
  })
  d <- pp_bind(parts)
  if (!nrow(d)) return(NULL)
  if (normalize) {
    groups <- c('Folder','time_granular',setdiff(dims,'disease_state'))
    d <- d %>% dplyr::group_by(dplyr::across(dplyr::all_of(groups))) %>%
      dplyr::mutate(Count=ifelse(sum(Count)>0,100*Count/sum(Count),0)) %>% dplyr::ungroup()
  }
  if (cumulative && nrow(d)) {
    group_cols <- c('Folder',if(has_room)'RoomID',if(facet_agent)'agent_type','disease_state')
    d <- d %>% dplyr::arrange(dplyr::across(dplyr::all_of(c(group_cols,'time_granular')))) %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) %>%
      dplyr::mutate(Count=cumsum(Count)) %>% dplyr::ungroup()
  }
  d$disease_state <- factor(d$disease_state,levels=states)
  base::attr(d,'has_room') <- has_room
  d
}
pp_metric <- function(store,metric,filters,granularity='day',facet_room=FALSE,cumulative=FALSE) {
  table <- if(metric=='contacts') 'contact_steps' else 'aerosol_steps'
  bucket <- pp_bucket(as.numeric(store$model$starting$step),granularity)
  rooms <- unique(store$mapping[!is.na(store$mapping$ID) & store$mapping$ID>=0,c('ID','CanvasID','Name','type','area')])
  rooms$RoomID <- if(nrow(rooms)) paste0(rooms$Name,' (',rooms$type,' - ',rooms$area,')') else character()
  if(length(filters$rooms) && !'All' %in% filters$rooms) rooms <- rooms[rooms$RoomID %in% filters$rooms,]
  if(length(filters$floors) && !'All' %in% filters$floors) rooms <- rooms[rooms$CanvasID %in% filters$floors,]
  dims <- if(facet_room) list(RoomID=unique(rooms$RoomID)) else list()
  query <- paste0('SELECT ',bucket,' time_granular',if(facet_room)',r.RoomID',',sum(metric_value) AS "Value" FROM ',table,
    ' s LEFT JOIN rooms r ON s.room_id=r.ID WHERE ',pp_condition('RoomID',filters$rooms),' AND ',pp_condition('CanvasID',filters$floors),
    ' GROUP BY time_granular',if(facet_room)',r.RoomID')
  d <- pp_bind(lapply(pp_runs(store,filters$sims,metric),function(run) {
    pp_complete(pp_sql(run$path,query),run,metric,pp_factor(store,granularity),dims,'Value')
  }))
  if(cumulative && nrow(d)) d <- d %>% dplyr::arrange(time_granular) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c('Folder',if(facet_room)'RoomID')))) %>%
    dplyr::mutate(Value=cumsum(Value)) %>% dplyr::ungroup()
  d
}
pp_new_infections <- function(store,filters,granularity='day',facet_agent=FALSE,facet_room=NULL) {
  # Conta gli agenti che passano da S a E (o S a I se E non è nel modello)
  has_room <- if(is.null(facet_room)) length(filters$rooms)>1L && !'All' %in% filters$rooms else isTRUE(facet_room)
  facet_agent <- facet_agent && length(filters$agents)>0 && !'All' %in% filters$agents
  dims <- c('time_granular',if(facet_agent)'agent_type',if(has_room)'RoomID')
  states <- unique(strsplit(postproc_disease_name(store$model),'')[[1]])
  target_state <- if('E' %in% states) 'E' else 'I'
  bucket <- pp_bucket(as.numeric(store$model$starting$step),granularity)
  parts <- lapply(pp_runs(store,filters$sims,'agents'),function(run) {
    base <- paste0('SELECT *,',bucket,' time_granular FROM simulation_events WHERE ',pp_where(filters,FALSE))
    columns <- paste(c('time_granular',if(facet_agent)'agent_type',if(has_room)'RoomID'),collapse=',')
    query <- paste0('SELECT ',columns,',count(DISTINCT id) Count FROM (',base,
      ') WHERE state_changed AND disease_state_prev = "S" AND disease_state = "',target_state,'" GROUP BY ',columns)
    d <- pp_sql(run$path,query)
    dimensions <- list()
    if(facet_agent) dimensions$agent_type <- filters$agents
    if(has_room) dimensions$RoomID <- filters$rooms
    pp_complete(d,run,'agents',pp_factor(store,granularity),dimensions,'Count')
  })
  d <- pp_bind(parts)
  if (!nrow(d)) return(NULL)
  d$State <- target_state
  base::attr(d,'has_room') <- has_room
  d
}
pp_room_values <- function(store,time,feature,folder=NULL,average=FALSE) {
  metric <- if(feature=='CumulContact') 'contacts' else 'aerosol'
  table <- if(metric=='contacts') 'contact_cumulative' else 'aerosol_cumulative'
  metric_value <- if(feature=='Aerosol') 'metric_value' else 'cumulative'
  runs <- pp_runs(store,if(average) NULL else folder,metric)
  values <- lapply(runs,function(run) {
    b <- run$bounds[run$bounds$metric==metric,]
    if(!is.finite(b$hi) || time<b$lo || time>b$hi) return(NULL)
    d <- pp_sql(run$path,paste0('SELECT r.ID,coalesce(s.',metric_value,',0) IDtoColor FROM rooms r LEFT JOIN
      (SELECT * FROM ',table,' WHERE time<=',as.numeric(time),' QUALIFY row_number() OVER
      (PARTITION BY room_id ORDER BY time DESC)=1) s ON r.ID=s.room_id'),cache=FALSE)
    d
  })
  d <- pp_bind(values)
  if(!nrow(d)) return(data.frame(ID=integer(),IDtoColor=numeric()))
  d %>% dplyr::group_by(ID) %>% dplyr::summarise(IDtoColor=mean(IDtoColor),.groups='drop')
}
.pp_scale_cache <- new.env(parent=emptyenv())
pp_scale <- function(store,feature,folder=NULL,average=FALSE) {
  metric <- if(feature=='CumulContact') 'contacts' else 'aerosol'
  table <- if(metric=='contacts') 'contact_cumulative' else 'aerosol_cumulative'
  column <- if(feature=='Aerosol') 'metric_value' else 'cumulative'
  if(!average) {
    d <- pp_query(store,paste0('SELECT max(',column,') metric_value FROM ',table),folder,metric)
    metric_value <- if(nrow(d)) max(d$metric_value,na.rm=TRUE) else 1
    return(if(!is.finite(metric_value)||metric_value<=0) 1 else metric_value)
  }
  # Same quantity pp_room_values draws: per room, the mean across runs at each time; the scale is its maximum.
  key <- paste(store$version,feature)
  if(!is.null(.pp_scale_cache[[key]])) return(.pp_scale_cache[[key]])
  runs <- lapply(pp_runs(store,NULL,metric),function(run) list(
    bounds=run$bounds[run$bounds$metric==metric,],
    d=pp_sql(run$path,paste0('SELECT room_id,time,',column,' AS room_value FROM ',table,
      ' WHERE room_id IN (SELECT ID FROM rooms) ORDER BY room_id,time'))))
  times <- sort(unique(unlist(lapply(runs,function(x) x$d$time))))
  rooms <- unique(unlist(lapply(runs,function(x) x$d$room_id)))
  sums <- matrix(0,length(times),length(rooms));n <- numeric(length(times))
  for(x in runs) {
    inside <- is.finite(x$bounds$hi) & times>=x$bounds$lo & times<=x$bounds$hi
    if(!any(inside)) next
    for(room in split(x$d,x$d$room_id)) {
      v <- c(0,room$room_value)[findInterval(times,room$time)+1L]
      j <- match(room$room_id[1],rooms)
      sums[inside,j] <- sums[inside,j]+v[inside]
    }
    n <- n+inside
  }
  metric_value <- if(any(n>0)) max((sums/pmax(n,1))[n>0,,drop=FALSE],na.rm=TRUE) else 1
  if(!is.finite(metric_value)||metric_value<=0) metric_value <- 1
  .pp_scale_cache[[key]] <- metric_value
  metric_value
}
# Small per-process LRU for temporal blocks, never a cross-seed raw log.
.pp_frame_cache <- new.env(parent=emptyenv())
pp_frame <- function(store,folder,time) {
  if(!is.numeric(time) || length(time)!=1L || !is.finite(time) || time<0)
    stop('Frame time must be a single finite, non-negative number.',call.=FALSE)
  runs <- pp_runs(store,folder,'agents')
  if(length(runs)!=1L) return(data.frame())
  path <- runs[[1]]$path
  block <- floor(time/120)*120
  key <- paste(path,block,sep=":")
  if(!exists(key,.pp_frame_cache,inherits=FALSE)) {
    # Hard row cap bounds the R allocation for dense logs. Fall back to one frame.
    d <- pp_sql(path,paste0('SELECT * EXCLUDE(state_changed,RoomID) FROM simulation_log
      WHERE time<',block+120,' AND (next_time>',block,' OR next_time IS NULL) LIMIT 250001'),cache=FALSE)
    if(nrow(d)>250000) {
      return(pp_sql(path,paste0('SELECT * EXCLUDE(next_time,state_changed,RoomID) FROM simulation_log
        WHERE time<=',as.numeric(time),' AND (next_time>',as.numeric(time),' OR next_time IS NULL)'),cache=FALSE))
    }
    keys <- ls(.pp_frame_cache)
    if(length(keys)>=2L) rm(list=keys,envir=.pp_frame_cache)
    assign(key,d,.pp_frame_cache)
  }
  d <- get(key,.pp_frame_cache,inherits=FALSE)
  d[d$time<=time & (is.na(d$next_time)|d$next_time>time),setdiff(names(d),'next_time'),drop=FALSE]
}
pp_export <- function(store,filters,directory) {
  dir.create(directory,recursive=TRUE,showWarnings=FALSE)
  for(run in pp_runs(store,filters$sims)) {
    target <- file.path(directory,run$Folder);dir.create(target,showWarnings=FALSE)
    con <- pp_connect(run$path); tryCatch({
      queries <- list(SIMULATION_LOG_filtered=paste0('SELECT * FROM simulation_log WHERE ',pp_where(filters)),
        AEROSOL_filtered=paste0('SELECT a.*,r.* EXCLUDE(ID) FROM aerosol a LEFT JOIN rooms r ON a.room_id=r.ID WHERE ',
          pp_condition('RoomID',filters$rooms),' AND ',pp_condition('CanvasID',filters$floors)),
        CONTACT_filtered=paste0('SELECT c.*,r.* EXCLUDE(ID) FROM contact_events c LEFT JOIN rooms r ON c.room_id=r.ID WHERE ',
          pp_condition('RoomID',filters$rooms),' AND ',pp_condition('CanvasID',filters$floors)),
        CONTACT_MATRIX_filtered=paste0('SELECT * FROM contact_matrix WHERE ',
          if(!length(filters$agents)||'All' %in% filters$agents) 'TRUE' else paste0(
            'type1 IN (SELECT code FROM agent_types WHERE ',pp_condition('agent_type',filters$agents),') OR type2 IN
            (SELECT code FROM agent_types WHERE ',pp_condition('agent_type',filters$agents),')')),
        COUNTERS_filtered='SELECT * FROM counters')
      channels <- c(SIMULATION_LOG_filtered="agents",AEROSOL_filtered="aerosol",
        CONTACT_filtered="contacts",CONTACT_MATRIX_filtered="contact_matrix",COUNTERS_filtered="counters")
      for(name in names(queries)) {
        if(!any(run$availability$metric==channels[[name]] & run$availability$available)) next
        DBI::dbExecute(con,paste0('COPY (',queries[[name]],') TO ',
          pp_quote(file.path(target,paste0(name,'.csv'))),' (HEADER, DELIMITER ",")'))
      }
    },finally=DBI::dbDisconnect(con,shutdown=TRUE))
  }
  saveRDS(filters,file.path(directory,'FILTER_INFO.RDs'))
  catalog <- pp_bind(lapply(pp_runs(store,filters$sims),function(run) {
    d <- merge(run$availability,run$bounds[,c('metric','lo','hi','n_rows')],by='metric',all.x=TRUE)
    d$Folder <- run$Folder;d$run_id <- run$run_id;d$seed <- run$seed;d
  }))
  utils::write.csv(catalog,file.path(directory,'MANIFEST.csv'),row.names=FALSE)
  if(length(store$warnings)) writeLines(store$warnings,file.path(directory,'WARNINGS.txt'))
}

pp_max_time <- function(store) {
  bounds <- pp_bind(lapply(store$runs,`[[`,'bounds'))
  metric_value <- max(bounds$hi,na.rm=TRUE)
  if(is.finite(metric_value)) metric_value else 0
}
pp_trajectory <- function(store,folder) {
  d <- pp_query(store,'SELECT agent_type,max(time) AS time FROM simulation_log GROUP BY agent_type',folder,'agents')
  base::attr(d,'store') <- store;base::attr(d,'folder') <- folder
  class(d) <- c('pp_trajectory',class(d));d
}

# Legacy simulation search operates on the precomputed evolution table, not trajectories.
pp_search_sql <- function(store) {
  states <- unique(strsplit(postproc_disease_name(store$model),'')[[1]])
  paste0('SELECT time AS Day,agent_type,',paste(vapply(states,function(state)
    paste0('sum(CASE WHEN disease_state=',pp_quote(state),' THEN Number ELSE 0 END) AS ',pp_ident(state)),character(1)),collapse=','),
    ' FROM evolution GROUP BY time,agent_type')
}
pp_search_ranges <- function(store) {
  columns <- c('Day',unique(strsplit(postproc_disease_name(store$model),'')[[1]]))
  query <- paste0('SELECT ',paste(vapply(columns,function(n)
    paste0('min(',pp_ident(n),') AS ',pp_ident(paste0(n,'_min')),',max(',pp_ident(n),') AS ',pp_ident(paste0(n,'_max'))),character(1)),collapse=','),
    ' FROM (',pp_search_sql(store),')')
  d <- pp_query(store,query,metric='agents')
  setNames(lapply(columns,function(n) {
    x <- c(d[[paste0(n,'_min')]],d[[paste0(n,'_max')]])
    if(any(is.finite(x))) range(x,na.rm=TRUE) else c(0,0)
  }),columns)
}
pp_search_runs <- function(store,selected,ranges) {
  active <- names(ranges)[vapply(names(ranges),function(n)
    length(selected[[n]])==2L && !isTRUE(all.equal(as.numeric(selected[[n]]),as.numeric(ranges[[n]]))),logical(1))]
  if(!length(active)) return(vapply(store$runs,`[[`,character(1),'Folder'))
  conditions <- vapply(active,function(n) {
    r <- as.numeric(selected[[n]])
    if(any(!is.finite(r))) stop('Invalid simulation search range')
    paste0(pp_ident(n),' BETWEEN ',r[1],' AND ',r[2])
  },character(1))
  d <- pp_query(store,paste0('SELECT count(*) matches FROM (',pp_search_sql(store),') WHERE ',paste(conditions,collapse=' AND ')),metric='agents')
  d$Folder[d$matches>0]
}
