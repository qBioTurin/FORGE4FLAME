# Shared controls: the exact same component is used by both post-processing tabs.
pp_evolution_ui <- function(comparison=FALSE) {
  node <- fluidRow(
                box(width = 12, collapsed = FALSE, collapsible = TRUE,
                    title = div(class = "icon-container", style="margin-top:20px",
                                h3("Disease State Evolution", icon("chart-line")),
                                div(class = "icon-text", "Visualise how disease states (S, E, I, R, D), contacts, or aerosol evolve over time with customizable filters for granularity, agent type, and room.")
                    ),
                    fluidRow(
                      box(width = 12, status = "info", solidHeader = TRUE, collapsible = TRUE,
                          title = div(class = "icon-container",
                                      h4("Filters", icon("filter")),
                                      div(class = "icon-text", "Customize the visualization by filtering data.")
                          ),
                          if(comparison) {
                            fluidRow(
                              column(3,
                                     checkboxInput("diseaseEvol_difference",
                                                  label = "Show difference from baseline",
                                                  value = FALSE)
                              ),
                              column(9,
                                     helpText("Scenario mean minus baseline mean at matching times and groups. In difference mode, individual curves and uncertainty bands are replaced by differences of means; seeds are not paired.")
                              )
                            )
                          },
                          fluidRow(
                            column(2,
                                   selectInput("diseaseEvol_metric",
                                               label = "Metric:",
                                               choices = c("Disease States" = "disease_states",
                                                           "Contacts" = "contacts",
                                                           "Aerosol" = "aerosol"),
                                               selected = "disease_states")
                            ),
                            column(2,
                                   selectInput("diseaseEvol_granularity",
                                               label = "Time Granularity:",
                                               choices = c("Step" = "step", "Minute" = "minute", "Hour" = "hour",
                                                           "Day" = "day", "Week" = "week", "Month" = "month"),
                                               selected = "day")
                            ),
                            column(2,
                                   selectizeInput("diseaseEvol_agentType",
                                                  label = "Agent Type:",
                                                  choices = c("All"),
                                                  selected = "All",
                                                  multiple = TRUE,
                                                  options = list(plugins = list('remove_button')))
                            ),
                            column(3,
                                   selectizeInput("diseaseEvol_room",
                                                  label = "Room/Position:",
                                                  choices = c("All"),
                                                  selected = "All",
                                                  multiple = TRUE,
                                                  options = list(plugins = list('remove_button')))
                            ),
                            column(2,
                                   selectizeInput("diseaseEvol_floor",
                                                  label = "Floor:",
                                                  choices = c("All"),
                                                  selected = "All",
                                                  multiple = TRUE,
                                                  options = list(plugins = list('remove_button')))
                            ),
                            conditionalPanel(
                              condition = "input.diseaseEvol_metric == 'disease_states'",
                              column(2,
                                     selectizeInput("diseaseEvol_states",
                                                    label = "Disease States:",
                                                    choices = c("All"),
                                                    selected = "All",
                                                    multiple = TRUE,
                                                    options = list(plugins = list('remove_button')))
                              )
                            ),
                            column(2,
                                   checkboxInput("diseaseEvol_cumulative",
                                                label = "Cumulative", value = FALSE)
                            ),
                            column(1,
                                   div(style = "padding-top: 25px;",
                                       actionButton("diseaseEvol_reset", "Reset", icon = icon("refresh"),
                                                    class = "btn-warning btn-sm")
                                   )
                            )
                          ),
                          fluidRow(
                            conditionalPanel(
                              condition = "input.diseaseEvol_metric == 'disease_states'",
                              column(2,
                                     selectInput("diseaseEvol_measureType",
                                                 label = "Measure Type:",
                                                 choices = c("Final State in Period" = "final_state",
                                                             "All States in Period" = "all_states",
                                                             "State Changes in Period" = "state_changes"),
                                                 selected = "all_states")
                              )
                            ),
                            column(3,
                                   selectizeInput("diseaseEvol_simulation",
                                                  label = "Simulation(s):",
                                                  choices = c("All (Aggregate)" = "All"),
                                                  selected = "All",
                                                  multiple = TRUE,
                                                  options = list(plugins = list('remove_button')))
                            ),
                            column(2,
                                   radioButtons("diseaseEvol_aggregateMode",
                                                label = "Multi-Simulation Mode:",
                                                choices = c("Mean ± SD" = "mean_sd",
                                                            "Mean ± 95% CI" = "mean_ci",
                                                            "Min/Max Range" = "minmax",
                                                            "Individual Lines" = "individual"),
                                                selected = "mean_sd")
                            ),
                            column(3,
                                   radioButtons("diseaseEvol_plotType",
                                                label = "Plot Type:",
                                                choices = c("Line" = "line", "Bar" = "bar"),
                                                selected = "line",
                                                inline = TRUE)
                            ),
                            column(3,
                                   checkboxGroupInput("diseaseEvol_options",
                                                      label = "Display Options:",
                                                      choices = c("Show Points" = "points", "Show Legend" = "legend"),
                                                      selected = "legend",
                                                      inline = TRUE)
                            )
                          ),
                          fluidRow(
                            column(2,
                                   checkboxInput("diseaseEvol_normalize",
                                                 label = "Normalize (Percentage)",
                                                 value = FALSE)
                            ),
                            conditionalPanel(
                              condition = "input.diseaseEvol_metric == 'disease_states'",
                              column(2,
                                     checkboxInput("diseaseEvol_facetAgent",
                                                   label = "Facet by Agent Type",
                                                   value = FALSE)
                              ),
                              column(2,
                                     checkboxInput("diseaseEvol_facetState",
                                                   label = "Facet by Disease State",
                                                   value = FALSE)
                              )
                            ),
                            conditionalPanel(
                              condition = "input.diseaseEvol_metric == 'aerosol'",
                              column(2,
                                     checkboxInput("diseaseEvol_facetRoom",
                                                   label = "Facet by Room",
                                                   value = FALSE)
                              )
                            ),
                            column(3,
                                   checkboxInput("diseaseEvol_showRibbon",
                                                 label = "Show Uncertainty Ribbon",
                                                 value = TRUE)
                            ),
                            column(3,
                                   sliderInput("diseaseEvol_alpha",
                                               label = "Ribbon Transparency:",
                                               min = 0.1, max = 0.5, value = 0.3, step = 0.05)
                            )
                          )
                      )
                    ),
                    fluidRow(
                      box(width = 12, status = "info", solidHeader = TRUE, collapsible = TRUE,collapsed = T,
                          title = div(class = "icon-container",
                                      h4("Scenario Colors", icon("filter")),
                                      div(class = "icon-text", "Customize the visualization by coloring.")
                          ),
                      column(10,
                             uiOutput("diseaseEvol_colour_pickers")
                      )
                      )
                    ),
                    fluidRow(
                      column(12,
                             plotlyOutput("DiseaseStateEvolutionPlot", width = "100%", height = "600px")
                      )
                    ),
                    div(style = "height:20px"),
                    fluidRow(
                      column(12,
                             h4("Summary Statistics"),
                             DT::dataTableOutput("DiseaseStateSummaryTable")
                      )
                    )
                )
              )
  if(!comparison) return(node)
  rewrite <- function(x) {
    if(inherits(x,'shiny.tag')) {
      x$attribs <- lapply(x$attribs,function(a) {
        if(!is.character(a)) return(a)
        a <- gsub('diseaseEvol_', 'comparisonEvol_',a,fixed=TRUE)
        a <- gsub('DiseaseStateEvolutionPlot','ComparisonEvolutionPlot',a,fixed=TRUE)
        gsub('DiseaseStateSummaryTable','ComparisonEvolutionSummary',a,fixed=TRUE)
      })
      x$children <- lapply(x$children,rewrite)
    } else if(is.list(x)) x <- lapply(x,rewrite)
    x
  }
  node <- rewrite(node)
  # Add status and download button after box
  extra <- shiny::fluidRow(shiny::column(12,
    shiny::textOutput('comparisonEvol_status'),
    shiny::downloadButton('comparisonEvol_download','Download dataframes (.zip)',
      icon=shiny::icon('download'))))
  inserted <- FALSE
  append_controls <- function(x) {
    if(inherits(x,'shiny.tag')) {
      if(!inserted && !is.null(x$attribs$class) && 'box-body' %in% strsplit(x$attribs$class,' ')[[1]]) {
        x$children <- c(x$children,list(extra));inserted <<- TRUE
      } else x$children <- lapply(x$children,append_controls)
    } else if(is.list(x)) x <- lapply(x,append_controls)
    x
  }
  append_controls(node)
}

pp_evolution_read <- function(store,filters,metric='disease_states',granularity='day',measure='all_states',
                              facet_agent=FALSE,facet_room=NULL,normalize=FALSE,cumulative=FALSE) {
  if(facet_agent && (!length(filters$agents) || 'All' %in% filters$agents)) filters$agents <- names(store$model$agents)
  if(metric=='disease_states') return(pp_disease(store,filters,granularity,measure,facet_agent,normalize,facet_room,cumulative))
  pp_metric(store,metric,filters,granularity,isTRUE(facet_room) && metric=='aerosol',cumulative)
}

# Compact, long-form seed data. No position histories enter these dataframes.
pp_evolution_frames <- function(datasets,filters,metric='disease_states',granularity='day',
                                 measure='all_states',facet_agent=FALSE,facet_room=FALSE,
                                 normalize=FALSE,cumulative=FALSE,progress=function(...)NULL) {
  mapping <- pp_scenario_rooms(datasets)
  catalog <- mapping$catalog
  if(length(filters$rooms) && !'All' %in% filters$rooms) catalog <- catalog[catalog$Key %in% filters$rooms,,drop=FALSE]
  if(length(filters$floors) && !'All' %in% filters$floors) catalog <- catalog[catalog$CanvasID %in% filters$floors,,drop=FALSE]
  all_rooms <- !length(filters$rooms) || 'All' %in% filters$rooms
  needs_mapping <- !all_rooms || (metric=='aerosol' && facet_room)
  if(needs_mapping && !nrow(catalog)) stop('No matched rooms for these filters.')
  steps <- vapply(datasets,function(d)as.numeric(d$store$model$starting$step),numeric(1))
  if(granularity=='step' && length(unique(steps))>1L) stop('Scenarios have different step lengths. Choose minute, hour or day to compare physical time.')
  split_rooms <- if(metric=='disease_states') length(filters$rooms)>1 && !'All' %in% filters$rooms else metric=='aerosol' && facet_room
  room_groups <- if(split_rooms) setNames(lapply(seq_len(nrow(catalog)),function(i)catalog[i,,drop=FALSE]),catalog$Label) else list('Selected rooms'=catalog)
  messages <- if(needs_mapping) paste('Unmatched rooms excluded:',paste(names(mapping$excluded),mapping$excluded,collapse=', ')) else character()
  data <- list(); completed <- 0L
  for(key in if(needs_mapping) setdiff(names(datasets),mapping$incompatible) else names(datasets)) {
    store <- datasets[[key]]$store
    selected <- Filter(function(r) key=='baseline' || !length(filters$sims) || 'All' %in% filters$sims || paste(key,r$run_id,sep=':') %in% filters$sims,store$runs)
    if(!length(selected)) next
    channel <- if(metric=='disease_states') 'agents' else metric
    runs <- pp_runs(store,vapply(selected,`[[`,character(1),'Folder'),channel)
    if(length(runs)<length(selected)) messages <- c(messages,paste(datasets[[key]]$label,length(selected)-length(runs),'unavailable logs omitted.'))
    own_agents <- names(store$model$agents)
    if(length(filters$agents) && !'All' %in% filters$agents) own_agents <- intersect(own_agents,filters$agents)
    if(metric=='disease_states' && !length(own_agents)) {messages <- c(messages,paste(datasets[[key]]$label,'has no selected agent types.'));next}
    # Match Single Scenario's grouped query: one read per metric/scenario,
    # including all room facets when labels are unambiguous across floors.
    map_all <- mapping$maps[[key]]
    map_all <- map_all[match(catalog$Key,map_all$Key),,drop=FALSE]
    labels <- paste0(map_all$Name,' (',map_all$type,' - ',map_all$area,')')
    batch_rooms <- split_rooms && !anyDuplicated(labels)
    groups <- if(batch_rooms) list(batch=catalog) else room_groups
    for(room_label in names(groups)) {
      group <- groups[[room_label]]
      map <- mapping$maps[[key]]
      map <- map[match(group$Key,map$Key),,drop=FALSE]
      local <- list(sims=vapply(runs,`[[`,character(1),'Folder'),
        rooms=if(all_rooms && !split_rooms) 'All' else unique(paste0(map$Name,' (',map$type,' - ',map$area,')')),
        floors=if(all_rooms && !split_rooms) filters$floors else unique(map$CanvasID),agents=if(facet_agent) own_agents else filters$agents,states=filters$states)
      if(!length(runs)) next
      d <- tryCatch(pp_evolution_read(store,local,metric,granularity,measure,facet_agent,
        facet_room=batch_rooms,normalize=normalize,cumulative=cumulative),error=function(e) {
          messages <<- c(messages,paste(datasets[[key]]$label,room_label,conditionMessage(e),sep=': '));NULL
        })
      if(is.null(d) || !nrow(d)) next
      divisor <- switch(granularity,step=steps[[key]],minute=60,hour=3600,day=86400,week=604800,month=2592000)
      data[[length(data)+1L]] <- data.frame(Dataset=key,Scenario=datasets[[key]]$label,Folder=d$Folder,
        Time=d$time_granular,Time_seconds=d$time_granular*divisor,
        Room=if(batch_rooms) group$Label[match(d$RoomID,local$rooms)] else room_label,
        Agent=if('agent_type' %in% names(d)) as.character(d$agent_type) else 'Selected agents',
        State=if('disease_state' %in% names(d)) as.character(d$disease_state) else metric,
        Value=if(metric=='disease_states') d$Count else d$Value,stringsAsFactors=FALSE)
    }
    completed <- completed+1L;progress(completed,length(datasets),datasets[[key]]$label)
  }
  per_run <- pp_bind(data)
  if(!nrow(per_run)) stop(paste('No available data.',paste(unique(messages),collapse=' ')))
  statistics <- pp_evolution_statistics(per_run)
  difference <- pp_evolution_difference(statistics)
  # As in Single Scenario: total each seed over time, then summarize seeds.
  totals <- dplyr::summarise(dplyr::group_by(per_run,Dataset,Scenario,Folder,Agent,State),Total=sum(Value),.groups='drop')
  summary <- as.data.frame(dplyr::summarise(dplyr::group_by(totals,Dataset,Scenario,Agent,State),
    Simulations=dplyr::n(),Mean_total=mean(Total),SD_total=sd(Total),Min_total=min(Total),Max_total=max(Total),.groups='drop'))
  per_time_summary <- as.data.frame(dplyr::summarise(dplyr::group_by(per_run,Dataset,Scenario,Agent,State),
    Mean=mean(Value),SD=sd(Value),Min=min(Value),Max=max(Value),Total=sum(Value),.groups='drop'))
  list(per_run=per_run,statistics=statistics,difference=difference,summary=summary,per_time_summary=per_time_summary,messages=unique(messages))
}
pp_evolution_statistics <- function(data) {
  as.data.frame(dplyr::summarise(dplyr::group_by(data,Dataset,Scenario,Time,Time_seconds,Room,Agent,State),
    Mean=mean(Value),SD=if(dplyr::n()>1) sd(Value) else NA_real_,Min=min(Value),Max=max(Value),N=dplyr::n(),
    SE=SD/sqrt(N),CI_lower=Mean-1.96*SE,CI_upper=Mean+1.96*SE,.groups='drop'))
}
pp_evolution_difference <- function(statistics) {
  by <- c('Time','Time_seconds','Room','Agent','State')
  baseline <- statistics[statistics$Dataset=='baseline',c(by,'Mean'),drop=FALSE]
  names(baseline)[names(baseline)=='Mean'] <- 'Baseline_mean'
  d <- merge(statistics,baseline,by=by)
  d$Scenario_mean <- d$Mean
  d$Mean <- d$Mean-d$Baseline_mean
  d[c('SD','SE','Min','Max','CI_lower','CI_upper')] <- NULL
  d
}
pp_evolution_plot <- function(frames,metric='disease_states',granularity='day',mode='mean_sd',
                              plot_type='line',options='legend',ribbon=TRUE,alpha=.3,
                              facet_agent=FALSE,facet_state=FALSE,normalize=FALSE,
                              cumulative=FALSE,difference=FALSE,colours=NULL) {
  individual <- mode=='individual' && !difference
  d <- if(difference) frames$difference else if(individual) frames$per_run else frames$statistics
  if(!nrow(d)) stop('No matching baseline data for the selected groups.')
  if(individual) d$Mean <- d$Value
  d$Series <- interaction(d$Dataset,d$Room,d$Agent,d$State,if(individual)d$Folder else '',drop=TRUE)
  d$Line <- if(metric=='disease_states' && !facet_state) d$State else ifelse(d$Dataset=='baseline','Baseline','Scenario')
  p <- ggplot2::ggplot(d,ggplot2::aes(Time,Mean,colour=Scenario,fill=Scenario,group=Series))
  if(!individual && !difference) {
    d$ymin <- pmax(0,switch(mode,mean_ci=d$CI_lower,minmax=d$Min,d$Mean-d$SD))
    d$ymax <- switch(mode,mean_ci=d$CI_upper,minmax=d$Max,d$Mean+d$SD)
    if(ribbon && plot_type=='line') p <- p+ggplot2::geom_ribbon(data=d,ggplot2::aes(ymin=ymin,ymax=ymax),alpha=alpha,colour=NA)
  }
  if(plot_type=='line') {
    p <- p+ggplot2::geom_line(ggplot2::aes(linetype=Line),linewidth=if(individual).8 else 1.2,alpha=if(individual).7 else 1)
    if('points' %in% options) p <- p+ggplot2::geom_point(size=if(individual)1.5 else 2.5)
  } else {
    p <- p+ggplot2::geom_col(position=ggplot2::position_dodge2(preserve='single'),alpha=.8)
    if(ribbon && !individual && !difference) p <- p+ggplot2::geom_errorbar(data=d,ggplot2::aes(ymin=ymin,ymax=ymax),position=ggplot2::position_dodge(.9),width=.25)
  }
  if(!(metric=='disease_states' && !facet_state)) p <- p+ggplot2::scale_linetype_manual(values=c(Baseline='dashed',Scenario='solid'),guide='none')
  room <- length(unique(d$Room))>1
  agent <- facet_agent && metric=='disease_states'
  state <- facet_state && metric=='disease_states'
  if(room && agent && state) p <- p+ggplot2::facet_grid(State~Room+Agent,scales='free_y')
  else if(room && agent) p <- p+ggplot2::facet_grid(Room~Agent,scales='free_y')
  else if(room && state) p <- p+ggplot2::facet_grid(State~Room,scales='free_y')
  else if(room) p <- p+ggplot2::facet_wrap(~Room,scales='free_y')
  else if(agent && state) p <- p+ggplot2::facet_grid(State~Agent,scales='free_y')
  else if(agent) p <- p+ggplot2::facet_wrap(~Agent,scales='free_y')
  else if(state) p <- p+ggplot2::facet_wrap(~State,scales='free_y')
  ylabel <- if(metric=='disease_states') if(normalize)'Percentage (%)' else 'Number of Agents' else if(metric=='contacts')'Number of Contacts' else 'Virus Concentration (PFU/m³)'
  if(cumulative) ylabel <- paste('Cumulative',ylabel)
  if(difference) ylabel <- paste('Scenario − baseline:',ylabel)
  title <- switch(metric,disease_states='Disease State Evolution',contacts='Contacts Evolution',aerosol='Aerosol Concentration Evolution')
  p <- p+theme_fancy()+ggplot2::labs(title=title,x=paste0('Time (',switch(granularity,step='Steps',minute='Minutes',hour='Hours',day='Days',week='Weeks',month='Months'),')'),y=ylabel,colour='Scenario',fill='Scenario')
  if(!is.null(colours)) p <- p+ggplot2::scale_colour_manual(values=colours)+ggplot2::scale_fill_manual(values=colours)
  if(!'legend' %in% options) p <- p+ggplot2::theme(legend.position='none')
  p
}
