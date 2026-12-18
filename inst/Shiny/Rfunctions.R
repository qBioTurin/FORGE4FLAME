CheckEntryExit = function(EntryTime, ExitTime, listTimes){
  if(EntryTime == ""){
    EntryTime = "00:00"
  }
  if(ExitTime == ""){
    ExitTime = "23:59"
  }

  if(EntryTime != ""){
    if (! (grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$", EntryTime) || grepl("^\\d{1,2}$", EntryTime)) )
    {
      return(c("Error", "The format of the time should be: hh:mm (e.g. 06:15, or 20)."))
    }
  }
  if(grepl("^\\d{1,2}$", EntryTime)){
    EntryTime <- paste0(EntryTime,":00")
  }

  if(ExitTime != ""){
    if (! (grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$",ExitTime) || grepl("^\\d{1,2}$",ExitTime)) )
    {
      return(c("Error","The format of the time should be: hh:mm (e.g. 06:15, or 20:30)"))

    }
  }
  if(grepl("^\\d{1,2}$", ExitTime)){
    ExitTime <- paste0(ExitTime,":00")
  }


  #check if the number before : in EntryTime is lower than number before : in ExitTime
  if(as.numeric(strsplit(EntryTime, ":")[[1]][1]) > as.numeric(strsplit(ExitTime, ":")[[1]][1])) {
    return(c("Error", "The Entry time should be lower than the Exit time."))

  }
  if (as.numeric(strsplit(EntryTime, ":")[[1]][1]) == as.numeric(strsplit(ExitTime, ":")[[1]][1]) &&
      as.numeric(strsplit(EntryTime, ":")[[1]][2]) > as.numeric(strsplit(ExitTime, ":")[[1]][2])) {
    return(c("Error", "The Entry time should be lower than the Exit time."))

  }

  new_slot = paste0(EntryTime," - ", ExitTime)
  # check if it is overlapping
  if(!is.null(listTimes)){
    new_times <- parse_time_slot(new_slot)

    for (slot in listTimes) {
      existing_times <- parse_time_slot(slot)

      if (new_times$start < existing_times$end &&
          new_times$end > existing_times$start) {
        return(c("Error", "The time slot overlaps with the existing slots w.r.t the selected room."))  # Overlap detected
      }
    }
  }

  return(new_slot)
}

parse_time_slot <- function(slot) {
  times <- str_split(slot, " - ", simplify = TRUE)
  list(
    start = lubridate::hm(times[1]),
    end   = lubridate::hm(times[2])
  )
}

theme_fancy <- function() {
  theme_minimal() +
    theme(
      plot.background = element_rect(fill = "#2b2b2b", color = NA),
      panel.background = element_rect(fill = "#3c3c3c", color = NA),
      panel.grid.major = element_line(color = "#666666", linewidth = 0.3),
      panel.grid.minor = element_line(color = "#444444", linewidth = 0.2),
      axis.text = element_text(color = "white", size = 10),
      axis.title = element_text(color = "white", size = 12, face = "bold"),
      plot.title = element_text(color = "white", size = 14, face = "bold", hjust = 0.5),
      legend.background = element_rect(fill = "#2b2b2b"),
      legend.text = element_text(color = "white", size = 10),
      legend.key.size = unit(0.8, "cm"),
      legend.key = element_rect(fill = "white"),
      legend.title = element_text(color = "white", face = "bold", size = 10),
      legend.position = "bottom",
      strip.background = element_rect(fill = "white", color = "white"),
      strip.text = element_text(color = "black", size = 7, face = "bold")
    )
}

find_ones_submatrix_coordinates <- function(mat, target_rows, target_cols) {
  # target_rows= 1 + target_rows
  # target_cols= 1 + target_cols

  for (start_row in 2:(nrow(mat)-target_rows-1)) {
    for (start_col in 2:(ncol(mat)-target_cols-1)) {
      end_row <- start_row + target_rows - 1
      end_col <- start_col + target_cols - 1

      submatrix <- mat[(start_row-1):end_row, (start_col-1):end_col]

      if (all(submatrix == 0)) {
        return(c(start_row-1, start_col-1))
      }
    }
  }
  return(NULL)
}

read_dxf_units <- function(dxf_path) {
  # Read only first few hundred lines (HEADER usually near top)
  hdr <- readLines(dxf_path, n = 500, warn = FALSE)

  # Find the line containing "$INSUNITS"
  idx <- which(hdr == "$INSUNITS")
  if (length(idx) == 0) {
    warning("No $INSUNITS found; assuming unitless (treat as mm).")
    return(list(code = NA, unit = "unknown", factor = 0.001))
  }

  # Next lines: group code 70 then the integer value
  # hdr[idx+1] should be "70", hdr[idx+2] the numeric code
  code <- as.integer(hdr[idx + 2])

  # Map DXF unit codes → unit names & conversion to meters
  map <- list(
    `0` = list(unit = "unitless", factor = 1),
    `1` = list(unit = "inches",   factor = 0.0254),
    `2` = list(unit = "feet",     factor = 0.3048),
    `3` = list(unit = "miles",    factor = 1609.344),
    `4` = list(unit = "millimeters", factor = 0.001),
    `5` = list(unit = "centimeters", factor = 0.01),
    `6` = list(unit = "meters",      factor = 1),
    `7` = list(unit = "kilometers",  factor = 1000)
    # add more codes if needed
  )

  if (!as.character(code) %in% names(map)) {
    warning("Unrecognized INSUNITS code: ", code,
            "; defaulting to millimeters.")
    return(list(code = code, unit = "millimeters", factor = 0.001))
  }

  unit_info <- map[[as.character(code)]]
  c(code = code, unit = unit_info$unit, factor = unit_info$factor)
}

detect_units_by_bbox <- function(plan_raw) {
  bb <- st_bbox(plan_raw)
  w  <- bb["xmax"] - bb["xmin"]
  h  <- bb["ymax"] - bb["ymin"]
  d  <- sqrt(w^2 + h^2)

  if (d > 5000) {
    c(unit = "millimeters", factor = 0.001)
  } else if (d > 500) {
    c(unit = "centimeters", factor = 0.01)
  } else if (d > 50) {
    c(unit = "meters", factor = 1)
  } else {
    c(unit = "unknown", factor = NA_real_)
  }
}

sendBG <- function(gg,canvas_w,canvas_h,session, canvasSelect){
  # 7. Save the plot in www folder so that Shiny can serve it
  tmpfile <- tempfile(pattern = paste0("floorBG", canvasSelect), fileext = ".png")

  ggsave(tmpfile, gg, width = canvas_w, height = canvas_h, units = "px")

  # Create a public URL that Shiny can serve dynamically
  file_url <- session$fileUrl(basename(tmpfile), tmpfile)

  session$sendCustomMessage("bgImageChanged", list(
    imgFile = file_url,
    wBG = canvas_w,
    hBG = canvas_h
  ))
}

CanvasToMatrix = function(canvasObjects,FullRoom = F,canvas){
  matrixCanvas = matrix(0,
                        nrow = canvasObjects$canvasDimension$canvasHeight/10,
                        ncol = canvasObjects$canvasDimension$canvasWidth/10)
  roomNames = canvasObjects$rooms

  if(!is.null(canvasObjects$roomsINcanvas)){
    rooms = canvasObjects$roomsINcanvas %>% filter(CanvasID == canvas)
    for(i in rooms$ID){
      r = rooms %>% filter(ID == i)

      x = r$x
      y = r$y

      r$l <- ceiling(r$l)
      r$w <- ceiling(r$w)

      if(FullRoom)
        matrixCanvas[y + 1:(r$w), x + 1:(r$l)] = i
      else
        matrixCanvas[y + 1:(r$w), x + 1:(r$l)] = 1

      ## Door position definition as 2
      matrixCanvas[r$door_y, r$door_x] = if(r$door != "none") 2 else 0
      if(r$type != "Fillingroom")
        matrixCanvas[r$center_y, r$center_x] = roomNames$ID[roomNames$Name == r$Name]
    }
  }

  if(!is.null(canvasObjects$nodesINcanvas)){
    nodes = canvasObjects$nodesINcanvas %>% filter(CanvasID == canvas)
    for(i in nodes$ID){
      r = nodes %>% filter(ID == i)
      matrixCanvas[r$y + 1, r$x + 1] = 3
    }
  }

  return(matrixCanvas)
}

CanvasRoomToMatrix = function(canvasObjects,canvas){

  roomsMatrix = lapply(names(canvasObjects$roomObjects),function(n){

    objects_list = canvasObjects$roomObjects[[n]]

    objects_df <- do.call(rbind, lapply(objects_list, function(obj) {
      data.frame(
        Name = obj$name,
        ID = obj$id,
        X = round(obj$x, 2),
        Y = round(obj$y, 2),
        Width = obj$width,
        Length = obj$length,
        Color = obj$color,
        Obstacle = ifelse(is.null(obj$isObstacle), FALSE, obj$isObstacle),
        Capacity = ifelse(is.null(obj$capacity) || is.na(obj$capacity), NA, obj$capacity),
        stringsAsFactors = FALSE
      )
    }))

    room= canvasObjects$roomsINcanvas %>%
      filter(Name == n, CanvasID == canvas)

    matrixCanvas = matrix(1,
                          nrow = room$w+2,
                          ncol = room$l+2)
    matrixCanvas[1,] = 0
    matrixCanvas[,1] = 0
    matrixCanvas[nrow(matrixCanvas),] = 0
    matrixCanvas[,ncol(matrixCanvas)] = 0

    for(i in 1:nrow(objects_df) ){
      r = objects_df[i,]

      x = floor(r$X)
      y = floor(r$Y)

      r$l <- ceiling(r$Length)
      r$w <- ceiling(r$Width)

      matrixCanvas[(y + 1:(r$l))+1,(x + 1:(r$w))+1] = - r$ID
    }

    ## Door position definition as 2
    if(room$door != "none")
      matrixCanvas[abs(room$y - room$door_y)+1, abs(room$x - room$door_x)+1] =  2

    return(matrixCanvas)
  })
  names(roomsMatrix) = names(canvasObjects$roomObjects)
  return(roomsMatrix)
}


command_addRoomObject = function(newroom){
  txt = paste0("// Crea un nuovo oggetto Square con le proprietà desiderate
                const newRoom = new Room(",newroom$ID,",",
               newroom$x*10," , ",newroom$y*10," ,",
               newroom$center_x*10,",",
               newroom$center_y*10,",",
               newroom$door_x*10,",",
               newroom$door_y*10,",",
               newroom$l*10,",",
               newroom$w*10,",",
               newroom$h,",",
               newroom$colorFill,",",
               newroom$colorBorder,", \" ",
               newroom$Name,"\" , \"",newroom$door,"\");")
  paste0(txt,"
          // Aggiungi il nuovo oggetto Square all'array arrayObject
         FloorArray[\"",newroom$CanvasID,"\"].arrayObject.push(newRoom);"
  )
}

# Return a useful compatibility diagnosis before changing the editor state.
# The post-processing reader separately supports the v2.2 door geometry.
model_editor_import_error <- function(model, supported_fields) {
  if(!is.list(model) || is.data.frame(model) || is.null(names(model)) ||
     anyDuplicated(names(model)) || !all(c('roomsINcanvas','floors','starting','canvasDimension') %in% names(model)))
    return('The RDS does not contain a recognizable FORGE4FLAME model (roomsINcanvas, floors, starting and canvasDimension are required).')
  rooms <- model$roomsINcanvas
  if(!is.null(rooms) && !is.data.frame(rooms))
    return('Invalid model: roomsINcanvas must be a table.')
  if(is.data.frame(rooms) && nrow(rooms) && !all(c('door','door_x','door_y') %in% names(rooms))) {
    if('doorsINcanvas' %in% names(model))
      return(paste('This RDS uses the v2.2 geometry format with a separate doorsINcanvas table.',
        'The v2.1 model editor requires door, door_x and door_y in each room and cannot edit this format.',
        'Use the v2.2 editor to modify the model, or load its simulation folder in Post Processing here.',
        'The file is not necessarily corrupted; the original model has not been changed.'))
    return('The room table is missing door, door_x or door_y, required by this model editor.')
  }
  extra <- setdiff(names(model),c(supported_fields,'message'))
  if(length(extra)) return(paste('This RDS contains fields unsupported by this model editor:',
    paste(extra,collapse=', '),'. It may have been saved by a different application version.'))
  NULL
}

UpdatingData = function(input,output,canvasObjects, mess,areasColor, session){
  messNames = names(mess)
  for(i in messNames)
    canvasObjects[[i]] = mess[[i]]

  if (!is.null(canvasObjects$nodesINcanvas)) {
    canvasObjects$nodesINcanvas <- unique(canvasObjects$nodesINcanvas)
    row.names(canvasObjects$nodesINcanvas) <- NULL
  }

  ### UPDATING THE CANVAS ####
  # deleting everything from canvas
  runjs("shinyjs.clearCanvas()")
  # update the canvas dimension
  runjs(paste0("shinyjs.canvasDimension({w:", canvasObjects$canvasDimension$canvasWidth, ", h:", canvasObjects$canvasDimension$canvasHeight, "})"))

  for(floor in canvasObjects$floors$Name){
    runjs(paste0("
                 FloorArray[\"", floor, "\"] = new FloorManager(\"", floor, "\");"))
  }

  selected = ""
  if(nrow(canvasObjects$floors) != 0){
    selected = canvasObjects$floors$Name[1]
  }

  if(length(canvasObjects$floors$Name)>1){
    output$FloorRank <- renderUI({
      div(
        rank_list(text = "Drag the floors in the desired order",
                  labels =  canvasObjects$floors$Name,
                  input_id = paste("list_floors")
        )
      )
    })
  }else{
    output$FloorRank <- renderUI({ NULL })
  }

  updateSelectizeInput(inputId = "canvas_selector",
                       selected = selected,
                       choices = c("", canvasObjects$floors$Name) )

  if(!is.null(canvasObjects$rooms)){
    output$length <- renderText({
      "Length of selected room (length refers to the wall with the door): "
    })

    output$width <- renderText({
      "Width of selected room: "
    })

    output$height <- renderText({
      "Height of selected room: "
    })
  }

  # draw rooms
  if(!is.null(canvasObjects$roomsINcanvas)){
    # Add colorFillBase column for backward compatibility with old saved models
    if (!"colorFillBase" %in% colnames(canvasObjects$roomsINcanvas)) {
      # Create colorFillBase from colorFill, ensuring alpha=1
      canvasObjects$roomsINcanvas$colorFillBase <- sapply(canvasObjects$roomsINcanvas$colorFill, function(color) {
        rgb_match <- regmatches(color, regexec("rgba?\\(([0-9]+),\\s*([0-9]+),\\s*([0-9]+)", color))
        if (length(rgb_match[[1]]) >= 4) {
          paste0("rgba(", rgb_match[[1]][2], ", ", rgb_match[[1]][3], ", ", rgb_match[[1]][4], ", 1)")
        } else {
          color
        }
      })
    }
    for(r_id in canvasObjects$roomsINcanvas$ID){
      newroom = canvasObjects$roomsINcanvas %>% filter(ID == r_id)
      runjs( command_addRoomObject( newroom) )
    }

    # update types
    updateSelectizeInput(inputId = "select_type",
                         selected = "",
                         choices = c("", unique(canvasObjects$types$Name)))
    updateSelectInput(inputId = "selectInput_color_type",
                      choices = unique(canvasObjects$types$Name))
    # update areas
    updateSelectInput(inputId = "selectInput_color_area",
                      choices = unique(canvasObjects$areas$Name))
    updateSelectizeInput(inputId = "select_area",
                         choices = unique(canvasObjects$areas$Name) )
  }
  # draw points
  if(!is.null(canvasObjects$nodesINcanvas)){
    for(r_id in canvasObjects$nodesINcanvas$ID){
      newpoint = canvasObjects$nodesINcanvas %>% filter(ID == r_id)
      runjs(paste0("// Crea un nuovo oggetto Square con le proprietà desiderate
                const newPoint = new Circle(", newpoint$ID,",", newpoint$x*10+5," , ", newpoint$y*10+5,", 5, rgba(0, 127, 255, 1));
                // Aggiungi il nuovo oggetto Square all'array arrayObject
                FloorArray[\"",newpoint$CanvasID,"\"].arrayObject.push(newPoint);"))
    }
  }

  ### updating the old RDs version with v.2 format ####
  for(a in names(canvasObjects$agents)){
    if(nrow(canvasObjects$agents[[a]]$RandFlow) > 0){
      if(! "TimeSlot" %in% colnames(canvasObjects$agents[[a]]$RandFlow))
        canvasObjects$agents[[a]]$RandFlow = data.frame(canvasObjects$agents[[a]]$RandFlow,TimeSlot = "00:00 - 23:59")

      if(! "AgentLinked" %in% colnames(canvasObjects$agents[[a]]$RandFlow))
        canvasObjects$agents[[a]]$RandFlow = data.frame(canvasObjects$agents[[a]]$RandFlow, AgentLinked = "None")

      if(! "AgentLinkedType" %in% colnames(canvasObjects$agents[[a]]$RandFlow))
        canvasObjects$agents[[a]]$RandFlow = data.frame(canvasObjects$agents[[a]]$RandFlow, AgentLinkedType = "None")

      if(! "AgentLinkedTimeout" %in% colnames(canvasObjects$agents[[a]]$RandFlow))
        canvasObjects$agents[[a]]$RandFlow = data.frame(canvasObjects$agents[[a]]$RandFlow, AgentLinkedTimeout = "None")

      if(! "AgentLinkedTimeoutBehave" %in% colnames(canvasObjects$agents[[a]]$RandFlow))
        canvasObjects$agents[[a]]$RandFlow = data.frame(canvasObjects$agents[[a]]$RandFlow, AgentLinkedTimeoutBehave = "None")
    }

    colnames(canvasObjects$agents[[a]]$RandFlow)[colnames(canvasObjects$agents[[a]]$RandFlow) == 'Weight'] <- 'Times'

    # Get the Weight vector
    times <- canvasObjects$agents[[a]]$RandFlow$Times

    # Find rows where NONE of the time_units appear in the weight string
    # Use grepl to check if any time unit exists in each weight entry
    has_time_unit <- sapply(times, function(w) {
      grepl("minute", w, fixed = TRUE) || grepl("hour", w, fixed = TRUE) || grepl("day", w, fixed = TRUE) || grepl("week", w, fixed = TRUE)
    })

    # Rows without any time unit
    rows_to_add <- which(!has_time_unit)

    # Add " (minute)" to those rows
    canvasObjects$agents[[a]]$RandFlow$Times[rows_to_add] <-
      paste0(canvasObjects$agents[[a]]$RandFlow$Times[rows_to_add], " (minute)")

    if(nrow(canvasObjects$agents[[a]]$DeterFlow) > 0){
      if(! "AgentLinked" %in% colnames(canvasObjects$agents[[a]]$DeterFlow)){
        canvasObjects$agents[[a]]$DeterFlow = data.frame(canvasObjects$agents[[a]]$DeterFlow, AgentLinked = "None")
        canvasObjects$agents[[a]]$DeterFlow$Label = paste0(canvasObjects$agents[[a]]$DeterFlow$Label, " - None" )
      }

      if(! "AgentLinkedType" %in% colnames(canvasObjects$agents[[a]]$DeterFlow))
        canvasObjects$agents[[a]]$DeterFlow = data.frame(canvasObjects$agents[[a]]$DeterFlow,AgentLinkedType = "None")

      if(! "AgentLinkedTimeout" %in% colnames(canvasObjects$agents[[a]]$DeterFlow))
        canvasObjects$agents[[a]]$DeterFlow = data.frame(canvasObjects$agents[[a]]$DeterFlow, AgentLinkedTimeout = "None")

      if(! "AgentLinkedTimeoutBehave" %in% colnames(canvasObjects$agents[[a]]$DeterFlow))
        canvasObjects$agents[[a]]$DeterFlow = data.frame(canvasObjects$agents[[a]]$DeterFlow, AgentLinkedTimeoutBehave = "None")

      for(i in 1:nrow(canvasObjects$agents[[a]]$DeterFlow)){
        if(canvasObjects$agents[[a]]$DeterFlow$AgentLinked[i] == "None"){
          activityLabel <- switch(paste(canvasObjects$agents[[a]]$DeterFlow$Activity[i]),
                                  "1" = "Very Light",
                                  "1.7777" = "Light",
                                  "2.5556" ="Quite Hard",
                                  "6.1111" = "Hard"
          )

          label <- paste0(canvasObjects$agents[[a]]$DeterFlow$Room[i], " - ", canvasObjects$agents[[a]]$DeterFlow$Dist[i], " ", canvasObjects$agents[[a]]$DeterFlow$Time[i], " min - ", activityLabel)
        }

        canvasObjects$agents[[a]]$DeterFlow$Label[i] <- label
      }
    }

    if(! "Shift" %in% colnames(canvasObjects$agents[[a]]$EntryExitTime)){
      canvasObjects$agents[[a]]$EntryExitTime$Shift <- "1 shift"
    }

    if(! "NumAgent" %in% colnames(canvasObjects$agents[[a]]$EntryExitTime)){
      if("NumAgent" %in% names(canvasObjects$agents[[a]]))
        canvasObjects$agents[[a]]$EntryExitTime$NumAgent <- canvasObjects$agents[[a]]$NumAgent
      else
        canvasObjects$agents[[a]]$EntryExitTime$NumAgent <- "0"
    }




    canvasObjects$agents[[a]]$RandFlow <- canvasObjects$agents[[a]]$RandFlow %>% filter(Room != "Do nothing")

    # Healing: Reset AgentLinked if the linked agent no longer exists
    all_agents_names <- names(canvasObjects$agents)
    if (!is.null(canvasObjects$agents[[a]]$DeterFlow)) {
      mask <- !(canvasObjects$agents[[a]]$DeterFlow$AgentLinked %in% c("None", all_agents_names))
      if (any(mask)) {
        canvasObjects$agents[[a]]$DeterFlow$AgentLinked[mask] <- "None"
        canvasObjects$agents[[a]]$DeterFlow$AgentLinkedType[mask] <- "None"
        # Update labels to remove the invalid agent name
        canvasObjects$agents[[a]]$DeterFlow$Label[mask] <- sapply(
          canvasObjects$agents[[a]]$DeterFlow$Label[mask],
          function(lbl) {
            parts <- strsplit(lbl, " - ")[[1]]
            if (length(parts) >= 4) {
              parts[length(parts)] <- "None"
              return(paste(parts, collapse = " - "))
            }
            return(lbl)
          }
        )
      }
    }
    if (!is.null(canvasObjects$agents[[a]]$RandFlow)) {
      mask <- !(canvasObjects$agents[[a]]$RandFlow$AgentLinked %in% c("None", all_agents_names))
      if (any(mask)) {
        canvasObjects$agents[[a]]$RandFlow$AgentLinked[mask] <- "None"
        canvasObjects$agents[[a]]$RandFlow$AgentLinkedType[mask] <- "None"
      }
    }
  }

  ####

  updateSelectizeInput(session = session, inputId = "id_new_agent", choices = if(!is.null(canvasObjects$agents)) unique(names(canvasObjects$agents)) else "", selected = "")
  updateSelectizeInput(session = session, inputId = "id_agents_to_copy", choices = if(!is.null(canvasObjects$agents)) unique(names(canvasObjects$agents)) else "", selected = "")
  updateSelectizeInput(session = session, inputId ="agentLink_rand_flow", choices = c("", unique(names(canvasObjects$agents))), selected = "" )
  updateSelectizeInput(session = session, inputId ="agentLink_det_flow", choices = c("", unique(names(canvasObjects$agents))), selected = "" )

  selected = "SIR"
  if(!is.null(canvasObjects$disease)){
    if(length(canvasObjects$disease) > 1){
      updateCheckboxInput(session, "enable_risk_classes", value = TRUE)
      updateSelectizeInput(session, "disease_model", selected = canvasObjects$disease[[1]]$disease_model_name)
      updateNumericInput(session, "num_risk_classes", value = length(canvasObjects$disease))

      # Load data for each risk class
    }
    else{
      disease_risk_class <- canvasObjects$disease[[1]]
      selected = disease_risk_class$disease_model_name

      updateTextInput(session, inputId = "beta_aerosol", value=disease_risk_class$beta_aerosol)
      updateTextInput(session, inputId = "beta_contact", value=disease_risk_class$beta_contact)

      params <- parse_distribution(disease_risk_class$gamma_time, disease_risk_class$gamma_dist)
      gamma_dist <- disease_risk_class$gamma_dist
      gamma_a <- params[[1]]
      gamma_b <- params[[2]]
      tab <- if(gamma_dist == "Deterministic") "DetTime_tab" else "StocTime_tab"

      update_distribution("gamma", gamma_dist, gamma_a, gamma_b, tab)


      if(grepl("E", selected)){
        params <- parse_distribution(disease_risk_class$alpha_time, disease_risk_class$alpha_dist)
        alpha_dist <- disease_risk_class$alpha_dist
        alpha_a <- params[[1]]
        alpha_b <- params[[2]]
        tab <- if(alpha_dist == "Deterministic") "DetTime_tab" else "StocTime_tab"


        update_distribution("alpha", alpha_dist, alpha_a, alpha_b, tab)
      }


      if(grepl("D", selected)){
        params <- parse_distribution(disease_risk_class$lambda_time, disease_risk_class$lambda_dist)
        lambda_dist <- disease_risk_class$lambda_dist
        lambda_a <- params[[1]]
        lambda_b <- params[[2]]
        tab <- if(lambda_dist == "Deterministic") "DetTime_tab" else "StocTime_tab"

        update_distribution("lambda", lambda_dist, lambda_a, lambda_b, tab)
      }


      if(grepl("^([^S]*S[^S]*S[^S]*)$", selected[length(selected)])){
        params <- parse_distribution(disease_risk_class$nu_time, disease_risk_class$nu_dist)
        nu_dist <- disease_risk_class$nu_dist
        nu_a <- params[[1]]
        nu_b <- params[[2]]
        tab <- if(nu_dist == "Deterministic") "DetTime_tab" else "StocTime_tab"

        update_distribution("nu", nu_dist, nu_a, nu_b, tab)
      }
    }
  }

  updateSelectizeInput(inputId = "disease_model",
                       selected = selected)

  updateNumericInput(session, "radius", value = canvasObjects$virus_parameters$radius)
  updateNumericInput(session, "ngen_base", value = canvasObjects$virus_parameters$ngen_base)
  updateNumericInput(session, "vl", value = canvasObjects$virus_parameters$vl)
  updateNumericInput(session, "decay_rate", value = canvasObjects$virus_parameters$decay_rate)
  updateNumericInput(session, "gravitational_settling_rate", value = canvasObjects$virus_parameters$gravitational_settling_rate)
  updateNumericInput(session, "inhalation_rate_pure", value = canvasObjects$virus_parameters$inhalation_rate_pure)

  updateTextInput(session, inputId = "seed", value = canvasObjects$starting$seed)
  updateRadioButtons(session, inputId = "initial_day", selected = canvasObjects$starting$day)
  updateTextInput(session, inputId = "nrun", value = canvasObjects$starting$nrun)
  updateTextInput(session, inputId = "prun", value = canvasObjects$starting$prun)
  updateTextInput(session, inputId = "initial_time", value = canvasObjects$starting$time)
  updateTextInput(session, inputId = "simulation_days", value = canvasObjects$starting$simulation_days)
  updateSelectizeInput(session, inputId = "step", choices = c(1, 2, 3, 4, 5, 6, 10, 12, 15, 20, 30, 60), selected = as.numeric(canvasObjects$starting$step))


  rooms = canvasObjects$roomsINcanvas %>% filter(type != "Fillingroom", type != "Stair")
  roomsAvailable = c("", unique(paste0( rooms$type,"-", rooms$area) ) )
  updateSelectizeInput(session = session, "room_ventilation",
                       choices = roomsAvailable, selected = "")

  updateNumericInput(session, inputId = "virus_severity", value = canvasObjects$virus_severity)

  hideElement("outside_contagion_plot")

  if(!is.null(canvasObjects$outside_contagion)){
    output$outside_contagion_plot <- renderPlot({
      ggplot(canvasObjects$outside_contagion) +
        geom_line(aes(x=day, y=percentage_infected), color="green") +
        ylim(0, NA) +
        labs(title = "Outside contagion", x = "Day", y = "Percentage") +
        theme(title = element_text(size = 34), axis.title = element_text(size = 26), axis.text = element_text(size = 22)) +
        theme_fancy()
    })

    showElement("outside_contagion_plot")
  }
  else{
    hideElement("outside_contagion_plot")
  }

  # Resources
  if(!is.null(canvasObjects$agents)){
    main_df <- do.call(rbind,
                       lapply(names(canvasObjects$agents), function(agent) {
                         rooms = unique(c(canvasObjects$agents[[agent]]$DeterFlow$Room,
                                          canvasObjects$agents[[agent]]$RandFlow$Room))
                         if(length(rooms)>0)
                           data.frame(Agent = agent , Room =  rooms, Flow = "Deter", stringsAsFactors = FALSE)
                         else NULL
                       })
    )

    alt_df <- NULL
    if (!is.null(canvasObjects$resources) && length(canvasObjects$resources) > 0) {
      alt_df <- do.call(rbind, lapply(names(canvasObjects$resources), function(res_key) {
        res_entry <- canvasObjects$resources[[res_key]]
        df_deter <- NULL
        df_rand <- NULL
        
        if (!is.null(res_entry$waitingRoomsDeter) && nrow(res_entry$waitingRoomsDeter) > 0) {
          valid_mask <- !res_entry$waitingRoomsDeter$Room %in% c("Same room", "Skip room", "") & !is.na(res_entry$waitingRoomsDeter$Room)
          valid_rows <- res_entry$waitingRoomsDeter[valid_mask, , drop = FALSE]
          if (nrow(valid_rows) > 0) {
            df_deter <- data.frame(
              Agent = valid_rows$Agent,
              Room = gsub(" - ", "-", valid_rows$Room),
              Flow = "Deter",
              stringsAsFactors = FALSE
            )
          }
        }
        
        if (!is.null(res_entry$waitingRoomsRand) && nrow(res_entry$waitingRoomsRand) > 0) {
          valid_mask <- !res_entry$waitingRoomsRand$Room %in% c("Same room", "Skip room", "") & !is.na(res_entry$waitingRoomsRand$Room)
          valid_rows <- res_entry$waitingRoomsRand[valid_mask, , drop = FALSE]
          if (nrow(valid_rows) > 0) {
            df_rand <- data.frame(
              Agent = valid_rows$Agent,
              Room = gsub(" - ", "-", valid_rows$Room),
              Flow = "Rand",
              stringsAsFactors = FALSE
            )
          }
        }
        
        rbind(df_deter, df_rand)
      }))
    }

    allResRooms <- rbind(main_df, alt_df)
    if (!is.null(allResRooms) && nrow(allResRooms) > 0) {
      allResRooms <- unique(allResRooms)
    }

    updateSelectizeInput(session = session, "selectInput_alternative_resources_global", choices = if(!is.null(allResRooms)) allResRooms$Room else "")

    choices <- unique( allResRooms$Room )
    choices <- choices[!grepl(paste0("Spawnroom", collapse = "|"), choices)]
    choices <- choices[!grepl(paste0("Stair", collapse = "|"), choices)]

    updateSelectizeInput(session, "selectInput_resources_type", choices = choices, selected= "", server = TRUE)
  }
  else{
    updateSelectizeInput(session, "selectInput_resources_type", choices = "", selected= "", server = TRUE)
  }

  # Healing: Remove orphaned agents and invalid keys from resources (Relocated and Hardened)
  if (!is.null(canvasObjects$resources)) {
    all_agents_list <- names(canvasObjects$agents)

    # Keep only resource entries whose keys are valid (Type-Area currently in canvas)
    if (!is.null(canvasObjects$roomsINcanvas)) {
      valid_keys <- unique(paste0(canvasObjects$roomsINcanvas$type, "-", canvasObjects$roomsINcanvas$area))
      current_res_names <- names(canvasObjects$resources)
      if (!is.null(current_res_names)) {
        canvasObjects$resources <- canvasObjects$resources[current_res_names %in% valid_keys]
      }
    }

    for (i in seq_along(canvasObjects$resources)) {
      # Clean roomResource columns
      if (!is.null(canvasObjects$resources[[i]]$roomResource)) {
        # Force conversion to data frame in case it was loaded as a list
        df_res <- as.data.frame(canvasObjects$resources[[i]]$roomResource, stringsAsFactors = FALSE)
        current_cols <- names(df_res)
        # Keep only 'room', 'MAX', and agents that actually exist
        cols_to_keep <- current_cols[current_cols %in% c("room", "MAX", all_agents_list)]
        canvasObjects$resources[[i]]$roomResource <- df_res[, cols_to_keep, drop = FALSE]
      }
      # Clean waiting rooms
      if (!is.null(canvasObjects$resources[[i]]$waitingRoomsRand)) {
        df_rand <- as.data.frame(canvasObjects$resources[[i]]$waitingRoomsRand, stringsAsFactors = FALSE)
        canvasObjects$resources[[i]]$waitingRoomsRand <- df_rand[df_rand$Agent %in% all_agents_list, ]
      }
      if (!is.null(canvasObjects$resources[[i]]$waitingRoomsDeter)) {
        df_deter <- as.data.frame(canvasObjects$resources[[i]]$waitingRoomsDeter, stringsAsFactors = FALSE)
        canvasObjects$resources[[i]]$waitingRoomsDeter <- df_deter[df_deter$Agent %in% all_agents_list, ]
      }
    }
  }

  "The file has been uploaded with success!"
}

UpdatingTimeSlots_tabs = function(input,output,canvasObjects, InfoApp, session, ckbox_entranceFlow){
  Agent = input$id_new_agent
  EntryExitTime= canvasObjects$agents[[Agent]]$EntryExitTime
  FlowID = canvasObjects$agents[[Agent]]$DeterFlow$FlowID
  entry_type = canvasObjects$agents[[Agent]]$entry_type

  NumShifts = InfoApp$NumTabsTimeShift
  NumTabs = InfoApp$NumTabsTimeSlot
  #if i change type from one agent to another I have to remove all tabs type
  if(length(NumShifts) > 0){
    #if it's the first agent ever we click on we remove the default void slot
    if(InfoApp$oldAgentType == ""){
      removeTab(inputId = "Rate_tabs", target = "slot_1", session = session)
      removeTab(inputId = "Shift_tabs", target = "shift_1", session = session)
    }
    #if(InfoApp$oldAgentType == "Time window"){
      for(i in names(NumShifts)) {
        removeTab(inputId = "Shift_tabs", target = i, session = session)
        removeUI(selector = paste0("Time_tabs_", i))
      }
    #}
    #else if(InfoApp$oldAgentType == "Daily Rate"){
      for(j in NumTabs) {
        removeTab(inputId = "Rate_tabs", target = paste0("slot_", j), session = session)
      }
    #}
  }

  if((is.null(EntryExitTime) || nrow(EntryExitTime) == 0) && ckbox_entranceFlow == "Daily Rate"){
    appendTab(inputId = "Rate_tabs",
              tabPanel("1 slot",
                       value = "slot_1",
                       tags$b("Entrance rate:"),
                       get_distribution_panel(paste0("daily_rate_1")),
                       column(7,
                              textInput(inputId = "EntryTimeRate_1", label = "Initial generation time:", placeholder = "hh:mm"),
                              textInput(inputId = "ExitTimeRate_1", label = "Final generation time:", placeholder = "hh:mm"),
                       ),
                       column(5,
                              checkboxGroupInput("selectedDaysRate_1", "Select Days of the Week",
                                                 choices = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"),
                                                 selected = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday")
                              )

                       )
              )
    )

    InfoApp$NumTabsTimeSlot = 1
    showTab(inputId = "Rate_tabs", target = "slot_1", select = T)
  }else if((is.null(EntryExitTime) || nrow(EntryExitTime) == 0) && ckbox_entranceFlow == "Time window"){
    appendTab(inputId = "Shift_tabs",
                tabPanel("1 shift",
                         value = "shift_1",
                         fluidRow(
                           column(4,offset=1,
                                  textInput(inputId = "num_agent_1", label = "Number of agents:",
                                            placeholder = "The number must be a positive integer")
                           )
                         ),
                         fluidRow(
                           column(11,offset=1,
                                  sortableTabsetPanel(id = "Time_tabs_1",
                                              tabPanel("1 slot",
                                                       value = "slot_1_1",
                                                       column(7,
                                                              textInput(inputId = "EntryTime_1_1", label = "Entry time:", placeholder = "hh:mm"),
                                                              selectInput(inputId = paste0("Select_TimeDetFlow_1_1"),
                                                                          label = "Associate with a determined flow:" ,
                                                                          choices = "1 flow" )
                                                       ),
                                                       column(5,
                                                              checkboxGroupInput("selectedDays_1_1", "Select Days of the Week",
                                                                                 choices = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"),
                                                                                 selected = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday")
                                                              )

                                                       )
                                              )
                                  )
                           )
                         )
                )
    )

    InfoApp$NumTabsTimeShift = list("shift_1"=1)
    showTab(inputId = "Shift_tabs", target = "shift_1", select = T)
    showTab(inputId = "Time_tabs", target = "slot_1_1", select = T)
  }else if((!is.null(EntryExitTime) || nrow(EntryExitTime) > 0) && ckbox_entranceFlow == "Time window"){
    # updateRadioButtons(session, "ckbox_entranceFlow", selected = "Time window")
    shifts = sort(unique(gsub(pattern = " shift", replacement = "", x = EntryExitTime$Shift)))
    InfoApp$NumTabsTimeShift <- list()
    for(j in shifts){
      EntryExitTimeShiftJ <- EntryExitTime %>%
        filter(Shift == paste0(j, " shift"))

      slots = sort(unique(gsub(pattern = " slot", replacement = "", x = EntryExitTimeShiftJ$Name)))

      appendTab(inputId = "Shift_tabs",
                tabPanel(paste0(j, " shift"),
                         value = paste0("shift_", j),
                         fluidRow(
                           column(4,offset=1,
                                  textInput(inputId = paste0("num_agent_", j), label = "Number of agents:",
                                            placeholder = "The number must be a positive integer", value = unique((EntryExitTimeShiftJ %>% filter(Shift == paste0(j, " shift")))$NumAgent))
                           )
                         ),
                         fluidRow(
                           column(11,offset=1,
                                  sortableTabsetPanel(id = paste0("Time_tabs_", j),
                                              !!!lapply(slots, function(i) {
                                                tabPanel(paste0(i, " slot"),
                                                         value = paste0("slot_", j, "_", i),
                                                         column(7,
                                                                textInput(inputId = paste0("EntryTime_", j, "_", i), value = unique((EntryExitTimeShiftJ %>% filter(Name == paste0(i, " slot")))$EntryTime), label = "Entry time:", placeholder = "hh:mm"),
                                                                selectInput(inputId = paste0("Select_TimeDetFlow_", j, "_", i),
                                                                            label = "Associate with a determined flow:",
                                                                            choices = sort(unique(FlowID)),
                                                                            selected = unique((EntryExitTimeShiftJ %>% filter(Name == paste0(i, " slot")))$FlowID))
                                                         ),
                                                         column(5,
                                                                checkboxGroupInput(inputId = paste0("selectedDays_", j, "_", i),
                                                                                   label = "Select Days of the Week",
                                                                                   choices = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"),
                                                                                   selected = (EntryExitTimeShiftJ %>% filter(Name == paste0(i, " slot")))$Days
                                                                )
                                                         )
                                                )
                                              })
                                  )
                           )
                         )
                )
      )

      InfoApp$NumTabsTimeShift[[paste0("shift_", j)]] = slots
    }

    showTab(inputId = "Shift_tabs", target = paste0("shift_", shifts[1]), select = T)
    showTab(inputId = "Time_tabs", target = paste0("slot_", slots[1]), select = T)
  } else if((!is.null(EntryExitTime) || nrow(EntryExitTime) > 0) && ckbox_entranceFlow == "Daily Rate"){
    # updateRadioButtons(session, "ckbox_entranceFlow", selected = "Daily Rate")
    slots = sort(unique(gsub(pattern = " slot", replacement = "", x = EntryExitTime$Name)))
    tab <- "DetTime_tab"
    InfoApp$NumTabsTimeSlot <- c()
    for(i in slots){
      InfoApp$NumTabsTimeSlot = c(InfoApp$NumTabsTimeSlot, i)
      df = EntryExitTime %>% filter(Name == paste0(i, " slot"))

      params <- parse_distribution(unique(df$RateTime), unique(df$RateDist))
      rate_dist <- unique(df$RateDist)
      rate_a <- params[[1]]
      rate_b <- params[[2]]

      tab <- if(rate_dist == "Deterministic") "DetTime_tab" else "StocTime_tab"

      appendTab(inputId = "Rate_tabs",
                tabPanel(paste0(i," slot"),
                         value = paste0("slot_", i),
                         tags$b("Entrance rate:"),
                         get_distribution_panel(paste0("daily_rate_", i), a=rate_a, b=rate_b, selected_dist = rate_dist),
                         column(7,
                                textInput(inputId = paste0("EntryTimeRate_",i), label = "Initial generation time:", value = unique(df$EntryTime), placeholder = "hh:mm"),
                                textInput(inputId = paste0("ExitTimeRate_",i), label = "Final generation time:", value = unique(df$ExitTime), placeholder = "hh:mm"),
                         ),
                         column(5,
                                checkboxGroupInput(paste0("selectedDaysRate_",i), "Select Days of the Week",
                                                   choices = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"),
                                                   selected = df$Days
                                )
                         )
                )
      )
      showTab(inputId = paste0("DistTime_tabs_daily_rate_", i), target = tab, select = T)
      # update_distribution(paste0("daily_rate_", i), rate_dist, rate_a, rate_b, tab)
    }
    showTab(inputId = "Rate_tabs", target = paste0("slot_", slots[1]), select = T)
    # if(tab == "StocTime_tab")
    #   updateSelectInput(inputId = paste0("DistStoc_id_daily_rate_", slots[1]), selected = rate_dist)
  }
}

get_distribution_panel = function(id, a = "", b = "", selected_dist = ""){
  dist_panel <-  tagList(
    div(style = "height:20px"),
    tabsetPanel(id = paste0("DistTime_tabs_", id),
                selected = if(selected_dist == "Deterministic" || selected_dist == "") "DetTime_tab" else "StocTime_tab",
                tabPanel("Deterministic",
                         value = "DetTime_tab",
                         textInput(inputId = paste0("DetTime_", id), label = HTML("<i>Fixed deterministic value:</i>"),placeholder = "Value", value = a)
                ),
                tabPanel("Stochastic",
                         value = "StocTime_tab",
                         selectizeInput(inputId = paste0("DistStoc_id_", id),
                                        label = HTML("<i>Distribution:</i>"),
                                        choices = c("Exponential","Uniform","Truncated Positive Normal"),
                                        selected = selected_dist),
                         conditionalPanel(
                           condition = paste0("input.DistStoc_id_", id, " == 'Exponential'"),
                           textInput(inputId = paste0("DistStoc_ExpRate_", id),
                                     label = HTML("<i>Value:</i>"),
                                     placeholder = "Value",
                                     value = a)

                         ),
                         conditionalPanel(
                           condition = paste0("input.DistStoc_id_", id, " == 'Uniform'"),
                           fluidRow(
                             column(width = 4,
                                    textInput(inputId = paste0("DistStoc_UnifRate_a_", id), label = "a:", placeholder = "Value", value = a)
                             ),
                             column(width = 4,
                                    textInput(inputId = paste0("DistStoc_UnifRate_b_", id), label = "b:", placeholder = "Value", value = b)

                             )
                           )
                         ),
                         conditionalPanel(
                           condition = paste0("input.DistStoc_id_", id, " == 'Truncated Positive Normal'"),
                           fluidRow(
                             column(width = 4,
                                    textInput(inputId = paste0("DistStoc_NormRate_m_", id), label = "Mean:", placeholder = "Value", value = a)
                             ),
                             column(width = 4,
                                    textInput(inputId = paste0("DistStoc_NormRate_sd_", id), label = "Sd:", placeholder = "Value", value = b)

                             )
                           )
                         )
                )
    ),
    div(style = "height:10px")
  )
  return(dist_panel)
}

check_distribution_parameters <- function(input, suffix){
  tab_val <- input[[paste0("DistTime_tabs_", suffix)]]
  if (is.null(tab_val) || length(tab_val) == 0) {
    return(list(NULL, NULL))
  }

  if(grepl("DetTime_tab", tab_val)) {
    val <- input[[paste0("DetTime_", suffix)]]
    if(is.null(val) || val == "")
      return(list(NULL, NULL))

    if(is.na(as.numeric(gsub(",", "\\.", val))) || as.numeric(gsub(",", "\\.", val)) <= 0){
      print(as.numeric(gsub(",", "\\.", val)))
      shinyalert("Error", "You must specify a time greater than 0 (in minutes).", type = "error")
      return(list(NULL, NULL))
    }
    new_time = val
    new_dist = "Deterministic"
  }else if(grepl("StocTime_tab", tab_val)){
    new_dist = input[[paste0("DistStoc_id_", suffix)]]
    if (is.null(new_dist) || length(new_dist) == 0) {
      return(list(NULL, NULL))
    }

    if(new_dist == 'Exponential'){
      val <- input[[paste0("DistStoc_ExpRate_", suffix)]]
      if(is.null(val) || val == "")
        return(list(NULL, NULL))

      if(is.na(as.numeric(gsub(",", "\\.", val))) || as.numeric(gsub(",", "\\.", val)) <= 0 ){
        shinyalert("Error", "You must specify a time greater than (in minutes).", type = "error")
        return(list(NULL, NULL))
      }
      new_time = val
    }else if(new_dist == 'Uniform'){
      val_a <- input[[paste0("DistStoc_UnifRate_a_", suffix)]]
      val_b <- input[[paste0("DistStoc_UnifRate_b_", suffix)]]
      if(is.null(val_a) || val_a == "" || is.null(val_b) || val_b == "")
        return(list(NULL, NULL))

      if( is.na(as.numeric(gsub(",", "\\.", val_a))) ||
          is.na(as.numeric(gsub(",", "\\.", val_b))) ||
          as.numeric(gsub(",", "\\.", val_a)) >= as.numeric(gsub(",", "\\.", val_b)) ||
          as.numeric(val_a) <= 0 || as.numeric(val_b) <= 0){
        shinyalert("Error", "You must specify a and b as numeric (in minutes and both greater than), with a < b.", type = "error")
        return(list(NULL, NULL))
      }
      new_time = paste0("a = ", val_a ,"; b = ", val_b)
    }else if(new_dist == 'Truncated Positive Normal'){
      val_m <- input[[paste0("DistStoc_NormRate_m_", suffix)]]
      val_sd <- input[[paste0("DistStoc_NormRate_sd_", suffix)]]
      if(is.null(val_m) || val_m == "" || is.null(val_sd) || val_sd == "")
        return(list(NULL, NULL))

      if( is.na(as.numeric(gsub(",", "\\.", val_m))) ||
          is.na(as.numeric(gsub(",", "\\.", val_sd))) ||
          as.numeric(val_m) <= 0 || as.numeric(val_sd) < 0){
        shinyalert("Error", "You must specify the mean and standard deviation as numeric (in minutes, with mean > 0 and std >= 0).", type = "error")
        return(list(NULL, NULL))
      }
      new_time = paste0("Mean = ", val_m ,"; Sd = ", val_sd)
    }
  }

  return(list(new_dist, new_time))
}

parse_distribution <- function(time, dist){
  # Deterministic or exponential: n
  a <- time
  b <- 0.0

  # Uniform: a = n; b = m
  # Truncated Positive Normal: Mean = n; Sd = m
  if(dist == 'Uniform' || dist == 'Truncated Positive Normal'){
    params <- str_split(time, ";")
    a <- params[[1]][1]
    b <- params[[1]][2]

    a = str_split(a, "=")[[1]][2]
    b = str_split(b, "=")[[1]][2]
  }

  return(list(as.double(gsub(",", "\\.", a)), as.double(gsub(",", "\\.", b))))
}

update_distribution <- function(id, dist, a, b, tab){
  showTab(inputId = paste0("DistTime_tabs_", id), target = tab, select = T)
  if(tab == "StocTime_tab")
    updateSelectInput(inputId = paste0("DistStoc_id_", id), selected = dist)

  if(dist == "Deterministic"){
    updateTextInput(inputId = paste0("DetTime_", id), value = a)
  }
  else if(dist == "Exponential"){
    updateSelectizeInput(inputId = paste0("DistStoc_id_", id), selected = "Exponential")
    updateTextInput(inputId = paste0("DistStoc_ExpRate_", id), value = a)
  }
  else if(dist == "Uniform"){
    updateSelectizeInput(inputId = paste0("DistStoc_id_", id), selected = "Uniform")
    updateTextInput(inputId = paste0("DistStoc_UnifRate_a_", id), value = a)
    updateTextInput(inputId = paste0("DistStoc_UnifRate_b_", id), value = b)
  }
  else if(dist == "Truncated Positive Normal"){
    updateSelectizeInput(inputId = paste0("DistStoc_id_", id), selected = "Truncated Positive Normal")
    updateTextInput(inputId = paste0("DistStoc_NormRate_m_", id), value = a)
    updateTextInput(inputId = paste0("DistStoc_NormRate_sd_", id), value = b)
  }
}

FromToMatrices.generation = function(WHOLEmodel){
  maxN = as.numeric(WHOLEmodel$starting$simulation_days)

  MeasuresFromTo <- NULL
  ## From_to matrix generation rooms
  if(!is.null(WHOLEmodel$roomsINcanvas)){
    rooms = WHOLEmodel$roomsINcanvas %>% mutate(Type= paste0(type,"-",area)) %>% select(Type) %>% distinct() %>% pull()
    rooms_fromto= matrix(0,ncol = maxN, nrow = length(rooms), dimnames = list(rooms = rooms, days= 1:maxN))

    room_default <- data.frame(
      Measure = c("Ventilation"),
      Type = "Global",
      Parameters = c( "Ventilation: 0; Sterilisation: 0; Air: 100"),
      From = 1,
      To = maxN,
      stringsAsFactors = FALSE
    )

    WHOLEmodel$rooms_whatif = rbind(room_default,WHOLEmodel$rooms_whatif)
    MeasuresFromTo = lapply( unique(WHOLEmodel$rooms_whatif$Measure),function(m,fromto){
      rooms_whatif = WHOLEmodel$rooms_whatif %>% filter(Measure == m) %>% rename(Name = Type)

      params = str_split(rooms_whatif[,"Parameters"],pattern = "; ")%>%
        as.data.frame() %>%
        t %>%
        data.frame(stringsAsFactors = F)

      colnames(params)= str_split(params[1,],pattern = ": ")%>%
        as.data.frame() %>%
        t %>%
        data.frame(stringsAsFactors = F) %>% pull(1)
      rownames(params) = NULL

      for(j in 1:nrow(params))
        params[j,] = gsub(x = params[j,],replacement = "",pattern = paste0(paste0(colnames(params),": "),collapse = "||"))

      rooms_whatif = cbind(rooms_whatif %>% select(-Parameters), params)

      fromto = lapply(names(params),function(i, fromto_p){
        r_specific = rooms_whatif[,c("Name","From","To",i) ]

        global = r_specific %>% filter(Name == "Global")
        if(dim(global)[1] >0){
          for(ii in seq_along(global[,1])){
            glob_specific = global[ii,]
            fromto_p[,glob_specific$From:glob_specific$To] = glob_specific[,i]
          }
        }

        room_specific = r_specific %>% filter(Name != "Global")
        if(dim(room_specific)[1] >0){
          for(ii in seq_along(room_specific[,1])){
            room_specific = room_specific[ii,]
            fromto_p[room_specific$Name,room_specific$From:room_specific$To] = room_specific[,i]
          }
        }
        fromto_p = cbind(rooms,fromto_p) # put rooms name as first column
        return(fromto_p)
      },fromto_p = fromto)
      names(fromto)= names(params)

      return(fromto)
    },fromto = rooms_fromto)
    names(MeasuresFromTo) = unique(WHOLEmodel$rooms_whatif$Measure)
  }

  AgentMeasuresFromTo <- NULL
  initial_infected <- NULL
  ## From_to matrix generation Agents
  if(!is.null(WHOLEmodel$agents)){
    agents = names( WHOLEmodel$agents )
    agents_fromto= matrix(0,ncol = maxN, nrow = length(agents), dimnames = list(agents = agents, days= 1:maxN))

    agent_default <- data.frame(
      Measure = c("Mask","Vaccination","Swab","Quarantine","External screening"),
      Type = "Global",
      Parameters = c( "Type: No mask; Fraction: 0",
                      "Efficacy: 1; Fraction: 0; Coverage Dist.Days: Deterministic, 0, 0",
                      "Sensitivity: 1; Specificity: 1; Dist: No swab, 0, 0 ",
                      paste0("Dist.Days: No quarantine, 0, 0; Q.Room: ", (WHOLEmodel$roomsINcanvas %>% filter(grepl("^Spawnroom", type)))$type[1], "-", (WHOLEmodel$roomsINcanvas %>% filter(grepl("^Spawnroom", type)))$area[1], "; Sensitivity: 1; Specificity: 1; Dist: No swab, 0, 0 "),
                      "First: 0; Second: 0" ),
      From = 1,
      To = maxN,
      stringsAsFactors = FALSE
    )

    WHOLEmodel$agents_whatif = rbind(agent_default,WHOLEmodel$agents_whatif)
    AgentMeasuresFromTo = lapply( unique(WHOLEmodel$agents_whatif$Measure),function(m,fromto){
      agents_whatif = WHOLEmodel$agents_whatif %>% filter(Measure == m) %>% rename(Name = Type)

      risk_classes = c()
      if (!is.null(WHOLEmodel$disease)) {
        risk_classes = sapply(WHOLEmodel$disease, function(x) x$name)
      }

      combinations = c()
      if (!is.null(WHOLEmodel$agents) && length(risk_classes) > 0) {
        for (a in names(WHOLEmodel$agents)) {
          for (rc in risk_classes) {
            combinations = c(combinations, paste0(a, "-", rc))
          }
        }
      }

      is_combined_measure = FALSE
      if (m == "Quarantine" && length(combinations) > 0) {
        is_combined_measure = TRUE
      }

      if (is_combined_measure) {
        agents = combinations
        fromto = matrix(0, ncol = maxN, nrow = length(agents), dimnames = list(agents = agents, days = 1:maxN))
      } else {
        agents = names(WHOLEmodel$agents)
      }

      # parsing the parameters
      params = str_split(agents_whatif[,"Parameters"],pattern = "; ")%>%
        as.data.frame() %>%
        t %>%
        data.frame(stringsAsFactors = F)

      colnames(params)= str_split(params[1,],pattern = ": ")%>%
        as.data.frame() %>%
        t %>%
        data.frame(stringsAsFactors = F) %>% pull(1)
      rownames(params) = NULL

      for(j in 1:nrow(params))
        params[j,] = gsub(x = params[j,],replacement = "",pattern = paste0(paste0(colnames(params),": "),collapse = "||"))

      agents_whatif = cbind(agents_whatif %>% select(-Parameters), params)

      fromto = lapply(names(params),function(i,fromto_p){
        a_specific = agents_whatif[,c("Name","From","To",i) ]

        global = a_specific %>% filter(Name == "Global")
        if(dim(global)[1] >0){
          for(ii in seq_along(global[,1])){
            glob_specific = global[ii,]
            fromto_p[,glob_specific$From:glob_specific$To] = glob_specific[,i]
          }
        }

        agent_specific = a_specific %>% filter(Name != "Global")
        if(dim(agent_specific)[1] >0){
          for(ii in seq_along(agent_specific[,1])){
            specific = agent_specific[ii,]
            
            rows_to_update = which(rownames(fromto_p) == specific$Name)
            if (length(rows_to_update) == 0) {
              rows_to_update = which(grepl(paste0("^", specific$Name, "-"), rownames(fromto_p)))
            }
            if (length(rows_to_update) == 0) {
              rows_to_update = which(grepl(paste0("-", specific$Name, "$"), rownames(fromto_p)))
            }
            
            if (length(rows_to_update) > 0) {
              for (r_idx in rows_to_update) {
                fromto_p[r_idx, specific$From:specific$To] = specific[,i]
              }
            } else {
              fromto_p[specific$Name, specific$From:specific$To] = specific[,i]
            }
          }
        }
        fromto_p = cbind(agents,fromto_p) # put agents name as first column
        return(fromto_p)
      },fromto_p = fromto)
      names(fromto)= names(params)

      return(fromto)
    },fromto = agents_fromto)

    names(AgentMeasuresFromTo) = unique(WHOLEmodel$agents_whatif$Measure)

    # set initial infected agents as default zero
    initial_infected <- data.frame(Agent = c(agents, "Random"), Number = c(rep(0, length(agents)), 0))

    # Process "Global" infection values
    global <- WHOLEmodel$initial_infected %>% filter(Type == "Global")
    if (nrow(global) > 0) {
      global <- global[1,]  # Ensure single row
      initial_infected$Number <- global$Number  # Apply globally
    }

    # Process specific agent types
    agent_specific <- WHOLEmodel$initial_infected %>% filter(!Type %in% c("Random", "Global"))
    if (nrow(agent_specific) > 0) {
      for (ii in seq_len(nrow(agent_specific))) {
        agent_name <- agent_specific$Type[ii]
        index <- which(initial_infected$Agent == agent_name)
        if (length(index) > 0) {
          initial_infected$Number[index] <- agent_specific$Number[ii]
        }
      }
    }

    # Process "Random" infection values
    random <- WHOLEmodel$initial_infected %>% filter(Type == "Random")
    if (nrow(random) > 0) {
      random <- random[1,]  # Ensure single row
      index <- which(initial_infected$Agent == "Random")
      initial_infected$Number[index] <- random$Number
    }

    initial_infected <- as.matrix(initial_infected)
  }

  ####
  return(list(AgentMeasuresFromTo = AgentMeasuresFromTo,
              RoomsMeasuresFromTo = MeasuresFromTo,
              initial_infected = initial_infected))
}

check_overlaps <- function(entry_exit_df, deter_flow_df) {
  # Function to calculate mean time based on distribution
  get_mean_time <- function(dist_type, time_value) {
    if (dist_type == "Deterministic") {
      return(as.numeric(time_value))  # Exact time
    } else if (dist_type == "Exponential") {
      return(as.numeric(time_value))  # Mean of exponential (1/lambda = time_value)
    } else if (dist_type == "Uniform") {
      values <- as.numeric(str_extract_all(time_value, "\\d+\\.?\\d*")[[1]])
      return((values[1] + values[2]) / 2)  # Uniform mean
    } else if (dist_type == "Truncated Positive Normal") {
      values <- as.numeric(str_extract_all(time_value, "\\d+\\.?\\d*")[[1]])
      return(values[1])  # Mean value
    }
  }


  # Merge datasets on FlowID
  merged_df <- entry_exit_df %>%
    inner_join(deter_flow_df, by = "FlowID") %>%
    mutate(
      EntryTime = as.numeric(str_split(EntryTime, ":")[[1]][1]) * 60 + as.numeric(str_split(EntryTime, ":")[[1]][2]),  # Convert EntryTime to time format
      MeanTime = mapply(get_mean_time, Dist, Time) * 60  # Convert minutes to seconds
    ) %>%
    group_by(Name.x, FlowID, Days) %>%
    mutate(CumulativeMeanTime = cumsum(MeanTime)) %>%
    summarise(
      EntryTime = min(EntryTime),  # Take the earliest entry time for the group
      TotalTime = sum(MeanTime),   # Total time spent in activities
      LastTime = EntryTime + max(CumulativeMeanTime),  # Final time after all activities
      .groups = "drop"
    )

  # Check for overlaps
  overlaps <- merged_df %>%
    group_by(Days) %>%
    filter(EntryTime < lag(LastTime, default = first(EntryTime)))

  if (nrow(overlaps) > 0) {
    return(overlaps)  # Return the overlapping entries
  } else {
    return(NULL)
  }
}

library(parallel)

parallel_search_directory <- function(start_path, dir_name, n_cores = detectCores() - 1) {
  all_dirs <- list.dirs(start_path, recursive = TRUE)

  # Split directories into chunks for parallel processing
  dir_chunks <- split(all_dirs, sort(rep(1:n_cores, length.out = length(all_dirs))))

  # Parallel search using mclapply
  matches <- mclapply(dir_chunks, function(dirs) {
    grep(paste0("/", dir_name, "$"), dirs, value = TRUE)
  }, mc.cores = n_cores)

  return(unlist(matches))
}

F4FgetVolumes=function(exclude, from="~", custom_name="Home"){
  library(xfun)
  library(fs)

  osSystem <- Sys.info()["sysname"]
  userHome <- path_expand(from)  # Get the user's home directory

  if (osSystem == "Darwin") {
    #volumes <- fs::dir_ls(userHome)
    #names(volumes) <- basename(volumes)
    volumes <- userHome
    names(volumes) <- basename(volumes)
  }
  else if (osSystem == "Linux") {
    volumes <- c(setNames(userHome, custom_name))
    media_path <- file.path(userHome, "media")
    if (isTRUE(dir_exists(media_path))) {
      media <- dir_ls(media_path)
      names(media) <- basename(media)
      volumes <- c(volumes, media)
    }
  }
  else if (osSystem == "Windows") {
    userHome <- gsub("\\\\", "/", userHome)  # Convert Windows path format
    volumes <- c(setNames(userHome, custom_name))

    # Check for mounted drives inside user home (e.g., OneDrive, Network Drives)
    possible_drives <- fs::dir_ls(userHome, type = "directory")
    names(possible_drives) <- basename(possible_drives)
    volumes <- c(volumes, possible_drives)
  }
  else {
    stop("unsupported OS")
  }

  if (!is.null(exclude)) {
    volumes <- volumes[!names(volumes) %in% exclude]
  }

  return(volumes)
}

is_room_connected <- function(matrix, room, roomsINcanvas, nodesINcanvas) {
  x <- room$door_x
  y <- room$door_y

  # Check if all matrix values along Bresenham path are in allowed set (0, 2, 3)
  check_path_values <- function(matrix, x_points, y_points) {
    allowed_values <- c(0, 2, 3)

    for (i in seq_along(x_points)) {
      x <- x_points[i]
      y <- y_points[i]

      if (!(matrix[y, x] %in% allowed_values))
        return(FALSE)
    }

    return(TRUE)
  }

  for (i in 1:nrow(roomsINcanvas)) {
    if (x == roomsINcanvas[i,]$door_x && y == roomsINcanvas[i,]$door_y) next

    ox <- roomsINcanvas[i,]$door_x
    oy <- roomsINcanvas[i,]$door_y

    line_pts <- bresenham(x = c(x, ox), y = c(y, oy))
    x_points <- line_pts$x
    y_points <- line_pts$y

    valid_path <- check_path_values(matrix, x_points, y_points)
    if(valid_path) return(TRUE)
  }

  if(!is.null(nodesINcanvas) && nrow(nodesINcanvas) > 0){
    for (i in 1:nrow(nodesINcanvas)) {
      ox <- nodesINcanvas[i,]$x
      oy <- nodesINcanvas[i,]$y

      line_pts <- bresenham(x = c(x, ox), y = c(y, oy))
      x_points <- line_pts$x
      y_points <- line_pts$y

      valid_path <- check_path_values(matrix, x_points, y_points)
      if(valid_path) return(TRUE)
    }
  }

  return(FALSE)
}

check <- function(canvasObjects, input, output, InfoApp){
  show_modal_spinner()


  if(is.null(canvasObjects$agents) || length(canvasObjects$agents) == 0){
    shinyalert("Error", "No agent is defined (Agents page).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  if(is.null(canvasObjects$rooms) || length(canvasObjects$rooms) == 0){
    shinyalert("Error", "No room is defined (Rooms page).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  if(is.null(canvasObjects$roomsINcanvas) || length(canvasObjects$roomsINcanvas) == 0){
    shinyalert("Error", "No room is drew in the canvas (Canvas page).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  if(is.null(canvasObjects$resources)){
    shinyalert("Error", "No resources are setted.", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  spawnroom <- canvasObjects$roomsINcanvas %>%
    filter(type == "Spawnroom")

  if(nrow(spawnroom) == 0){
    shinyalert("Error", "There must be at least one Spawnroom in the canvas (Canvas page).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  rooms <- canvasObjects$roomsINcanvas %>%
    filter(!type %in% c("Spawnroom", "Fillingroom", "Stair", "Waitingroom"))

  if(nrow(rooms) < 1){
    shinyalert("Error", "There must be at least one room in the canvas with a type different from Spawnroom, Fillingroom, Stair, and Waitingroom (Canvas page).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  for(agent in 1:length(canvasObjects$agents)){
    if(is.null(canvasObjects$agents[[agent]]$DeterFlow) || nrow(canvasObjects$agents[[agent]]$DeterFlow) == 0){
      shinyalert("Error", paste0("No determined flow is defined for the agent ", names(canvasObjects$agents)[[agent]], " (Agents page)."), type = "error")
      remove_modal_spinner()
      return(NULL)
    }

    for(df in unique(canvasObjects$agents[[agent]]$DeterFlow$FlowID)){
      df_local <- canvasObjects$agents[[agent]]$DeterFlow %>%
        filter(FlowID == df)

      rooms_type <- unique(df_local$Room)

      if(length(rooms_type) <= 1){
        shinyalert(
          title = "Error",
          text = sprintf(
            "The flow %s of agent %s has less than two rooms' types. The first and last rooms of a determined flow must be the Spawnroom, with at least another type of room in the middle (Agents page).",
            df, names(canvasObjects$agents)[[agent]]
          ),
          type = "error"
        )
        remove_modal_spinner()
        return(NULL)
      }

      if(!("Spawnroom" == strsplit(df_local$Room[1], "-")[[1]][1]) || !("Spawnroom" == strsplit(df_local$Room[nrow(df_local)], "-")[[1]][1])){
        shinyalert("Error", paste0("The first and/or the last room of agent ", names(canvasObjects$agents)[[agent]], ", ", df, " is not a Spawnroom (Agents page)."), type = "error")
        remove_modal_spinner()
        return(NULL)
      }

      df_local$Time[nrow(df_local)] <- 0
      label <- strsplit(df_local$Label[nrow(df_local)], "-")[[1]]
      df_local$Label[nrow(df_local)] <- paste0(label[1], " - ", label[2], " - 0 min - ", label[4])
    }

    if(is.null(canvasObjects$agents[[agent]]$EntryExitTime) || nrow(canvasObjects$agents[[agent]]$EntryExitTime) == 0){
      shinyalert("Error", paste0("No entry flow is defined for the agent ", names(canvasObjects$agents)[[agent]], " (Agents page)."), type = "error")
      remove_modal_spinner()
      return(NULL)
    }

    if(canvasObjects$agents[[agent]]$entry_type != "Daily Rate"){
      for(shift in unique(canvasObjects$agents[[agent]]$EntryExitTime$Shift)){
        EntryExitTimeShift <- canvasObjects$agents[[agent]]$EntryExitTime %>% filter(Shift == shift)

        for(df in unique(EntryExitTimeShift)){
          # Sovrapposition check
          overlaps <- check_overlaps(EntryExitTimeShift, canvasObjects$agents[[agent]]$DeterFlow)
          if(!is.null(overlaps)){
            shinyalert("Error", paste0("There is a sovrapposition in the definition of the entry flow for the agent ", names(canvasObjects$agents)[[agent]], " (Agents page)."), type = "error")
            remove_modal_spinner()
            return(NULL)
          }
        }
      }
    }
  }

  proportion <- 0
  for(i in 1:length(canvasObjects$disease)){
    disease_risk_class <- canvasObjects$disease[[i]]
    disease_model <- canvasObjects$disease[[i]]$disease_model_name

    proportion <- proportion + disease_risk_class$proportion

    if(is.null(disease_risk_class$beta_contact)){
      shinyalert("Error", "You must insert the beta contact parameter (Infection page).", type = "error")
      remove_modal_spinner()
      return(NULL)
    }

    if(is.null(disease_risk_class$beta_aerosol)){
      shinyalert("Error", "You must insert the beta aerosol parameter (Infection page).", type = "error")
      remove_modal_spinner()
      return(NULL)
    }

    if(is.null(disease_risk_class$gamma_time)){
      shinyalert("Error", "You must insert the gamma parameter (Infection page).", type = "error")
      remove_modal_spinner()
      return(NULL)
    }

    if(grepl("E", disease_model)){
      if(is.null(disease_risk_class$alpha_time)){
        shinyalert("Error", "You must insert the alpha parameter (Infection page).", type = "error")
        remove_modal_spinner()
        return(NULL)
      }
    }

    if(grepl("D", disease_model)){
      if(is.null(disease_risk_class$lambda_time)){
        shinyalert("Error", "You must insert the lambda parameter (Infection page).", type = "error")
        remove_modal_spinner()
        return(NULL)
      }
    }

    if(disease_model[length(disease_model)] == "S"){
      if(is.null(disease_risk_class$nu_time)){
        shinyalert("Error", "You must insert the nu parameter (Infection page).", type = "error")
        remove_modal_spinner()
        return(NULL)
      }
    }
  }

  if(abs(proportion - 1.0) > 0.01){
    shinyalert("Error", "The sum of the proportions in each infection risk class must be equals to 1 (Infection page).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  if (!(grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$", input$initial_time) || grepl("^\\d{1,2}$", input$initial_time))){
    shinyalert("Error", "The format of the initial time (Configuration page) should be: hh:mm (e.g. 06:15, or 20).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  if(input$seed == "" || !grepl("(^[0-9]+).*", input$seed) || input$seed < 0){
    shinyalert("Error", "You must specify a number greater or equals than 0 as seed (Configuration page).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  if(input$simulation_days == "" || !grepl("(^[0-9]+).*", input$simulation_days) || input$simulation_days <= 0){
    shinyalert("Error", "You must specify a number greater than 0 as number of days to simulate (Configuration page).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  if(input$nrun == "" || !grepl("(^[0-9]+).*", input$nrun) || input$nrun <= 0){
    shinyalert("Error", "You must specify a number greater than 0 as number of run to execute (in the Configuration page).", type = "error")
    remove_modal_spinner()
    return(NULL)
  }

  for(i in canvasObjects$roomsINcanvas$ID){
    room = canvasObjects$roomsINcanvas %>% filter(ID == i)

    if(room$door == "top"){
      door_x = room$x + floor(room$l/2) + 1
      door_y = room$y
      center_y = room$y + ceiling((room$w + 1) / 2)
      center_x = room$x + floor(room$l/2) + 1
    }
    else if(room$door == "bottom"){
      door_x = room$x + floor(room$l/2) + 1
      door_y = room$y + room$w + 1
      center_y = room$y + floor((room$w + 1) / 2)
      center_x = room$x + floor(room$l/2) + 1
    }
    else if(room$door == "left"){
      door_x = room$x
      door_y = room$y + round(room$w/2) + 1
      center_y = room$y + round(room$w/2) + 1
      center_x = room$x + ceiling((room$l + 1) / 2)
    }
    else if(room$door == "right"){
      door_x = room$x + room$l + 1
      door_y = room$y + floor(room$w/2) + 1
      center_y = room$y + floor(room$w/2) + 1
      center_x = room$x + floor((room$l + 1) / 2)
    }
    else{
      door_x = 0
      door_y = 0
      center_y = 0
      center_x = 0
    }

    canvasObjects$roomsINcanvas[canvasObjects$roomsINcanvas$ID == i,"door_x"] = door_x
    canvasObjects$roomsINcanvas[canvasObjects$roomsINcanvas$ID == i,"door_y"] = door_y
    canvasObjects$roomsINcanvas[canvasObjects$roomsINcanvas$ID == i,"center_y"] = center_y
    canvasObjects$roomsINcanvas[canvasObjects$roomsINcanvas$ID == i,"center_x"] = center_x
  }

  # Check if there are rooms not linked to any other room
  if(length(InfoApp$invalidRooms) > 0){
    for(i in 1:length(InfoApp$invalidRooms)){
      room <- canvasObjects$roomsINcanvas %>%
        filter(ID == InfoApp$invalidRooms[i])

      matrix <- CanvasToMatrix(canvasObjects, canvas = room$CanvasID)

      valid_rooms <- is_room_connected(matrix, room, canvasObjects$roomsINcanvas, canvasObjects$nodesINcanvas)

      if(valid_rooms){
        InfoApp$invalidRooms <- InfoApp$invalidRooms[InfoApp$invalidRooms != room$id]
      }
    }

    if(length(InfoApp$invalidRooms) > 0){
      shinyalert("Error", paste0("There are rooms that are not connected to any other room or graph point on the canvas (Cansa page). Please, move it in a different position. Rooms: ", paste0(canvasObjects$roomsINcanvas$Name[which(canvasObjects$roomsINcanvas$ID %in% InfoApp$invalidRooms)], " #", InfoApp$invalidRooms, collapse = ", "), "."), type = "error")
      remove_modal_spinner()
      return(NULL)
    }
  }

  enable("rds_generation")

  remove_modal_spinner()
  return("OK")
}

first_missing_number <- function(arr) {
  arr <- as.integer(arr)
  arr <- sort(unique(arr))
  for (i in seq_along(arr)) {
    if (arr[i] != i) {
      return(i+1)
    }
  }
  return(length(arr) + 1)
}


# Legacy editor geometry: Canvas.js draws a rectangle at (x,y) of size (l,w)
# and centres its door marker on the chosen side. Saved door_x/door_y are
# discretized simulation cells (bottom/right include +1), not marker positions.
# Do not translate the simulation logs or apply the v2.2 cell-wall convention.
postproc_floorplan_geometry <- function(rooms, doors = NULL) {
  if(!"door" %in% names(rooms) || !is.null(doors)) return(postproc_cell_geometry(rooms,doors))
  interiors <- data.frame(CanvasID = rooms$CanvasID, canvasRoomID = rooms$ID,
    xmin = rooms$x, xmax = rooms$x + rooms$l,
    ymin = rooms$y, ymax = rooms$y + rooms$w)
  labels <- data.frame(CanvasID = rooms$CanvasID, canvasRoomID = rooms$ID,
    label_x = rooms$x + rooms$l / 2, label_y = rooms$y + rooms$w / 2)
  has_door <- !is.na(rooms$door) & rooms$door %in% c('top','bottom','left','right') &
    is.finite(rooms$x) & is.finite(rooms$y) & is.finite(rooms$l) & is.finite(rooms$w)
  r <- rooms[has_door,,drop=FALSE]
  doors <- data.frame(CanvasID = r$CanvasID, canvasRoomID = r$ID,
    x = ifelse(r$door=='left',r$x,ifelse(r$door=='right',r$x+r$l,r$x+r$l/2)),
    y = ifelse(r$door=='top',r$y,ifelse(r$door=='bottom',r$y+r$w,r$y+r$w/2)))
  walls <- do.call(rbind, lapply(seq_len(nrow(rooms)), function(i) {
    r <- rooms[i, ]
    data.frame(CanvasID = r$CanvasID,
      x = c(r$x, r$x, r$x, r$x + r$l),
      xend = c(r$x + r$l, r$x + r$l, r$x, r$x + r$l),
      y = c(r$y, r$y + r$w, r$y, r$y),
      yend = c(r$y, r$y + r$w, r$y + r$w, r$y + r$w))
  }))
  list(interiors = interiors, labels = labels, doors = doors,
       wall_segments = walls)
}

# Post-processing helpers ported from v2.2.
postproc_room_mapping <- function(model, mapping) {
  rooms <- model$roomsINcanvas
  rooms$canvasRoomID <- rooms$ID
  floors <- model$floors
  mapping$CanvasID <- floors$Name[match(mapping$y / 10 + 1, floors$Order)]
  key <- function(x, y, floor) paste(x, y, floor, sep = ":")
  exported <- key(mapping$x, mapping$z, mapping$CanvasID)
  centers <- key(rooms$center_x, rooms$center_y, rooms$CanvasID)
  entries <- key(rooms$x + 1, rooms$y + 1, rooms$CanvasID)
  # Recent exports identify rooms by their entry cell; legacy exports use centres.
  keys <- if (sum(exported %in% entries) > sum(exported %in% centers)) entries else centers
  ambiguous <- duplicated(keys) | duplicated(keys, fromLast = TRUE)
  index <- match(keys, exported)
  index[ambiguous] <- NA_integer_
  rooms$ID <- mapping$ID[index]
  rooms$ID[rooms$type == "Fillingroom"] <- -1
  if (any(ambiguous)) warning("Ambiguous room coordinates in rooms_mapping.txt: ",
    paste(rooms$Name[ambiguous], collapse = ", "),
    ". Room statistics cannot be assigned safely; regenerate mapping with unique room identifiers.")
  rooms
}

# Twemoji identifiers and Unicode previews share the same validated code points.
postproc_emoji_code <- function(code) {
  code <- sub("^#", "23", sub("^\\*", "2a", code))
  code <- tolower(gsub("\\\\[uU]", "-", code))
  code <- gsub("^-+|-+$", "", code)
  if (length(code) != 1L || is.na(code) || !grepl("^[0-9a-f]{1,8}(-[0-9a-f]{1,8})*$", code))
    stop("Invalid emoji code.")
  points <- strtoi(strsplit(code, "-", fixed = TRUE)[[1]], 16L)
  if (anyNA(points) || any(points > 0x10ffff | points >= 0xd800 & points <= 0xdfff))
    stop("Invalid emoji code points.")
  # Twemoji omits the presentation selector for non-ZWJ sequences.
  if (!any(points == 0x200d)) points <- points[points != 0xfe0f]
  if (!length(points)) stop("Empty emoji code.")
  paste(sprintf("%x", points), collapse = "-")
}

postproc_emoji_character <- function(code) {
  intToUtf8(strtoi(strsplit(postproc_emoji_code(code), "-", fixed = TRUE)[[1]], 16L))
}

# Cache successes AND failures, so animation and video rendering never fetch images.
postproc_emoji_cache <- function(fetch = function(code) {
  file <- tempfile(fileext = ".png")
  previous <- options(timeout = min(5, getOption("timeout", 60)))
  on.exit(options(previous), add = TRUE)
  on.exit(unlink(file), add = TRUE)
  utils::download.file(paste0("https://cdnjs.cloudflare.com/ajax/libs/twemoji/14.0.2/72x72/",
                             code, ".png"), file, mode = "wb", quiet = TRUE)
  png::readPNG(file)
}) {
  cache <- new.env(parent = emptyenv())
  function(code) {
    code <- postproc_emoji_code(code)
    if (!exists(code, cache, inherits = FALSE)) {
      value <- tryCatch(suppressWarnings(fetch(code)), error = function(e) NULL)
      assign(code, value, cache)
    }
    get(code, cache, inherits = FALSE)
  }
}

postproc_emoji_layer <- function(data, assignments, size = 6) {
  data$EmojiCode[is.na(data$EmojiCode)] <- "unavailable"
  images <- setNames(assignments$EmojiImage, assignments$EmojiCode)
  geom <- ggplot2::ggproto(NULL, ggplot2::Geom,
    required_aes = c("x", "y", "emoji"),
    default_aes = ggplot2::aes(alpha = 1),
    draw_key = ggplot2::draw_key_blank,
    draw_panel = function(data, panel_params, coord) {
      coords <- coord$transform(data, panel_params)
      grobs <- lapply(seq_len(nrow(coords)), function(i) {
        code <- as.character(coords$emoji[i])
        image <- if (is.na(code)) NULL else images[[code]]
        if (is.null(image)) {
          return(grid::pointsGrob(coords$x[i], coords$y[i], default.units = "native",
            pch = 21, size = grid::unit(size * 0.55, "mm"),
            gp = grid::gpar(fill = "white", col = "#64748b")))
        }
        grid::rasterGrob(image, x = coords$x[i], y = coords$y[i], default.units = "native",
          width = grid::unit(size, "mm"), height = grid::unit(size, "mm"), interpolate = TRUE)
      })
      do.call(grid::grobTree, grobs)
    })
  ggplot2::layer(geom = geom, stat = "identity", position = "identity", data = data,
    mapping = ggplot2::aes(x = x, y = z, emoji = EmojiCode),
    inherit.aes = FALSE, show.legend = FALSE)
}

# Saved projects may use the original single disease record or risk-class records.
postproc_disease_name <- function(model) {
  disease <- model$disease
  if (!is.null(disease$Name)) return(disease$Name)
  if (!is.null(disease$disease_model_name)) return(disease$disease_model_name)
  if (length(disease) && is.list(disease[[1]])) return(disease[[1]]$disease_model_name)
  NULL
}

# Saved v2.2 floorplans can also be inspected without changing the v2.1 editor.
postproc_interior_mask <- function(room, rooms) {
  mask <- matrix(TRUE, nrow = ceiling(room$w), ncol = ceiling(room$l))
  own_area <- ceiling(room$l) * ceiling(room$w)
  others <- rooms[rooms$CanvasID == room$CanvasID & rooms$ID != room$ID, , drop = FALSE]
  grid_x <- room$x + seq_len(ncol(mask))
  grid_y <- room$y + seq_len(nrow(mask))
  for (i in seq_len(nrow(others))) {
    other <- others[i, ]
    right <- other$x + ceiling(other$l) + 1
    bottom <- other$y + ceiling(other$w) + 1
    xs <- which(grid_x >= other$x & grid_x <= right)
    ys <- which(grid_y >= other$y & grid_y <= bottom)
    other_area <- ceiling(other$l) * ceiling(other$w)
    if (other_area < own_area || (other_area == own_area && other$ID > room$ID)) {
      # Exclude both the child interior and its surrounding wall cells.
      mask[ys, xs] <- FALSE
    } else {
      mask[which(grid_y %in% c(other$y, bottom)), xs] <- FALSE
      mask[ys, which(grid_x %in% c(other$x, right))] <- FALSE
    }
  }
  mask
}

postproc_cell_geometry <- function(rooms, doors) {
  empty <- data.frame(CanvasID = character(), canvasRoomID = integer(),
                      xmin = numeric(), xmax = numeric(), ymin = numeric(), ymax = numeric())
  runs <- function(mask, room) {
    result <- lapply(seq_len(nrow(mask)), function(y) {
      spans <- rle(mask[y, ])
      ends <- cumsum(spans$lengths)
      keep <- which(spans$values)
      data.frame(CanvasID = rep(as.character(room$CanvasID), length(keep)),
        canvasRoomID = rep(room$ID, length(keep)),
        xmin = room$x + ends[keep] - spans$lengths[keep] + 0.5,
        xmax = room$x + ends[keep] + 0.5,
        ymin = rep(room$y + y - 0.5, length(keep)),
        ymax = rep(room$y + y + 0.5, length(keep)))
    })
    do.call(rbind, result)
  }
  interiors <- walls <- labels <- segments <- list()
  # Saved simulation coordinates are authoritative; do not mutate editor geometry.
  if(is.null(doors) || !nrow(doors)) doors <- data.frame(CanvasID=character(),x=numeric(),y=numeric())
  doors <- unique(doors[,c("CanvasID","x","y"),drop=FALSE])
  for (i in seq_len(nrow(rooms))) {
    room <- rooms[i, , drop = FALSE]
    mask <- postproc_interior_mask(room, rooms)
    interiors[[i]] <- runs(mask, room)
    # A label belongs to an accessible cell, never to a nested room.
    cells <- which(mask, arr.ind = TRUE)
    if (nrow(cells)) {
      best <- which.min((cells[, 2] - (ncol(mask) + 1) / 2)^2 +
                        (cells[, 1] - (nrow(mask) + 1) / 2)^2)
      labels[[i]] <- data.frame(CanvasID = room$CanvasID, canvasRoomID = room$ID,
        label_x = room$x + cells[best, 2], label_y = room$y + cells[best, 1])
    }
    wall <- matrix(FALSE, nrow(mask) + 2, ncol(mask) + 2)
    wall[c(1, nrow(wall)), ] <- TRUE
    wall[, c(1, ncol(wall))] <- TRUE
    floor_doors <- doors[doors$CanvasID == room$CanvasID, , drop = FALSE]
    dx <- floor_doors$x - room$x + 1
    dy <- floor_doors$y - room$y + 1
    valid <- dx >= 1 & dx <= ncol(wall) & dy >= 1 & dy <= nrow(wall)
    wall[cbind(dy[valid], dx[valid])] <- FALSE
    # Draw wall centre-lines, keeping the full one-cell gaps at doors.
    edge <- function(values, horizontal, fixed, origin) {
      spans <- rle(values)
      ends <- cumsum(spans$lengths)
      keep <- which(spans$values)
      start <- pmax(origin, origin + ends[keep] - spans$lengths[keep] - 0.5)
      end <- pmin(origin + length(values) - 1, origin + ends[keep] - 0.5)
      data.frame(CanvasID = rep(as.character(room$CanvasID), length(keep)),
        x = if (horizontal) start else rep(fixed, length(keep)),
        xend = if (horizontal) end else rep(fixed, length(keep)),
        y = if (horizontal) rep(fixed, length(keep)) else start,
        yend = if (horizontal) rep(fixed, length(keep)) else end)
    }
    segments[[i]] <- rbind(
      edge(wall[1, ], TRUE, room$y, room$x),
      edge(wall[nrow(wall), ], TRUE, room$y + nrow(wall) - 1, room$x),
      edge(wall[, 1], FALSE, room$x, room$y),
      edge(wall[, ncol(wall)], FALSE, room$x + ncol(wall) - 1, room$y))
    room$x <- room$x - 1
    room$y <- room$y - 1
    walls[[i]] <- runs(wall, room)
  }
  list(interiors = if (length(interiors)) do.call(rbind, interiors) else empty,
       walls = if (length(walls)) unique(do.call(rbind, walls)) else empty,
       doors = doors,
       wall_segments = if (length(segments)) unique(do.call(rbind, segments)) else
         data.frame(CanvasID = character(), x = numeric(), xend = numeric(), y = numeric(), yend = numeric()),
       labels = if (length(labels)) do.call(rbind, labels) else
         data.frame(CanvasID = character(), canvasRoomID = integer(), label_x = numeric(), label_y = numeric()))
}
