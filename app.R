        > # app.R  (GTFS-only, cached in-memory; robust calendar handling)
          > #
          > # ✅ Upload one or more GTFS .zip files
          > # ✅ No FST converter at all (uses GTFS directly)
          > # ✅ Builds stop dropdowns (N rows controlled by numericInput)
          > # ✅ For each selected stop, automatically includes ALL ROUTES serving that stop
          > # ✅ Colors are unique per (feed, route) so routes at the same stop are different colors
          > # ✅ Robust weekday selection:
          > #    - tries calendar.txt + calendar_dates.txt
          > #    - if broken/missing, falls back to "use all trips/stop_times" (no weekday filtering)
          > # ✅ Bottom occupancy panel counts only feeds you mark as "Count in BUS occupancy"
          > # ✅ Time axis labels show 6:00 AM style
          > #
          > # Install packages:
          > # install.packages(c("shiny","ggplot2","dplyr","tidyr","readr","stringr","lubridate","zip"))
          > 
          > library(shiny)
        Warning message:
          package ‘shiny’ was built under R version 4.5.2 
        > library(ggplot2)
        Warning message:
          package ‘ggplot2’ was built under R version 4.5.2 
        > library(dplyr)
        
        Attaching package: ‘dplyr’
        
        The following objects are masked from ‘package:stats’:
          
          filter, lag
        
        The following objects are masked from ‘package:base’:
          
          intersect, setdiff, setequal, union
        
        Warning message:
          package ‘dplyr’ was built under R version 4.5.2 
        > library(tidyr)
        Warning message:
          package ‘tidyr’ was built under R version 4.5.2 
        > library(readr)
        Warning message:
          package ‘readr’ was built under R version 4.5.2 
        > library(stringr)
        Warning message:
          package ‘stringr’ was built under R version 4.5.2 
        > library(lubridate)
        
        Attaching package: ‘lubridate’
        
        The following objects are masked from ‘package:base’:
          
          date, intersect, setdiff, union
        
        Warning message:
          package ‘lubridate’ was built under R version 4.5.2 
        > library(zip)
        
        Attaching package: ‘zip’
        
        The following objects are masked from ‘package:utils’:
          
          unzip, zip
        
        Warning message:
          package ‘zip’ was built under R version 4.5.2 
        > 
          > `%||%` <- function(x, y) if (is.null(x)) y else x
        > 
          > # -----------------------------
        > # Constants
          > # -----------------------------
        > TICK_HEIGHT <- 0.35
        > TICK_LINEWIDTH <- 0.9
        > PLOT_HEIGHT_RATIO_TICKS <- 0.78
        > PLOT_HEIGHT_RATIO_OCC <- 0.22
        > 
          > # -----------------------------
        > # Helpers
          > # -----------------------------
        > 
          > infer_prefix <- function(zip_path) {
            +     listing <- zip_list(zip_path)$filename
            +     rt <- listing[grepl("routes\\.txt$", listing)]
            +     if (length(rt) == 0) return("")
            +     d <- dirname(rt[1])
            +     if (d == ".") "" else d
            + }
        > 
          > read_csv_from_zip <- function(zip_path, inner_path) {
            +     tryCatch({
              +         con <- unz(zip_path, inner_path, open = "rb")
              +         on.exit(close(con), add = TRUE)
              +         readr::read_csv(
                +             con,
                +             col_types = cols(.default = col_character()),
                +             progress = FALSE,
                +             show_col_types = FALSE
                +         )
              +     }, error = function(e) {
                +         out <- NULL
                +         attr(out, "error") <- paste0("Failed reading ", inner_path, ": ", e$message)
                +         out
                +     })
            + }
        > 
          > parse_gtfs_time_to_sec <- function(x) {
            +     if (length(x) == 0) return(numeric(0))
            +     parts <- str_split_fixed(x, ":", 3)
            +     if (ncol(parts) < 3) return(rep(NA_real_, length(x)))
            +     h <- suppressWarnings(as.numeric(parts[, 1]))
            +     m <- suppressWarnings(as.numeric(parts[, 2]))
            +     s <- suppressWarnings(as.numeric(parts[, 3]))
            +     h * 3600 + m * 60 + s
            + }
        > 
          > weekday_name_lower <- function(date_yyyymmdd) {
            +     d <- suppressWarnings(lubridate::ymd(date_yyyymmdd))
            +     if (is.na(d)) return(NA_character_)
            +     tolower(weekdays(d))
            + }
        > 
          > active_service_ids_for_date <- function(cal, cal_dates, date_yyyymmdd) {
            +     wd <- weekday_name_lower(date_yyyymmdd)
            +     if (is.na(wd)) {
              +         return(list(service_ids = character(), weekday = NA_character_, mode = "invalid_date"))
              +     }
            +     
              +     svc <- character()
              +     
                +     # calendar.txt path (if valid + has weekday columns)
                +     if (!is.null(cal) && nrow(cal) > 0 &&
                          +         all(c("service_id","start_date","end_date") %in% names(cal))) {
                  +         
                    +         day_cols <- c("monday","tuesday","wednesday","thursday","friday","saturday","sunday")
                    +         have_days <- intersect(day_cols, names(cal))
                    +         
                      +         cal2 <- cal %>%
                        +             mutate(
                          +                 start_date = as.character(start_date),
                          +                 end_date   = as.character(end_date)
                          +             )
                      +         
                        +         if (wd %in% have_days) {
                          +             cal2 <- cal2 %>% mutate(across(all_of(have_days), ~ suppressWarnings(as.integer(.x))))
                          +             
                            +             active <- cal2 %>%
                              +                 filter(!is.na(start_date), !is.na(end_date)) %>%
                              +                 filter(start_date <= date_yyyymmdd, end_date >= date_yyyymmdd) %>%
                              +                 filter(.data[[wd]] == 1)
                            +             
                              +             svc <- unique(active$service_id)
                              +         }
                      +     }
              +     
                +     # calendar_dates overrides/add/removes
                +     if (!is.null(cal_dates) && nrow(cal_dates) > 0 &&
                          +         all(c("service_id","date") %in% names(cal_dates))) {
                  +         
                    +         cd <- cal_dates %>%
                      +             mutate(
                        +                 date = as.character(date),
                        +                 exception_type = as.character(exception_type %||% "")
                        +             ) %>%
                      +             filter(date == date_yyyymmdd)
                    +         
                      +         if (nrow(cd) > 0) {
                        +             add <- cd %>% filter(exception_type == "1") %>% pull(service_id)
                        +             rem <- cd %>% filter(exception_type == "2") %>% pull(service_id)
                        +             svc <- unique(c(svc, add))
                        +             if (length(rem) > 0) svc <- setdiff(svc, rem)
                        +         }
                    +     }
              +     
                +     list(service_ids = svc, weekday = wd, mode = "calendar")
              + }
        > 
          > pick_valid_weekday_date <- function(cal, cal_dates, prefer = "monday") {
            +     
              +     # Try calendar.txt bounds if parseable
              +     if (!is.null(cal) && nrow(cal) > 0 && all(c("start_date","end_date") %in% names(cal))) {
                +         
                  +         sd <- suppressWarnings(lubridate::ymd(as.character(cal$start_date)))
                  +         ed <- suppressWarnings(lubridate::ymd(as.character(cal$end_date)))
                  +         
                    +         start <- suppressWarnings(min(sd, na.rm = TRUE))
                    +         end   <- suppressWarnings(max(ed, na.rm = TRUE))
                    +         
                      +         if (is.finite(as.numeric(start)) && is.finite(as.numeric(end)) && start <= end) {
                        +             
                          +             candidates <- c(
                            +                 seq.Date(start, min(end, start + lubridate::days(180)), by = "day"),
                            +                 seq.Date(max(start, end - lubridate::days(180)), end, by = "day")
                            +             )
                          +             candidates <- unique(candidates)
                          +             
                            +             wds <- c(prefer, setdiff(c("monday","tuesday","wednesday","thursday","friday"), prefer))
                            +             
                              +             for (wd in wds) {
                                +                 wd_dates <- candidates[tolower(weekdays(candidates)) == wd]
                                +                 for (d in wd_dates) {
                                  +                     date_yyyymmdd <- base::format(d, format = "%Y%m%d")
                                  +                     act <- active_service_ids_for_date(cal, cal_dates, date_yyyymmdd)$service_ids
                                  +                     if (length(act) > 0) return(date_yyyymmdd)
                                  +                 }
                                +             }
                            +         }
                    +     }
            +     
              +     # If calendar.txt is unusable, try calendar_dates.txt
              +     if (!is.null(cal_dates) && nrow(cal_dates) > 0 && "date" %in% names(cal_dates)) {
                +         cd <- cal_dates %>%
                  +             mutate(
                    +                 date = as.character(date),
                    +                 exception_type = as.character(exception_type %||% "")
                    +             ) %>%
                  +             filter(exception_type == "1") %>%
                  +             distinct(date) %>%
                  +             arrange(date)
                +         
                  +         if (nrow(cd) > 0) {
                    +             dates <- cd$date
                    +             w <- sapply(dates, weekday_name_lower)
                    +             weekday_idx <- which(w %in% c("monday","tuesday","wednesday","thursday","friday"))
                    +             if (length(weekday_idx) > 0) return(dates[weekday_idx[1]])
                    +             return(dates[1])
                    +         }
                +     }
            +     
              +     NA_character_
            + }
        > 
          > format_hour_labels <- function(hours) {
            +     sapply(hours, function(h) {
              +         dh <- h %% 24
              +         ampm <- ifelse(dh < 12, "AM", "PM")
              +         h12 <- dh %% 12
              +         if (h12 == 0) h12 <- 12
              +         paste0(h12, ":00 ", ampm)
              +     })
            + }
        > 
          > route_palette <- function(keys) {
            +     base <- c(
              +         "#1f77b4","#ff7f0e","#2ca02c","#d62728","#9467bd",
              +         "#8c564b","#e377c2","#7f7f7f","#bcbd22","#17becf",
              +         "#aec7e8","#ffbb78","#98df8a","#ff9896","#c5b0d5",
              +         "#c49c94","#f7b6d2","#c7c7c7","#dbdb8d","#9edae5"
              +     )
            +     keys <- as.character(keys)
            +     idx <- sapply(keys, function(k) (sum(utf8ToInt(k)) %% length(base)) + 1)
            +     setNames(base[idx], keys)
            + }
        > 
          > calculate_occupancy <- function(event_times, tmin_sec, tmax_sec, buffer_sec, grid) {
            +     if (length(event_times) == 0) {
              +         return(tibble(time_sec = grid, time_hr = grid / 3600, occ = 0L))
              +     }
            +     diff <- rep(0L, length(grid) + 1L)
            +     buf <- as.integer(buffer_sec)
            +     
              +     for (t in event_times) {
                +         a <- max(tmin_sec, t - buf)
                +         b <- min(tmax_sec, t + buf)
                +         i1 <- findInterval(a, grid) + 1L
                +         i2 <- findInterval(b, grid) + 2L
                +         diff[i1] <- diff[i1] + 1L
                +         diff[i2] <- diff[i2] - 1L
                +     }
            +     
              +     occ <- cumsum(diff[1:length(grid)])
              +     tibble(time_sec = grid, time_hr = grid / 3600, occ = occ)
              + }
        > 
          > create_plot_layout <- function(include_occupancy) {
            +     nrows <- if (include_occupancy) 2 else 1
            +     heights <- if (include_occupancy) {
              +         grid::unit(c(PLOT_HEIGHT_RATIO_TICKS, PLOT_HEIGHT_RATIO_OCC), "npc")
              +     } else {
                +         grid::unit(1, "npc")
                +     }
            +     grid::grid.layout(nrow = nrows, ncol = 1, heights = heights)
            + }
        > 
          > # -----------------------------
        > # GTFS -> cache (events + stop choices + diag)
          > # -----------------------------
        > process_gtfs_zip_to_cache <- function(zip_path, display_name, time_mode = "arrival_fallback") {
          +     prefix <- infer_prefix(zip_path)
          +     p <- function(f) if (prefix == "") f else paste0(prefix, "/", f)
          +     
            +     diag <- list(
              +         feed = display_name, prefix = prefix,
              +         picked_date = "", weekday = "",
              +         routes_found = character(), stops_found = 0L, events_n = 0L,
              +         warnings = character(), errors = character()
              +     )
            +     
              +     stops <- read_csv_from_zip(zip_path, p("stops.txt"))
              +     routes <- read_csv_from_zip(zip_path, p("routes.txt"))
              +     trips <- read_csv_from_zip(zip_path, p("trips.txt"))
              +     stop_times <- read_csv_from_zip(zip_path, p("stop_times.txt"))
              +     cal <- read_csv_from_zip(zip_path, p("calendar.txt"))
              +     cal_dates <- read_csv_from_zip(zip_path, p("calendar_dates.txt"))
              +     
                +     # Required for plotting
                +     if (is.null(stops)) { diag$errors <- c(diag$errors, attr(stops, "error") %||% "Failed reading stops.txt"); return(list(events=tibble(), stop_choices=setNames(character(0),character(0)), diag=diag)) }
              +     if (is.null(routes)) { diag$errors <- c(diag$errors, attr(routes, "error") %||% "Failed reading routes.txt"); return(list(events=tibble(), stop_choices=setNames(character(0),character(0)), diag=diag)) }
              +     if (is.null(trips)) { diag$errors <- c(diag$errors, attr(trips, "error") %||% "Failed reading trips.txt"); return(list(events=tibble(), stop_choices=setNames(character(0),character(0)), diag=diag)) }
              +     if (is.null(stop_times)) { diag$errors <- c(diag$errors, attr(stop_times, "error") %||% "Failed reading stop_times.txt"); return(list(events=tibble(), stop_choices=setNames(character(0),character(0)), diag=diag)) }
              +     
                +     # Calendar is optional (we fallback if broken)
                +     if (is.null(cal)) {
                  +         diag$warnings <- c(diag$warnings, "calendar.txt missing/unreadable (will use ALL trips as fallback).")
                  +         cal <- tibble()
                  +     }
              +     if (is.null(cal_dates)) {
                +         diag$warnings <- c(diag$warnings, "calendar_dates.txt missing/unreadable.")
                +         cal_dates <- tibble()
                +     }
              +     
                +     # Stop choices
                +     if (!("stop_id" %in% names(stops)) || !("stop_name" %in% names(stops))) {
                  +         diag$errors <- c(diag$errors, "stops.txt missing stop_id or stop_name")
                  +         return(list(events=tibble(), stop_choices=setNames(character(0),character(0)), diag=diag))
                  +     }
              +     stop_labels <- paste0(stops$stop_name, " (", stops$stop_id, ")")
              +     stop_vals <- stops$stop_id
              +     dup <- duplicated(stop_labels)
              +     if (any(dup)) stop_labels[dup] <- paste0(stop_labels[dup], " [dup]")
              +     stop_choices <- setNames(stop_vals, stop_labels)
              +     
                +     # route_short_name required for row labels
                +     if (!("route_short_name" %in% names(routes))) {
                  +         diag$errors <- c(diag$errors, "routes.txt missing route_short_name")
                  +         return(list(events=tibble(), stop_choices=stop_choices, diag=diag))
                  +     }
              +     
                +     # Pick a weekday date if possible
                +     picked <- pick_valid_weekday_date(cal, cal_dates, prefer = "monday")
                +     
                  +     # Build trips_active (with robust fallback)
                  +     if (is.na(picked)) {
                    +         diag$warnings <- c(diag$warnings, "No usable calendar/calendar_dates. Using ALL trips/stop_times (no weekday filtering).")
                    +         diag$picked_date <- ""
                    +         diag$weekday <- ""
                    +         
                      +         trips_active <- trips %>%
                        +             left_join(routes %>% select(route_id, route_short_name), by = "route_id") %>%
                        +             select(trip_id, route_short_name) %>%
                        +             filter(!is.na(route_short_name), route_short_name != "")
                      +         
                        +     } else {
                          +         diag$picked_date <- picked
                          +         act <- active_service_ids_for_date(cal, cal_dates, picked)
                          +         diag$weekday <- act$weekday
                          +         active_ids <- act$service_ids
                          +         
                            +         if (length(active_ids) == 0) {
                              +             diag$warnings <- c(diag$warnings, paste0("No active service_ids on picked date ", picked, ". Using ALL trips as fallback."))
                              +             trips_active <- trips %>%
                                +                 left_join(routes %>% select(route_id, route_short_name), by = "route_id") %>%
                                +                 select(trip_id, route_short_name) %>%
                                +                 filter(!is.na(route_short_name), route_short_name != "")
                              +         } else {
                                +             if (!("service_id" %in% names(trips))) {
                                  +                 diag$warnings <- c(diag$warnings, "trips.txt missing service_id. Using ALL trips as fallback.")
                                  +                 trips_active <- trips %>%
                                    +                     left_join(routes %>% select(route_id, route_short_name), by = "route_id") %>%
                                    +                     select(trip_id, route_short_name) %>%
                                    +                     filter(!is.na(route_short_name), route_short_name != "")
                                  +             } else {
                                    +                 trips_active <- trips %>%
                                      +                     filter(service_id %in% active_ids) %>%
                                      +                     left_join(routes %>% select(route_id, route_short_name), by = "route_id") %>%
                                      +                     select(trip_id, route_short_name) %>%
                                      +                     filter(!is.na(route_short_name), route_short_name != "")
                                    +             }
                                +         }
                          +     }
                +     
                  +     if (nrow(trips_active) == 0) {
                    +         diag$errors <- c(diag$errors, "No trips with route_short_name after filtering (or fallback).")
                    +         return(list(events=tibble(), stop_choices=stop_choices, diag=diag))
                    +     }
                +     
                  +     st_joined <- stop_times %>%
                    +         inner_join(trips_active, by = "trip_id") %>%
                    +         filter(!is.na(stop_id), stop_id != "")
                  +     
                    +     if (nrow(st_joined) == 0) {
                      +         diag$errors <- c(diag$errors, "No stop_times after joining trips/routes.")
                      +         return(list(events=tibble(), stop_choices=stop_choices, diag=diag))
                      +     }
                  +     
                    +     # Parse times based on time_mode
                    +     if (time_mode == "arrival_fallback") {
                      +         a <- parse_gtfs_time_to_sec(st_joined$arrival_time)
                      +         d <- parse_gtfs_time_to_sec(st_joined$departure_time)
                      +         st_joined$time_sec <- ifelse(is.na(a), d, a)
                      +     } else if (time_mode == "arrival_only") {
                        +         st_joined$time_sec <- parse_gtfs_time_to_sec(st_joined$arrival_time)
                        +     } else {
                          +         st_joined$time_sec <- parse_gtfs_time_to_sec(st_joined$departure_time)
                          +     }
                  +     
                    +     events <- st_joined %>%
                      +         filter(!is.na(time_sec)) %>%
                      +         transmute(
                        +             feed = display_name,
                        +             route = route_short_name,
                        +             stop_id = stop_id,
                        +             time_sec = as.integer(time_sec)
                        +         )
                    +     
                      +     diag$events_n <- nrow(events)
                      +     diag$routes_found <- sort(unique(events$route))
                      +     diag$stops_found <- length(unique(events$stop_id))
                      +     
                        +     list(events = events, stop_choices = stop_choices, diag = diag)
                      + }
        > 
          > # -----------------------------
        > # UI
          > # -----------------------------
        > ui <- fluidPage(
          +     titlePanel("GTFS Stop Activity + Bus Bay Occupancy (GTFS-only)"),
          +     sidebarLayout(
            +         sidebarPanel(
              +             fileInput("gtfs_zips", "Upload one or more GTFS .zip files",
                                      +                       multiple = TRUE, accept = c(".zip")),
              +             tags$hr(),
              +             numericInput("num_stops", "Number of Stops to Include", value = 1, min = 1, max = 10, step = 1),
              +             textInput("plot_title", "Plot Title", value = ""),
              +             sliderInput("time_range", "Time window (hours)", min = 0, max = 30, value = c(0, 24), step = 0.5),
              +             selectInput(
                +                 "time_mode", "Time field",
                +                 choices = c("Arrival (fallback to departure)" = "arrival_fallback",
                                              +                             "Arrival only" = "arrival_only",
                                              +                             "Departure only" = "departure_only"),
                +                 selected = "arrival_fallback"
                +             ),
              +             tags$hr(),
              +             h4("Stop Selection"),
              +             uiOutput("stop_dropdowns"),
              +             tags$hr(),
              +             h4("Feed Configuration"),
              +             helpText("Toggle whether each feed counts toward BUS occupancy (exclude light rail, etc.)."),
              +             uiOutput("feed_config"),
              +             tags$hr(),
              +             h4("Bay Occupancy (Bus Only)"),
              +             checkboxInput("include_occupancy", "Include bottom bus occupancy panel", value = TRUE),
              +             numericInput("buffer_sec", "Occupancy buffer seconds (bus only)", value = 150, min = 0, max = 1800, step = 10),
              +             tags$hr(),
              +             actionButton("run", "Generate Graphic", class = "btn-primary"),
              +             downloadButton("download_png", "Download PNG")
              +         ),
            +         mainPanel(
              +             tabsetPanel(
                +                 tabPanel("Chart", plotOutput("chart", height = "900px")),
                +                 tabPanel("Diagnostics", verbatimTextOutput("diagnostics"))
                +             )
              +         )
            +     )
          + )
        > 
          > # -----------------------------
        > # Server
          > # -----------------------------
        > server <- function(input, output, session) {
          +     
            +     cache <- reactiveVal(list())   # feed_key -> list(events, stop_choices, diag)
            +     last_plot <- reactiveVal(NULL)
            +     diags <- reactiveVal(list())
            +     
              +     observeEvent(input$gtfs_zips, {
                +         req(input$gtfs_zips)
                +         z <- input$gtfs_zips
                +         cur <- list()
                +         
                  +         withProgress(message = "Reading GTFS feeds...", value = 0, {
                    +             for (i in seq_len(nrow(z))) {
                      +                 incProgress(1 / nrow(z), detail = z$name[i])
                      +                 feed_key <- tools::file_path_sans_ext(z$name[i])
                      +                 res <- process_gtfs_zip_to_cache(z$datapath[i], feed_key, time_mode = input$time_mode)
                      +                 cur[[feed_key]] <- res
                      +             }
                    +         })
                +         
                  +         cache(cur)
                +     }, ignoreInit = TRUE)
            +     
              +     output$feed_config <- renderUI({
                +         cch <- cache()
                +         if (length(cch) == 0) return(helpText("Upload GTFS zips first"))
                +         feed_keys <- names(cch)
                +         
                  +         tagList(
                    +             lapply(seq_along(feed_keys), function(i) {
                      +                 fk <- feed_keys[i]
                      +                 fluidRow(
                        +                     column(7, textInput(paste0("feedname_", i), label = paste0("Display name for ", fk), value = fk)),
                        +                     column(5, checkboxInput(paste0("count_in_occ_", i), "Count in BUS occupancy", value = TRUE))
                        +                 )
                      +             })
                    +         )
                +     })
              +     
                +     output$stop_dropdowns <- renderUI({
                  +         cch <- cache()
                  +         if (length(cch) == 0) return(helpText("Upload GTFS zips first"))
                  +         feed_choices <- names(cch)
                  +         n <- input$num_stops
                  +         
                    +         tagList(
                      +             lapply(seq_len(n), function(i) {
                        +                 fluidRow(
                          +                     column(3, selectInput(paste0("stop_feed_", i), paste0("Feed (Stop ", i, ")"),
                                                                      +                                           choices = feed_choices, selected = feed_choices[1], selectize = FALSE)),
                          +                     column(6, selectInput(paste0("stop_id_", i), paste0("Stop ", i),
                                                                      +                                           choices = character(0), selected = NULL, selectize = TRUE)),
                          +                     column(3, textInput(paste0("stop_label_", i), "Name (optional)", value = ""))
                          +                 )
                        +             })
                      +         )
                  +     })
                +     
                  +     observe({
                    +         cch <- cache()
                    +         if (length(cch) == 0) return()
                    +         n <- input$num_stops
                    +         
                      +         for (i in seq_len(n)) {
                        +             feed_sel <- input[[paste0("stop_feed_", i)]]
                        +             if (is.null(feed_sel) || feed_sel == "" || !(feed_sel %in% names(cch))) next
                        +             updateSelectInput(session, paste0("stop_id_", i), choices = cch[[feed_sel]]$stop_choices)
                        +         }
                    +     })
                +     
                  +     build_plot <- eventReactive(input$run, {
                    +         
                      +         cch <- cache()
                      +         if (length(cch) == 0) {
                        +             p <- ggplot() + annotate("text", x = 0, y = 0, label = "No feeds loaded.", size = 6) + theme_void()
                        +             last_plot(p)
                        +             return(p)
                        +         }
                      +         
                        +         stop_rows <- tibble(i = seq_len(input$num_stops)) %>%
                          +             mutate(
                            +                 feed_key = sapply(i, function(k) input[[paste0("stop_feed_", k)]] %||% ""),
                            +                 stop_id  = sapply(i, function(k) input[[paste0("stop_id_", k)]] %||% "")
                            +             ) %>%
                          +             filter(feed_key != "", stop_id != "")
                        +         
                          +         if (nrow(stop_rows) == 0) {
                            +             p <- ggplot() + annotate("text", x = 0, y = 0, label = "No stops selected.", size = 6) + theme_void()
                            +             last_plot(p)
                            +             return(p)
                            +         }
                        +         
                          +         # Time window
                          +         tmin_hr <- input$time_range[1]
                          +         tmax_hr <- input$time_range[2]
                          +         tmin_sec <- as.integer(tmin_hr * 3600)
                          +         tmax_sec <- as.integer(tmax_hr * 3600)
                          +         
                            +         all_events <- tibble()
                            +         dd <- list()
                            +         
                              +         feed_keys <- names(cch)
                              +         
                                +         for (j in seq_along(feed_keys)) {
                                  +             fk <- feed_keys[j]
                                  +             display_name <- input[[paste0("feedname_", j)]] %||% fk
                                  +             count_in_occ <- isTRUE(input[[paste0("count_in_occ_", j)]])
                                  +             
                                    +             selected_stops <- stop_rows %>% filter(feed_key == fk) %>% pull(stop_id) %>% unique()
                                    +             diag_local <- cch[[fk]]$diag
                                    +             diag_local$feed <- display_name
                                    +             
                                      +             if (length(selected_stops) == 0) {
                                        +                 diag_local$warnings <- c(diag_local$warnings, "Skipped: no selected stops for this feed.")
                                        +                 dd[[display_name]] <- diag_local
                                        +                 next
                                        +             }
                                    +             
                                      +             ev <- cch[[fk]]$events %>%
                                        +                 filter(stop_id %in% selected_stops) %>%
                                        +                 mutate(feed = display_name, count_in_occ = count_in_occ)
                                      +             
                                        +             dd[[display_name]] <- diag_local
                                        +             all_events <- bind_rows(all_events, ev)
                                        +         }
                              +         
                                +         diags(dd)
                              +         
                                +         if (nrow(all_events) == 0) {
                                  +             p <- ggplot() + annotate("text", x = 0, y = 0, label = "No events found. See Diagnostics.", size = 6) + theme_void()
                                  +             last_plot(p)
                                  +             return(p)
                                  +         }
                              +         
                                +         all_events <- all_events %>%
                                  +             filter(time_sec >= tmin_sec, time_sec <= tmax_sec) %>%
                                  +             mutate(time_hr = time_sec / 3600)
                                +         
                                  +         if (nrow(all_events) == 0) {
                                    +             p <- ggplot() + annotate("text", x = 0, y = 0, label = "No events in selected time window.", size = 6) + theme_void()
                                    +             last_plot(p)
                                    +             return(p)
                                    +         }
                                +         
                                  +         route_keys <- all_events %>%
                                    +             distinct(feed, route) %>%
                                    +             arrange(feed, route) %>%
                                    +             mutate(key = paste0(feed, "||", route))
                                  +         
                                    +         pal <- route_palette(route_keys$key)
                                    +         
                                      +         rows <- route_keys %>%
                                        +             mutate(
                                          +                 row_label = paste0(feed, " ", route),
                                          +                 row_id = row_number()
                                          +             )
                                      +         
                                        +         plot_df <- all_events %>%
                                          +             mutate(key = paste0(feed, "||", route)) %>%
                                          +             inner_join(rows %>% select(feed, route, key, row_id, row_label),
                                                                   +                        by = c("feed","route","key")) %>%
                                          +             mutate(line_color = unname(pal[key]))
                                        +         
                                          +         # Bottom occupancy panel (only feeds toggled ON)
                                          +         occ_df <- tibble(time_hr = numeric(0), occ = numeric(0))
                                          +         if (isTRUE(input$include_occupancy)) {
                                            +             bus_events <- plot_df %>% filter(isTRUE(count_in_occ))
                                            +             grid <- seq(tmin_sec, tmax_sec, by = 60)
                                            +             occ_df <- calculate_occupancy(bus_events$time_sec, tmin_sec, tmax_sec, input$buffer_sec, grid)
                                            +         }
                                          +         
                                            +         hour_breaks <- seq(ceiling(tmin_hr), floor(tmax_hr), by = 1)
                                            +         hour_labels <- format_hour_labels(hour_breaks)
                                            +         
                                              +         p_ticks <- ggplot(plot_df) +
                                                +             geom_segment(
                                                  +                 aes(x = time_hr, xend = time_hr,
                                                                        +                     y = row_id - TICK_HEIGHT, yend = row_id + TICK_HEIGHT,
                                                                        +                     color = line_color),
                                                  +                 linewidth = TICK_LINEWIDTH
                                                  +             ) +
                                                +             scale_color_identity() +
                                                +             scale_y_reverse(
                                                  +                 breaks = rows$row_id,
                                                  +                 labels = rows$row_label,
                                                  +                 expand = expansion(mult = c(0.02, 0.02))
                                                  +             ) +
                                                +             scale_x_continuous(
                                                  +                 limits = c(tmin_hr, tmax_hr),
                                                  +                 breaks = hour_breaks,
                                                  +                 labels = hour_labels
                                                  +             ) +
                                                +             labs(x = NULL, y = NULL) +
                                                +             theme_minimal(base_size = 12) +
                                                +             theme(
                                                  +                 panel.grid.major.y = element_blank(),
                                                  +                 panel.grid.minor = element_blank(),
                                                  +                 axis.text.y = element_text(size = 11, face = "bold"),
                                                  +                 axis.text.x = element_blank()
                                                  +             )
                                              +         
                                                +         p_occ <- ggplot(occ_df) +
                                                  +             geom_area(aes(x = time_hr, y = occ), alpha = 0.25) +
                                                  +             geom_step(aes(x = time_hr, y = occ), linewidth = 0.7) +
                                                  +             scale_x_continuous(
                                                    +                 limits = c(tmin_hr, tmax_hr),
                                                    +                 breaks = hour_breaks,
                                                    +                 labels = hour_labels
                                                    +             ) +
                                                  +             labs(x = "Time of Day", y = "Buses\nin Bay") +
                                                  +             theme_minimal(base_size = 12) +
                                                  +             theme(panel.grid.minor = element_blank())
                                                +         
                                                  +         title_txt <- input$plot_title %||% ""
                                                  +         if (title_txt == "") title_txt <- "GTFS Stop Activity (Auto Routes) + Bus Bay Occupancy"
                                                  +         p_ticks <- p_ticks + ggtitle(title_txt)
                                                  +         
                                                    +         obj <- list(ticks = p_ticks, occ = p_occ)
                                                    +         last_plot(obj)
                                                    +         obj
                                                    +     })
                  +     
                    +     output$chart <- renderPlot({
                      +         obj <- build_plot()
                      +         
                        +         if (inherits(obj, "ggplot")) {
                          +             print(obj)
                          +             return(invisible())
                          +         }
                      +         
                        +         include_occ <- isTRUE(input$include_occupancy)
                        +         
                          +         grid::grid.newpage()
                        +         lay <- create_plot_layout(include_occ)
                        +         vp <- grid::viewport(layout = lay)
                        +         grid::pushViewport(vp)
                        +         
                          +         print(obj$ticks, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
                        +         if (include_occ) {
                          +             print(obj$occ, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
                          +         }
                        +         
                          +         grid::popViewport()
                        +     }, res = 120)
                    +     
                      +     output$diagnostics <- renderText({
                        +         dd <- diags()
                        +         if (length(dd) == 0) return("Run the chart to see diagnostics.")
                        +         out <- c()
                        +         for (nm in names(dd)) {
                          +             d <- dd[[nm]]
                          +             out <- c(out,
                                                 +                      paste0("=== ", nm, " ==="),
                                                 +                      paste0("Prefix: ", d$prefix %||% ""),
                                                 +                      paste0("Picked weekday date: ", d$picked_date %||% "", ifelse((d$picked_date %||% "") != "", paste0(" (", d$weekday %||% "", ")"), "")),
                                                 +                      paste0("Routes found: ", paste(d$routes_found %||% character(), collapse = ", ")),
                                                 +                      paste0("Stops found: ", d$stops_found %||% 0),
                                                 +                      paste0("Events extracted: ", d$events_n %||% 0),
                                                 +                      if (length(d$warnings %||% character()) > 0) paste0("Warnings:\n- ", paste(d$warnings, collapse = "\n- ")) else "Warnings: (none)",
                                                 +                      if (length(d$errors %||% character()) > 0) paste0("Errors:\n- ", paste(d$errors, collapse = "\n- ")) else "Errors: (none)",
                                                 +                      "")
                          +         }
                        +         paste(out, collapse = "\n")
                        +     })
                      +     
                        +     output$download_png <- downloadHandler(
                          +         filename = function() paste0(
                            +             "gtfs_stop_activity_",
                            +             base::format(Sys.time(), format = "%Y%m%d_%H%M%S"),
                            +             ".png"
                            +         ),
                          +         content = function(file) {
                            +             obj <- last_plot()
                            +             if (is.null(obj)) stop("No plot yet. Click Generate Graphic first.")
                            +             
                              +             include_occ <- isTRUE(input$include_occupancy)
                              +             
                                +             png(file, width = 1800, height = 1200, res = 150)
                              +             grid::grid.newpage()
                              +             lay <- create_plot_layout(include_occ)
                              +             vp <- grid::viewport(layout = lay)
                              +             grid::pushViewport(vp)
                              +             
                                +             print(obj$ticks, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
                              +             if (include_occ) {
                                +                 print(obj$occ, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
                                +             }
                              +             
                                +             grid::popViewport()
                              +             dev.off()
                              +         }
                          +     )
                        + }
        > 
          > shinyApp(ui, server)
