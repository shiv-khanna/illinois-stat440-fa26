library(shiny)
library(bslib)
library(dplyr)
library(readr)
library(DT)
library(ggplot2)
library(maps)      # map outlines used by ggplot2::map_data()

#data
DATA_URL <- "https://raw.githubusercontent.com/shiv-khanna/illinois-stat440-fa26/main/data/processed/"

read_data <- function(file) {
  read_csv(paste0(DATA_URL, file), show_col_types = FALSE)
}

matches  <- read_data("matches_enriched.csv")
stadiums <- read_data("stadiums.csv")

bin_labels <- c("<250", "250-750", "750-1,500", "1,500-2,500", "2,500+")
tz_labels  <- c("2+ zones west", "1 zone west", "Same zone", "1 zone east", "2+ zones east")

matches <- matches |>
  mutate(
    date     = as.Date(date),
    away_gd  = -gd,
    dist_bin = cut(dist_miles, breaks = c(-Inf, 250, 750, 1500, 2500, Inf),
                   labels = bin_labels, right = FALSE),
    tz_cat   = factor(case_when(tz_east <= -2 ~ tz_labels[1], tz_east == -1 ~ tz_labels[2],
                                tz_east == 0  ~ tz_labels[3], tz_east == 1  ~ tz_labels[4],
                                TRUE ~ tz_labels[5]), levels = tz_labels)
  )

all_teams    <- sort(unique(c(matches$home, matches$away)))
season_range <- range(matches$season)
dist_max     <- ceiling(max(matches$dist_miles) / 100) * 100

#map outlines (U.S. states + Canada) for the ggplot map
us_map  <- map_data("state")
can_map <- map_data("world", region = "Canada")

blue <- "#1b6ca8"; orange <- "#e07b39"; grey <- "#b0b7bf"
theme_set(theme_minimal(base_size = 14) +
            theme(panel.grid.minor = element_blank(), legend.position = "top"))

#data prepared once for the regression on the Results tab
model_df <- matches |>
  mutate(home_ts = paste(home, season), away_ts = paste(away, season),
         tz_east_hrs = pmax(tz_east, 0), tz_west_hrs = pmax(-tz_east, 0),
         d_linear = dist_miles / 1000, d_log2 = log2(dist_miles + 1),
         d_long = as.numeric(dist_miles > 1500))

fit_model <- function(spec, fe) {
  df <- model_df
  df$dist_term <- df[[c(linear = "d_linear", log2 = "d_log2", long = "d_long")[[spec]]]]
  rhs <- "dist_term + tz_east_hrs + tz_west_hrs + rest_diff"
  if (fe) rhs <- paste(rhs, "+ factor(home_ts) + factor(away_ts)")
  m  <- lm(as.formula(paste("gd ~", rhs)), data = df)
  cf <- summary(m)$coefficients
  keep <- c("dist_term", "tz_east_hrs", "tz_west_hrs", "rest_diff")
  tq <- qt(0.975, m$df.residual)
  list(
    coefs = tibble(term = keep, estimate = cf[keep, 1], se = cf[keep, 2], p = cf[keep, 4]) |>
      mutate(lo = estimate - tq * se, hi = estimate + tq * se),
    n = nobs(m), r2 = summary(m)$r.squared
  )
}
term_labels <- function(spec) {
  c(dist_term   = switch(spec, linear = "Distance (per 1,000 miles)",
                         log2 = "Distance (per doubling)", long = "Long trip (over 1,500 miles)"),
    tz_east_hrs = "Visitor travels east (per time zone)",
    tz_west_hrs = "Visitor travels west (per time zone)",
    rest_diff   = "Rest advantage: home minus away (per day)")
}

fmt <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ",")
pct <- function(x) paste0(fmt(100 * x, 1), "%")
no_data <- "No matches fit these filters. Loosen one of the filters on the left."

# ui
ui <- page_navbar(
  title = "MLS Travel & Home Advantage",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  fillable = FALSE,

  #overview
  nav_panel(
    "Overview",
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("The question"),
        p("MLS spans four time zones across the U.S. and Canada; the longest trip in this data is",
          strong(paste0(fmt(max(matches$dist_miles), 0), " miles")),
          "each way. Does that travel hurt the visiting team?"),
        p("This dashboard combines every regular-season MLS match from",
          strong(paste(season_range, collapse = " to ")), "(2020 excluded) with stadium locations to",
          "measure each visitor's trip distance, time-zone shift and rest, then relates those to results."),
        tags$ul(
          tags$li(strong("Data Explorer:"), " filter matches and see plots, a map and tables update."),
          tags$li(strong("Results / Findings:"), " a regression that controls for team strength."),
          tags$li(strong("About the Project:"), " sources, methods and limitations.")
        )
      ),
      card(card_header("Results by season"), plotOutput("p_season", height = "320px"))
    ),
    layout_column_wrap(
      width = "170px",
      value_box("Matches", textOutput("ov_matches"), theme = "primary"),
      value_box("Clubs", textOutput("ov_clubs"), theme = "primary"),
      value_box("Avg trip (miles)", textOutput("ov_miles"), theme = "primary"),
      value_box("Home win rate", textOutput("ov_homewin"), theme = "primary"),
      value_box("Avg home goal diff", textOutput("ov_gd"), theme = "primary")
    )
  ),

  # data explorer
  nav_panel(
    "Data Explorer",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        h5("Filters"),
        sliderInput("seasons", "Seasons", min = season_range[1], max = season_range[2],
                    value = season_range, step = 1, sep = ""),
        selectizeInput("teams", "Visiting team(s)", choices = all_teams, multiple = TRUE,
                       options = list(placeholder = "All teams (or click a club on the map)")),
        sliderInput("dist", "Trip distance (miles)", min = 0, max = dist_max,
                    value = c(0, dist_max), step = 50, sep = ","),
        radioButtons("tzdir", "Visitor's time-zone shift",
                     choices = c("All" = "all", "Same zone" = "same",
                                 "Traveled east" = "east", "Traveled west" = "west")),
        textInput("search", "Search host club", placeholder = "e.g. Seattle"),
        actionButton("reset", "Reset filters", class = "btn-secondary btn-sm")
      ),
      layout_column_wrap(
        width = "170px",
        value_box("Matches in view", textOutput("vb_n"), theme = "secondary"),
        value_box("Visitor points / game", textOutput("vb_ppg"), theme = "secondary"),
        value_box("Home win rate", textOutput("vb_hw"), theme = "secondary"),
        value_box("Avg trip (miles)", textOutput("vb_miles"), theme = "secondary")
      ),
      navset_card_tab(
        nav_panel("Travel plots",
          layout_column_wrap(
            width = 1/2,
            card(card_header("Visitor points per game by trip distance"),
                 plotOutput("p_dist", height = "330px"), textOutput("txt_dist")),
            card(card_header("Home goal difference by visitor's time-zone shift"),
                 plotOutput("p_tz", height = "330px"), textOutput("txt_tz"))
          )),
        nav_panel("Map",
          p(class = "text-muted small",
            "Dot size = visitor's average trip length; color = visitor points per game (red low, green high).",
            "Hover over a club for details. Click a club to select it and see all of its away trips as lines."),
          plotOutput("map", height = "540px", click = "map_click",
                     hover = hoverOpts("map_hover", delay = 100, delayType = "debounce")),
          uiOutput("map_info")),
        nav_panel("Matches", DTOutput("tbl_matches")),
        nav_panel("Teams",   DTOutput("tbl_teams"))
      )
    )
  ),

  # results/findings
  nav_panel(
    "Results / Findings",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        h5("Model choices"),
        radioButtons("spec", "How to measure distance",
                     choices = c("Linear: per 1,000 miles" = "linear",
                                 "Log: per doubling of distance" = "log2",
                                 "Long trip: over 1,500 miles" = "long")),
        checkboxInput("fe", "Control for team strength (team-season fixed effects)", TRUE),
        p(class = "text-muted small",
          "Outcome: home goal difference. A positive coefficient means a BIGGER home advantage,",
          "i.e. the visitor does worse. Switching the controls off shows how team quality can",
          "confound a naive comparison.")
      ),
      card(card_header("What this model says"), uiOutput("res_summary")),
      layout_column_wrap(
        width = 1/2,
        card(card_header("Effect on home goal difference, with 95% confidence intervals"),
             plotOutput("p_coef", height = "420px")),
        card(card_header("Regression table"), DTOutput("tbl_coef"))
      ),
      card(card_header("How to read this"),
           p("Each coefficient is the change in home goal difference associated with a one-unit",
             "change in that variable, holding the others fixed. With team-season fixed effects, the",
             "comparison is within the same teams in the same season, so it asks whether a club",
             "does worse than ITS OWN norm when it travels further."),
           p("This is an association from observational data. Scheduling is not random, so the",
             "estimates should not be read as proof of cause and effect."))
    )
  ),

  # about
  nav_panel(
    "About the Project",
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Project"),
        p("Final Portfolio, Product 1 (Interactive Shiny Dashboard)."),
        p(strong("Author: "), "Shiv Khanna", br(),
          strong("Course: "), "STAT 440: Statistical Data Management", br(),
          strong("Term: "), "Fall 2026"),
        h6("Method in brief"),
        tags$ol(
          tags$li("Extract MLS match results and stadium coordinates (sources at right)."),
          tags$li("Transform: harmonise club names, add time zones, compute great-circle trip",
                  "distance, time-zone shift and days of rest, and remove playoff matches."),
          tags$li("Load: write analysis tables read by this app and the slide deck."),
          tags$li("Model: regress home goal difference on travel and rest with team-season fixed effects.")
        ),
        h6("Limitations"),
        tags$ul(
          tags$li("Distance is straight-line (great-circle), not the real route; charters and multi-city road trips are ignored."),
          tags$li("Rest days use league matches only (no U.S. Open Cup, Leagues Cup or CONCACAF games)."),
          tags$li("2020 is excluded (COVID); 2021 had early-season attendance limits."),
          tags$li("Current stadium coordinates are used for every season."),
          tags$li("Observational data: results are associations, not causal effects.")
        )
      ),
      card(
        card_header("Data sources"),
        tags$ul(
          tags$li(a("football-data.co.uk (MLS results)", href = "https://www.football-data.co.uk/usa.php",
                    target = "_blank")),
          tags$li(a("gavinr/usa-soccer (MLS stadium coordinates, from Wikipedia)",
                    href = "https://github.com/gavinr/usa-soccer", target = "_blank"))
        ),
        h6("Code and data"),
        p(a("github.com/shiv-khanna/illinois-stat440-fa26", href = "https://github.com/shiv-khanna/illinois-stat440-fa26", target = "_blank")),
        h6("Built with"),
        p("R, Shiny, bslib, ggplot2, DT, dplyr.")
      )
    )
  )
)

# server
server <- function(input, output, session) {

  ## overview
  output$ov_matches <- renderText(fmt(nrow(matches), 0))
  output$ov_clubs   <- renderText(fmt(length(all_teams), 0))
  output$ov_miles   <- renderText(fmt(mean(matches$dist_miles), 0))
  output$ov_homewin <- renderText(pct(mean(matches$gd > 0)))
  output$ov_gd      <- renderText(fmt(mean(matches$gd), 2))

  output$p_season <- renderPlot({
    matches |> group_by(season) |>
      summarise(`Home win` = mean(gd > 0), Draw = mean(gd == 0), `Away win` = mean(gd < 0), .groups = "drop") |>
      tidyr::pivot_longer(-season, names_to = "Result", values_to = "share") |>
      mutate(Result = factor(Result, levels = c("Away win", "Draw", "Home win")), season = factor(season)) |>
      ggplot(aes(season, share, fill = Result)) +
      geom_col() +
      scale_fill_manual(values = c("Home win" = blue, "Draw" = grey, "Away win" = orange),
                        breaks = c("Home win", "Draw", "Away win")) +
      scale_y_continuous(labels = scales::percent) +
      labs(x = NULL, y = "Share of matches", fill = NULL)
  }, res = 96)

  ## data explorer
  fm <- reactive({
    d <- matches |>
      filter(season >= input$seasons[1], season <= input$seasons[2],
             dist_miles >= input$dist[1], dist_miles <= input$dist[2])
    if (length(input$teams)) d <- d |> filter(away %in% input$teams)
    d <- switch(input$tzdir,
                same = filter(d, tz_east == 0), east = filter(d, tz_east > 0),
                west = filter(d, tz_east < 0), d)
    s <- tolower(trimws(input$search))
    if (nzchar(s)) d <- d |> filter(grepl(s, tolower(home), fixed = TRUE))
    d
  })

  observeEvent(input$reset, {
    updateSliderInput(session, "seasons", value = season_range)
    updateSelectizeInput(session, "teams", selected = character(0))
    updateSliderInput(session, "dist", value = c(0, dist_max))
    updateRadioButtons(session, "tzdir", selected = "all")
    updateTextInput(session, "search", value = "")
  })

  output$vb_n     <- renderText({ fmt(nrow(fm()), 0) })
  output$vb_ppg   <- renderText({ d <- fm(); if (nrow(d)) fmt(mean(d$away_pts), 2) else "-" })
  output$vb_hw    <- renderText({ d <- fm(); if (nrow(d)) pct(mean(d$gd > 0)) else "-" })
  output$vb_miles <- renderText({ d <- fm(); if (nrow(d)) fmt(mean(d$dist_miles), 0) else "-" })

  ## plot 1: visitor points by distance bin
  d_dist <- reactive({
    fm() |> group_by(dist_bin) |>
      summarise(n = n(), ppg = mean(away_pts), se = sd(away_pts) / sqrt(n()), .groups = "drop") |>
      mutate(se = ifelse(is.na(se), 0, se))
  })
  output$p_dist <- renderPlot({
    validate(need(nrow(fm()) > 0, no_data))
    d <- d_dist() |> mutate(lab = factor(paste0(dist_bin, "\n(n=", n, ")"), levels = paste0(dist_bin, "\n(n=", n, ")")))
    ggplot(d, aes(lab, ppg)) +
      geom_col(fill = blue) +
      geom_errorbar(aes(ymin = ppg - se, ymax = ppg + se), width = 0.25) +
      scale_x_discrete(guide = guide_axis(n.dodge = 2)) +
      labs(x = "Trip distance (miles)", y = "Visitor points per game") +
      expand_limits(y = 0) +
      theme(axis.text.x = element_text(size = 10))
  }, res = 96)
  output$txt_dist <- renderText({
    validate(need(nrow(fm()) > 0, no_data))
    d <- d_dist()
    if (nrow(d) < 2) return(paste0("Only one distance band is in view (", d$dist_bin[1], " miles, n = ", d$n[1],
                                   "). Widen the distance filter to compare bands."))
    a <- d[1, ]; b <- d[nrow(d), ]
    paste0("Visitors average ", fmt(a$ppg, 2), " points per game on trips of ", a$dist_bin, " miles (n = ", a$n,
           ") versus ", fmt(b$ppg, 2), " on trips of ", b$dist_bin, " miles (n = ", b$n, "), a gap of ",
           sprintf("%+.2f", b$ppg - a$ppg), ". This compares raw averages; team quality is not controlled here ",
           "(see Results / Findings). Error bars show one standard error.")
  })

  ## plot 2: home goal difference by time-zone shift
  d_tz <- reactive({
    fm() |> group_by(tz_cat) |>
      summarise(n = n(), se = sd(gd) / sqrt(n()), gd = mean(gd), .groups = "drop") |>
      mutate(se = ifelse(is.na(se), 0, se))
  })
  output$p_tz <- renderPlot({
    validate(need(nrow(fm()) > 0, no_data))
    d <- d_tz() |> mutate(lab_txt = paste0(scales::label_wrap(8)(as.character(tz_cat)), "\n(n=", n, ")"),
                          lab = factor(lab_txt, levels = lab_txt))
    ggplot(d, aes(lab, gd)) +
      geom_hline(yintercept = 0, colour = "grey50") +
      geom_col(fill = orange) +
      geom_errorbar(aes(ymin = gd - se, ymax = gd + se), width = 0.25) +
      labs(x = "Visitor's time-zone shift", y = "Avg home goal difference") +
      theme(axis.text.x = element_text(size = 10))
  }, res = 96)
  output$txt_tz <- renderText({
    validate(need(nrow(fm()) > 0, no_data))
    d <- d_tz()
    if (nrow(d) < 2) return(paste0("Only one time-zone group is in view (", d$tz_cat[1], ", n = ", d$n[1], ")."))
    hi <- d[which.max(d$gd), ]; lo <- d[which.min(d$gd), ]
    paste0("Home teams do best against visitors in the '", hi$tz_cat, "' group (", sprintf("%+.2f", hi$gd),
           " goals, n = ", hi$n, ") and worst against '", lo$tz_cat, "' (", sprintf("%+.2f", lo$gd),
           " goals, n = ", lo$n, "). Groups with small n are noisy; positive = home side wins by more.")
  })

  ## map (ggplot)
  map_theme <- theme_void() + theme(legend.position = "right")
  fill_scale <- scale_fill_gradient2(low = "#d73027", mid = "#ffffbf", high = "#1a9850", midpoint = 1.25,
                                     limits = c(0.5, 2), oob = scales::squish, name = "Visitor\npts/game")

  output$map <- renderPlot({
    d <- fm(); req(nrow(d) > 0)
    p <- ggplot() +
      geom_polygon(data = us_map,  aes(long, lat, group = group), fill = "#f3f3f3", colour = "#c4c4c4", linewidth = 0.2) +
      geom_polygon(data = can_map, aes(long, lat, group = group), fill = "#f3f3f3", colour = "#c4c4c4", linewidth = 0.2)
    sel <- input$teams
    if (length(sel) == 1) {
      origin <- stadiums |> filter(team == sel)
      trips <- d |> group_by(home, h_lat, h_lon) |>
        summarise(n = n(), miles = mean(dist_miles), pts = mean(away_pts), .groups = "drop") |>
        mutate(o_lon = origin$lon, o_lat = origin$lat)
      p <- p +
        geom_point(data = stadiums, aes(lon, lat), colour = "#9a9a9a", size = 1.5) +
        geom_segment(data = trips, aes(x = o_lon, y = o_lat, xend = h_lon, yend = h_lat),
                     colour = "#555555", alpha = 0.55) +
        geom_point(data = trips, aes(h_lon, h_lat, fill = pts), shape = 21, size = 5, colour = "#333333") +
        geom_point(data = origin, aes(lon, lat), shape = 18, size = 7, colour = "black") +
        geom_label(data = origin, aes(lon, lat, label = team), nudge_y = 1.6, size = 4, fontface = "bold")
    } else {
      ts <- d |> group_by(away) |>
        summarise(trips = n(), avg_miles = mean(dist_miles), ppg = mean(away_pts), .groups = "drop") |>
        left_join(stadiums |> select(team, lat, lon), by = c("away" = "team"))
      p <- p +
        geom_point(data = stadiums, aes(lon, lat), colour = "#9a9a9a", size = 1.5) +
        geom_point(data = ts, aes(lon, lat, size = avg_miles, fill = ppg), shape = 21, colour = "#333333", alpha = 0.9) +
        scale_size_area(max_size = 12, name = "Avg trip\n(miles)")
    }
    p + fill_scale + coord_quickmap(xlim = c(-127, -64), ylim = c(24, 52)) + map_theme
  }, res = 96)

  # click a club -> select it as the visiting team (map then shows its trips)
  observeEvent(input$map_click, {
    hit <- nearPoints(stadiums, input$map_click, xvar = "lon", yvar = "lat", threshold = 20, maxpoints = 1)
    if (nrow(hit)) updateSelectizeInput(session, "teams", selected = hit$team)
  })

  output$map_info <- renderUI({
    hit <- if (is.null(input$map_hover)) stadiums[0, ] else
      nearPoints(stadiums, input$map_hover, xvar = "lon", yvar = "lat", threshold = 15, maxpoints = 1)
    if (!nrow(hit))
      return(p(class = "text-muted small mt-2", "Hover over a club for details; click a club to select it."))
    d <- fm() |> filter(away == hit$team)
    extra <- if (nrow(d)) paste0(" | ", nrow(d), " away trips in view, avg ", fmt(mean(d$dist_miles), 0),
                                 " miles, ", fmt(mean(d$away_pts), 2), " pts/game") else ""
    p(class = "mt-2", strong(hit$team), paste0(" (", hit$city, ", ", hit$state, ": ", hit$stadium, ")", extra))
  })

  ## tables
  output$tbl_matches <- renderDT({
    validate(need(nrow(fm()) > 0, no_data))
    fm() |> arrange(desc(date)) |>
      transmute(Season = season, Date = format(date), Home = home, Away = away,
                Score = paste0(hg, "-", ag), Miles = round(dist_miles),
                `TZ shift (+east)` = tz_east, `Rest diff (days)` = rest_diff) |>
      datatable(rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE),
                caption = "Search across any column with the box at top right.")
  })
  output$tbl_teams <- renderDT({
    validate(need(nrow(fm()) > 0, no_data))
    fm() |> group_by(Team = away) |>
      summarise(`Away trips` = n(), `Avg miles` = round(mean(dist_miles)),
                `Total miles` = round(sum(dist_miles)), `Pts / game` = round(mean(away_pts), 2),
                `Goal diff / game` = round(mean(away_gd), 2), .groups = "drop") |>
      arrange(desc(`Avg miles`)) |>
      datatable(rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE),
                caption = "Visiting-team summary for the current filters.")
  })

  ## results/findings
  fit <- reactive(fit_model(input$spec, input$fe)) |> bindCache(input$spec, input$fe)

  coef_tbl <- reactive({
    f <- fit(); lab <- term_labels(input$spec)
    f$coefs |> mutate(label = unname(lab[term]))
  })

  output$res_summary <- renderUI({
    f <- fit(); ct <- coef_tbl(); r <- ct[ct$term == "dist_term", ]
    sig <- if (r$p < 0.05) "statistically significant at the 5% level"
           else "not statistically distinguishable from zero at the 5% level"
    tagList(
      p(HTML(paste0("<b>", r$label, ":</b> ", sprintf("%+.3f", r$estimate), " goals of home goal difference ",
                    "(95% CI ", sprintf("%.3f", r$lo), " to ", sprintf("%.3f", r$hi), "; p = ",
                    sprintf("%.3f", r$p), "). This is ", sig, "."))),
      p(class = "text-muted",
        paste0("Model: ", fmt(f$n, 0), " matches, R-squared ", fmt(f$r2, 3), ". ",
               if (input$fe) "Team-season fixed effects control for how good each side is that year."
               else "No team-strength controls, so differences in team quality are folded into the estimates."))
    )
  })

  output$p_coef <- renderPlot({
    coef_tbl() |>
      mutate(label = gsub(" \\(", "\n(", label), label = factor(label, levels = rev(unique(label)))) |>
      ggplot(aes(estimate, label)) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
      geom_pointrange(aes(xmin = lo, xmax = hi), colour = blue, linewidth = 0.9, size = 0.8) +
      labs(x = "Effect (goals)", y = NULL)
  }, res = 96)

  output$tbl_coef <- renderDT({
    coef_tbl() |>
      transmute(Variable = label, Estimate = round(estimate, 3), `Std. error` = round(se, 3),
                `p-value` = round(p, 3), `95% CI low` = round(lo, 3), `95% CI high` = round(hi, 3)) |>
      datatable(rownames = FALSE, class = "compact stripe", options = list(dom = "t", scrollX = TRUE))
  })
}

shinyApp(ui, server)
