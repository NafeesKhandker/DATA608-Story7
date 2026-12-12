library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggiraph)
library(DT)
library(scales)
library(maps)

data_dir <- "data"

downstate_keys <- c("new york", "kings", "queens", "bronx", "richmond",
                    "nassau", "suffolk", "westchester", "rockland", "putnam")

pal <- c(`Billed price` = "#D55E00", `Hospital's cost` = "#0072B2", Markup = "#CC79A7", Hospital = "#009E73",
         Downstate = "#E69F00", Upstate = "#56B4E9", Unknown = "#999999")
measure_color <- c(charge = "Billed price", cost = "Hospital's cost", markup = "Markup")
measure_name_of <- c(charge = "billed price", cost = "hospital's cost", markup = "markup")

severity_labels <- c(`1` = "Mild", `2` = "Moderate", `3` = "Serious", `4` = "Most serious")
severity_phrase <- c(`1` = "mild cases", `2` = "moderate cases", `3` = "serious cases", `4` = "the most serious cases")

`%||%` <- function(a, b) if (is.null(a)) b else a

title_case <- function(x) tools::toTitleCase(tolower(x))

str_to_sentence <- function(x) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))

norm_county <- function(x) {
  x <- gsub("\\.", "", tolower(trimws(x)))
  recode(x, manhattan = "new york", brooklyn = "kings", `staten island` = "richmond", `saint lawrence` = "st lawrence")
}

stays <- readr::read_csv(file.path(data_dir, "hospital_stays.csv.gz"), show_col_types = FALSE,
                         col_types = readr::cols(facility_id = "c", .default = "d"))

drg_list <- readr::read_csv(file.path(data_dir, "stay_types.csv"), show_col_types = FALSE)

ny_map <- map_data("county", "new york") |>
  rename(county_key = subregion) |>
  mutate(area = if_else(county_key %in% downstate_keys, "Downstate", "Upstate"))

county_names <- ny_map |>
  distinct(county_key) |>
  mutate(county_label = if_else(county_key == "new york", "Manhattan", title_case(county_key)))

hospitals <- readr::read_csv(file.path(data_dir, "hospitals.csv"), show_col_types = FALSE,
                             col_types = readr::cols(facility_id = "c", lat = "d", lon = "d", .default = "c")) |>
  mutate(county_key = norm_county(county)) |>
  left_join(county_names, by = "county_key") |>
  mutate(
    county = coalesce(county_label, county),
    area = case_when(
      is.na(county_key) ~ "Unknown",
      county_key %in% downstate_keys ~ "Downstate",
      TRUE ~ "Upstate"
    )
  ) |>
  select(facility_id, hospital, county, county_key, area, lat, lon)

years_all <- sort(unique(as.integer(stays$year)), decreasing = TRUE)

all_code <- "all"
all_label <- "All reasons combined"

drg_sorted <- drg_list |> arrange(description)
drg_names <- c(setNames(all_label, all_code), setNames(drg_list$description, as.character(drg_list$drg)))
drg_choices <- c(setNames(all_code, all_label), setNames(as.character(drg_sorted$drg), drg_sorted$description))
default_drg <- all_code

all_stays <- stays |>
  group_by(year, facility_id, severity) |>
  summarise(
    mean_charge = weighted.mean(mean_charge, discharges),
    mean_cost = weighted.mean(mean_cost, discharges),
    discharges = sum(discharges),
    .groups = "drop"
  ) |>
  mutate(median_charge = mean_charge, median_cost = mean_cost)

get_drg <- function(code) {
  rows <- if (code == all_code) all_stays else stays |> filter(drg == as.integer(code))
  rows |>
    mutate(year = as.integer(year), severity = as.integer(severity)) |>
    inner_join(hospitals, by = "facility_id")
}

fmt_value <- function(v, measure) {
  if (measure == "markup") paste0(number(v, accuracy = 0.1), "x") else dollar(v, accuracy = 1)
}

short_dollar <- function(v) {
  out <- ifelse(abs(v) >= 1e6, paste0("$", number(v / 1e6, accuracy = 0.1), "M"),
                ifelse(abs(v) >= 1e3, paste0("$", number(v / 1e3, accuracy = 1), "K"), dollar(v, accuracy = 1)))
  ifelse(is.na(v), NA_character_, out)
}

times_label <- function(v) paste0(v, "x")

wrap_cap <- function(x, width_in) {
  max_chars <- floor((width_in - 0.3) * 72 / 5.6)
  paste(strwrap(x, max_chars), collapse = "\n")
}

fmt_ratio <- function(v) paste0(number(v, accuracy = 0.1), "x")

spread <- function(v) unname(quantile(v, 0.9) / quantile(v, 0.1))

tip_text <- function(d) {
  paste0(
    "<b>", htmltools::htmlEscape(d$hospital), "</b><br>",
    ifelse(is.na(d$county), "", paste0(d$county, " County (", d$area, ")<br>")),
    "Patient stays: ", comma(d$discharges), "<br>",
    "Billed price: ", dollar(d$charge, accuracy = 1), "<br>",
    "Hospital's cost: ", dollar(d$cost, accuracy = 1), "<br>",
    "Markup: the bill is ", fmt_ratio(d$markup), " the cost"
  )
}

girafe_opts <- list(
  opts_hover(css = "stroke:#000000;stroke-width:2px;"),
  opts_tooltip(css = "background:#ffffff;color:#222222;border:1px solid #cccccc;padding:8px;border-radius:6px;font-size:13px;"),
  opts_selection(type = "none"),
  opts_toolbar(saveaspng = FALSE)
)

base_theme <- theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "top",
    legend.title = element_blank(),
    plot.caption = element_text(color = "#444444", size = 12.5, hjust = 0, lineheight = 1.1, margin = margin(t = 8)),
    plot.caption.position = "plot"
  )

on_tabs <- function(tabs, ...) {
  conditionalPanel(paste0("[", paste0("'", tabs, "'", collapse = ","), "].includes(input.tab)"), ...)
}

chart_card <- function(title_id, plot_id, height) {
  card(
    card_header(class = "chart-title", textOutput(title_id)),
    card_body(fillable = FALSE, class = "p-2", girafeOutput(plot_id, height = height))
  )
}

controls <- card(
  card_header(class = "chart-title", "Choose what to compare"),
  card_body(
    on_tabs(c("Overview", "Maps", "Counties", "Over time", "Hospital records"),
      selectizeInput("drg", "Reason for the hospital stay", choices = drg_choices, selected = default_drg,
                     options = list(placeholder = "Type to search, for example heart failure")),
      radioButtons("severity", "How sick was the patient?", choices = setNames(names(severity_labels), severity_labels),
                   selected = "1", inline = TRUE)
    ),
    on_tabs(c("Overview", "Maps", "Counties", "Hospital records"),
            selectInput("year", "Year", choices = years_all, selected = years_all[1])),
    on_tabs("Over time", helpText(paste0("This tab shows every year from ", min(years_all), " to ", max(years_all), "."))),
    on_tabs(c("Overview", "Maps", "Counties", "Over time", "Hospital records"),
      sliderInput("min_n", "Minimum patient stays per hospital", min = 1, max = 100, value = 10)
    ),
    on_tabs(c("Overview", "Maps", "Counties", "Hospital records"),
            radioButtons("measure", "Compare hospitals by",
                         choices = setNames(c("charge", "cost", "markup"),
                                            c("Billed price", "Hospital's cost", "Markup (bill \u00f7 cost)")),
                         selected = "charge")),
    on_tabs(c("Overview", "Maps", "Counties", "Over time", "Hospital records"),
            radioButtons("stat", "Typical value per hospital",
                         choices = c(`Median` = "median", `Average` = "mean"), selected = "median", inline = TRUE),
            conditionalPanel("input.drg == 'all'",
                             helpText("With all reasons combined, each hospital's figures are averages over all its stays. Hospitals that treat more complex cases look pricier, so markup is the fairest comparison here."))),
    on_tabs("Overview",
            radioButtons("color", "Color hospitals by", choices = c(`One color` = "none", `Downstate vs upstate` = "area"),
                         selected = "none", inline = TRUE)),
    on_tabs("Maps",
            radioButtons("map_scale", "Map colors",
                         choices = c(`Five equal-size groups (quintiles)` = "quintile", `Smooth scale` = "continuous"),
                         selected = "quintile")),
    on_tabs(c("Overview", "Maps", "Hospital records"),
            selectizeInput("focus", "Find a hospital", choices = NULL,
                           options = list(placeholder = "Type a hospital name", allowEmptyOption = TRUE))),
    on_tabs("About",
      h5("Words used in this app"),
      tags$ul(
          tags$li(tags$b("Billed price: "), "the full price on the hospital's bill for one stay, before any insurance discount. Most patients and insurers pay less than this."),
          tags$li(tags$b("Hospital's cost: "), "what it cost the hospital to provide the care, estimated by the Department of Health from each hospital's audited financial reports. It is not what the patient pays."),
          tags$li(tags$b("Markup: "), "the billed price divided by the hospital's cost. A markup of 3x means the bill is three times what the care cost."),
          tags$li(tags$b("Patient stays: "), "the number of patients who stayed in the hospital and went home (or left) during the year."),
          tags$li(tags$b("Middle value (median): "), "half of the hospital's patients were billed more than this and half less."),
          tags$li(tags$b("Downstate: "), "New York City, Long Island (Nassau and Suffolk), Westchester, Rockland and Putnam counties. Upstate is the rest of the state.")
        ),
      p(class = "text-muted small", "The controls for each tab appear here when you open that tab.")
    )
  )
)

ui <- page_fluid(
  title = "New York Hospital Prices",
  theme = bs_theme(
    version = 5,
    primary = "#43285D",
    secondary = "#5B6770",
    "link-color" = "#43285D",
    "link-hover-color" = "#2E1B41",
    "nav-tabs-link-active-color" = "#43285D",
    base_font = font_google("Source Sans 3", local = FALSE)
  ),
  tags$style(HTML("
    .bslib-value-box .value-box-area { padding: 0.55rem 1rem !important; }
    .bslib-value-box .value-box-title { font-size: 0.9rem; margin-bottom: 0.1rem; }
    .bslib-value-box .value-box-value { font-size: 1.7rem; line-height: 1.2; margin-bottom: 0.1rem; }
    .bslib-value-box p { font-size: 0.85rem; margin-bottom: 0; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
    .card-header { padding-top: 0.45rem; padding-bottom: 0.45rem; }
    .card-header.chart-title { background-color: #F1ECF6; color: #2E1B41; font-weight: 600; border-bottom: 1px solid #DDD2EA; }
    .story-card { background-color: #F8F5FB; border-left: 5px solid #FACE00; }
    .nav-tabs .nav-link { color: #5B4A70; }
    .nav-tabs .nav-link.active { color: #43285D; font-weight: 600; border-top: 3px solid #FACE00; }
    table.dataTable { font-size: 0.9rem; }
    .form-group, .shiny-input-container { margin-bottom: 0.6rem; }
  ")),
  tags$header(
    class = "text-white rounded-3 px-4 py-2 my-2 d-flex flex-wrap justify-content-between align-items-center gap-2",
    style = "background-color: #43285D; border-bottom: 4px solid #FACE00;",
    h4("New York Hospital Prices: What Hospitals Bill vs. What Care Costs", class = "mb-0"),
    tags$small(style = "color: #FACE00;", paste0("Source: NYS DOH, SPARCS ", min(years_all), "\u2013", max(years_all)))
  ),
  layout_columns(
    col_widths = c(3, 9),
    fill = FALSE,
    class = "align-items-start",
    controls,
    navset_card_tab(
      id = "tab",
  nav_panel(
    "Overview",
    layout_columns(
      fill = FALSE,
      value_box(title = "Hospitals compared", value = textOutput("vb_n"), p(textOutput("vb_n_sub", inline = TRUE))),
      value_box(title = textOutput("vb_low_title"), value = textOutput("vb_low"), p(textOutput("vb_low_name", inline = TRUE))),
      value_box(title = textOutput("vb_high_title"), value = textOutput("vb_high"), p(textOutput("vb_high_name", inline = TRUE))),
      value_box(title = "Priciest vs cheapest 10%", value = textOutput("vb_gap"), p(textOutput("vb_gap_sub", inline = TRUE)))
    ),
    card(fill = FALSE, class = "story-card", card_body(fillable = FALSE, class = "py-2", uiOutput("narrative"))),
    layout_columns(
      col_widths = c(6, 6),
      fill = FALSE,
      chart_card("rank_title", "rank_plot", "330px"),
      chart_card("scatter_title", "scatter_plot", "330px")
    )
  ),
  nav_panel(
    "Maps",
    layout_columns(
      col_widths = c(6, 6),
      fill = FALSE,
      chart_card("upstate_title", "upstate_map", "440px"),
      chart_card("downstate_title", "downstate_map", "440px")
    )
  ),
  nav_panel(
    "Counties",
    chart_card("county_title", "county_plot", "560px")
  ),
  nav_panel(
    "Over time",
    chart_card("trend_title", "trend_plot", "310px"),
    chart_card("markup_title", "markup_plot", "250px")
  ),
  nav_panel(
    "Hospital records",
    card(
      card_header(class = "chart-title", textOutput("records_title")),
      card_body(fillable = FALSE, DTOutput("records"))
    )
  ),
  nav_panel(
    "About",
    card(
      card_body(
        h4("What this app shows"),
        p("When you stay in a New York hospital, the hospital sends a bill. This app compares those bills across hospitals for the same kind of stay, and asks a simple question: when one hospital bills much more than another, is it because the care really costs that hospital more, or because the hospital adds a bigger markup? It uses data that every hospital in the state reports to the New York State Department of Health."),
        h4("How to use it"),
        p("Start with the panel on the left, which shows only the controls that change the tab you are on. Choose the reason for the hospital stay (for example, giving birth or heart failure), how sick the patient was, and the year. The Overview tab then lines up every hospital from cheapest to priciest, and the boxes at the top show the lowest price, the highest price and how far apart the priciest and cheapest hospitals are. Hover over any dot to see the hospital's name, county, number of patient stays, billed price, cost and markup. \"Compare hospitals by\" switches every chart between the billed price, the hospital's own cost, and the markup. \"Find a hospital\" circles one hospital in every chart. The Maps tab shows the same numbers by county, with upstate and downstate on separate maps so that the many hospitals around New York City are easy to see. By default the maps split counties into five equal-size groups (quintiles), so that one or two unusual counties do not wash out the colors of all the others; \"Map colors\" switches to a smooth scale. The Counties tab ranks every county, the Over time tab shows how prices and costs have changed, and the Hospital records tab lists the numbers behind every dot."),
        p("A printed report can only cover a few kinds of hospital stays. This app lets you ask your own questions: Does the price gap hold for the kind of stay you care about, or for sicker patients? Is your local hospital expensive because its care costs more, or because it marks up more? Are downstate hospitals pricier than upstate ones? Has the gap grown over the years? The slider for patient stays leaves out hospitals that treated only a few patients, because a handful of unusual bills can make their numbers jump around."),
        h4("Data sources"),
        tags$ul(
          tags$li("Hospital Inpatient Discharges (SPARCS De-Identified), one dataset for each year from 2018 to 2024 (New York State Department of Health, ",
                  tags$a(href = "https://health.data.ny.gov", target = "_blank", "health.data.ny.gov"),
                  "). Each dataset lists every hospital stay in the state that year, about two million per year, with the hospital, the reason for the stay, how sick the patient was, the billed charges and the estimated cost."),
          tags$li(tags$a(href = "https://health.data.ny.gov/d/vn5v-hh5r", target = "_blank", "Health Facility General Information"),
                  " (New York State Department of Health). Gives each hospital's location, matched to the stays by the hospital's ID number."),
          tags$li("County outlines come from the ", tags$code("maps"), " R package.")
        ),
        h4("Methods"),
        p("The script prepare_data.R downloads the seven yearly datasets from the state's open data API and, for each hospital, reason for stay (an APR-DRG, a standard group of similar hospital stays), level of sickness and year, counts the stays and computes the average and median billed price and cost. The app reads that summary, so it loads quickly and every year from 2018 to 2024 is included. The price gap compares the hospital at the 90th percentile with the one at the 10th percentile, which is less affected by one unusual hospital than the very highest divided by the very lowest. State and county typical values are medians across hospitals. Because a billed price equals the hospital's cost times its markup, the differences in billed prices can be split into a part due to cost and a part due to markup: the markup share is the covariance of log billed price and log markup divided by the variance of log billed price, and the cost share is the rest. The option All reasons combined pools every type of stay at the chosen level of sickness, weighting each type by its number of stays; because the medians of different stay types cannot be combined, this option uses averages. Dollar amounts are not adjusted for inflation.")
      )
    )
  ),
    )
  )
)

server <- function(input, output, session) {

  drg_data <- reactive({
    req(input$drg)
    get_drg(input$drg)
  })

  observeEvent(drg_data(), {
    yrs <- sort(unique(drg_data()$year), decreasing = TRUE)
    keep <- if (isolate(input$year) %in% yrs) isolate(input$year) else yrs[1]
    updateSelectInput(session, "year", choices = yrs, selected = keep)
  })

  with_measures <- function(d) {
    d |>
      mutate(
        charge = if (input$stat == "mean") mean_charge else median_charge,
        cost = if (input$stat == "mean") mean_cost else median_cost,
        markup = charge / cost
      ) |>
      filter(is.finite(markup), cost > 0, discharges >= input$min_n)
  }

  selected <- reactive({
    req(input$year)
    d <- drg_data() |>
      filter(year == as.integer(input$year), severity == as.integer(input$severity)) |>
      with_measures()
    validate(need(nrow(d) >= 5, "Fewer than five hospitals match these choices. Try a milder case, another year, or a lower number of patient stays."))
    d |>
      mutate(value = .data[[input$measure]], tip = tip_text(pick(everything())))
  })

  observeEvent(selected(), {
    hosp <- sort(unique(selected()$hospital))
    keep <- if (isolate(input$focus) %in% hosp) isolate(input$focus) else ""
    updateSelectizeInput(session, "focus", choices = c("", hosp), selected = keep, server = TRUE)
  })

  summary_stats <- reactive({
    d <- selected()
    lo <- d |> slice_min(value, n = 1, with_ties = FALSE)
    hi <- d |> slice_max(value, n = 1, with_ties = FALSE)
    list(
      n = nrow(d),
      discharges = sum(d$discharges),
      median = median(d$value),
      lo = lo, hi = hi,
      gap = spread(d$value),
      gap_charge = spread(d$charge),
      gap_cost = spread(d$cost),
      markup_share = cov(log(d$charge), log(d$markup)) / var(log(d$charge))
    )
  })

  measure_name <- reactive(measure_name_of[[input$measure]])
  procedure <- reactive(drg_names[[input$drg]])
  severity_name <- reactive(severity_phrase[[input$severity]])
  has_focus <- reactive(nzchar(input$focus %||% ""))

  output$vb_n <- renderText(comma(summary_stats()$n))
  output$vb_n_sub <- renderText(paste(comma(summary_stats()$discharges), "patient stays"))
  output$vb_low_title <- renderText(paste("Lowest", measure_name()))
  output$vb_high_title <- renderText(paste("Highest", measure_name()))
  output$vb_low <- renderText(fmt_value(summary_stats()$lo$value, input$measure))
  output$vb_high <- renderText(fmt_value(summary_stats()$hi$value, input$measure))
  output$vb_low_name <- renderText(summary_stats()$lo$hospital)
  output$vb_high_name <- renderText(summary_stats()$hi$hospital)
  output$vb_gap <- renderText(fmt_ratio(summary_stats()$gap))
  output$vb_gap_sub <- renderText(paste("Typical:", fmt_value(summary_stats()$median, input$measure)))

  output$narrative <- renderUI({
    s <- summary_stats()
    share <- s$markup_share
    headline <- paste0(percent(share, accuracy = 1), " of the price gap between hospitals is markup; ",
                       percent(1 - share, accuracy = 1), " is the cost of care")
    body <- paste0(
      str_to_sentence(tolower(procedure())), " (", severity_name(), "), ", input$year, ": the priciest 10% of hospitals bill ",
      fmt_ratio(s$gap_charge), " as much as the cheapest 10%, but their own costs also differ ", fmt_ratio(s$gap_cost), "."
    )
    tagList(h5(headline, class = "mb-1"), p(body, class = "mb-0"))
  })

  focus_layer <- function(d, x, y) {
    f <- d |> filter(hospital == input$focus)
    if (!has_focus() || nrow(f) == 0) return(NULL)
    list(
      geom_point(data = f, aes(x = .data[[x]], y = .data[[y]]), inherit.aes = FALSE,
                 shape = 21, size = 6, stroke = 1.6, color = "#000000", fill = NA),
      geom_label(data = f, aes(x = .data[[x]], y = .data[[y]], label = hospital), inherit.aes = FALSE,
                 vjust = -0.9, size = 3.6, label.size = 0, fill = "#ffffffcc")
    )
  }

  color_layer <- function(fixed) {
    if (input$color == "area") {
      list(aes(color = area), scale_color_manual(values = pal))
    } else {
      list(aes(color = fixed), scale_color_manual(values = pal, guide = "none"))
    }
  }

  output$rank_title <- renderText({
    s <- summary_stats()
    paste0(str_to_sentence(measure_name()), " ranges from ", fmt_value(s$lo$value, input$measure),
           " to ", fmt_value(s$hi$value, input$measure))
  })

  output$rank_plot <- renderGirafe({
    d <- selected() |> arrange(value) |> mutate(rank = row_number())
    s <- summary_stats()
    y_scale <- if (input$measure == "markup") scale_y_continuous(labels = times_label)
               else scale_y_continuous(labels = short_dollar)
    p <- ggplot(d, aes(x = rank, y = value)) +
      geom_hline(yintercept = s$median, linetype = "dashed", color = "#555555") +
      annotate("text", x = 1, y = s$median, label = paste("Typical hospital", fmt_value(s$median, input$measure)),
               hjust = 0, vjust = -0.6, size = 3.8, color = "#333333") +
      color_layer(measure_color[[input$measure]]) +
      geom_point_interactive(aes(tooltip = tip, data_id = facility_id), size = 2.8, alpha = 0.85) +
      focus_layer(d, "rank", "value") +
      y_scale +
      labs(x = NULL, y = NULL,
           caption = wrap_cap("Figure 1. One dot per hospital, cheapest first. Dashed line: typical hospital.", 6.5)) +
      base_theme +
      theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank())
    do.call(girafe, list(ggobj = p, width_svg = 6.5, height_svg = 3.6, options = girafe_opts))
  })

  output$scatter_title <- renderText({
    s <- summary_stats()
    paste0("Bills differ ", fmt_ratio(s$gap_charge), " across hospitals; costs differ ", fmt_ratio(s$gap_cost))
  })

  output$scatter_plot <- renderGirafe({
    d <- selected()
    p <- ggplot(d, aes(x = cost, y = charge)) +
      color_layer("Hospital") +
      geom_point_interactive(aes(size = discharges, tooltip = tip, data_id = facility_id), alpha = 0.75) +
      focus_layer(d, "cost", "charge") +
      scale_x_log10(labels = short_dollar, breaks = breaks_log(6)) +
      scale_y_log10(labels = short_dollar, breaks = breaks_log(6)) +
      scale_size_area(max_size = 7, guide = "none") +
      labs(x = "Hospital's cost per stay", y = "Billed price per stay",
           caption = wrap_cap("Figure 2. Dots are hospitals, sized by stays. Gaps compare top and bottom 10%.", 6.5)) +
      base_theme
    do.call(girafe, list(ggobj = p, width_svg = 6.5, height_svg = 3.6, options = girafe_opts))
  })

  county_stats <- reactive({
    selected() |>
      filter(!is.na(county_key)) |>
      group_by(county_key, county, area) |>
      summarise(
        hospitals = n(),
        discharges = sum(discharges),
        mid = median(value),
        lo = min(value),
        hi = max(value),
        .groups = "drop"
      ) |>
      mutate(tip = paste0(
        "<b>", county, " County</b><br>Hospitals: ", hospitals, "<br>Patient stays: ", comma(discharges),
        "<br>Typical ", measure_name(), ": ", fmt_value(mid, input$measure),
        "<br>Range: ", fmt_value(lo, input$measure), " to ", fmt_value(hi, input$measure)
      ))
  })

  area_title <- function(which) {
    cs <- county_stats() |> filter(area == which)
    validate(need(nrow(cs) >= 1, paste("No", tolower(which), "hospitals match these choices.")))
    hi <- cs |> slice_max(mid, n = 1, with_ties = FALSE)
    lo <- cs |> slice_min(mid, n = 1, with_ties = FALSE)
    if (nrow(cs) == 1) {
      return(paste0(which, ": ", hi$county, " (", fmt_value(hi$mid, input$measure), ")"))
    }
    paste0(which, ": ", hi$county, " highest (", fmt_value(hi$mid, input$measure),
           "), ", lo$county, " lowest (", fmt_value(lo$mid, input$measure), ")")
  }

  map_classes <- reactive({
    cs <- county_stats()
    breaks <- unique(quantile(cs$mid, probs = seq(0, 1, 0.2), names = FALSE))
    if (input$map_scale != "quintile" || length(breaks) < 3) return(NULL)
    fmt <- if (input$measure == "markup") function(v) paste0(number(v, accuracy = 0.1), "x") else function(v) paste0("$", number(v / 1000, accuracy = 0.1), "K")
    list(breaks = breaks, labels = paste0(fmt(head(breaks, -1)), "\u2013", fmt(breaks[-1])))
  })

  area_map <- function(which, show_legend, width, height) {
    cs <- county_stats()
    validate(need(nrow(cs) >= 1, "County information is not available for these hospitals."))
    classes <- map_classes()
    shapes <- ny_map |>
      filter(area == which) |>
      left_join(cs |> select(-area), by = "county_key") |>
      left_join(county_names |> rename(county_name = county_label), by = "county_key") |>
      mutate(tip = coalesce(tip, paste0("<b>", county_name, " County</b><br>No hospitals match these choices")))
    pts <- selected() |>
      filter(area == which, is.finite(lat), is.finite(lon),
             between(lat, min(shapes$lat) - 0.05, max(shapes$lat) + 0.05),
             between(lon, min(shapes$long) - 0.05, max(shapes$long) + 0.05))
    legend_title <- paste("Typical", measure_name())
    if (is.null(classes)) {
      legend_labels <- if (input$measure == "markup") times_label else short_dollar
      fill_scale <- scale_fill_viridis_c(option = "viridis", direction = -1, na.value = "#E5E5E5", labels = legend_labels,
                                         limits = range(cs$mid), name = legend_title,
                                         guide = if (show_legend) guide_colorbar(barwidth = unit(14, "lines"), barheight = unit(0.7, "lines"),
                                                                                title.position = "top") else "none")
      shapes <- shapes |> mutate(fill_value = mid)
      note <- "County color: its typical hospital."
    } else {
      colors <- setNames(viridis_pal(option = "D", direction = -1)(length(classes$labels)), classes$labels)
      fill_scale <- scale_fill_manual(values = colors, breaks = classes$labels, drop = FALSE, na.value = "#E5E5E5",
                                      name = paste0(legend_title, " (each color holds a fifth of counties)"),
                                      guide = if (show_legend) guide_legend(nrow = 1, title.position = "top", label.position = "bottom",
                                                                            keywidth = unit(5.6, "lines"), keyheight = unit(0.8, "lines")) else "none")
      shapes <- shapes |>
        mutate(fill_value = cut(mid, breaks = classes$breaks, labels = classes$labels, include.lowest = TRUE))
      note <- "Five equal-size county groups."
    }
    p <- ggplot(shapes, aes(x = long, y = lat, group = group)) +
      geom_polygon_interactive(aes(fill = fill_value, tooltip = tip, data_id = county_key), color = "#ffffff", linewidth = 0.4) +
      fill_scale +
      coord_quickmap() +
      base_theme +
      theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid = element_blank(),
            legend.position = "bottom", legend.title = element_text(size = 11), legend.text = element_text(size = 9.5),
            legend.spacing.x = unit(0, "lines"))
    if (nrow(pts) > 0) {
      p <- p + geom_point_interactive(data = pts, aes(x = lon, y = lat, tooltip = tip, data_id = facility_id),
                                      inherit.aes = FALSE, shape = 21, fill = "#ffffff", color = "#222222",
                                      size = if (which == "Downstate") 2.2 else 2.6, stroke = 0.6)
    }
    f <- pts |> filter(hospital == input$focus)
    if (has_focus() && nrow(f) > 0) {
      p <- p + geom_point(data = f, aes(x = lon, y = lat), inherit.aes = FALSE, shape = 21, size = 7,
                          stroke = 1.8, color = "#000000", fill = NA)
    }
    p <- p + labs(caption = wrap_cap(if (show_legend) paste("Figure 3.", note, "Dots: hospitals. Grey: no data.")
                                     else "Figure 4. Downstate, zoomed in. Same colors as upstate.", width))
    do.call(girafe, list(ggobj = p, width_svg = width, height_svg = height, options = girafe_opts))
  }

  output$upstate_title <- renderText(area_title("Upstate"))
  output$downstate_title <- renderText(area_title("Downstate"))
  output$upstate_map <- renderGirafe(area_map("Upstate", TRUE, 7.5, 5.6))
  output$downstate_map <- renderGirafe(area_map("Downstate", FALSE, 7.5, 5.6))

  output$county_title <- renderText({
    cs <- county_stats()
    validate(need(nrow(cs) >= 2, ""))
    down <- median(selected()$value[selected()$area == "Downstate"])
    up <- median(selected()$value[selected()$area == "Upstate"])
    if (is.finite(down) && is.finite(up)) {
      paste0("The typical downstate hospital's ", measure_name(), " is ", fmt_value(down, input$measure),
             ", versus ", fmt_value(up, input$measure), " upstate")
    } else {
      paste("Counties ranked by typical", measure_name())
    }
  })

  output$county_plot <- renderGirafe({
    cs <- county_stats()
    validate(need(nrow(cs) >= 2, "County information is not available for these hospitals."))
    half_size <- ceiling(nrow(cs) / 2)
    cs <- cs |>
      arrange(desc(mid)) |>
      mutate(
        half = factor(if_else(row_number() <= half_size, "Higher half", "Lower half"), levels = c("Higher half", "Lower half")),
        county = reorder(county, mid)
      )
    x_scale <- if (input$measure == "markup") scale_x_continuous(labels = times_label)
               else scale_x_continuous(labels = short_dollar)
    p <- ggplot(cs, aes(y = county)) +
      geom_segment(aes(x = lo, xend = hi, yend = county), color = "#BBBBBB", linewidth = 0.8) +
      geom_point_interactive(aes(x = mid, color = area, size = hospitals, tooltip = tip, data_id = county_key)) +
      scale_color_manual(values = pal) +
      scale_size_area(max_size = 5, guide = "none") +
      x_scale +
      facet_wrap(~half, ncol = 2, scales = "free_y") +
      labs(x = NULL, y = NULL,
           caption = wrap_cap("Figure 5. Dot: the county's typical hospital (bigger dots, more hospitals). Grey line: from the county's cheapest to its priciest hospital.", 12)) +
      base_theme +
      theme(axis.text.y = element_text(size = 10), panel.grid.major.y = element_blank(),
            strip.text = element_text(face = "bold", hjust = 0, size = 11), panel.spacing.x = unit(2, "lines"))
    do.call(girafe, list(ggobj = p, width_svg = 12, height_svg = 6, options = girafe_opts))
  })

  trend_data <- reactive({
    drg_data() |>
      filter(severity == as.integer(input$severity)) |>
      with_measures() |>
      group_by(year) |>
      filter(n() >= 5) |>
      summarise(
        across(c(charge, cost, markup),
               list(mid = median, lo = ~ quantile(.x, 0.1), hi = ~ quantile(.x, 0.9))),
        hospitals = n(),
        .groups = "drop"
      )
  })

  gap_note <- function(yrs) {
    missing <- setdiff(seq(min(yrs), max(yrs)), yrs)
    if (length(missing) == 0) "" else paste0(" No data for ", min(missing), "–", max(missing), ".")
  }

  pct_change <- function(v) (last(v) / first(v) - 1) * 100

  change_phrase <- function(label, v) {
    p <- pct_change(v)
    paste0(label, if (p >= 0) " rose " else " fell ", number(abs(p), accuracy = 1), "%")
  }

  output$trend_title <- renderText({
    t <- trend_data()
    validate(need(nrow(t) >= 2, "Not enough years with five or more hospitals."))
    paste0(change_phrase("The typical billed price", t$charge_mid), " from ", min(t$year), " to ", max(t$year), "; ",
           tolower(change_phrase("The typical hospital cost", t$cost_mid)))
  })

  output$trend_plot <- renderGirafe({
    t <- trend_data()
    validate(need(nrow(t) >= 2, "Not enough years with five or more hospitals."))
    long <- t |>
      select(year, hospitals, starts_with("charge_"), starts_with("cost_")) |>
      pivot_longer(-c(year, hospitals), names_to = c("series", ".value"), names_sep = "_") |>
      mutate(
        series = if_else(series == "charge", "Billed price", "Hospital's cost"),
        tip = paste0("<b>", year, " · ", series, "</b><br>Typical hospital: ", dollar(mid, accuracy = 1),
                     "<br>Middle 80% of hospitals: ", dollar(lo, accuracy = 1), " to ", dollar(hi, accuracy = 1),
                     "<br>Hospitals: ", hospitals)
      )
    p <- ggplot(long, aes(x = year, y = mid, color = series, fill = series)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.12, color = NA) +
      geom_line(linewidth = 1.1) +
      geom_point_interactive(aes(tooltip = tip, data_id = paste(year, series)), size = 2.8) +
      scale_color_manual(values = pal) +
      scale_fill_manual(values = pal) +
      scale_y_continuous(labels = short_dollar) +
      scale_x_continuous(breaks = pretty_breaks()) +
      labs(x = NULL, y = NULL,
           caption = wrap_cap(paste0("Figure 6. Line: typical hospital. Shaded band: middle 80% of hospitals. Not adjusted for inflation.",
                                     gap_note(t$year)), 12)) +
      base_theme
    do.call(girafe, list(ggobj = p, width_svg = 12, height_svg = 3.2, options = girafe_opts))
  })

  output$markup_title <- renderText({
    t <- trend_data()
    validate(need(nrow(t) >= 2, ""))
    paste0("Typical markup: ", fmt_ratio(first(t$markup_mid)), " in ", min(t$year), ", ",
           fmt_ratio(last(t$markup_mid)), " in ", max(t$year))
  })

  output$markup_plot <- renderGirafe({
    t <- trend_data()
    validate(need(nrow(t) >= 2, "Not enough years with five or more hospitals."))
    t <- t |> mutate(tip = paste0("<b>", year, "</b><br>Typical markup: ", fmt_ratio(markup_mid),
                                  "<br>Middle 80% of hospitals: ", fmt_ratio(markup_lo), " to ", fmt_ratio(markup_hi)))
    p <- ggplot(t, aes(x = year, y = markup_mid)) +
      geom_hline(yintercept = 1, color = "#999999", linetype = "dotted") +
      geom_ribbon(aes(ymin = markup_lo, ymax = markup_hi), fill = pal[["Markup"]], alpha = 0.18) +
      geom_line(color = pal[["Markup"]], linewidth = 1.1) +
      geom_point_interactive(aes(tooltip = tip, data_id = year), color = pal[["Markup"]], size = 2.8) +
      scale_y_continuous(labels = times_label, limits = c(0, NA)) +
      scale_x_continuous(breaks = pretty_breaks()) +
      labs(x = NULL, y = NULL,
           caption = wrap_cap(paste0("Figure 7. Markup = billed price \u00f7 cost. Dotted line: billing at cost.", gap_note(t$year)), 12)) +
      base_theme
    do.call(girafe, list(ggobj = p, width_svg = 12, height_svg = 2.6, options = girafe_opts))
  })

  output$records_title <- renderText(paste0(procedure(), ", ", severity_name(), ", ", input$year,
                                            ": one row per hospital"))

  output$records <- renderDT({
    d <- selected() |>
      arrange(desc(value)) |>
      transmute(
        Hospital = hospital, County = county, Area = area, `Patient stays` = discharges,
        `Average bill` = mean_charge, `Median bill` = median_charge,
        `Average cost` = mean_cost, `Median cost` = median_cost,
        Markup = markup,
        `Versus typical hospital` = value / summary_stats()$median
      )
    search <- if (has_focus()) input$focus else ""
    datatable(d, rownames = FALSE, class = "compact stripe hover",
              options = list(pageLength = 10, scrollX = TRUE, dom = "ftip", search = list(search = search),
                             autoWidth = TRUE, columnDefs = list(list(width = "260px", targets = 0)))) |>
      formatCurrency(c("Average bill", "Median bill", "Average cost", "Median cost"), digits = 0) |>
      formatRound("Patient stays", digits = 0) |>
      formatRound(c("Markup", "Versus typical hospital"), digits = 1)
  })
}

shinyApp(ui, server)
