# SCCCD Outcomes dashboard (R Shiny)
# State Center Community College District compared with California.
# Data: Chancellor's Office DataVista, IPEDS, ACS, BLS, Census QWI.
# Run locally: shiny::runApp()   Deploy: see README.md

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(plotly)
library(DT)

# ---- Data -------------------------------------------------------------------
trend    <- read_csv("data/trend.csv", show_col_types = FALSE)
colleges <- read_csv("data/colleges.csv", show_col_types = FALSE)
areas    <- read_csv("data/areas.csv", show_col_types = FALSE)
employment   <- read_csv("data/employment.csv", show_col_types = FALSE)   # DataVista metric 700
student_race <- read_csv("data/student_race.csv", show_col_types = FALSE) # DataVista metric 122, 2024-25
equity       <- read_csv("data/equity.csv", show_col_types = FALSE,
                         col_types = cols(.default = col_character(), value = col_double(), n = col_double()))
course_success <- read_csv("data/course_success.csv", show_col_types = FALSE) # CCC Data Mart, fall 2015 to fall 2025
retention   <- read_csv("data/retention.csv", show_col_types = FALSE)    # IPEDS fall-retention, 2015-2024
persistence <- read_csv("data/persistence.csv", show_col_types = FALSE)
c2c <- read_csv("data/c2c_transfer.csv", show_col_types = FALSE)  # Cradle-to-Career Transfer Outcomes, 6-year cohorts  # DataVista metric 406, 2014-15 to 2024-25
# Rates for fewer than SMALL_N students show in grey
SMALL_N <- 30
REGION  <- "Central/Mother Lode"
is_small <- function(n) !is.na(n) & n < SMALL_N
fmt_gap <- function(g, f) ifelse(is.na(g), "", paste0(ifelse(g >= 0, "+", "-"),
  if (f == "usd") paste0("$", formatC(abs(g), format = "d", big.mark = ",")) else paste0(formatC(abs(g), format = "f", digits = 1), " pts")))
fmt_n <- function(n) ifelse(is.na(n), "", paste0("n ", format(n, big.mark = ",", trim = TRUE)))

DISTRICT <- "State Center"
dist_col <- colleges |> filter(district == DISTRICT)
short_name <- function(x) sub(" (Community )?College$", "", x)
dist_col <- dist_col |> mutate(short = short_name(college))

# Labels and formats for the district trend metrics
metric_info <- tribble(
  ~metric,             ~label,                                        ~fmt,  ~source,
  "gateway_both",      "Finished math and English in year one",       "pct", "DataVista Guided Pathways, first-time cohort",
  "gateway_math",      "Transfer-level math in year one",             "pct", "DataVista Guided Pathways, first-time cohort",
  "gateway_english",   "Transfer-level English in year one",          "pct", "DataVista Guided Pathways, first-time cohort",
  "units_30",          "Earned 30+ units in year one",                "pct", "DataVista Guided Pathways, first-time cohort",
  "avg_units",         "Average units in year one",                   "num", "DataVista Guided Pathways, first-time cohort",
  "persist_term",      "Persisted to the next term",                  "pct", "DataVista Guided Pathways, first-time cohort",
  "transfer_4yr",      "Transferred to a four-year university",       "pct", "DataVista, degree and transfer students",
  "transfer_csu_uc",   "Transferred to CSU or UC",                    "pct", "DataVista, degree and transfer students",
  "cte_earnings",      "CTE leavers, median annual earnings",         "usd", "DataVista Strong Workforce, metric 800",
  "cte_living_wage",   "CTE leavers at a living wage",                "pct", "DataVista Strong Workforce, metric 802",
  "cte_earnings_gain", "CTE leavers, earnings change",                "pct", "DataVista Strong Workforce, metric 801",
  "cte_awards",        "CTE students earning a degree or certificate","pct", "DataVista Strong Workforce, metric 632",
  "became_employed",   "Unemployed leavers who became employed",      "pct", "DataVista Strong Workforce, metric 700",
  "survey_close",      "Job close to training (survey)",              "pct", "DataVista CTE Outcomes Survey, respondents"
)

fmt_val <- function(v, f) {
  ifelse(is.na(v), "n/a",
    switch(f,
      pct = paste0(formatC(v, format = "f", digits = 1), "%"),
      usd = paste0("$", formatC(v, format = "d", big.mark = ",")),
      num = formatC(v, format = "f", digits = 1)))
}

# First and latest year per metric for SCCCD, with region and California values
latest <- trend |>
  filter(area %in% c("SCCCD", "California", REGION), !is.na(value)) |>
  arrange(year) |>
  group_by(metric) |>
  group_modify(function(d, k) {
    s <- d |> filter(area == "SCCCD")
    if (nrow(s) == 0) return(tibble())
    last_y <- tail(s$year, 1)
    tibble(first_year = s$year[1], latest_year = last_y,
           scccd_first = s$value[1], scccd = tail(s$value, 1), scccd_n = tail(s$n, 1),
           region = d$value[d$area == REGION & d$year == last_y][1],
           california = d$value[d$area == "California" & d$year == last_y][1])
  }) |>
  ungroup() |>
  mutate(change = scccd - scccd_first) |>
  left_join(metric_info, by = "metric")

kpi_metrics <- c("gateway_both", "units_30", "persist_term", "transfer_4yr",
                 "cte_earnings", "cte_living_wage", "became_employed", "survey_close", "cte_awards")

# State medians across all California colleges
state_med <- function(col) median(colleges[[col]], na.rm = TRUE)

# Outcome table: each college, district not available, state median
bench_vars <- tribble(
  ~var,                        ~label,                                    ~fmt,
  "gateway_both",              "Math and English in year one",            "pct",
  "gateway_math",              "Transfer-level math in year one",         "pct",
  "gateway_english",           "Transfer-level English in year one",      "pct",
  "units_30_first_year",       "30+ units in year one",                   "pct",
  "retention_ft",              "Full-time retention",                     "pct",
  "grad_rate_150",             "Graduation within 150% time",             "pct",
  "award_or_transfer_8yr",     "Award or transfer within 8 years",        "pct",
  "cte_median_earnings_2024",  "CTE median earnings, 2023-24",            "usd",
  "cte_living_wage_2024",      "CTE living wage, 2023-24",                "pct",
  "survey_job_related_2023",   "Job close to training, 2022-23 survey",   "pct"
)
bench_vars <- bench_vars |> filter(var %in% names(colleges))

ink  <- "#1f5f99"
grey <- "#8a8f98"
col_pal <- c("Clovis" = "#1f5f99", "Fresno City" = "#d9822b",
             "Madera" = "#3a9a6b", "Reedley" = "#9b59b6")

plotly_clean <- function(p) {
  p |> config(displaylogo = FALSE,
              modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

# ---- UI ---------------------------------------------------------------------
src_note <- function(txt) card_footer(class = "small text-muted", paste0("Source: ", txt))
kpi_box <- function(m) {
  r <- latest |> filter(metric == m)
  if (nrow(r) == 0) return(NULL)
  sign <- ifelse(r$change >= 0, "+", "-")
  ch <- if (r$fmt == "usd") paste0(sign, "$", formatC(abs(r$change), format = "d", big.mark = ","))
        else paste0(sign, formatC(abs(r$change), format = "f", digits = 1), " pts")
  value_box(
    title = paste0(r$label, ", ", r$latest_year),
    value = span(style = if (is_small(r$scccd_n)) "color:#8a8f98" else NULL, fmt_val(r$scccd, r$fmt)),
    p(paste0(ch, " since ", r$first_year, ".",
             if (!is.na(r$region)) paste0(" Region ", fmt_val(r$region, r$fmt), ".") else "",
             " California ", fmt_val(r$california, r$fmt), ".")),
    p(class = "small text-muted", paste0(if (!is.na(r$scccd_n)) paste0(fmt_n(r$scccd_n), " students. ") else "",
                                         "Source: ", r$source, ", ", r$first_year, " to ", r$latest_year, ".")),
    theme = "light", min_height = "210px", fill = FALSE
  )
}

ui <- page_navbar(
  title = "SCCCD Outcomes",
  fillable = FALSE,
  theme = bs_theme(version = 5, primary = ink, base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "sans-serif")),
  nav_panel(
    "District",
    p(class = "lead",
      "State Center Community College District serves Fresno and Madera counties and part of Tulare County. ",
      "These figures are district totals from the Chancellor's Office DataVista, compared with the Central/Mother Lode region and California. ",
      "Student counts sit beside rates, and rates for fewer than 30 students show in grey."),
    layout_column_wrap(width = "260px", fill = FALSE, heights_equal = "row", !!!lapply(kpi_metrics, kpi_box)),
    card(
      card_header("District trends, up to ten years. Solid: SCCCD. Dotted: Central/Mother Lode. Dashed: California."),
      p(class = "text-muted small", "Strong Workforce metrics (awards, earnings, living wage, employment) run from 2014-15 and include the region. Guided Pathways and transfer metrics start in 2017-18 or 2018-19, with no regional total in the data used here. Grey dots: fewer than 30 students."),
      selectInput("trend_metrics", "Metrics", multiple = TRUE,
                  choices = setNames(metric_info$metric, metric_info$label),
                  selected = c("cte_awards", "cte_earnings", "cte_living_wage", "became_employed",
                               "gateway_math", "gateway_english", "gateway_both", "units_30",
                               "persist_term", "transfer_4yr", "survey_close", "cte_earnings_gain"),
                  width = "100%"),
      plotlyOutput("trend_plot", height = "1150px"),
      src_note("Chancellor's Office DataVista. Strong Workforce metrics 632, 700, 800, 801, 802 from the Central/Mother Lode bulk download (2025 snapshot), 2014-15 to 2024-25. Guided Pathways, transfer and survey metrics from DataVista views, 2017-18 to 2023-24.")
    )
  ),
  nav_panel(
    "Colleges",
    p(class = "lead", "Clovis, Fresno City, Madera and Reedley, compared with the median of California's 116 colleges."),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Where each college sits among California's colleges"),
           selectInput("strip_var", NULL, choices = setNames(bench_vars$var, bench_vars$label)),
           plotlyOutput("strip_plot", height = "300px"),
           p(class = "small text-muted", "Madera has no living wage value. DataVista reports 0% for Madera every year, which signals a missing value."),
           src_note("DataVista (Guided Pathways 2023-24 cohort, Strong Workforce 2023-24, CTE Outcomes Survey 2022-23) and IPEDS (retention fall 2024, graduation 2021 cohort, Outcome Measures 2016 cohort).")),
      card(card_header("Transfer to a four-year university, by college"),
           plotlyOutput("transfer_plot", height = "350px"),
           src_note("DataVista, degree and transfer students, 2018-19 to 2023-24. Hover for the student count."),
           p(class = "small text-muted", local({
             g <- function(a, f) c2c[[f]][c2c$area == a & c2c$cohort == "2018-19"]
             paste0("Cradle-to-Career counts it another way. It follows students who intend to transfer for six years. Of the 2018-19 group, ",
                    fmt_val(g("SCCCD", "pct_enrolled_csu_uc"), "pct"), " of SCCCD students enrolled at CSU or UC, against ",
                    fmt_val(g("California", "pct_enrolled_csu_uc"), "pct"), " statewide. ",
                    fmt_val(g("SCCCD", "pct_bachelors"), "pct"), " earned a bachelor's degree in that time, against ",
                    fmt_val(g("California", "pct_bachelors"), "pct"), ".")
           })))
    ),
    card(card_header("Retention: who comes back"),
         p(class = "text-muted small", "IPEDS retention: first-time students who return the next fall. DataVista persistence: all students who stay from fall to spring at the same college. Grey dots: fewer than 30 students. Hover for counts and California rank."),
         selectInput("ret_measure", "Measure", choices = c(
           "IPEDS retention, full-time students" = "Full-time",
           "IPEDS retention, part-time students" = "Part-time",
           "DataVista fall-to-spring persistence, all students" = "persist",
           "Data Mart course success, fall terms (A, B, C or P)" = "dm_success",
           "Data Mart course retention, fall terms (did not withdraw)" = "dm_retention")),
         plotlyOutput("ret_plot", height = "520px"),
         src_note("IPEDS Fall Enrollment retention via the Urban Institute Education Data API, fall 2015 to fall 2024 (Fresno City has no fall 2024 report yet; Clovis starts fall 2016; Madera fall 2021). District adds the colleges' cohorts in years when all reported. Medians: 116 California and 15 Central California community colleges. DataVista Strong Workforce bulk download, metric 406, all programs. CCC Data Mart Credit Course Retention/Success Rate report, fall 2015 to fall 2025: counts are course enrollments, district adds the four colleges, fall 2025 statewide is provisional.")),
    layout_columns(
      col_widths = c(12),
      card(card_header("Graduation within 150% of normal time"),
           plotlyOutput("grad_plot", height = "260px"),
           src_note("IPEDS Graduation Rates, latest cohort 2021 (Fresno City 2018). Cohort counts are not in this file."))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("CTE median earnings by exit year"),
           plotlyOutput("earn_plot", height = "300px"),
           src_note("DataVista Strong Workforce, metric 800, CTE exiters, 2017-18, 2021-22 and 2023-24.")),
      card(card_header("Survey: job close to training, 2022-23"),
           plotlyOutput("survey_plot", height = "300px"),
           src_note("DataVista CTE Outcomes Survey (metric 701), 2022-23. Labels show respondents."))
    ),
    card(card_header("Unemployed students who found work after leaving college"),
         p(class = "text-muted small", "DataVista metric 700: students who left college without transferring and were unemployed, share who became employed."),
         plotlyOutput("emp_plot", height = "300px"),
         src_note("DataVista Strong Workforce, metric 700, all programs, 2018-19 to 2023-24. Labels show 2023-24 unemployed leavers.")),
    card(card_header("All outcomes, side by side"), DTOutput("bench_table"),
         src_note("DataVista, IPEDS and CTE Outcomes Survey, as named in each row. Madera living wage reads Not reported because DataVista shows 0% every year."))
  ),
  nav_panel(
    "Equity gaps",
    p(class = "lead", "Which students fall behind? Strong Workforce outcomes by race and ethnicity, Pell grant and first-generation status."),
    layout_columns(
      col_widths = c(4, 4, 4),
      selectInput("eq_metric", "Outcome", choices = c(
        "CTE leavers at a living wage" = "cte_living_wage",
        "CTE leavers, median annual earnings" = "cte_earnings",
        "CTE students who earned an award" = "cte_awards",
        "Unemployed leavers who became employed" = "became_employed")),
      selectInput("eq_area", "Place", choices = c(
        "State Center district" = "district", "Clovis" = "clovis", "Fresno City" = "fresno_city",
        "Madera" = "madera", "Reedley" = "reedley", "Central/Mother Lode" = "region", "California" = "state")),
      selectInput("eq_year", "Year", choices = c("2024-25 (awards only)" = "24-25", "2023-24" = "23-24", "2022-23" = "22-23",
        "2021-22" = "21-22", "2020-21" = "20-21", "2019-20" = "19-20", "2018-19" = "18-19", "2017-18" = "17-18",
        "2016-17" = "16-17", "2015-16" = "15-16", "2014-15" = "14-15"), selected = "23-24")
    ),
    card(card_header("Each group against all students in the same place and year"),
         p(class = "text-muted small", "Black line: all students. Grey dots: fewer than 30 students, too few to read as a rate."),
         uiOutput("eq_msg"),
         plotlyOutput("eq_plot", height = "520px"),
         DTOutput("eq_table"),
         src_note("DataVista Strong Workforce bulk download, Central/Mother Lode snapshot 2025, metrics 632, 700, 800, 802, 2014-15 to 2024-25 (earnings and employment end in 2023-24). Unknown race and unknown first-generation status are left out. Madera living wage is left out."))
  ),
  nav_panel(
    "Service area",
    p(class = "lead", "The district's service area earns less and has more people near poverty than California."),
    card(card_header("District, counties and California"), DTOutput("area_table")),
    card(card_header("Race and ethnicity: students, then the counties they come from"),
         p(class = "text-muted small", "Students: DataVista, all students enrolled in 2024-25, share of those with a known race. Counties: ACS 2020-24 residents."),
         plotlyOutput("race_plot", height = "420px"),
         src_note("DataVista metric 122, 2024-25 students. ACS 2020-24 5-year residents."))
  ),
  nav_panel(
    "Sources",
    tags$ul(
      tags$li("Transfer, second view: Cradle-to-Career Transfer Outcomes Dashboard (c2c.ca.gov), transfer-intending students who started in 2017-18 and 2018-19, followed six years."),
      tags$li("District trends: DataVista district, Central/Mother Lode and statewide totals. Strong Workforce metrics (awards, earnings, living wage, employment) run 2014-15 to 2024-25 from the DataVista bulk download. Other metrics run 2017-18 to 2023-24. Gateway, units and persistence from the Guided Pathways view (first-time students). CTE earnings and living wage from the Strong Workforce view. Transfer from the Comprehensive Student Report, degree and transfer students."),
      tags$li("Survey: DataVista CTE Outcomes Survey (metric 701), share answering very close or close."),
      tags$li("Retention, graduation and Outcome Measures: IPEDS, via the Urban Institute Education Data API."),
      tags$li("Employment: DataVista metric 700, students who left the community college system without transferring and were unemployed, share who became employed. Madera reports from 2020-21."),
      tags$li("Students by race: DataVista students enrolled in 2024-25 (metric 122). Unknown and masked students are left out of the shares. Asian includes Filipino."),
      tags$li("Service area: ACS 2020 to 2024, BLS LAUS 2024, BLS QCEW 2019 and 2024, Census QWI 2025."),
      tags$li("Equity gaps: DataVista Strong Workforce metrics only, since the bulk download holds the Strong Workforce population. Gateway, units, persistence and transfer have no group breakdown here."),
      tags$li("Course success and retention: CCC Data Mart, credit course enrollments in fall terms 2015 to 2025. Success means a grade of A, B, C or P. Retention means the student did not withdraw."),
      tags$li("Retention: IPEDS first-time full-time and part-time retention, fall 2015 to fall 2024, with cohort counts and each college's rank among California community colleges. Persistence: DataVista metric 406, all students, fall to spring at the same college."),
      tags$li("Small groups: rates show their student count, and rates for fewer than 30 students show in grey. IPEDS graduation has no counts in this file."),
      tags$li("Madera living wage: DataVista reports 0% of Madera CTE leavers at a living wage every year, against 47% to 65% at the other colleges. That signals a missing living wage threshold, so the app shows it as Not reported."),
      tags$li("Site visits have no public data and are not shown.")
    )
  )
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {

  output$trend_plot <- renderPlotly({
    req(input$trend_metrics)
    d <- trend |>
      filter(area %in% c("SCCCD", REGION, "California"), metric %in% input$trend_metrics, !is.na(value)) |>
      left_join(metric_info, by = "metric") |>
      mutate(label = factor(label, levels = metric_info$label[metric_info$metric %in% input$trend_metrics]),
             area = factor(area, levels = c("SCCCD", REGION, "California")),
             tip = paste0(area, ", ", year, ": ", mapply(fmt_val, value, fmt), ", ", fmt_n(n),
                          ifelse(is_small(n), " (fewer than 30 students)", "")))
    pts <- filter(d, area == "SCCCD")
    g <- ggplot(d, aes(year, value, group = area, linetype = area, colour = area, text = tip)) +
      geom_line(linewidth = 0.9) +
      geom_point(data = filter(pts, !is_small(n)), size = 1.6) +
      geom_point(data = filter(pts, is_small(n)), size = 1.6, colour = "#c5cad3") +
      facet_wrap(~label, scales = "free", ncol = 3) +
      scale_colour_manual(values = setNames(c(ink, "#d9822b", grey), c("SCCCD", REGION, "California"))) +
      scale_linetype_manual(values = setNames(c("solid", "dotted", "dashed"), c("SCCCD", REGION, "California"))) +
      labs(x = NULL, y = NULL, colour = NULL, linetype = NULL) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "top", panel.grid.minor = element_blank(),
            axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
            panel.spacing.y = unit(2.2, "lines"), panel.spacing.x = unit(1.5, "lines"))
    ggplotly(g, tooltip = "text") |> layout(legend = list(orientation = "h", y = 1.06)) |> plotly_clean()
  })

  output$strip_plot <- renderPlotly({
    v <- input$strip_var
    f <- bench_vars$fmt[bench_vars$var == v]
    all <- colleges |> filter(!is.na(.data[[v]])) |>
      mutate(is_d = district == DISTRICT, short = short_name(college),
             tip = paste0(college, ": ", fmt_val(.data[[v]], f)))
    med <- median(all[[v]])
    g <- ggplot(all, aes(.data[[v]], 0, text = tip)) +
      geom_jitter(data = filter(all, !is_d), height = 0.15, width = 0, colour = "#c5cad3", size = 2) +
      geom_point(data = filter(all, is_d), aes(colour = short), size = 4) +
      geom_vline(xintercept = med, linetype = "dotted") +
      scale_colour_manual(values = col_pal) +
      scale_y_continuous(limits = c(-0.5, 0.5), breaks = NULL) +
      labs(x = paste0("State median ", fmt_val(med, f)), y = NULL, colour = NULL) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "top", axis.text.y = element_blank(), panel.grid.major.y = element_blank())
    ggplotly(g, tooltip = "text") |> plotly_clean()
  })

  output$transfer_plot <- renderPlotly({
    d <- trend |> filter(metric == "transfer_4yr", !area %in% c("SCCCD")) |>
      mutate(tip = paste0(area, ", ", year, ": ", fmt_val(value, "pct"), " (n = ", format(n, big.mark = ","), ")"))
    g <- ggplot(d, aes(year, value, colour = area, group = area, text = tip)) +
      geom_line(data = filter(d, area != "California"), linewidth = 0.9) +
      geom_line(data = filter(d, area == "California"), linewidth = 0.9, linetype = "dashed") +
      geom_point(data = filter(d, !is_small(n)), size = 1.6) +
      geom_point(data = filter(d, is_small(n)), size = 1.6, colour = "#c5cad3") +
      scale_colour_manual(values = c(col_pal, California = grey)) +
      labs(x = NULL, y = "% of degree and transfer students", colour = NULL) +
      theme_minimal(base_size = 11) + theme(legend.position = "top")
    ggplotly(g, tooltip = "text") |> plotly_clean()
  })

  dumbbell <- function(before, after, before_lab, after_lab, state_col) {
    d <- dist_col |> select(short, b = all_of(before), a = all_of(after)) |>
      mutate(short = factor(short, levels = rev(sort(short))))
    st <- state_med(state_col)
    g <- ggplot(d, aes(y = short)) +
      geom_segment(aes(x = b, xend = a, yend = short), colour = "#c5cad3", linewidth = 2, na.rm = TRUE) +
      geom_point(aes(x = b, text = paste0(short, ", ", before_lab, ": ", fmt_val(b, "pct"))),
                 shape = 21, fill = "white", colour = ink, size = 3.5, stroke = 1.2, na.rm = TRUE) +
      geom_point(aes(x = a, text = paste0(short, ", ", after_lab, ": ", fmt_val(a, "pct"))),
                 colour = ink, size = 3.5, na.rm = TRUE) +
      geom_vline(xintercept = st, linetype = "dotted") +
      labs(x = paste0("Hollow: ", before_lab, ". Solid: ", after_lab, ". Dotted: state median ", fmt_val(st, "pct"), "."), y = NULL) +
      theme_minimal(base_size = 11)
    ggplotly(g, tooltip = "text") |> plotly_clean()
  }
  output$ret_plot <- renderPlotly({
    keys <- c(district = "District", clovis = "Clovis", fresno_city = "Fresno City", madera = "Madera", reedley = "Reedley")
    unit <- "students"
    if (input$ret_measure %in% c("dm_success", "dm_retention")) {
      s <- input$ret_measure == "dm_success"
      d <- course_success |> transmute(area, year = paste("fall", fall), v = if (s) success_rate else retention_rate,
                                       k = if (s) succeeded else retained, n = enrollments, rank = NA, of = NA)
      refs <- c(region = "No regional total", state = "California total")
      unit <- "enrollments"
    } else if (input$ret_measure == "persist") {
      d <- persistence |> transmute(area, year, v = pct_persisted, k = persisted, n = students, rank = NA, of = NA)
      refs <- c(region = "Central/Mother Lode total", state = "California total")
    } else {
      d <- retention |> filter(status == input$ret_measure) |>
        transmute(area, year = paste("fall", year), v = rate, k = returning, n = cohort, rank, of)
      refs <- c(region_median = "Central California median", state_median = "California median")
    }
    d <- d |> filter(!is.na(v))
    lines <- bind_rows(lapply(names(keys), function(a) {
      bind_rows(d |> filter(area == a) |> mutate(series = "District or college"),
                d |> filter(area == names(refs)[1]) |> mutate(series = refs[[1]]),
                d |> filter(area == names(refs)[2]) |> mutate(series = refs[[2]])) |>
        mutate(panel = keys[[a]])
    })) |>
      mutate(panel = factor(panel, levels = keys),
             series = factor(series, levels = c("District or college", refs)),
             tip = paste0(panel, ", ", year, ": ", fmt_val(v, "pct"),
                          ifelse(series == "District or college",
                                 paste0(" (", format(k, big.mark = ","), " of ", format(n, big.mark = ","), " ", unit, ")",
                                        ifelse(!is.na(rank), paste0(", rank ", rank, " of ", of), ""),
                                        ifelse(is_small(n), ", fewer than 30 students", "")),
                                 paste0(" (", series, ")"))))
    own <- filter(lines, series == "District or college")
    g <- ggplot(lines, aes(year, v, group = series, colour = series, linetype = series, text = tip)) +
      geom_line(linewidth = 0.8) +
      geom_point(data = filter(own, !is_small(n)), size = 1.8) +
      geom_point(data = filter(own, is_small(n)), size = 1.8, colour = "#c5cad3") +
      facet_wrap(~panel, ncol = 3) +
      scale_colour_manual(values = setNames(c(ink, "#d9822b", grey), c("District or college", refs))) +
      scale_linetype_manual(values = setNames(c("solid", "solid", "dashed"), c("District or college", refs))) +
      scale_y_continuous(labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = NULL, colour = NULL, linetype = NULL) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "top", axis.text.x = element_text(angle = 45, hjust = 1, size = 8))
    ggplotly(g, tooltip = "text") |> layout(legend = list(orientation = "h", y = 1.1)) |> plotly_clean()
  })
  output$grad_plot <- renderPlotly(dumbbell("grad_rate_150_prior", "grad_rate_150", "earlier cohort", "latest cohort", "grad_rate_150"))

  output$earn_plot <- renderPlotly({
    d <- dist_col |>
      select(short, `2017-18` = cte_median_earnings_2018, `2021-22` = cte_median_earnings_2022,
             `2023-24` = cte_median_earnings_2024) |>
      pivot_longer(-short, names_to = "year", values_to = "v") |>
      mutate(tip = paste0(short, ", ", year, ": ", fmt_val(v, "usd")))
    g <- ggplot(d, aes(short, v, fill = year, text = tip)) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75, na.rm = TRUE) +
      scale_fill_manual(values = c("#c9d7e8", "#7ea6cf", ink)) +
      scale_y_continuous(labels = scales::dollar) +
      labs(x = NULL, y = NULL, fill = NULL) +
      theme_minimal(base_size = 11) + theme(legend.position = "top")
    ggplotly(g, tooltip = "text") |> plotly_clean()
  })

  output$survey_plot <- renderPlotly({
    st <- state_med("survey_job_related_2023")
    d <- dist_col |> mutate(tip = paste0(short, ": ", fmt_val(survey_job_related_2023, "pct"),
                                         " of ", survey_n_2023, " respondents"))
    g <- ggplot(d, aes(reorder(short, survey_job_related_2023), survey_job_related_2023, text = tip)) +
      geom_col(aes(fill = is_small(survey_n_2023)), width = 0.6, show.legend = FALSE) +
      scale_fill_manual(values = c(`FALSE` = ink, `TRUE` = "#c5cad3")) +
      geom_text(aes(y = 2, label = fmt_n(survey_n_2023)), hjust = 0, colour = "white", size = 3.2) +
      geom_hline(yintercept = st, linetype = "dotted") +
      coord_flip() +
      labs(x = NULL, y = paste0("% very close or close. Dotted: state median ", fmt_val(st, "pct"))) +
      theme_minimal(base_size = 11)
    ggplotly(g, tooltip = "text") |> plotly_clean()
  })

  output$bench_table <- renderDT({
    rows <- lapply(seq_len(nrow(bench_vars)), function(i) {
      v <- bench_vars$var[i]; f <- bench_vars$fmt[i]
      vals <- setNames(dist_col[[v]], dist_col$short)
      c(Outcome = bench_vars$label[i],
        sapply(c("Clovis", "Fresno City", "Madera", "Reedley"), function(k)
          if (k == "Madera" && grepl("living_wage", v)) "Not reported" else fmt_val(unname(vals[k]), f), USE.NAMES = TRUE),
        `State median` = fmt_val(state_med(v), f))
    })
    emp_keys <- c(Clovis = "clovis", `Fresno City` = "fresno_city", Madera = "madera", Reedley = "reedley")
    e23 <- employment |> filter(year == "23-24")
    ev <- function(a) e23$pct_became_employed[e23$area == a][1]
    rows[[length(rows) + 1]] <- c(Outcome = "Unemployed exiters who became employed, 2023-24 (DataVista; last column is the statewide total)",
      sapply(names(emp_keys), function(k) fmt_val(ev(emp_keys[[k]]), "pct"), USE.NAMES = TRUE),
      `State median` = fmt_val(ev("state"), "pct"))
    datatable(as.data.frame(do.call(rbind, rows), check.names = FALSE),
              rownames = FALSE, options = list(dom = "t", pageLength = 50, ordering = FALSE))
  })

  output$area_table <- renderDT({
    d <- areas |> transmute(
      Area = area,
      Population = format(population, big.mark = ","),
      `Median family income` = fmt_val(median_family_income, "usd"),
      `Below 200% poverty` = fmt_val(pct_below_200_poverty, "pct"),
      `Unemployment 2024` = fmt_val(unemployment_2024, "pct"),
      `Job change 2019-24` = fmt_val(job_change_2019_2024, "pct"),
      `Average wage 2024` = fmt_val(avg_annual_wage_2024, "usd"),
      `New hire wage` = fmt_val(new_hire_annual_wage, "usd"))
    datatable(d, rownames = FALSE, options = list(dom = "t", ordering = FALSE))
  })

  output$emp_plot <- renderPlotly({
    keys <- c(District = "district", Clovis = "clovis", `Fresno City` = "fresno_city", Madera = "madera", Reedley = "reedley")
    pick <- function(a, yrs) { r <- employment |> filter(area == a, year %in% yrs, !is.na(pct_became_employed)) |> arrange(year); if (nrow(r)) r[1, ] else NULL }
    d <- bind_rows(lapply(names(keys), function(k) {
      o <- pick(keys[[k]], c("18-19", "19-20", "20-21")); n <- pick(keys[[k]], "23-24")
      tibble(short = k, b = if (is.null(o)) NA else o$pct_became_employed, by = if (is.null(o)) NA else o$year,
             a = n$pct_became_employed, an = n$unemployed_exiters)
    })) |> mutate(short = factor(short, levels = rev(names(keys))))
    st <- pick("state", "23-24")$pct_became_employed
    rg <- pick("region", "23-24")$pct_became_employed
    g <- ggplot(d, aes(y = short)) +
      geom_segment(aes(x = b, xend = a, yend = short), colour = "#c5cad3", linewidth = 2, na.rm = TRUE) +
      geom_point(aes(x = b, text = paste0(short, ", ", by, ": ", fmt_val(b, "pct"))),
                 shape = 21, fill = "white", colour = ink, size = 3.5, stroke = 1.2, na.rm = TRUE) +
      geom_point(aes(x = a, text = paste0(short, ", 23-24: ", fmt_val(a, "pct"), " of ", format(an, big.mark = ","))),
                 colour = ink, size = 3.5, na.rm = TRUE) +
      geom_vline(xintercept = st, linetype = "dotted") +
      geom_vline(xintercept = rg, linetype = "dashed", colour = "#d9822b") +
      geom_text(aes(x = a, label = fmt_n(an)), nudge_y = 0.3, size = 3, colour = grey) +
      labs(x = paste0("Hollow: 2018-19 (Madera 2020-21). Solid: 2023-24. Dotted: California ", fmt_val(st, "pct"),
                      ". Dashed: Central/Mother Lode ", fmt_val(rg, "pct"), "."), y = NULL) +
      theme_minimal(base_size = 11)
    ggplotly(g, tooltip = "text") |> plotly_clean()
  })

  eq_data <- reactive({
    equity |> filter(metric == input$eq_metric, area == input$eq_area, year == input$eq_year)
  })
  eq_fmt <- reactive(if (input$eq_metric == "cte_earnings") "usd" else "pct")
  output$eq_msg <- renderUI({
    if (input$eq_area == "madera" && input$eq_metric == "cte_living_wage")
      p(class = "text-warning", "Not reported. DataVista shows 0% of Madera CTE leavers at a living wage in every year, which signals a missing value.")
    else if (nrow(eq_data()) == 0)
      p(class = "text-warning", "No data for this choice. Madera reports from 2020-21, Clovis from 2015-16, and only awards reach 2024-25.")
  })
  output$eq_plot <- renderPlotly({
    d <- eq_data(); req(nrow(d) > 0)
    f <- eq_fmt()
    ov <- d$value[d$group_type == "Overall"][1]
    gt_lv <- c("Overall", "Race/ethnicity", "Pell grant", "First generation")
    d <- d |> filter(!is.na(value)) |>
      mutate(group_type = factor(group_type, levels = gt_lv),
             small = is_small(n),
             gap = value - ov,
             tip = paste0(group, ": ", mapply(fmt_val, value, f), ", ", fmt_n(n),
                          ifelse(group_type != "Overall", paste0(", gap ", fmt_gap(gap, f)), ""),
                          ifelse(small, " (fewer than 30 students)", ""))) |>
      arrange(group_type, value) |>
      mutate(group = factor(group, levels = unique(group)))
    g <- ggplot(d, aes(value, group, text = tip)) +
      geom_vline(xintercept = ov, colour = "black") +
      geom_point(aes(colour = small), size = 3.5, show.legend = FALSE) +
      scale_colour_manual(values = c(`FALSE` = ink, `TRUE` = "#c5cad3")) +
      facet_grid(group_type ~ ., scales = "free_y", space = "free_y") +
      scale_x_continuous(labels = if (f == "usd") scales::dollar else function(x) paste0(x, "%")) +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 11) + theme(strip.text.y = element_text(angle = 0, hjust = 0))
    ggplotly(g, tooltip = "text") |> plotly_clean()
  })
  output$eq_table <- renderDT({
    d <- eq_data(); req(nrow(d) > 0)
    f <- eq_fmt(); ov <- d$value[d$group_type == "Overall"][1]
    out <- d |> transmute(Group = group, Type = group_type,
                          Value = ifelse(is.na(value), "Masked", mapply(fmt_val, value, f)),
                          Students = format(n, big.mark = ","),
                          `Gap vs all` = ifelse(group_type == "Overall", "", fmt_gap(value - ov, f)),
                          `Under 30` = ifelse(is_small(n), "yes", ""))
    datatable(out, rownames = FALSE, options = list(dom = "t", pageLength = 50, ordering = FALSE)) |>
      formatStyle(columns = names(out), valueColumns = "Under 30", color = styleEqual("yes", "#8a8f98"))
  })

  output$race_plot <- renderPlotly({
    groups <- c(Hispanic = "hispanic", White = "white", Black = "black", Asian = "asian", Other = "other")
    stu <- student_race |> transmute(short = area, across(all_of(paste0("pct_", groups)))) 
    pop <- areas |> filter(kind != "District") |> transmute(short = paste0(area, " residents"), across(all_of(paste0("pct_", groups))))
    lv <- c(stu$short, pop$short)
    d <- bind_rows(stu, pop) |>
      pivot_longer(-short, names_to = "group", values_to = "pct") |>
      mutate(group = factor(names(groups)[match(sub("pct_", "", group), groups)], levels = names(groups)),
             short = factor(short, levels = rev(lv)),
             tip = paste0(short, ", ", group, ": ", fmt_val(pct, "pct")))
    g <- ggplot(d, aes(short, pct, fill = group, text = tip)) +
      geom_col(width = 0.65) + coord_flip() +
      scale_fill_manual(values = c("#1f5f99", "#9fb4c9", "#d9822b", "#3a9a6b", "#c5cad3")) +
      labs(x = NULL, y = "% of students or residents", fill = NULL) +
      theme_minimal(base_size = 11) + theme(legend.position = "top")
    ggplotly(g, tooltip = "text") |> plotly_clean()
  })
}

shinyApp(ui, server)
