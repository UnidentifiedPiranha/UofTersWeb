library(shiny)
library(ggplot2)

survey_items <- c(
  "'UofTears' describes my experience" = "UofTears_rate",
  "My workload is manageable" = "workload_rate",
  "I have good study-life balance" = "balance_rate",
  "I feel part of the campus community" = "community_rate",
  "University expenses put pressure on me" = "expenses_rate",
  "I get enough sleep" = "sleep_rate",
  "University support is adequate" = "support_rate"
)

campus_factors <- c(
  "Manageable workload" = "workload_rate",
  "Study-life balance" = "balance_rate",
  "Campus belonging" = "community_rate",
  "Financial pressure" = "expenses_rate",
  "Enough sleep" = "sleep_rate",
  "University support" = "support_rate"
)

short_items <- c("'UofTears' experience" = "UofTears_rate", campus_factors)

demographics <- c(
  "CGPA range" = "cgpa_range",
  "Student status" = "student_status",
  "Paid work per week" = "work_group"
)

status_levels <- c("International", "Domestic")
cgpa_levels <- c("Below 2.80", "2.80-3.19", "3.20-3.49", "3.50-4.00", "Not disclosed")
work_levels <- c("0 hours", "1-15 hours", "16+ hours", "Not available")
group_levels <- list(cgpa_range = cgpa_levels, student_status = status_levels, work_group = work_levels)
unknown_group <- c(cgpa_range = "Not disclosed", student_status = "", work_group = "Not available")

response_labels <- c(
  "Strongly disagree", "Disagree", "Partially disagree", "Neutral",
  "Partially agree", "Agree", "Strongly agree"
)
axis_labels <- c("Strongly\ndisagree", "Disagree", "Partially\ndisagree", "Neutral",
                 "Partially\nagree", "Agree", "Strongly\nagree")

campus_blue <- "#1E3765"

mix_colours <- function(from, to, proportion) {
  values <- grDevices::colorRamp(c(from, to))(proportion) / 255
  grDevices::rgb(values[, 1], values[, 2], values[, 3])
}

relative_luminance <- function(rgb_values) {
  rgb_values <- rgb_values / 255
  linear <- ifelse(rgb_values <= 0.04045, rgb_values / 12.92,
                   ((rgb_values + 0.055) / 1.055)^2.4)
  drop(linear %*% c(0.2126, 0.7152, 0.0722))
}

readable_name <- function(labels, code) names(labels)[match(code, labels)]
format_count <- function(n) format(n, trim = TRUE, big.mark = ",")
format_percent <- function(value) sprintf("%.1f%%", 100 * value)

paired_answers <- function(data, x, y) {
  answers <- data.frame(x = data[[x]], y = data[[y]])
  answers[complete.cases(answers), , drop = FALSE]
}

pair_correlations <- function(answers) {
  if (nrow(answers) < 3L || length(unique(answers$x)) < 2L || length(unique(answers$y)) < 2L) {
    return(NULL)
  }
  list(
    spearman = cor(answers$x, answers$y, method = "spearman"),
    pearson = cor(answers$x, answers$y, method = "pearson")
  )
}

correlation_readout <- function(correlations) {
  tagList(
    strong(sprintf("Spearman rank correlation = %.2f.", correlations$spearman)),
    span(sprintf("Supplementary Pearson r = %.2f.", correlations$pearson))
  )
}

survey <- read.csv(
  "Dataset_UofTers_Web.csv",
  colClasses = c(rep("integer", length(survey_items)), rep("character", length(demographics))),
  fileEncoding = "UTF-8"
)

stopifnot(
  identical(names(survey), c(unname(survey_items), "student_status", "cgpa_range", "work_group")),
  nrow(survey) > 0,
  all(vapply(survey[unname(survey_items)], function(x) all(is.na(x) | x %in% 1:7), logical(1)))
)
for (column in names(group_levels)) {
  stopifnot(all(survey[[column]] %in% group_levels[[column]]))
}

total_responses <- nrow(survey)
full_financial_rho <- pair_correlations(paired_answers(survey, "expenses_rate", "UofTears_rate"))$spearman

styles <- "
:root {
  --ink: #142441;
  --muted: #4c5d75;
  --line: #dce4ef;
  --paper: #f3f6fa;
  --accent: #254da4;
  --deep: #1e3765;
}
* { box-sizing: border-box; }
body {
  color: var(--ink);
  background: var(--paper);
  font-family: 'Segoe UI', system-ui, sans-serif;
  font-size: 15px;
  line-height: 1.55;
}
.container-fluid { padding: 0; }
.site-width { width: min(1392px, 100%); padding-inline: 34px; margin-inline: auto; }
.masthead { background: var(--deep); color: #fff; }
.masthead-inner { display: flex; justify-content: space-between; align-items: center; gap: 12px;
  min-height: 64px; border-bottom: 1px solid #ffffff30; }
.brand { display: flex; align-items: center; gap: 10px; font-size: 17px; font-weight: 700; }
.brand-mark { width: 29px; height: 29px; border: 1px solid #88a7e2; border-radius: 8px;
  display: grid; place-items: center; color: #dbe7ff; font-family: Georgia, serif; }
.course { color: #dce7fb; font-size: 13px; text-align: right; }
.hero { background: var(--deep); }
.hero-inner { padding-block: 32px 35px; }
.hero h1 { font-family: Georgia, serif; font-size: clamp(38px, 5.5vw, 68px); font-weight: 400;
  letter-spacing: -0.035em; line-height: 1.08; margin: 0 0 12px; }
.hero p { color: #dfebff; max-width: 680px; margin: 0; font-size: clamp(15px, 2vw, 17px); }
.layout { display: grid; grid-template-columns: 244px minmax(0, 1fr);
  align-items: start; gap: 26px; padding-block: 25px 40px; }
.sidebar, .panel-surface, .reading, .about-surface { background: #fff;
  border: 1px solid var(--line); border-radius: 15px; }
.sidebar { padding: 16px 18px 17px; }
.sidebar summary { display: flex; align-items: center; gap: 9px; list-style: none;
  font-size: 17px; font-weight: 700; cursor: pointer; }
.sidebar summary::-webkit-details-marker { display: none; }
.sidebar summary::after { content: ''; width: 7px; height: 7px; margin: 0 2px 4px auto;
  border-right: 1.5px solid #4d668b; border-bottom: 1.5px solid #4d668b; transform: rotate(45deg); }
.sidebar[open] summary::after { margin-bottom: 0; transform: rotate(225deg); }
.compact-tally { display: none; }
.filter-tally { padding: 9px 11px; margin: 12px 0 14px; background: #eaf0fb; border-radius: 9px;
  color: #24457f; line-height: 1.35; }
.filter-tally strong { font-size: 20px; margin-right: 3px; }
.sidebar .form-group { margin: 0 0 12px; }
.sidebar .shiny-input-checkboxgroup { border-top: 1px solid var(--line); padding-top: 9px; }
.sidebar .control-label { margin-bottom: 4px; }
.sidebar .checkbox { margin: 2px 0; }
.sidebar .checkbox label { padding-block: 1px; }
.reset { background: #fff; border: 1px solid #a7b8d5; color: #25467c;
  font-weight: 600; border-radius: 7px; padding: 6px 10px; }
.reset:hover { background: #eaf0fb; color: #173963; }
.colour-field { margin-bottom: 12px; }
.colour-field label { display: block; margin-bottom: 4px; }
.colour-row { display: flex; flex-wrap: wrap; align-items: center; gap: 7px; }
.colour-row input { width: 42px; height: 32px; padding: 2px 4px; cursor: pointer;
  border: 1px solid #aebdd3; border-radius: 7px; background: #fff; }
.colour-value { font-family: ui-monospace, monospace; font-size: 12px; color: var(--muted); }
.colour-actions { display: flex; flex-wrap: wrap; align-items: center; gap: 9px; margin-top: 6px; }
.colour-apply { padding: 4px 8px; border: 1px solid #1e3765; border-radius: 6px;
  color: #fff; background: #1e3765; font-size: 12px; font-weight: 600; }
.colour-apply:disabled { border-color: var(--line); color: var(--muted); background: #edf1f7; }
.colour-reset { padding: 2px 0; border: 0; background: transparent;
  color: #25467c; font-size: 12px; text-decoration: underline; }
.analysis > .tabbable > .nav-tabs { border: 0; display: flex; flex-wrap: wrap; float: none;
  gap: 5px; padding: 4px; border-radius: 12px; background: #e6ecf5; margin: 0 0 14px; }
.analysis > .tabbable > .nav-tabs > li { float: none; margin: 0; }
.analysis > .tabbable > .nav-tabs > li > a { color: #334762; white-space: normal;
  border: 1px solid transparent; border-radius: 8px; margin: 0; font-weight: 600;
  font-size: 14px; line-height: 1.3; padding: 8px 10px; }
.analysis > .tabbable > .nav-tabs > li.active > a,
.analysis > .tabbable > .nav-tabs > li.active > a:hover {
  background: #fff; border-color: #cfdaeb; color: #244889; box-shadow: 0 1px 3px #182c5412; }
.analysis > .tabbable > .nav-tabs > li > a:hover { background: #f3f6fb; }
.panel-surface, .about-surface { padding: clamp(13px, 2.15vw, 25px); }
.panel-surface h2, .about-surface h2 { margin: 0 0 6px; color: var(--ink);
  font-size: clamp(21px, 2.7vw, 29px); font-weight: 700; letter-spacing: -.022em; }
.panel-surface .lede { margin: 0 0 16px; color: var(--muted); }
.toolbar { display: flex; flex-wrap: wrap; align-items: end; gap: 5px 15px;
  border-block: 1px solid var(--line); background: #f8fafd; padding: 10px 12px; }
.toolbar > div { min-width: 0; max-width: 100%; }
.toolbar .form-group { max-width: 100%; margin: 0; }
.toolbar .radio-inline { padding-bottom: 3px; }
.form-control { border-color: #aebdd3; border-radius: 7px; color: #182b4c; }
.form-control, .selectize-input { min-height: 34px; }
:focus-visible { outline: 2px solid #245cb8; outline-offset: 3px; }
.figure-area { margin-top: 12px; min-width: 0; }
.figure-area .shiny-plot-output img { max-width: 100%; height: auto !important; }
.chart-note { color: var(--muted); font-size: 13px; margin: 0 0 10px; }
.figure-area .shiny-output-error-validation { display: grid; place-content: center;
  padding: 18px; border: 1px dashed #b7c5d9; border-radius: 10px; text-align: center;
  min-height: 120px; height: auto !important; color: #3a4f6c; background: #f8fafd; }
.reading { margin-top: 12px; padding: 13px 15px 3px; background: #f5f8ff; }
.reading h3 { font-size: 15px; font-weight: 750; margin: 0 0 5px; }
.analysis-context { margin: 12px 2px 0; color: var(--muted); font-size: 13px; }
.about-surface { max-width: 840px; }
.about-surface h3 { border-top: 1px solid var(--line); padding-top: 15px;
  font-size: 17px; font-weight: 700; margin: 21px 0 6px; }
.about-surface li { margin-bottom: 6px; }
.question-controls { margin-top: 14px; }
.focus-metrics { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 8px;
  margin-top: 13px; }
.focus-metric { padding: 8px 11px; border-radius: 8px; background: #eef3fb; color: var(--muted); }
.focus-metric strong { display: block; color: var(--ink); font-size: 21px; line-height: 1.15; }
.focus-metric span { display: block; margin-top: 3px; font-size: 12px; }
.focus-charts { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 13px; margin-top: 14px; align-items: start; }
.focus-chart { min-width: 0; border: 1px solid var(--line); border-radius: 10px; padding: 12px; }
.focus-chart h3 { margin: 0 0 5px; color: var(--ink); font-size: 17px; font-weight: 700; }
.focus-chart .chart-note { margin-top: 6px; }
.profile-cards { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 13px; margin-top: 12px; }
.profile-work { grid-column: 1 / -1; }
.profile-denominator { margin-top: 12px; }
.profile-summary { margin: 4px 0 10px; color: var(--muted); }
.profile-bars { list-style: none; padding: 0; margin: 8px 0 0; }
.profile-bar { display: grid; grid-template-columns: 8.5em minmax(0, 1fr) 6.4em;
  gap: 9px; align-items: center; padding: 5px 0; font-size: 13px; }
.profile-track { display: block; height: 10px; border-radius: 5px; background: #edf2fa; }
.profile-fill { display: block; height: 100%; border-radius: inherit; }
.profile-value { text-align: right; white-space: nowrap; font-variant-numeric: tabular-nums; }
@media (max-width: 1050px) {
  .focus-charts { grid-template-columns: minmax(0, 1fr); }
  .profile-cards { grid-template-columns: minmax(0, 1fr); }
}
@media (max-width: 440px) {
  .profile-bar { grid-template-columns: minmax(0, 1fr) auto; row-gap: 4px; }
  .profile-track { grid-row: 2; grid-column: 1 / -1; }
}
.data-details { border-top: 1px solid var(--line); margin-top: 12px; padding-top: 10px; }
.data-details summary { display: list-item; list-style-position: inside;
  cursor: pointer; font-size: 14px; font-weight: 650; color: #284777; }
.data-scroll { max-width: 100%; overflow-x: auto; margin-top: 8px; }
.data-scroll .table { font-size: 13px; color: var(--ink); margin-bottom: 3px; }
.data-scroll .table th { background: #f2f6fc; }
.data-scroll .table td:not(:first-child), .data-scroll .table th:not(:first-child) {
  font-variant-numeric: tabular-nums; text-align: right; }
.pair-key { margin-top: 6px; }
@media (max-width: 865px) {
  .site-width { padding-inline: 15px; }
  .layout { grid-template-columns: minmax(0, 1fr); gap: 12px; padding-top: 14px; }
  .hero-inner { padding-block: 25px 28px; }
  .sidebar { padding: 11px 13px; }
  .sidebar[open] .filter-controls { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr));
    gap: 3px 12px; }
  .sidebar summary { font-size: 16px; }
  .sidebar:not([open]) .compact-tally { display: inline; margin-left: auto; color: var(--muted);
    font-size: 12px; font-weight: 500; white-space: nowrap; }
  .sidebar:not([open]) summary::after { margin-left: 3px; }
  .analysis > .tabbable > .nav-tabs { margin-bottom: 10px; }
}
@media (max-width: 540px) {
  .masthead-inner { min-height: 52px; }
  .course { font-size: 11px; }
  .layout { padding-inline: 10px; }
  .analysis > .tabbable > .nav-tabs > li { flex: 1 0 45%; }
  .analysis > .tabbable > .nav-tabs > li > a { font-size: 12px; height: 100%; }
  .sidebar[open] .filter-controls { grid-template-columns: minmax(0, 1fr); }
  .toolbar { padding: 8px; }
  .toolbar > div { flex-basis: 100%; }
}
"

page_controls <- "
document.addEventListener('DOMContentLoaded', function () {
  const filters = document.getElementById('survey-filters');
  const colour = document.getElementById('chart-colour');
  const colourValue = document.getElementById('chart-colour-value');
  const apply = document.getElementById('apply-chart-colour');
  const reset = document.getElementById('reset-chart-colour');
  let appliedColour = colour.value;
  if (filters && window.matchMedia('(max-width: 865px)').matches) {
    filters.open = false;
  }
  function updatePicker() {
    colourValue.textContent = colour.value.toUpperCase();
    apply.disabled = colour.value === appliedColour;
  }
  function applyColour() {
    if (colour.value !== appliedColour && typeof window.Shiny?.setInputValue === 'function') {
      window.Shiny.setInputValue('chart_colour', colour.value);
      appliedColour = colour.value;
    }
    updatePicker();
  }
  colour.addEventListener('input', updatePicker);
  colour.addEventListener('change', updatePicker);
  apply.addEventListener('click', applyColour);
  reset.addEventListener('click', function () {
    colour.value = colour.defaultValue;
    applyColour();
    colour.focus();
  });
});
"

interpretation <- function(id) {
  div(class = "reading", h3("What this shows"),
      div(`aria-live` = "polite", uiOutput(id)))
}

response_page <- tabPanel(
  "Survey Responses", value = "responses",
  tags$section(
    class = "panel-surface", `aria-labelledby` = "responses-heading",
    h2(id = "responses-heading", "How did students respond?"),
    p(class = "lede", "See how strongly the surveyed students agreed with each statement."),
    div(
      class = "toolbar",
      selectInput("survey_item", "Survey statement", choices = survey_items,
                  width = "360px", selectize = FALSE),
      radioButtons("response_scale", "Y-axis scale", c("Automatic" = "auto", "Set a maximum" = "manual"),
                   inline = TRUE),
      conditionalPanel(
        "input.response_scale === 'manual'",
        numericInput("response_limit", "Y-axis maximum", value = min(30L, total_responses),
                     min = 1, max = total_responses, step = 1, width = "145px")
      )
    ),
    div(class = "figure-area",
        plotOutput("response_plot", height = "308px")),
    div(class = "chart-note", `aria-live` = "polite", textOutput("scale_note")),
    interpretation("response_summary")
  )
)

factor_page <- tabPanel(
  "Campus Life & UofTears", value = "factors",
  tags$section(
    class = "panel-surface", `aria-labelledby` = "factors-heading",
    h2(id = "factors-heading", "What goes with the 'UofTears' experience?"),
    p(class = "lede", "Each cell combines two answers given by the same students."),
    div(
      class = "toolbar",
      selectInput("campus_factor", "Campus life factor", choices = campus_factors,
                  selected = "expenses_rate", width = "235px", selectize = FALSE),
      radioButtons("heat_metric", "Show", c("Student counts" = "count", "Percent within each column" = "percent"),
                   inline = TRUE)
    ),
    div(class = "figure-area", plotOutput("factor_plot", height = "365px")),
    p(class = "chart-note", "For both questions, 1 means strongly disagree, 4 means neutral, and 7 means strongly agree. Spearman compares the ranks of paired ratings. The supplementary Pearson r describes their linear association on the original scale."),
    interpretation("factor_summary"),
    p(class = "analysis-context",
      sprintf("In the original full-sample analysis, financial pressure had the largest positive Spearman rank correlation with 'UofTears' agreement (%.2f). The chart and reading above reflect your current filters.", full_financial_rho))
  )
)

group_page <- tabPanel(
  "Compare Student Groups", value = "groups",
  tags$section(
    class = "panel-surface", `aria-labelledby` = "groups-heading",
    h2(id = "groups-heading", "How did student groups compare?"),
    p(class = "lede", "Box plots showing how 'UofTears' ratings varied within each group. The large dots mark the group averages."),
    div(class = "toolbar",
        selectInput("group_by", "Compare by", choices = demographics,
                    width = "240px", selectize = FALSE)),
    div(class = "figure-area", plotOutput("group_plot", height = "300px")),
    p(class = "chart-note", "Each box spans the middle half of ratings and its dark line marks the median. Small dots show unusually low or high ratings beyond the whiskers. The dashed line marks neutral (4). Each n counts valid answers."),
    interpretation("group_summary"),
    p(class = "analysis-context",
      strong("Full-sample EDA."),
      "Of the three one-way ANOVAs, only CGPA range showed a statistically significant difference in mean agreement (p = 0.003). Average agreement generally fell as CGPA rose. The p-values were 0.124 for student status and 0.329 for weekly paid work. Only 7 students reported working 16+ hours per week. The chart reflects your current filters.")
  )
)

question_page <- tabPanel(
  "Explore Questions", value = "questions",
  tags$section(
    class = "panel-surface", `aria-labelledby` = "questions-heading",
    h2(id = "questions-heading", "Explore every survey question"),
    p(class = "lede", "Explore how students answered and who took part in the survey."),
    div(
      class = "toolbar",
        radioButtons("question_view", "View", c("One question" = "focus", "All distributions" = "all",
                                            "Compare two questions" = "pair", "Student profile" = "profile"),
                     inline = TRUE)
    ),
    conditionalPanel(
      "input.question_view === 'focus'",
      div(
        class = "toolbar question-controls",
        selectInput("focus_question", "Survey statement", choices = survey_items,
                    width = "355px", selectize = FALSE),
        selectInput("focus_group", "Group box plots by", choices = c(demographics, "All selected students" = "pooled"),
                    selected = "student_status", width = "190px", selectize = FALSE),
        selectInput("focus_units", "Bar chart units", choices = c("Students" = "count", "Percent" = "percent"),
                    width = "150px", selectize = FALSE)
      ),
      uiOutput("focus_overview"),
      div(
        class = "focus-charts",
        tags$section(
          class = "focus-chart", `aria-labelledby` = "focus-bars-heading",
          h3(id = "focus-bars-heading", "Response distribution"),
          div(class = "figure-area", plotOutput("focus_bars", height = "284px"))
        ),
        tags$section(
          class = "focus-chart", `aria-labelledby` = "focus-boxes-heading",
          h3(id = "focus-boxes-heading", "Ratings by group"),
          div(class = "figure-area", plotOutput("focus_boxes", height = "284px")),
          p(class = "chart-note",
            "The dark line marks the median and the box covers the middle half of ratings. Larger dots below each box show ratings given by more students.")
        )
      ),
      interpretation("focus_summary"),
      tags$details(
        class = "data-details",
        tags$summary("Group statistics and exact response counts"),
        uiOutput("focus_group_counts")
      )
    ),
    conditionalPanel(
      "input.question_view === 'all'",
      div(class = "figure-area", plotOutput("question_distributions", height = "auto")),
      p(class = "chart-note", "Each bar counts students who selected that score. The same count scale is used across all seven charts."),
      tags$details(
        class = "data-details",
        tags$summary("Exact response counts by question"),
        uiOutput("question_counts")
      ),
      tags$details(
        class = "data-details",
        tags$summary("Student status, CGPA and paid work counts"),
        uiOutput("demographic_counts")
      )
    ),
    conditionalPanel(
      "input.question_view === 'pair'",
      div(
        class = "toolbar question-controls",
        selectInput("pair_x", "Horizontal axis (X)", choices = short_items,
                    selected = "expenses_rate", width = "250px", selectize = FALSE),
        selectInput("pair_y", "Vertical axis (Y)", choices = short_items,
                    selected = "UofTears_rate", width = "250px", selectize = FALSE)
      ),
      div(class = "figure-area", plotOutput("pair_plot", height = "380px")),
      p(class = "chart-note pair-key", "A larger dot means more students gave that exact pair of scores. The dashed line, when shown, is a linear fit to the original 1-7 scores. Spearman compares the ranks of paired ratings. The supplementary Pearson r describes their linear association on the original scale."),
      interpretation("pair_summary"),
      tags$details(
        class = "data-details",
        tags$summary("Exact counts for each pair of scores"),
        uiOutput("pair_counts")
      )
    ),
    conditionalPanel("input.question_view === 'profile'", uiOutput("student_profile")),
    conditionalPanel(
      "input.question_view !== 'profile'",
      p(class = "analysis-context", "A rating of 1 means strongly disagree, 4 means neutral, and 7 means strongly agree.")
    )
  )
)

about_page <- tabPanel(
  "About the Survey", value = "about",
  tags$section(
    class = "about-surface", `aria-labelledby` = "about-heading",
    h2(id = "about-heading", "About the Survey"),
    p(sprintf("Group UofTers collected %s responses from students enrolled in STA304H5 at the University of Toronto Mississauga during the Fall 2026 semester. The survey used a seven-point agreement scale and asked students about their agreement with the 'UofTears' nickname and certain aspects of university life.", total_responses)),
    h3("Who the results describe"),
    p("The study proposal describes a Google Forms survey conducted on this STA304H5 class. It should be known that students voluntarily responded and so this is not a true random sample of the entire class. The findings are based solely on the respondents and should be generalized with caution."),
    h3("How the data was prepared"),
    tags$ul(
      tags$li("The website keeps the CGPA ranges used in the questionnaire. Five students chose not to disclose their CGPA."),
      tags$li("Paid work is grouped into 0, 1-15, and 16+ hours per week. One reported value of 100 hours was treated as unavailable for work-hour comparisons. The student's other answers were retained."),
      tags$li("Students with unavailable work hours or undisclosed CGPA remain in the survey and campus-life analyses when their filter options are selected."),
      tags$li("The website data omits the identifiers used for course verification.")
    ),
    h3("How to interpret the patterns"),
    p("Both two-question views report Spearman rank correlation as the main measure and Pearson r as a supplement. The group chart shows averages and the spread of ratings in the sample. An average based on a small group can change a great deal if only a few answers change.")
  )
)

ui <- fluidPage(
  title = "Is 'UofTears' Real?",
  tags$head(
    tags$meta(charset = "utf-8"),
    tags$meta(name = "description", content = "Explore the Fall 2026 STA304H5 survey on student life and the 'UofTears' nickname."),
    tags$style(HTML(styles)),
    tags$script(HTML(page_controls))
  ),
  tags$header(
    class = "masthead",
    div(class = "site-width masthead-inner",
        div(class = "brand", span(class = "brand-mark", `aria-hidden` = "true", "U"), "Group UofTers"),
        span(class = "course", "STA304H5 | Fall 2026")),
    div(class = "hero",
        div(class = "site-width hero-inner",
            h1("Is 'UofTears' Real?"),
            p("Does this nickname describe students' experiences while attending the University of Toronto? Explore what one STA304H5 class reported about this statement.")))
  ),
  tags$main(
    class = "site-width layout",
    tags$aside(
      `aria-label` = "Survey filters and chart colour",
      tags$details(
        id = "survey-filters", class = "sidebar", open = NA,
        tags$summary("Filter responses",
                     textOutput("compact_filter_count", inline = TRUE, container = span) |>
                       tagAppendAttributes(class = "compact-tally")),
        div(class = "filter-tally", `aria-live` = "polite", uiOutput("filter_count")),
        div(
          class = "filter-controls",
          div(
            class = "colour-field",
            tags$label(`for` = "chart-colour", "Chart colour"),
            div(
              class = "colour-row",
              tags$input(id = "chart-colour", type = "color", value = campus_blue),
              span(id = "chart-colour-value", class = "colour-value", campus_blue)
            ),
            div(
              class = "colour-actions",
              tags$button(id = "apply-chart-colour", type = "button", class = "colour-apply",
                          disabled = NA, "Apply colour"),
              tags$button(id = "reset-chart-colour", type = "button", class = "colour-reset",
                          `aria-label` = "Reset chart colour to U of T Blue", "Reset blue")
            )
          ),
          checkboxGroupInput("status_filter", "Student status", choices = status_levels,
                             selected = status_levels),
          checkboxGroupInput("cgpa_filter", "CGPA range", choices = cgpa_levels,
                             selected = cgpa_levels),
          checkboxGroupInput("work_filter", "Paid work per week", choices = work_levels,
                             selected = work_levels)
        ),
        actionButton("reset_filters", "Reset filters", class = "reset")
      )
    ),
    div(class = "analysis",
        tabsetPanel(id = "view", response_page, factor_page, group_page, question_page, about_page))
  )
)

chart_theme <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      text = element_text(colour = "#142441"),
      axis.text = element_text(colour = "#3b4d67"),
      axis.title = element_text(colour = "#253a58", face = "bold"),
      axis.title.x = element_text(margin = margin(t = 9)),
      axis.title.y = element_text(margin = margin(r = 9)),
      plot.title = element_text(size = rel(1.13), face = "bold", margin = margin(b = 8)),
      plot.title.position = "plot",
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#e6ecf4", linewidth = 0.35),
      plot.margin = margin(8, 7, 5, 4)
    )
}

chart_title <- function(title, width) {
  paste(strwrap(title, width = if (width < 460) 37 else 66), collapse = "\n")
}

count_table <- function(headers, rows, description) {
  div(
    class = "data-scroll", tabindex = "0", role = "region", `aria-label` = description,
    tags$table(
      class = "table table-condensed table-bordered",
      tags$thead(tags$tr(lapply(headers, function(label) tags$th(scope = "col", label)))),
      tags$tbody(lapply(rows, function(row) tags$tr(
        tags$th(scope = "row", row[[1]]), lapply(row[-1], tags$td)
      )))
    )
  )
}

profile_chart <- function(title, id, counts, colour, outline, summary = NULL, extra_class = NULL) {
  shares <- as.integer(counts) / sum(counts)
  tags$section(
    class = paste(c("focus-chart", extra_class), collapse = " "), `aria-labelledby` = id,
    h3(id = id, title),
    summary,
    tags$ul(
      class = "profile-bars",
      lapply(seq_along(counts), function(i) {
        fill_style <- NULL
        if (counts[i] > 0L) {
          fill_style <- sprintf("width:%.3f%%;background:%s;border:1px solid %s;",
                                shares[i] * 100, colour, outline)
        }
        tags$li(
          class = "profile-bar",
          span(names(counts)[i]),
          span(class = "profile-track", `aria-hidden` = "true",
               if (!is.null(fill_style)) span(class = "profile-fill", style = fill_style)),
          span(class = "profile-value", paste0(format_count(counts[i]), " (", format_percent(shares[i]), ")"))
        )
      })
    )
  )
}

server <- function(input, output, session) {
  no_matches <- "No students match these filters. Select at least one option in each filter or reset the filters."

  filtered <- reactive({
    include <- survey$student_status %in% input$status_filter &
      survey$cgpa_range %in% input$cgpa_filter &
      survey$work_group %in% input$work_filter
    survey[include, , drop = FALSE]
  })

  observeEvent(input$reset_filters, {
    updateCheckboxGroupInput(session, "status_filter", selected = status_levels)
    updateCheckboxGroupInput(session, "cgpa_filter", selected = cgpa_levels)
    updateCheckboxGroupInput(session, "work_filter", selected = work_levels)
  })

  chart_colour <- reactive({
    colour <- input$chart_colour
    if (is.null(colour) || !grepl("^#[[:xdigit:]]{6}$", colour)) return(campus_blue)
    colour
  })

  chart_outline <- reactive({
    colour <- chart_colour()
    luminance <- relative_luminance(t(grDevices::col2rgb(colour)))
    if (luminance >= 0.36) mix_colours(colour, "#111A2D", 0.60) else colour
  })

  heat_colours <- reactive({
    colour <- chart_colour()
    c(
      mix_colours("#FFFFFF", colour, 0.10),
      mix_colours("#FFFFFF", colour, 0.53),
      mix_colours(colour, "#111A2D", 0.17),
      mix_colours(colour, "#111A2D", 0.76)
    )
  })

  output$filter_count <- renderUI({
    tagList(strong(format_count(nrow(filtered()))), "of", format_count(total_responses), "responses")
  })
  output$compact_filter_count <- renderText({
    sprintf("%s of %s", format_count(nrow(filtered())), format_count(total_responses))
  })
  outputOptions(output, "compact_filter_count", suspendWhenHidden = FALSE)

  responses <- reactive({
    item <- req(input$survey_item)
    scores <- filtered()[[item]]
    scores <- scores[!is.na(scores)]
    list(scores = scores, counts = tabulate(scores, nbins = 7L),
         label = readable_name(survey_items, item))
  })

  plot_limit <- reactive({
    if (!identical(input$response_scale, "manual")) return(NULL)
    limit <- input$response_limit
    if (is.null(limit) || !is.finite(limit) || limit < 1 || limit > total_responses || limit != floor(limit)) {
      return(NA_real_)
    }
    limit
  })

  output$response_plot <- renderPlot({
    current <- responses()
    validate(
      need(nrow(filtered()) > 0, no_matches),
      need(length(current$scores) > 0, "No valid answers to this statement in the selected responses.")
    )
    limit <- plot_limit()
    validate(need(is.null(limit) || !is.na(limit),
                  sprintf("Enter a whole-number Y-axis maximum from 1 to %s.", total_responses)))
    width <- session$clientData$output_response_plot_width
    chart_size <- if (width < 420) 9 else 11
    bars <- data.frame(score = 1:7, count = current$counts)
    upper <- if (is.null(limit)) max(1, max(bars$count) * 1.18) else limit
    bars$label_y <- ifelse(bars$count < upper * 0.85, bars$count, NA_real_)
    ticks <- if (is.null(limit)) {
      scales_breaks <- pretty(c(0, upper), n = 5)
      scales_breaks[scales_breaks == floor(scales_breaks)]
    } else {
      unique(c(round(seq(0, upper, length.out = 5)), upper))
    }

    ggplot(bars, aes(score, count)) +
      geom_col(width = 0.72, fill = chart_colour(), colour = chart_outline(), linewidth = 0.4) +
      geom_text(aes(y = label_y, label = count), vjust = -0.55,
                colour = "#263c60", size = if (width < 420) 2.85 else 3.3, na.rm = TRUE) +
      scale_x_continuous(breaks = 1:7, labels = axis_labels, expand = expansion(add = 0.48)) +
      scale_y_continuous(breaks = ticks, expand = expansion(mult = 0)) +
      coord_cartesian(ylim = c(0, upper)) +
      labs(title = chart_title(current$label, width), x = "Agreement with the statement", y = "Students") +
      chart_theme(chart_size) +
      theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = rel(0.88)))
  }, res = 96,
  alt = "Bar chart showing the number of students who chose each of the seven agreement levels.")

  output$scale_note <- renderText({
    limit <- plot_limit()
    if (is.null(limit) || is.na(limit) || !any(responses()$counts > limit)) return("")
    paste("The selected axis maximum cuts off part of the chart.",
          "The interpretation uses all valid responses.")
  })

  output$response_summary <- renderUI({
    current <- responses()
    n <- length(current$scores)
    if (nrow(filtered()) == 0) return(p(no_matches))
    if (n == 0) return(p("No selected students have a valid answer to this statement."))

    agree <- sum(current$scores >= 5L)
    modes <- which(current$counts == max(current$counts))
    most_common <- paste(shQuote(response_labels[modes], type = "cmd"), collapse = ", ")
    mode_sentence <- if (length(modes) == 1L) "The most common answer was" else "The most common answers were"
    p(
      "Of the", strong(format_count(n)), if (n == 1L) "student who answered," else "students who answered,",
      strong(paste0(format_count(agree), " (", format_percent(agree / n), ")")),
      "chose 5-7, meaning they partially agreed, agreed, or strongly agreed.",
      mode_sentence, paste0(most_common, ".")
    )
  })

  paired <- reactive({
    factor_code <- req(input$campus_factor)
    answers <- paired_answers(filtered(), factor_code, "UofTears_rate")
    list(data = answers, label = readable_name(campus_factors, factor_code),
         correlations = pair_correlations(answers))
  })

  output$factor_plot <- renderPlot({
    current <- paired()
    validate(
      need(nrow(filtered()) > 0, no_matches),
      need(nrow(current$data) > 0, "No selected students answered both questions.")
    )
    width <- session$clientData$output_factor_plot_width
    counts <- table(factor(current$data$x, levels = 1:7),
                    factor(current$data$y, levels = 1:7))
    tiles <- expand.grid(campus = 1:7, experience = 1:7)
    tiles$count <- as.integer(counts)
    tiles$denominator <- rowSums(counts)[tiles$campus]
    is_percent <- identical(input$heat_metric, "percent")

    if (is_percent) {
      tiles$value <- ifelse(tiles$denominator > 0, tiles$count / tiles$denominator, NA_real_)
      tiles$label <- ifelse(is.na(tiles$value), "-", sprintf("%.0f%%", 100 * tiles$value))
      fill_max <- 1
      legend_title <- "Column share"
      legend_breaks <- seq(0, 1, by = 0.25)
      legend_labels <- function(x) sprintf("%.0f%%", 100 * x)
    } else {
      tiles$value <- tiles$count
      tiles$label <- as.character(tiles$count)
      fill_max <- max(tiles$count)
      legend_title <- "Students"
      legend_breaks <- unique(round(seq(0, fill_max, length.out = 5)))
      legend_labels <- function(x) format(x, trim = TRUE)
    }
    gradient <- heat_colours()
    fractions <- ifelse(is.na(tiles$value), 0, tiles$value / fill_max)
    tile_rgb <- grDevices::colorRamp(gradient, space = "Lab")(fractions)
    tiles$dark_fill <- relative_luminance(tile_rgb) < 0.179

    ggplot(tiles, aes(campus, experience)) +
      geom_tile(aes(fill = value), colour = "#ffffff", linewidth = 0.65) +
      geom_text(aes(label = label, colour = dark_fill), size = if (width < 420) 2.85 else 3.5) +
      scale_colour_manual(values = c(`FALSE` = "#000000", `TRUE` = "#ffffff"), guide = "none") +
      scale_fill_gradientn(
        colours = gradient, name = legend_title, limits = c(0, fill_max),
        breaks = legend_breaks, labels = legend_labels, na.value = "#f1f2f5"
      ) +
      scale_x_continuous(breaks = 1:7, expand = expansion(add = 0.025)) +
      scale_y_continuous(breaks = 1:7, expand = expansion(add = 0.025)) +
      labs(title = chart_title(paste(current$label, "and 'UofTears' agreement"), width),
           x = paste(current$label, "rating"), y = "'UofTears' agreement rating") +
      chart_theme(if (width < 420) 9 else 11) +
      guides(fill = guide_colourbar(title.position = "top", direction = "horizontal",
                                    barwidth = grid::unit(95, "pt"), barheight = grid::unit(7, "pt"))) +
      theme(panel.grid.major = element_blank(), legend.position = "bottom",
            legend.margin = margin(1, 0, 0, 0), legend.title = element_text(size = rel(0.9)))
  }, res = 96,
  alt = "Heatmap of paired campus-life and 'UofTears' ratings, with a number in each square.")

  output$factor_summary <- renderUI({
    current <- paired()
    n <- nrow(current$data)
    if (nrow(filtered()) == 0) return(p(no_matches))
    if (n == 0) return(p("No selected students answered both questions."))
    coverage <- paste(format_count(n), if (n == 1L) "student answered" else "students answered", "both questions.")
    correlations <- current$correlations
    if (is.null(correlations)) {
      return(p(coverage, "There are too few paired answers or too little variation to describe a correlation."))
    }

    rho <- correlations$spearman
    if (round(rho, 2) == 0) {
      direction <- "There is little upward or downward pattern in these answers."
    } else {
      agreement <- if (rho > 0) "higher" else "lower"
      direction <- sprintf("Higher ratings for %s tended to go with %s agreement with 'UofTears'.",
                           tolower(current$label), agreement)
    }
    p(coverage, correlation_readout(correlations), direction,
      "A pattern in these survey answers does not tell us what caused it.")
  })

  grouped <- reactive({
    column <- req(input$group_by)
    current <- filtered()
    label <- current[[column]]
    keep <- !is.na(current$UofTears_rate) & label != unknown_group[[column]]
    scores <- split(
      current$UofTears_rate[keep],
      factor(label[keep], levels = group_levels[[column]]),
      drop = TRUE
    )
    groups <- data.frame(
      group = names(scores),
      n = unname(lengths(scores)),
      mean = unname(vapply(scores, mean, numeric(1)))
    )
    list(data = groups, scores = scores, label = readable_name(demographics, column), excluded = sum(!keep))
  })

  output$group_plot <- renderPlot({
    current <- grouped()
    validate(
      need(nrow(filtered()) > 0, no_matches),
      need(nrow(current$data) > 0, "No selected students have a known group and a valid 'UofTears' answer.")
    )
    width <- session$clientData$output_group_plot_width
    groups <- current$data
    axis_text <- paste0(groups$group, "  (n = ", groups$n, ")")
    groups$axis_name <- factor(axis_text, levels = rev(axis_text))
    groups$mean_label <- sprintf("%.2f", groups$mean)
    groups$label_hjust <- ifelse(groups$mean < 1.5, 0, ifelse(groups$mean > 6.5, 1, 0.5))
    observations <- data.frame(
      axis_name = rep(groups$axis_name, groups$n),
      rating = unlist(current$scores, use.names = FALSE)
    )

    ggplot(observations, aes(rating, axis_name)) +
      geom_vline(xintercept = 4, linetype = "dashed", colour = "#75849e", linewidth = 0.65) +
      geom_boxplot(orientation = "y", width = 0.32, linewidth = 0.55,
                   fill = mix_colours(chart_colour(), "#ffffff", 0.84), colour = chart_outline(),
                   outlier.size = 1.4, outlier.alpha = 0.85) +
      geom_point(data = groups, aes(x = mean), size = if (width < 420) 3.2 else 4.0,
                 shape = 21, fill = chart_colour(),
                 colour = chart_outline(), stroke = 0.55) +
      geom_text(data = groups, aes(x = mean, label = mean_label, hjust = label_hjust),
                nudge_y = 0.23, vjust = 0,
                size = if (width < 420) 2.9 else 3.55, colour = "#182d52") +
      scale_x_continuous(breaks = 1:7, expand = expansion(add = 0.12)) +
      scale_y_discrete(expand = expansion(add = 0.65)) +
      coord_cartesian(xlim = c(1, 7)) +
      labs(title = chart_title(paste("'UofTears' agreement by", current$label), width),
           x = "'UofTears' agreement rating (1-7)", y = current$label) +
      chart_theme(if (width < 420) 9 else 11)
  }, res = 96,
  alt = "Box plots showing the spread of 'UofTears' ratings by group, with a large dot for each mean and a valid answer count for each group.")

  output$group_summary <- renderUI({
    current <- grouped()
    groups <- current$data
    if (nrow(filtered()) == 0) return(p(no_matches))
    if (nrow(groups) == 0) {
      return(p("No selected students have a known group and a valid 'UofTears' answer for this comparison."))
    }

    n_valid <- sum(groups$n)
    shown <- sprintf("%s used in the chart.",
                     if (n_valid == 1L) "1 valid answer was" else paste(format_count(n_valid), "valid answers were"))
    excluded <- ""
    if (current$excluded == 1L) {
      excluded <- " One selected response lacked a known group or a valid answer for this comparison."
    } else if (current$excluded > 1L) {
      excluded <- paste("", format_count(current$excluded),
                        "selected responses lacked a known group or a valid answer for this comparison.")
    }
    if (nrow(groups) == 1L) {
      return(p(paste0(shown, excluded), sprintf("%s averaged %.2f out of 7.",
                                               groups$group, groups$mean),
               "Select another group to make a comparison."))
    }

    means <- round(groups$mean, 2)
    if (all(means == means[1])) {
      comparison <- sprintf("All shown groups averaged %.2f out of 7.", means[1])
    } else {
      top <- paste(groups$group[means == max(means)], collapse = ", ")
      bottom <- paste(groups$group[means == min(means)], collapse = ", ")
      comparison <- sprintf("The highest shown average was %.2f (%s) and the lowest was %.2f (%s) out of 7.",
                            max(means), top, min(means), bottom)
    }
    p(paste0(shown, excluded), comparison,
      "An average based on only a few students can change substantially with a few different answers.")
  })

  focus_answers <- reactive({
    current <- filtered()
    item <- req(input$focus_question)
    answers <- current[[item]]
    list(data = current[!is.na(answers), , drop = FALSE], scores = answers[!is.na(answers)])
  })

  focus_groups <- reactive({
    current <- focus_answers()
    field <- req(input$focus_group)
    if (field == "pooled") {
      categories <- "All selected"
      groups <- rep(categories, length(current$scores))
    } else {
      categories <- group_levels[[field]]
      groups <- current$data[[field]]
    }
    split(current$scores, factor(groups, levels = categories), drop = TRUE)
  })

  output$focus_overview <- renderUI({
    scores <- focus_answers()$scores
    if (!length(scores)) return(NULL)
    values <- c(format_count(length(scores)), sprintf("%g / 7", median(scores)),
                format_percent(mean(scores >= 5L)))
    labels <- c("Valid responses", "Median rating", "Agreement (5-7)")
    div(
      class = "focus-metrics",
      lapply(seq_along(labels), function(i) {
        div(class = "focus-metric", strong(values[i]), span(labels[i]))
      })
    )
  })

  output$focus_summary <- renderUI({
    scores <- focus_answers()$scores
    if (nrow(filtered()) == 0) return(p(no_matches))
    if (!length(scores)) return(p("No selected students have a valid rating for this statement."))
    n <- length(scores)
    agree <- mean(scores >= 5L)
    disagree <- mean(scores <= 3L)
    leaning <- if (agree > disagree) "more students agreed than disagreed" else if (agree < disagree) "more students disagreed than agreed" else "as many students agreed as disagreed"
    p(
      sprintf("For \"%s\", %s:", readable_name(survey_items, input$focus_question), leaning),
      strong(format_percent(agree)), "chose 5-7 (some level of agreement) and",
      strong(format_percent(disagree)), sprintf("chose 1-3 (some level of disagreement), out of %s valid %s.",
                                                 format_count(n), if (n == 1L) "answer" else "answers"),
      sprintf("The middle answer (median) was %g out of 7.", median(scores)),
      "The box plots show whether the selected groups answered differently."
    )
  })

  output$focus_bars <- renderPlot({
    scores <- focus_answers()$scores
    validate(
      need(nrow(filtered()) > 0, no_matches),
      need(length(scores) > 0, "No selected students have a valid rating for this statement.")
    )
    width <- session$clientData$output_focus_bars_width
    counts <- data.frame(rating = 1:7, responses = tabulate(scores, nbins = 7L))
    is_percent <- identical(input$focus_units, "percent")
    if (is_percent) {
      counts$height <- counts$responses / length(scores)
      counts$label <- format_percent(counts$height)
      tick_labels <- function(values) sprintf("%.0f%%", 100 * values)
      tick_breaks <- waiver()
      axis_title <- "Percent of valid responses"
    } else {
      counts$height <- counts$responses
      counts$label <- as.character(counts$responses)
      tick_labels <- waiver()
      tick_breaks <- function(limits) {
        at <- pretty(limits, n = 4)
        at[at >= 0 & floor(at) == at]
      }
      axis_title <- "Students"
    }

    ggplot(counts, aes(rating, height)) +
      geom_col(data = counts[counts$responses > 0, , drop = FALSE],
               width = 0.70, fill = chart_colour(), colour = chart_outline(), linewidth = 0.35) +
      geom_text(aes(label = label), vjust = -0.45, colour = "#263c60",
                size = if (width < 380) 2.55 else 3.1) +
      scale_x_continuous(breaks = 1:7, expand = expansion(add = 0.5)) +
      scale_y_continuous(breaks = tick_breaks, labels = tick_labels, expand = expansion(mult = c(0, 0.18))) +
      labs(x = "Agreement rating (1-7)", y = axis_title) +
      chart_theme(if (width < 420) 9 else 10) +
      theme(panel.grid.major.x = element_blank())
  }, res = 96,
  alt = "Bar chart with a count or percentage for each of the seven agreement ratings.")

  output$focus_boxes <- renderPlot({
    groups <- focus_groups()
    validate(
      need(nrow(filtered()) > 0, no_matches),
      need(length(groups) > 0, "No selected students have a valid rating for this statement.")
    )
    width <- session$clientData$output_focus_boxes_width
    group_names <- paste0(names(groups), " (n = ", lengths(groups), ")")
    observations <- data.frame(
      group = factor(rep(group_names, lengths(groups)), levels = rev(group_names)),
      rating = unlist(groups, use.names = FALSE)
    )
    dots <- as.data.frame(table(observations), responseName = "students")
    dots$rating <- as.integer(as.character(dots$rating))
    dots <- dots[dots$students > 0, , drop = FALSE]

    ggplot(observations, aes(rating, group)) +
      geom_vline(xintercept = 4, linetype = "dashed", colour = "#8291a8", linewidth = 0.45) +
      geom_boxplot(orientation = "y", width = 0.34, outlier.shape = NA,
                   fill = mix_colours("#FFFFFF", chart_colour(), 0.20), colour = "#263852",
                   linewidth = 0.55, position = position_nudge(y = 0.11)) +
      geom_point(data = dots, aes(size = students), shape = 21, fill = chart_colour(),
                 colour = chart_outline(), stroke = 0.35, position = position_nudge(y = -0.24)) +
      scale_size_area(max_size = if (width < 420) 4.4 else 5.2, guide = "none") +
      scale_x_continuous(breaks = 1:7, limits = c(0.7, 7.3), expand = expansion()) +
      scale_y_discrete(expand = expansion(add = 0.62)) +
      labs(x = "Agreement rating (1-7)", y = NULL) +
      chart_theme(if (width < 420) 9 else 10) +
      theme(panel.grid.major.y = element_blank())
  }, res = 96,
  alt = "Box plots of the selected rating by group, with dots showing the frequency of exact scores.")

  output$focus_group_counts <- renderUI({
    groups <- focus_groups()
    if (nrow(filtered()) == 0) return(p(no_matches))
    if (!length(groups)) return(p("No selected students have a valid rating for this statement."))
    rows <- lapply(names(groups), function(group) {
      scores <- groups[[group]]
      quartiles <- unname(quantile(scores, c(0.25, 0.75)))
      c(group, length(scores), median(scores), sprintf("%g to %g", quartiles[1], quartiles[2]),
        tabulate(scores, nbins = 7L))
    })
    count_table(c("Group", "Valid", "Median", "Middle 50%", 1:7), rows,
                "Sample size, quartiles and number of responses at each rating by group")
  })

  question_bins <- reactive({
    current <- filtered()
    do.call(rbind, lapply(seq_along(short_items), function(i) {
      values <- current[[short_items[[i]]]]
      data.frame(item = names(short_items)[i], score = 1:7,
                 students = tabulate(values, nbins = 7L))
    }))
  })

  question_columns <- reactive({
    width <- req(session$clientData$output_question_distributions_width)
    if (width >= 760) return(3L)
    if (width >= 485) return(2L)
    1L
  })

  output$question_distributions <- renderPlot({
    validate(need(nrow(filtered()) > 0, no_matches))
    panels <- question_bins()
    panels$item <- factor(panels$item, levels = names(short_items))
    columns <- question_columns()

    ggplot(panels, aes(score, students)) +
      geom_col(width = 0.70, fill = chart_colour(), colour = chart_outline(), linewidth = 0.35) +
      geom_text(aes(label = students), colour = "#253a58", vjust = -0.45, size = 2.65) +
      facet_wrap(vars(item), ncol = columns, axes = "all", axis.labels = "all_x") +
      scale_x_continuous(breaks = 1:7, expand = expansion(add = 0.48)) +
      scale_y_continuous(
        breaks = function(limits) {
          at <- pretty(limits, n = 4)
          at[at >= 0 & floor(at) == at]
        },
        expand = expansion(mult = c(0, 0.16))
      ) +
      labs(x = "Agreement rating (1-7)", y = "Students") +
      chart_theme(if (columns == 1L) 9 else 10) +
      theme(
        panel.grid.major.x = element_blank(),
        panel.spacing = grid::unit(13, "pt"),
        strip.text = element_text(face = "bold", hjust = 0, margin = margin(b = 4)),
        strip.background = element_rect(fill = "#f1f5fb", colour = NA)
      )
  }, height = function() ceiling(length(short_items) / question_columns()) * 154 + 48, res = 96,
  alt = "Seven response distributions, one per agreement statement. An exact count table is available below.")

  output$question_counts <- renderUI({
    n <- nrow(filtered())
    if (n == 0) return(p(no_matches))
    panels <- question_bins()
    bins <- split(panels$students, factor(panels$item, levels = names(short_items)))
    rows <- lapply(seq_along(bins), function(i) {
      counts <- bins[[i]]
      c(names(survey_items)[i], counts, sum(counts), n - sum(counts))
    })
    count_table(c("Survey statement", 1:7, "Valid", "Missing"), rows,
                "Number of responses for each rating, by survey statement")
  })

  profile_counts <- reactive({
    current <- filtered()
    lapply(names(group_levels), function(column) {
      table(factor(current[[column]], levels = group_levels[[column]]))
    }) |>
      setNames(names(group_levels))
  })

  output$demographic_counts <- renderUI({
    if (nrow(filtered()) == 0) return(p(no_matches))
    rows <- lapply(c("student_status", "cgpa_range", "work_group"), function(column) {
      counts <- profile_counts()[[column]]
      lapply(seq_along(counts), function(i) {
        c(readable_name(demographics, column), names(counts)[i], as.integer(counts[i]))
      })
    })
    count_table(c("Measure", "Group", "Students"), do.call(c, rows), "Demographic group counts")
  })

  output$student_profile <- renderUI({
    n <- nrow(filtered())
    if (n == 0) return(div(class = "reading", p(no_matches)))

    counts <- profile_counts()
    work <- counts$work_group
    no_work <- as.integer(work["0 hours"])
    worked <- sum(work[c("1-15 hours", "16+ hours")])
    work_known <- no_work + worked
    colour <- chart_colour()
    outline <- chart_outline()
    work_summary <- "Work hours are unavailable for the selected students."
    if (work_known > 0) {
      work_summary <- sprintf(
        "%s of %s with known work hours (%s) reported paid work. %s reported zero hours.",
        format_count(worked), format_count(work_known), format_percent(worked / work_known),
        format_count(no_work)
      )
    }
    cgpa_summary <- sprintf(
      "%s of %s selected students disclosed their CGPA range.",
      format_count(n - counts$cgpa_range["Not disclosed"]), format_count(n)
    )
    tagList(
      p(class = "chart-note profile-denominator",
        sprintf("Bar percentages use all %s selected %s.", format_count(n),
                if (n == 1L) "student" else "students")),
      div(
        class = "profile-cards",
        profile_chart("Paid work per week", "profile-work-heading", work, colour, outline,
                      p(class = "profile-summary", work_summary), "profile-work"),
        profile_chart("CGPA range", "profile-cgpa-heading", counts$cgpa_range, colour, outline,
                      p(class = "profile-summary", cgpa_summary)),
        profile_chart("Student status", "profile-status-heading", counts$student_status, colour, outline)
      )
    )
  })

  selected_pair <- reactive({
    x <- req(input$pair_x)
    y <- req(input$pair_y)
    distinct_items <- x != y
    answers <- paired_answers(filtered(), x, y)
    possibilities <- table(
      factor(answers$x, levels = 1:7), factor(answers$y, levels = 1:7),
      dnn = c("x", "y")
    )
    correlations <- if (distinct_items) pair_correlations(answers)
    trend <- NULL
    if (!is.null(correlations)) {
      trend <- data.frame(x = range(answers$x))
      trend$y <- predict(lm(y ~ x, data = answers), newdata = trend)
    }
    list(
      distinct_items = distinct_items, counts = possibilities, n = nrow(answers),
      x_label = readable_name(short_items, x), y_label = readable_name(short_items, y),
      correlations = correlations, trend = trend
    )
  })

  same_question <- "Choose a different question for each axis to compare two responses."
  no_pairs <- "No selected students have a valid response to both questions."

  output$pair_plot <- renderPlot({
    current <- selected_pair()
    validate(
      need(nrow(filtered()) > 0, no_matches),
      need(current$distinct_items, same_question),
      need(current$n > 0, no_pairs)
    )
    width <- session$clientData$output_pair_plot_width
    points <- as.data.frame(current$counts, responseName = "students")
    points$x <- as.integer(points$x)
    points$y <- as.integer(points$y)
    points <- points[points$students > 0, , drop = FALSE]
    sizes <- unique(round(seq(1, max(points$students), length.out = 4)))
    plot <- ggplot(points, aes(x, y))
    if (!is.null(current$trend)) {
      plot <- plot + geom_line(data = current$trend, colour = chart_outline(),
                               linetype = "dashed", linewidth = 0.65)
    }

    plot +
      geom_point(aes(size = students), shape = 21, fill = chart_colour(),
                 colour = chart_outline(), stroke = 0.55, alpha = 0.9) +
      scale_size_area(name = "Students", max_size = 9, breaks = sizes,
                      limits = c(0, max(points$students))) +
      scale_x_continuous(breaks = 1:7) +
      scale_y_continuous(breaks = 1:7) +
      coord_cartesian(xlim = c(0.7, 7.3), ylim = c(0.7, 7.3), expand = FALSE) +
      labs(x = paste(current$x_label, "(1-7)"), y = paste(current$y_label, "(1-7)")) +
      chart_theme(if (width < 420) 9 else 11) +
      theme(legend.position = "bottom")
  }, res = 96,
  alt = "Scatter plot of two agreement scores. Larger dots represent more students, and a dashed line shows the fitted linear trend when available.")

  output$pair_summary <- renderUI({
    current <- selected_pair()
    if (nrow(filtered()) == 0) return(p(no_matches))
    if (!current$distinct_items) return(p(same_question))
    if (current$n == 0) return(p(no_pairs))
    coverage <- paste(format_count(current$n),
                      if (current$n == 1L) "student answered" else "students answered", "both questions.")
    correlations <- current$correlations
    if (is.null(correlations)) {
      return(p(coverage, "There are too few paired answers or too little variation to describe a correlation."))
    }
    rho <- correlations$spearman
    direction <- "There is little upward or downward pattern in these answers."
    if (round(rho, 2) != 0) {
      direction <- sprintf(
        "Higher scores on the horizontal axis tended to go with %s scores on the vertical axis.",
        if (rho > 0) "higher" else "lower"
      )
    }
    p(coverage, correlation_readout(correlations), direction,
      "A pattern in these survey answers does not tell us what caused it.")
  })

  output$pair_counts <- renderUI({
    current <- selected_pair()
    if (nrow(filtered()) == 0) return(p(no_matches))
    if (!current$distinct_items) return(p(same_question))
    if (current$n == 0) return(p(no_pairs))

    rows <- lapply(1:7, function(y) c(y, as.integer(current$counts[, y])))
    tagList(
      p(class = "chart-note pair-key",
        paste0("Rows show ", current$y_label, " (Y). Columns show ", current$x_label, " (X).")),
      count_table(c("Y score / X score", 1:7), rows, "Number of responses for each pair of scores")
    )
  })
}

shinyApp(ui = ui, server = server)
