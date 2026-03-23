suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(tidyverse)
  library(scales)
})

results_dir <- file.path(getwd(), "results")
fig_dir <- file.path(results_dir, "figures")

data_path <- file.path(results_dir, "analysis_output_with_adjusted_metric.csv")
if (!file.exists(data_path)) {
  fallback_path <- file.path(results_dir, "simulated_learning_data.csv")
  if (!file.exists(fallback_path)) {
    stop("Missing data files. Run scripts/01_simulate_data.R and scripts/02_analysis_case.R first.")
  }
  df <- readr::read_csv(fallback_path, show_col_types = FALSE)
  if (!"gain" %in% names(df)) df <- df %>% mutate(gain = post_score - baseline_score)
  if (!"group" %in% names(df)) df <- df %>% mutate(group = if_else(treatment == 1, "Treatment", "Control"))
  if (!"adjusted_gain" %in% names(df)) {
    bias_adjust_model <- lm(gain ~ theta, data = df %>% filter(treatment == 0))
    df <- df %>%
      mutate(
        expected_gain_no_treatment = predict(bias_adjust_model, newdata = df),
        adjusted_gain = gain - expected_gain_no_treatment
      )
  }
} else {
  df <- readr::read_csv(data_path, show_col_types = FALSE)
}

if (!"group" %in% names(df)) df <- df %>% mutate(group = if_else(treatment == 1, "Treatment", "Control"))
if (!"gain" %in% names(df)) df <- df %>% mutate(gain = post_score - baseline_score)

executive_summary_path <- file.path(results_dir, "executive_summary.csv")
if (file.exists(executive_summary_path)) {
  exec_tbl <- readr::read_csv(executive_summary_path, show_col_types = FALSE)
} else {
  exec_tbl <- tibble(
    metric = c("Naive post-score gap", "Average gain (control)", "Average gain (treatment)"),
    value = c(
      mean(df$post_score[df$treatment == 1]) - mean(df$post_score[df$treatment == 0]),
      mean(df$gain[df$treatment == 0]),
      mean(df$gain[df$treatment == 1])
    )
  )
}

het_tbl <- df %>%
  group_by(ability_group) %>%
  summarise(
    mean_true_effect = mean(true_effect, na.rm = TRUE),
    mean_adjusted_gain = mean(adjusted_gain, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

kpi_lookup <- setNames(exec_tbl$value, exec_tbl$metric)
naive_gap <- unname(kpi_lookup[["Naive post-score gap"]])
did_est <- unname(kpi_lookup[["Gain DID estimate"]])
rdd_est <- unname(kpi_lookup[["RDD local treatment estimate"]])
true_est <- unname(kpi_lookup[["Mean estimated true effect"]])

plot_df <- df %>%
  group_by(group) %>%
  summarise(
    Baseline = mean(baseline_score, na.rm = TRUE),
    Post = mean(post_score, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(Baseline, Post), names_to = "time", values_to = "score")

ui <- dashboardPage(
  dashboardHeader(title = "Causal Measurement Case"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("chart-line")),
      menuItem("Causal Results", tabName = "causal", icon = icon("flask")),
      menuItem("Segments", tabName = "segments", icon = icon("users")),
      menuItem("Measurement", tabName = "measurement", icon = icon("gauge-high")),
      menuItem("Artifacts", tabName = "artifacts", icon = icon("folder-open"))
    )
  ),
  dashboardBody(
    tags$head(tags$style(HTML('
      .content-wrapper, .right-side { background-color: #f7f7f7; }
      .small-box h3 { font-size: 28px; }
      .metric-note { font-size: 14px; color: #555; margin-top: 8px; }
      .story-card { background: white; border-radius: 8px; padding: 16px; margin-bottom: 16px; box-shadow: 0 1px 3px rgba(0,0,0,0.08); }
      .artifact-img { width: 100%; border-radius: 6px; border: 1px solid #ddd; margin-bottom: 12px; }
    '))),
    tabItems(
      tabItem(
        tabName = "overview",
        fluidRow(
          valueBoxOutput("vb1", width = 3),
          valueBoxOutput("vb2", width = 3),
          valueBoxOutput("vb3", width = 3),
          valueBoxOutput("vb4", width = 3)
        ),
        fluidRow(
          box(width = 7, title = "Business framing", status = "primary", solidHeader = TRUE,
              p("Question: Does product use causally improve student outcomes, or do naive metrics simply reflect selection bias?"),
              p("This case demonstrates how a measurement scientist can move from descriptive analysis to decision-grade causal evidence."),
              tags$div(class = "metric-note", "Recommended interview message: naive score gains are directionally useful but not decision-safe.")
          ),
          box(width = 5, title = "Executive summary", status = "info", solidHeader = TRUE,
              tableOutput("executive_table"))
        ),
        fluidRow(
          box(width = 12, title = "Pre/Post trend by group", status = "primary", solidHeader = TRUE,
              plotOutput("didPlot", height = 360))
        )
      ),
      tabItem(
        tabName = "causal",
        fluidRow(
          box(width = 6, title = "Regression discontinuity view", status = "primary", solidHeader = TRUE,
              plotOutput("rddScatter", height = 360)),
          box(width = 6, title = "Adjusted gain distribution", status = "primary", solidHeader = TRUE,
              plotOutput("adjustedGainPlot", height = 360))
        ),
        fluidRow(
          box(width = 12, title = "How to explain the result", status = "warning", solidHeader = TRUE,
              HTML("<ul>
                <li>Naive post-score gaps can be misleading because stronger students are more likely to adopt the product.</li>
                <li>DID gives a more credible average treatment effect by focusing on score change rather than level differences.</li>
                <li>RDD adds local causal evidence near a threshold where assignment is plausibly quasi-random.</li>
              </ul>"))
        )
      ),
      tabItem(
        tabName = "segments",
        fluidRow(
          box(width = 6, title = "Treatment effect heterogeneity", status = "primary", solidHeader = TRUE,
              plotOutput("hetPlot", height = 360)),
          box(width = 6, title = "Segment summary", status = "info", solidHeader = TRUE,
              tableOutput("segment_table"))
        )
      ),
      tabItem(
        tabName = "measurement",
        fluidRow(
          box(width = 6, title = "Metric recommendation", status = "success", solidHeader = TRUE,
              p(HTML("<b>Adjusted Learning Gain</b> = Post − Baseline − Expected Gain given ability")),
              p("This metric reduces bias from user mix and creates a more decision-useful scoreboard."),
              p("Recommended use cases:"),
              tags$ul(
                tags$li("Product impact monitoring"),
                tags$li("Segment-level prioritization"),
                tags$li("Metric governance and stakeholder reporting")
              )
          ),
          box(width = 6, title = "Portfolio / interview framing", status = "success", solidHeader = TRUE,
              p("What this demonstrates:"),
              tags$ul(
                tags$li("Measurement framework design"),
                tags$li("Bias detection and causal inference"),
                tags$li("User-segment insight generation"),
                tags$li("Translation of analysis into product decisions")
              )
          )
        )
      ),
      tabItem(
        tabName = "artifacts",
        fluidRow(
          box(width = 6, title = "Generated figures", status = "primary", solidHeader = TRUE,
              imageOutput("artifact1"),
              imageOutput("artifact2")),
          box(width = 6, title = "Generated figures", status = "primary", solidHeader = TRUE,
              imageOutput("artifact3"),
              imageOutput("artifact4"))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  output$vb1 <- renderValueBox({
    valueBox(sprintf("%0.2f", naive_gap), "Naive gap", icon = icon("chart-column"), color = "light-blue")
  })
  output$vb2 <- renderValueBox({
    valueBox(sprintf("%0.2f", did_est), "DID estimate", icon = icon("wave-square"), color = "green")
  })
  output$vb3 <- renderValueBox({
    valueBox(sprintf("%0.2f", rdd_est), "RDD estimate", icon = icon("arrows-to-dot"), color = "yellow")
  })
  output$vb4 <- renderValueBox({
    valueBox(sprintf("%0.2f", true_est), "Mean true effect", icon = icon("bullseye"), color = "purple")
  })

  output$executive_table <- renderTable({
    exec_tbl %>% mutate(value = round(value, 2))
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$didPlot <- renderPlot({
    ggplot(plot_df, aes(x = time, y = score, group = group)) +
      geom_line(linewidth = 1) +
      geom_point(size = 3) +
      labs(x = NULL, y = "Average score") +
      theme_minimal(base_size = 13)
  })

  output$rddScatter <- renderPlot({
    bandwidth <- 8
    rdd_df <- df %>% filter(abs(running) <= bandwidth)
    ggplot(rdd_df, aes(x = baseline_score, y = post_score)) +
      geom_point(alpha = 0.20) +
      geom_vline(xintercept = 50, linetype = "dashed") +
      labs(x = "Baseline score", y = "Post score") +
      theme_minimal(base_size = 13)
  })

  output$adjustedGainPlot <- renderPlot({
    ggplot(df, aes(x = adjusted_gain, fill = group)) +
      geom_histogram(alpha = 0.45, bins = 40, position = "identity") +
      labs(x = "Adjusted gain", y = "Count") +
      theme_minimal(base_size = 13)
  })

  output$hetPlot <- renderPlot({
    ggplot(df, aes(x = theta, y = true_effect)) +
      geom_point(alpha = 0.12) +
      geom_smooth(se = FALSE) +
      labs(x = "Latent ability", y = "True treatment effect") +
      theme_minimal(base_size = 13)
  })

  output$segment_table <- renderTable({
    het_tbl %>% mutate(across(where(is.numeric), ~ round(.x, 2)))
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$artifact1 <- renderImage({ list(src = file.path(fig_dir, "did_trend.png"), contentType = "image/png", alt = "DID trend") }, deleteFile = FALSE)
  output$artifact2 <- renderImage({ list(src = file.path(fig_dir, "rdd_plot.png"), contentType = "image/png", alt = "RDD plot") }, deleteFile = FALSE)
  output$artifact3 <- renderImage({ list(src = file.path(fig_dir, "heterogeneous_effect.png"), contentType = "image/png", alt = "Heterogeneous effect") }, deleteFile = FALSE)
  output$artifact4 <- renderImage({ list(src = file.path(fig_dir, "adjusted_gain_distribution.png"), contentType = "image/png", alt = "Adjusted gain distribution") }, deleteFile = FALSE)
}

shinyApp(ui, server)
