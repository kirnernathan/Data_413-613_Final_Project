# ============================================================
# Breast Cancer Risk Factor Estimates (Shiny)
# ============================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(shiny, tidyverse, scales,shinythemes)
library(shinythemes)
library(tidyverse)
data_RE <- ("Risk_Estimates.csv")  # CSV in the same folder as app.R

# Column with the NUMBER OF CANCER CASES in each row (cancer within one year of the screening mammogram)
Cases_for_each_col <- "cancer_count"

# Column name -> label shown in the app
vars <- c(
  age_group = "Age group",
  race_ethnicity = "Race / ethnicity",
  first_degree_history  = "First-degree relatives with breast cancer",
  age_at_first_birth  = "Age at first childbirth",
  BI_RADS_breast_density = "BI-RADS breast density",
  use_of_hormone_therapy  = "Current hormone therapy",
  menopaus_status = "Menopausal status",
  bmi_range = "BMI range",
  previous_biopsy_or_aspiration = "Previous breast procedure (e.g. biopsy)"
)

## Cleaning up data:

df <- read_csv(data_RE, show_col_types = FALSE)

missing_cols <- setdiff(names(vars), names(df))
if (length(missing_cols) > 0) {
  stop("These columns are missing from the data: ", paste(missing_cols, collapse = ", "))
}

# Use the real weight column if it exists, otherwise every row counts as 1.

if (!"count" %in% names(df)) df$count <- 1
if (!is.null(Cases_for_each_col) && !Cases_for_each_col %in% names(df)) {
  stop("Cases for each collumn '", Cases_for_each_col, "' is not a column in the data.")
}

df <- df %>%
  mutate(across(all_of(names(vars)), ~ as.character(.x))) %>%
  mutate(across(all_of(names(vars)), ~ ifelse(is.na(.x) | .x == "", "Unknown", .x)))

# Sort categories:
ordered_choices <- function(x) {
  u <- unique(as.character(x))
  num <- suppressWarnings(readr::parse_number(u))
  u[order(is.na(num), num, u)]
}

## Helper functions(?)

`%||%` <- function(a, b) if (is.null(a)) b else a

apply_filters <- function(d, sel) {
  for (v in names(sel)) {
    if (!identical(sel[[v]], "All")) d <- d[d[[v]] == sel[[v]], , drop = FALSE]
  }
  d
}

# Wilson-type CI for a proportion (prop.test); returns c(lower, upper)
prop_ci <- function(x, n) {
  if (n <= 0) return(c(NA_real_, NA_real_))
  as.numeric(suppressWarnings(prop.test(round(x), round(n))$conf.int))
}

# Safe label checks: return FALSE if the field is missing or on "All"/"Unknown"
is_yes   <- function(x) isTRUE(identical(x, "Yes"))
is_dense <- function(x) isTRUE(x %in% c("Heterogeneously dense", "Extremely dense"))
has_fam  <- function(x) isTRUE(x %in% c("1 relative", "2 or more relatives"))


# UI
filter_inputs <- lapply(names(vars), function(v) {
  selectInput(
    inputId = v,
    label   = vars[[v]],
    choices = c("All", ordered_choices(df[[v]])),
    selected = "All"
  )
})

ui <- fluidPage(
    uiOutput("theme_ui"),
    checkboxInput("dark_mode", "Dark mode", value = FALSE),
  titlePanel("Breast Cancer Risk Factor Explorer"),
  sidebarLayout(
    sidebarPanel(
      width = 4,
      helpText("Choose the options that describe you. Leave a field on 'All' ",
               "if you don't know/don't want to filter on it."),
      filter_inputs,
      actionButton("Reset", "Reset all", class = "btn-secondary")
    ),
    mainPanel(
      width = 8,
      tabsetPanel(
        tabPanel(
          "Women like you",
          br(),
          uiOutput("summary_box"),
          uiOutput("warning_box"),
          h4("How your profile narrows the group"),
          plotOutput("attrition_plot", height = "330px"),
          p(em("Each bar shows how many women remain after adding one more of your selections."))
        ),
        tabPanel(
          "Compare a factor",
          br(),
          selectInput("compare_var", "Factor to compare",
                      choices = setNames(names(vars), vars), selected = names(vars)[1]),
          plotOutput("dist_plot", height = "380px"),
          p(em("Compares the share of each category among women like you versus all women in the data."))
        ),
        tabPanel(
          "Risk",
          br(),
          uiOutput("risk_box"),
          plotOutput("risk_plot", height = "320px")
        )
      )
    )
  )
)

# ------------------------------------------------------------
# 5. SERVER
# ------------------------------------------------------------
server <- function(input, output, session) {
  output$theme_ui <- renderUI({
    th <- if (isTRUE(input$dark_mode)) "darkly" else "flatly"
    tags$link(rel = "stylesheet", type = "text/css",
              href = shinythemes::shinytheme(th))
  })
  
  
  # Current selections as a named list
  sel <- reactive({
    setNames(lapply(names(vars), function(v) input[[v]] %||% "All"), names(vars))
  })
  
  active <- reactive(Filter(function(s) !identical(s, "All"), sel()))
  
  filtered <- reactive(apply_filters(df, sel()))
  
  grand_total <- sum(df$count)
  total_sim   <- reactive(sum(filtered()$count))
  
  observeEvent(input$reset, {
    for (v in names(vars)) updateSelectInput(session, v, selected = "All")
  })
  
# Tab 1
  output$summary_box <- renderUI({
    n   <- total_sim()
    validate(need(n > 0, "No women in the data match this exact combination. Try setting some fields to 'All'."))
    p   <- n / grand_total
    ci  <- prop_ci(n, grand_total)
    tagList(
      wellPanel(
        h4(paste("Women like you in the data:", format(round(n), big.mark = ","))),
        p(paste0(percent(p, accuracy = 0.01), " of all women in the data ",
                 "(95% CI ", percent(ci[1], accuracy = 0.01), " to ",
                 percent(ci[2], accuracy = 0.01), ").")),
        p(em("These are counts of a screened group, not a risk of cancer."))
      )
    )
  })
  
  output$warning_box <- renderUI({
    n <- total_sim()
    if (n > 0 && n < 100) {
      div(class = "alert alert-warning",
          "Few women match this profile, so any statistics here are unstable. ",
          "Consider setting some fields to 'All'.")
    }
  })
  
  output$attrition_plot <- renderPlot({
    s <- active()
    cur <- df
    out <- tibble(step = "Everyone in the data", n = grand_total)
    for (v in names(s)) {
      cur <- cur[cur[[v]] == s[[v]], , drop = FALSE]
      out <- bind_rows(out, tibble(step = paste0(vars[[v]], ": ", s[[v]]), n = sum(cur$count)))
    }
    out$step <- factor(out$step, levels = rev(out$step))
    ggplot(out, aes(step, n)) +
      geom_col(fill = "#c2185b") +
      geom_text(aes(label = comma(round(n))), hjust = -0.1, size = 3.6) +
      coord_flip() +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.18))) +
      scale_x_discrete(labels = function(x) str_wrap(x, 38)) +
      labs(x = NULL, y = "Women remaining") +
      theme_minimal(base_size = 13)
  })
  
  #Tab 2
  output$dist_plot <- renderPlot({
    v   <- input$compare_var
    sim <- filtered()
    validate(need(sum(sim$count) > 0, "No women match this profile."))
    
    lv <- ordered_choices(df[[v]])
    make <- function(d, label) {
      d %>% group_by(category = .data[[v]]) %>%
        summarise(n = sum(count), .groups = "drop") %>%
        mutate(pct = n / sum(n), group = label)
    }
    plot_df <- bind_rows(make(df, "All women in data"), make(sim, "Women like you")) %>%
      mutate(category = factor(category, levels = lv))
    
    ggplot(plot_df, aes(category, pct, fill = group)) +
      geom_col(position = "dodge") +
      scale_y_continuous(labels = percent) +
      scale_x_discrete(labels = function(x) str_wrap(x, 14)) +
      scale_fill_manual(values = c("All women in data" = "#9e9e9e", "Women like you" = "#c2185b")) +
      labs(x = vars[[v]], y = "Share of group", fill = NULL) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "top")
  })
  
  #Tab 3
  risk_stats <- reactive({
    if (is.null(Cases_for_each_col)) return(NULL)
    sim <- filtered()
    n_all   <- sum(df$count);  c_all <- sum(df[[Cases_for_each_col]])
    n_sim   <- sum(sim$count); c_sim <- sum(sim[[Cases_for_each_col]])
    tibble(
      group = c("Women like you", "All women in data"),
      cases = c(c_sim, c_all),
      n     = c(n_sim, n_all),
      rate  = cases / n,
      lo    = c(prop_ci(c_sim, n_sim)[1], prop_ci(c_all, n_all)[1]),
      hi    = c(prop_ci(c_sim, n_sim)[2], prop_ci(c_all, n_all)[2])
    )
  })
  
  output$risk_box <- renderUI({
    rs <- risk_stats()
    if (is.null(rs)) {
      return(wellPanel(
        h4("Risk estimate not available yet"),
        p("The current data has no cancer outcome column (set Cases_for_each_col), so the app cannot compute a rate."),
        p("To add one, either:"),
        tags$ul(
          tags$li("point Cases_for_each_col at a column with cancer case counts, so the app reports observed rates with confidence intervals, or"),
          tags$li("add a published model (e.g. the Gail model via the BCRA package, or the iCARE package) and show its 5-year and lifetime risk here.")
        )
      ))
    }
    validate(need(rs$n[1] > 0, "No women match this profile."))
    ratio <- rs$rate[1] / rs$rate[2]
    wellPanel(
      h4(paste0("Observed cancer rate among women like you: ", percent(rs$rate[1], accuracy = 0.01))),
      p(em("This is the share of screening exams followed by an invasive or in-situ breast cancer diagnosis within one year. It is not a lifetime or 5-year risk.")),
      p(paste0("95% CI ", percent(rs$lo[1], accuracy = 0.01), " to ", percent(rs$hi[1], accuracy = 0.01),
               ". All women in the data: ", percent(rs$rate[2], accuracy = 0.01), ".")),
      p(paste0("Relative to everyone in the data, that is ", round(ratio, 2), "x."))
    )
  })
  
  output$risk_plot <- renderPlot({
    rs <- risk_stats()
    req(rs)
    req(rs$n[1] > 0)
    ggplot(rs, aes(group, rate, fill = group)) +
      geom_col(width = 0.5) +
      geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15) +
      scale_y_continuous(labels = percent) +
      scale_fill_manual(values = c("Women like you" = "#c2185b", "All women in data" = "#9e9e9e")) +
      labs(x = NULL, y = "Observed rate", fill = NULL) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none")
  })

}

shinyApp(ui, server)