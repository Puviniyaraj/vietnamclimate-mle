# app.R
# STS3409 Computational Statistics — ASEAN Climate MLE Studio (Central Vietnam, 1960–2014)

library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(plotly)

source("R/mle_core.R")

# --- 1. Load & Validate Dataset ---
climate_df <- read.csv("data/central_vietnam_clean.csv", stringsAsFactors = FALSE)
climate_df$Date <- as.Date(climate_df$Date)
if ("Wind_ms" %in% names(climate_df)) {
  names(climate_df)[names(climate_df) == "Wind_ms"] <- "wind_ms"
}
climate_df$MonthName <- factor(month.abb[climate_df$Month], levels = month.abb)

VAR_CHOICES <- c(
  "Precipitation (mm/day)" = "Precip_mm",
  "Air Temperature (°C)"   = "Temp_C",
  "Wind Speed (m/s)"       = "wind_ms",
  "Solar Radiation (W/m²)" = "Solar_Wm2"
)

VAR_UNITS <- c(
  Precip_mm = "mm/day",
  Temp_C    = "°C",
  wind_ms   = "m/s",
  Solar_Wm2 = "W/m²"
)

DIST_CHOICES <- c(
  "Gamma (shape α, rate β)"    = "gamma",
  "Weibull (shape k, scale λ)" = "weibull",
  "Normal (mean μ, sd σ)"      = "normal"
)

# --- 2. Polished Scientific Theme & Custom CSS ---
app_theme <- bs_theme(
  version = 5,
  bootswatch = "zephyr",
  primary = "#0B3C5D",
  secondary = "#328CC1",
  success = "#1D8348",
  info = "#1F618D",
  warning = "#D9822B",
  danger = "#C0392B",
  base_font = font_google("Inter"),
  heading_font = font_google("Plus Jakarta Sans"),
  code_font = font_google("JetBrains Mono")
)

custom_css <- tags$head(tags$style(HTML("
  body { background-color: #F0F4F8; color: #102A43; }
  .navbar {
    background: linear-gradient(90deg, #092C48 0%, #0B3C5D 55%, #165B88 100%) !important;
    box-shadow: 0 3px 14px rgba(9, 44, 72, 0.22);
    padding-top: 0.6rem;
    padding-bottom: 0.6rem;
  }
  .navbar-brand { font-weight: 700; font-size: 1.08rem; letter-spacing: -0.01em; }
  .navbar-nav .nav-link { font-weight: 500; font-size: 0.92rem; padding-left: 0.85rem !important; padding-right: 0.85rem !important; }
  .sidebar {
    background: #FFFFFF !important;
    border-right: 1px solid #D9E2EC;
    box-shadow: 2px 0 10px rgba(16, 42, 67, 0.03);
  }
  .card {
    border: 1px solid #E2E8F0;
    border-radius: 14px;
    box-shadow: 0 4px 16px rgba(16, 42, 67, 0.05);
    margin-bottom: 16px;
    background: #FFFFFF;
    overflow: visible !important;
  }
  .card-body { overflow: visible !important; }
  .card-header {
    background: linear-gradient(180deg, #FFFFFF 0%, #F8FAFC 100%);
    border-bottom: 1px solid #E2E8F0;
    font-weight: 700;
    font-size: 0.94rem;
    color: #0B3C5D;
    border-radius: 14px 14px 0 0 !important;
    padding: 0.72rem 1.05rem;
  }
  .bslib-value-box {
    border-radius: 14px !important;
    border: 1px solid rgba(255,255,255,0.18);
    box-shadow: 0 6px 16px rgba(11, 60, 93, 0.10);
  }
  .hero-strip {
    background: linear-gradient(135deg, #FFFFFF 0%, #EBF4FA 100%);
    border-left: 5px solid #0B3C5D;
    border-radius: 12px;
    padding: 12px 18px;
    margin-bottom: 16px;
    box-shadow: 0 2px 8px rgba(16, 42, 67, 0.04);
  }
  .rationale-card {
    background: #F8FAFC;
    border-left: 4px solid #328CC1;
    border-radius: 8px;
    padding: 12px 15px;
    margin-bottom: 12px;
    font-size: 0.91rem;
    line-height: 1.55;
  }
  table.table { font-size: 0.89rem; margin-bottom: 0; }
  table.table thead th {
    background-color: #EBF2F7;
    color: #0B3C5D;
    font-weight: 700;
    border-bottom: 2px solid #BCCCDC;
  }
")))

ui <- page_navbar(
  title = tags$span(
    bs_icon("globe-asia-australia", class = "me-2"),
    "ASEAN Climate MLE Studio · Central Vietnam"
  ),
  theme = app_theme,
  header = custom_css,
  inverse = TRUE,
  fillable = FALSE,
  
  sidebar = sidebar(
    width = 300,
    title = tags$span(bs_icon("sliders2-vertical", class = "me-1"), " Experiment Controls"),
    selectInput("var", "1. Climate Variable (4 Available):", choices = VAR_CHOICES, selected = "Precip_mm"),
    selectInput("dist", "2. Candidate Distribution:", choices = DIST_CHOICES, selected = "gamma"),
    selectInput(
      "subset_mode", "3. Temporal Stratification (i.i.d. Control):",
      choices = c(
        "Typhoon / Wet Season (Sep–Dec)" = "Typhoon / Wet (Sep-Dec)",
        "Drier Season (Jan–Aug)"         = "Drier Season (Jan-Aug)",
        "Annual Block Maxima (1960–2014)" = "annual_max",
        "All Daily Observations (Raw)"   = "all"
      ),
      selected = "Typhoon / Wet (Sep-Dec)"
    ),
    selectInput(
      "era", "4. Multi-Decadal Climate Era:",
      choices = c(
        "Full 55-Year Record (1960–2014)" = "all",
        "Early Baseline (1960–1987)"      = "1960-1987 (Early)",
        "Recent Warming Era (1988–2014)"  = "1988-2014 (Recent)"
      ),
      selected = "all"
    ),
    sliderInput("conf_level", "5. Confidence Level (1 − α):", min = 0.90, max = 0.99, value = 0.95, step = 0.01),
    hr(),
    div(
      class = "small text-muted",
      tags$div(class = "mb-1", bs_icon("database-fill-check", class = "text-primary"), strong(" Source:"), " NASA Earthdata GLDAS-2.0"),
      tags$div(class = "mb-1", bs_icon("geo-alt-fill", class = "text-danger"), strong(" Region:"), " Central Vietnam (1960–2014)"),
      tags$div(class = "mb-2", bs_icon("calendar-range", class = "text-success"), strong(" Volume:"), " 55 Years (n = 20,089 days)"),
      tags$div(class = "p-2 rounded bg-light border",
               bs_icon("lightbulb-fill", class = "text-warning"),
               " Tip: Compare ", strong("Annual Block Maxima"), " vs. ", strong("Typhoon Season"), " on Tab 3 to observe asymmetric Profile Likelihood CIs.")
    )
  ),
  
  # =========================================================================
  # TAB 1: DATA EXPLORER
  # =========================================================================
  nav_panel(
    title = "1. Data Explorer",
    icon = bs_icon("graph-up-arrow"),
    div(
      class = "hero-strip d-flex justify-content-between align-items-center flex-wrap",
      div(
        tags$h5(class = "mb-1 fw-bold text-primary", "Exploratory Climatology & Temporal Dependency Check"),
        tags$span(class = "small text-muted", "Inspecting 55 years of daily NASA GLDAS records across Central Vietnam's monsoon regimes.")
      ),
      uiOutput("active_badge")
    ),
    layout_columns(
      fill = FALSE,
      value_box(
        title = "Sample Size (n)",
        value = textOutput("vb_n"),
        showcase = bs_icon("calendar3"),
        theme = "primary"
      ),
      value_box(
        title = "Sample Mean ± SD",
        value = textOutput("vb_mean_sd"),
        showcase = bs_icon("bullseye"),
        theme = "info"
      ),
      value_box(
        title = "Skewness / Wet-Day %",
        value = textOutput("vb_skew_wet"),
        showcase = bs_icon("droplet-half"),
        theme = "warning"
      ),
      value_box(
        title = "Lag-1 Autocorrelation (ρ₁)",
        value = textOutput("vb_acf1"),
        showcase = bs_icon("activity"),
        theme = "secondary"
      )
    ),
    layout_columns(
      col_widths = c(8, 4),
      card(
        min_height = "390px",
        card_header("Historical Time Series & Rolling Annual Trend (1960–2014)"),
        plotlyOutput("ts_plot", height = "330px")
      ),
      card(
        min_height = "390px",
        card_header("Monsoon vs. Drier Regime Boxplot"),
        plotlyOutput("season_box", height = "330px")
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        min_height = "360px",
        card_header("Monthly Climatological Cycle (Mean & 90th Percentile Extremes)"),
        plotlyOutput("monthly_profile", height = "300px")
      ),
      card(
        min_height = "360px",
        card_header("Sample Autocorrelation Function (ACF Lags 1–20: i.i.d. Check)"),
        plotlyOutput("acf_plot", height = "300px")
      )
    )
  ),
  
  # =========================================================================
  # TAB 2: MLE ENGINE
  # =========================================================================
  nav_panel(
    title = "2. MLE Engine",
    icon = bs_icon("cpu-fill"),
    uiOutput("support_banner"),
    layout_columns(
      fill = FALSE,
      value_box(
        title = "Maximized Log-Likelihood l(θ̂)",
        value = textOutput("vb_ll"),
        showcase = bs_icon("reception-4"),
        theme = "primary"
      ),
      value_box(
        title = "Numerical Optimizer",
        value = textOutput("vb_conv"),
        showcase = bs_icon("check-circle-fill"),
        theme = "success"
      ),
      value_box(
        title = "Score Root Norm ||∇l(θ̂)||∞",
        value = textOutput("vb_score"),
        showcase = bs_icon("crosshair2"),
        theme = "info"
      ),
      value_box(
        title = "Model Selection (AIC / BIC)",
        value = textOutput("vb_aic_bic"),
        showcase = bs_icon("trophy-fill"),
        theme = "warning"
      )
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("MLE Parameter Estimates, Score Roots & Interval Comparison"),
        tableOutput("mle_table"),
        tags$hr(class = "my-2"),
        tags$div(
          class = "small text-muted px-2 pb-1",
          bs_icon("info-circle"), " ",
          strong("Score Root Verification: "),
          "Analytical gradient ∇l(θ̂) ≈ 0 confirms a true stationary maximum. Compare symmetric Wald CIs against asymmetric Profile Likelihood CIs."
        )
      ),
      card(
        card_header("Climatological & Statistical Justification"),
        uiOutput("clim_notes")
      )
    ),
    card(
      card_header("Candidate Distribution Benchmark — Ranked by AIC, BIC & Kolmogorov–Smirnov Fit"),
      tableOutput("model_comp_table")
    )
  ),
  
  # =========================================================================
  # TAB 3: LIKELIHOOD SURFACES
  # =========================================================================
  nav_panel(
    title = "3. Likelihood Surfaces",
    icon = bs_icon("layers-fill"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        min_height = "510px",
        card_header(
          class = "d-flex justify-content-between align-items-center",
          tags$span(bs_icon("compass-fill"), " Joint Log-Likelihood Surface l(θ₁, θ₂)"),
          radioButtons("surf_type", NULL, choices = c("2D Contour + Wilks Region" = "contour", "3D Surface" = "surface"), inline = TRUE)
        ),
        plotlyOutput("ll_surface_plot", height = "440px")
      ),
      card(
        min_height = "510px",
        card_header(
          class = "d-flex justify-content-between align-items-center",
          tags$span(bs_icon("bounding-box-circles"), " Profile Log-Likelihood Curve (Asymmetry Check)"),
          radioButtons("prof_param", NULL, choices = c("Parameter 1" = 1, "Parameter 2" = 2), inline = TRUE)
        ),
        plotlyOutput("prof_plot", height = "440px")
      )
    )
  ),
  
  # =========================================================================
  # TAB 4: INFERENCE & DIAGNOSTICS
  # =========================================================================
  nav_panel(
    title = "4. Inference & Diagnostics",
    icon = bs_icon("clipboard2-pulse-fill"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Observed Fisher Information Matrix I(θ̂) = −∇²l(θ̂)"),
        tableOutput("fisher_table"),
        tags$div(class = "small text-muted px-2 pb-1", "Measures local curvature at the MLE peak; larger curvature yields tighter parameter precision.")
      ),
      card(
        card_header("Asymptotic Covariance Matrix Cov(θ̂) = I(θ̂)⁻¹"),
        tableOutput("vcov_table"),
        tags$div(class = "small text-muted px-2 pb-1", "Diagonal elements equal Var(θ̂ᵢ) = SE(θ̂ᵢ)²; off-diagonals show parameter estimation covariance.")
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        min_height = "380px",
        card_header("1. Empirical Histogram + Fitted MLE Density Overlay"),
        plotlyOutput("pdf_overlay_plot", height = "320px")
      ),
      card(
        min_height = "380px",
        card_header("2. Empirical vs. Theoretical CDF Overlay"),
        plotlyOutput("cdf_plot", height = "320px")
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        min_height = "380px",
        card_header("3. Theoretical vs. Empirical Q-Q Goodness-of-Fit Plot"),
        plotlyOutput("qq_plot", height = "320px")
      ),
      card(
        min_height = "380px",
        card_header("4. PIT Residual Uniformity Check U = F̂(X) ~ Uniform(0,1)"),
        plotlyOutput("pit_plot", height = "320px")
      )
    )
  )
)

server <- function(input, output, session) {
  
  # --- 1. Reactive Filtered Dataset ---
  filtered_data <- reactive({
    df <- climate_df
    if (input$era != "all") {
      df <- df[df$Era == input$era, , drop = FALSE]
    }
    if (input$subset_mode %in% c("Typhoon / Wet (Sep-Dec)", "Drier Season (Jan-Aug)")) {
      df <- df[df$Season == input$subset_mode, , drop = FALSE]
    } else if (input$subset_mode == "annual_max") {
      df <- df %>%
        group_by(Year) %>%
        summarise(
          Date      = max(Date),
          Season    = first(Season),
          Era       = first(Era),
          Precip_mm = max(Precip_mm, na.rm = TRUE),
          Temp_C    = max(Temp_C, na.rm = TRUE),
          wind_ms   = max(wind_ms, na.rm = TRUE),
          Solar_Wm2 = max(Solar_Wm2, na.rm = TRUE),
          .groups   = "drop"
        )
    }
    validate(need(nrow(df) >= 10, "Not enough observations for this filter combination."))
    df
  })
  
  # --- 2. Primary MLE Fit + Profile Curves ---
  mle_results <- reactive({
    df <- filtered_data()
    x <- df[[input$var]]
    fit <- tryCatch(
      fit_mle_2p(x, dist = input$dist, conf_level = input$conf_level),
      error = function(e) validate(need(FALSE, paste("MLE optimization failed:", e$message)))
    )
    prof1 <- profile_curve_2p(fit, param_idx = 1L, conf_level = input$conf_level)
    prof2 <- profile_curve_2p(fit, param_idx = 2L, conf_level = input$conf_level)
    list(fit = fit, prof1 = prof1, prof2 = prof2)
  })
  
  # --- 3. Multi-Model Benchmark (Gamma vs Weibull vs Normal) ---
  all_models_fit <- reactive({
    x <- filtered_data()[[input$var]]
    dists <- c("gamma", "weibull", "normal")
    lapply(dists, function(d) {
      tryCatch(fit_mle_2p(x, dist = d, conf_level = input$conf_level), error = function(e) NULL)
    })
  })
  
  observe({
    fit <- mle_results()$fit
    pnames <- names(fit$estimates)
    choices <- setNames(c(1, 2), c(paste0("Param 1 (", pnames[1], ")"), paste0("Param 2 (", pnames[2], ")")))
    updateRadioButtons(session, "prof_param", choices = choices, selected = input$prof_param, inline = TRUE)
  })
  
  # =========================================================================
  # TAB 1 OUTPUTS
  # =========================================================================
  output$active_badge <- renderUI({
    tags$span(
      class = "badge bg-primary fs-6 px-3 py-2",
      paste0(names(VAR_CHOICES)[VAR_CHOICES == input$var], " · ", input$subset_mode)
    )
  })
  
  output$vb_n <- renderText({
    format(nrow(filtered_data()), big.mark = ",")
  })
  
  output$vb_mean_sd <- renderText({
    x <- filtered_data()[[input$var]]
    sprintf("%.2f ± %.2f %s", mean(x, na.rm = TRUE), sd(x, na.rm = TRUE), VAR_UNITS[input$var])
  })
  
  output$vb_skew_wet <- renderText({
    df <- filtered_data()
    x <- df[[input$var]]
    skew <- mean((x - mean(x))^3) / (sd(x)^3)
    wet_pct <- 100 * mean(df$Precip_mm > 0, na.rm = TRUE)
    sprintf("%.2f / %.1f%%", skew, wet_pct)
  })
  
  output$vb_acf1 <- renderText({
    x <- filtered_data()[[input$var]]
    r1 <- acf(x, lag.max = 1, plot = FALSE)$acf[2]
    sprintf("%.3f", r1)
  })
  
  output$ts_plot <- renderPlotly({
    df <- filtered_data()
    ann_df <- df %>%
      group_by(Year) %>%
      summarise(Date = as.Date(paste0(first(Year), "-07-01")), AnnMean = mean(.data[[input$var]], na.rm = TRUE), .groups = "drop")
    if (nrow(df) > 4500) df <- df[seq(1, nrow(df), by = 3), ]
    
    plot_ly() %>%
      add_lines(data = df, x = ~Date, y = df[[input$var]], name = "Daily / Block Series",
                line = list(width = 0.8, color = "rgba(11, 60, 93, 0.45)")) %>%
      add_lines(data = ann_df, x = ~Date, y = ~AnnMean, name = "Annual Mean Trend",
                line = list(width = 2.4, color = "#D9822B")) %>%
      layout(
        margin = list(t = 35, b = 45, l = 55, r = 15),
        xaxis = list(title = "Year", gridcolor = "#EDF2F7"),
        yaxis = list(title = names(VAR_CHOICES)[VAR_CHOICES == input$var], gridcolor = "#EDF2F7"),
        legend = list(orientation = "h", y = 1.12),
        plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF"
      )
  })
  
  output$season_box <- renderPlotly({
    plot_ly(climate_df, x = ~Season, y = climate_df[[input$var]], color = ~Season,
            colors = c("#328CC1", "#D9822B"), type = "box") %>%
      layout(
        margin = list(t = 25, b = 55, l = 55, r = 15),
        showlegend = FALSE,
        xaxis = list(title = ""),
        yaxis = list(title = names(VAR_CHOICES)[VAR_CHOICES == input$var], gridcolor = "#EDF2F7"),
        plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF"
      )
  })
  
  output$monthly_profile <- renderPlotly({
    monthly_df <- climate_df %>%
      group_by(MonthName) %>%
      summarise(
        MeanVal = mean(.data[[input$var]], na.rm = TRUE),
        Q90Val  = quantile(.data[[input$var]], 0.90, na.rm = TRUE),
        .groups = "drop"
      )
    plot_ly(monthly_df, x = ~MonthName) %>%
      add_bars(y = ~MeanVal, name = "Monthly Mean", marker = list(color = "#0B3C5D")) %>%
      add_lines(y = ~Q90Val, name = "90th Percentile", line = list(color = "#C0392B", width = 2.5)) %>%
      layout(
        margin = list(t = 35, b = 45, l = 55, r = 15),
        xaxis = list(title = "Calendar Month"),
        yaxis = list(title = VAR_UNITS[input$var], gridcolor = "#EDF2F7"),
        legend = list(orientation = "h", y = 1.14),
        plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF"
      )
  })
  
  output$acf_plot <- renderPlotly({
    x <- filtered_data()[[input$var]]
    max_lag <- min(20L, length(x) - 2L)
    acf_obj <- acf(x, lag.max = max_lag, plot = FALSE)
    lags <- as.numeric(acf_obj$lag)[-1]
    vals <- as.numeric(acf_obj$acf)[-1]
    ci_bound <- 1.96 / sqrt(length(x))
    
    plot_ly(x = lags, y = vals, type = "bar", name = "Sample ACF",
            marker = list(color = "#328CC1")) %>%
      add_segments(x = 0.5, xend = max_lag + 0.5, y = ci_bound, yend = ci_bound,
                   line = list(dash = "dash", color = "#C0392B", width = 1.5), name = "95% White Noise Bound") %>%
      add_segments(x = 0.5, xend = max_lag + 0.5, y = -ci_bound, yend = -ci_bound,
                   line = list(dash = "dash", color = "#C0392B", width = 1.5), showlegend = FALSE) %>%
      layout(
        margin = list(t = 35, b = 45, l = 55, r = 15),
        xaxis = list(title = "Lag (Days / Years)"),
        yaxis = list(title = "Autocorrelation ρ(k)", gridcolor = "#EDF2F7"),
        legend = list(orientation = "h", y = 1.14),
        plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF"
      )
  })
  
  # =========================================================================
  # TAB 2 OUTPUTS
  # =========================================================================
  output$support_banner <- renderUI({
    fit <- mle_results()$fit
    if (fit$n_excluded > 0) {
      div(
        class = "alert alert-info d-flex align-items-center py-2 mb-3 shadow-sm",
        bs_icon("funnel-fill", class = "me-2 fs-5"),
        sprintf("Strict Support Filter: Excluded %s zero/non-positive observations because %s requires x > 0 (active sample n = %s).",
                format(fit$n_excluded, big.mark = ","), toupper(fit$dist), format(fit$n, big.mark = ","))
      )
    }
  })
  
  output$vb_ll <- renderText({
    sprintf("%.2f", mle_results()$fit$loglik)
  })
  
  output$vb_conv <- renderText({
    ifelse(mle_results()$fit$convergence == 0, "Converged (Code 0)", "Check Fit")
  })
  
  output$vb_score <- renderText({
    sprintf("%.2e", max(abs(mle_results()$fit$score_at_mle)))
  })
  
  output$vb_aic_bic <- renderText({
    fit <- mle_results()$fit
    aic <- 4 - 2 * fit$loglik
    bic <- 2 * log(fit$n) - 2 * fit$loglik
    sprintf("%.1f / %.1f", aic, bic)
  })
  
  output$mle_table <- renderTable({
    res <- mle_results()
    fit <- res$fit
    p_ci <- rbind(res$prof1$profile_ci, res$prof2$profile_ci)
    pct_lbl <- sprintf("%.0f%%", input$conf_level * 100)
    out <- data.frame(
      Parameter = names(fit$estimates),
      `MLE (θ̂)` = sprintf("%.4f", fit$estimates),
      `Std. Error` = sprintf("%.4f", fit$se),
      `Score ∇l(θ̂)` = sprintf("%.2e", fit$score_at_mle),
      Wald = sprintf("[%.4f, %.4f]", fit$wald_ci[, 1], fit$wald_ci[, 2]),
      Profile = sprintf("[%.4f, %.4f]", p_ci[, 1], p_ci[, 2]),
      check.names = FALSE
    )
    names(out)[5:6] <- c(paste0(pct_lbl, " Wald CI"), paste0(pct_lbl, " Profile CI"))
    out
  }, striped = TRUE, hover = TRUE, bordered = TRUE, width = "100%")
  
  output$clim_notes <- renderUI({
    var_txt <- switch(
      input$var,
      Precip_mm = "Central Vietnam receives intense autumn rainfall (Sep–Dec) from Northeast Monsoon–Annamite Range orographic lift and South China Sea typhoons. Wet-day totals (>0 mm) are strictly positive and strongly right-skewed, physically matching Gamma and Weibull distributions.",
      Temp_C    = "Near-surface air temperature is governed by tropical monsoon radiative balance. Conditioning on season or annual maxima stabilizes variance and mitigates short-term thermal persistence.",
      wind_ms   = "Near-surface wind speed is a non-negative vector magnitude skewed upward during tropical cyclone surges; Weibull is the standard distribution in wind climatology.",
      Solar_Wm2 = "Downward shortwave solar radiation reflects seasonal cloud-cover shifts between typhoon and drier regimes."
    )
    tagList(
      div(class = "rationale-card", strong("1. Climatological Justification: "), var_txt),
      div(class = "rationale-card", strong("2. Mitigating Serial Correlation: "),
          "Check Tab 1's ACF plot: daily series show significant lag-1 persistence. Switching to Typhoon Season or Annual Block Maxima restores approximate i.i.d. validity for Fisher Information.")
    )
  })
  
  output$model_comp_table <- renderTable({
    fits <- Filter(Negate(is.null), all_models_fit())
    rows <- lapply(fits, function(f) {
      aic <- 4 - 2 * f$loglik
      bic <- 2 * log(f$n) - 2 * f$loglik
      ks <- suppressWarnings(
        if (f$dist == "gamma") ks.test(f$data_used, "pgamma", f$estimates[1], f$estimates[2])$statistic
        else if (f$dist == "weibull") ks.test(f$data_used, "pweibull", f$estimates[1], f$estimates[2])$statistic
        else ks.test(f$data_used, "pnorm", f$estimates[1], f$estimates[2])$statistic
      )
      data.frame(
        Distribution = toupper(f$dist),
        `n Used` = format(f$n, big.mark = ","),
        `Parameters (θ̂₁, θ̂₂)` = sprintf("%.4f, %.4f", f$estimates[1], f$estimates[2]),
        `Log-Likelihood` = sprintf("%.2f", f$loglik),
        AIC = aic,
        BIC = bic,
        `KS Stat (D)` = sprintf("%.4f", as.numeric(ks)),
        check.names = FALSE
      )
    })
    df_comp <- do.call(rbind, rows)
    df_comp <- df_comp[order(df_comp$AIC), ]
    df_comp$Rank <- paste0("#", seq_len(nrow(df_comp)))
    df_comp$AIC <- sprintf("%.2f", df_comp$AIC)
    df_comp$BIC <- sprintf("%.2f", df_comp$BIC)
    df_comp[, c("Rank", "Distribution", "n Used", "Parameters (θ̂₁, θ̂₂)", "Log-Likelihood", "AIC", "BIC", "KS Stat (D)")]
  }, striped = TRUE, hover = TRUE, bordered = TRUE, width = "100%")
  
  # =========================================================================
  # TAB 3 OUTPUTS
  # =========================================================================
  output$ll_surface_plot <- renderPlotly({
    fit <- mle_results()$fit
    surf <- loglik_surface_2p(fit, n_grid = 32L)
    cutoff_2d <- fit$loglik - 0.5 * qchisq(input$conf_level, df = 2)
    
    if (input$surf_type == "contour") {
      plot_ly(x = surf$p1, y = surf$p2, z = t(surf$z), type = "contour", colorscale = "Viridis",
              contours = list(showlabels = TRUE)) %>%
        add_contour(x = surf$p1, y = surf$p2, z = t(surf$z),
                    contours = list(start = cutoff_2d, end = cutoff_2d, size = 1, coloring = "none"),
                    line = list(color = "#C0392B", width = 3, dash = "dash"),
                    showscale = FALSE, name = "Wilks Joint Region") %>%
        add_markers(x = surf$mle[1], y = surf$mle[2], name = "MLE Peak (θ̂)",
                    marker = list(color = "#C0392B", size = 11, symbol = "x")) %>%
        layout(
          xaxis = list(title = surf$param_names[1]),
          yaxis = list(title = surf$param_names[2])
        )
    } else {
      plot_ly(x = surf$p1, y = surf$p2, z = t(surf$z), type = "surface", colorscale = "Viridis") %>%
        add_markers(x = surf$mle[1], y = surf$mle[2], z = fit$loglik, name = "MLE Peak",
                    marker = list(color = "#C0392B", size = 6)) %>%
        layout(scene = list(
          xaxis = list(title = surf$param_names[1]),
          yaxis = list(title = surf$param_names[2]),
          zaxis = list(title = "Log-Likelihood l(θ)")
        ))
    }
  })
  
  output$prof_plot <- renderPlotly({
    res <- mle_results()
    prof <- if (as.integer(input$prof_param) == 1L) res$prof1 else res$prof2
    y_span <- max(prof$prof_ll) - min(prof$prof_ll)
    offset <- max(y_span * 0.04, 0.15)
    
    plot_ly(x = prof$grid, y = prof$prof_ll, type = "scatter", mode = "lines",
            line = list(color = "#0B3C5D", width = 2.6), name = "Profile Log-Lik") %>%
      add_markers(x = prof$mle, y = res$fit$loglik, name = "MLE (θ̂)",
                  marker = list(color = "#0B3C5D", size = 9)) %>%
      add_segments(x = min(prof$grid), xend = max(prof$grid), y = prof$cutoff, yend = prof$cutoff,
                   line = list(dash = "dash", color = "#C0392B", width = 1.5), name = "Wilks Cutoff") %>%
      add_segments(x = prof$profile_ci[1], xend = prof$profile_ci[2], y = prof$cutoff, yend = prof$cutoff,
                   line = list(color = "#1D8348", width = 5), name = "Profile CI (Asymmetric)") %>%
      add_segments(x = prof$wald_ci[1], xend = prof$wald_ci[2], y = prof$cutoff - offset, yend = prof$cutoff - offset,
                   line = list(color = "#D9822B", width = 5), name = "Wald CI (Symmetric)") %>%
      layout(
        margin = list(t = 35, b = 45, l = 55, r = 15),
        xaxis = list(title = prof$param_name, gridcolor = "#EDF2F7"),
        yaxis = list(title = "Profile Log-Likelihood l_p(θ)", gridcolor = "#EDF2F7"),
        legend = list(orientation = "h", y = 1.14),
        plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF"
      )
  })
  
  # =========================================================================
  # TAB 4 OUTPUTS
  # =========================================================================
  output$fisher_table <- renderTable({
    mat <- mle_results()$fit$obs_fisher
    as.data.frame(round(mat, 4))
  }, rownames = TRUE, bordered = TRUE, width = "100%")
  
  output$vcov_table <- renderTable({
    mat <- mle_results()$fit$vcov
    as.data.frame(round(mat, 6))
  }, rownames = TRUE, bordered = TRUE, width = "100%")
  
  output$pdf_overlay_plot <- renderPlotly({
    fit <- mle_results()$fit
    x <- fit$data_used
    est <- fit$estimates
    grid <- seq(min(x), max(x), length.out = 250)
    dens <- if (fit$dist == "gamma") dgamma(grid, est[1], est[2])
    else if (fit$dist == "weibull") dweibull(grid, est[1], est[2])
    else dnorm(grid, est[1], est[2])
    
    plot_ly() %>%
      add_histogram(x = x, histnorm = "probability density", name = "Empirical Data",
                    marker = list(color = "#9FB3C8", line = list(color = "#FFFFFF", width = 0.4))) %>%
      add_lines(x = grid, y = dens, name = paste0("Fitted ", toupper(fit$dist), " PDF"),
                line = list(color = "#C0392B", width = 2.8)) %>%
      layout(
        margin = list(t = 35, b = 45, l = 55, r = 15),
        xaxis = list(title = names(VAR_CHOICES)[VAR_CHOICES == input$var]),
        yaxis = list(title = "Probability Density", gridcolor = "#EDF2F7"),
        legend = list(orientation = "h", y = 1.14),
        plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF"
      )
  })
  
  output$cdf_plot <- renderPlotly({
    fit <- mle_results()$fit
    x_s <- sort(fit$data_used)
    if (length(x_s) > 2000) x_s <- x_s[round(seq(1, length(x_s), length.out = 2000))]
    emp_cdf <- ecdf(fit$data_used)(x_s)
    est <- fit$estimates
    theo_cdf <- if (fit$dist == "gamma") pgamma(x_s, est[1], est[2])
    else if (fit$dist == "weibull") pweibull(x_s, est[1], est[2])
    else pnorm(x_s, est[1], est[2])
    
    plot_ly(x = x_s) %>%
      add_lines(y = emp_cdf, name = "Empirical CDF", line = list(color = "#0B3C5D", width = 2.2)) %>%
      add_lines(y = theo_cdf, name = "Theoretical CDF", line = list(color = "#C0392B", dash = "dash", width = 2.2)) %>%
      layout(
        margin = list(t = 35, b = 45, l = 55, r = 15),
        xaxis = list(title = names(VAR_CHOICES)[VAR_CHOICES == input$var]),
        yaxis = list(title = "Cumulative Probability F(x)", gridcolor = "#EDF2F7"),
        legend = list(orientation = "h", y = 1.14),
        plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF"
      )
  })
  
  output$qq_plot <- renderPlotly({
    qq <- qq_points_2p(mle_results()$fit)
    if (nrow(qq) > 2000) qq <- qq[round(seq(1, nrow(qq), length.out = 2000)), ]
    rng <- range(c(qq$theoretical, qq$empirical))
    plot_ly(qq, x = ~theoretical, y = ~empirical, type = "scatter", mode = "markers",
            marker = list(size = 4.5, color = "#0B3C5D", opacity = 0.65), name = "Sample Quantiles") %>%
      add_segments(x = rng[1], xend = rng[2], y = rng[1], yend = rng[2],
                   line = list(color = "#C0392B", dash = "dash", width = 2), name = "45° Reference") %>%
      layout(
        margin = list(t = 35, b = 45, l = 55, r = 15),
        xaxis = list(title = "Theoretical Quantiles", gridcolor = "#EDF2F7"),
        yaxis = list(title = "Empirical Quantiles", gridcolor = "#EDF2F7"),
        legend = list(orientation = "h", y = 1.14),
        plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF"
      )
  })
  
  output$pit_plot <- renderPlotly({
    fit <- mle_results()$fit
    x <- fit$data_used
    est <- fit$estimates
    u <- if (fit$dist == "gamma") pgamma(x, est[1], est[2])
    else if (fit$dist == "weibull") pweibull(x, est[1], est[2])
    else pnorm(x, est[1], est[2])
    
    plot_ly(x = u, type = "histogram", histnorm = "probability density", nbinsx = 20,
            marker = list(color = "#328CC1", line = list(color = "#FFFFFF", width = 0.6)),
            name = "PIT Residuals U = F̂(X)") %>%
      add_segments(x = 0, xend = 1, y = 1, yend = 1,
                   line = list(color = "#C0392B", dash = "dash", width = 2.5),
                   name = "Ideal Uniform(0,1)") %>%
      layout(
        margin = list(t = 35, b = 45, l = 55, r = 15),
        xaxis = list(title = "PIT Residual u = F̂(x)", range = c(0, 1)),
        yaxis = list(title = "Density (Target = 1.0)", gridcolor = "#EDF2F7"),
        legend = list(orientation = "h", y = 1.14),
        plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF"
      )
  })
}

shinyApp(ui, server)