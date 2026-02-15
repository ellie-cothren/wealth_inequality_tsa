# Wealth Inequality and Macroeconomic Dynamics: Time Series Analysis
# Improved code from Time Series Analysis final course project (Spring 2021)
# Author: Ellie Cothren


# load required packages
required_packages <- c("vars", "ggplot2", "gridExtra", "reshape2", "scales")

install_if_missing <- function(packages) {
  new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
  if (length(new_packages)) {
    install.packages(new_packages, repos = "https://cran.r-project.org")
  }
}

install_if_missing(required_packages)

library(vars)
library(ggplot2)
library(gridExtra)
library(reshape2)
library(scales)
library(zoo)


# CONFIGURATION
data_path <- "data/processed/TimeSeries_Data.csv"
covid_quarters_exclude <- 3
figures_dir <- "figures"

# create output directory if it doesn't already exist
if (!dir.exists(figures_dir)) {
  dir.create(figures_dir)
}


# FUNCTION TO LOAD AND PREPARE DATA FOR ANALYSIS (create time series objects)
load_and_prepare_data <- function(file_path, exclude_last_n = 3) {
  # load data
  data <- read.csv(file_path, header = TRUE)

  # calculate sample size
  n_total <- nrow(data)
  n_sample <- n_total - exclude_last_n

  # create time series objects for wealth distribution
  wealth_series <- list(
    w1 = ts(data$networth_top1[1:n_sample], start = 1),
    w9 = ts(data$networth_next9[1:n_sample], start = 1),
    w40 = ts(data$networth_next40[1:n_sample], start = 1),
    w50 = ts(data$networth_bottom50[1:n_sample], start = 1)
  )

  # create time series objects for macro variables
  macro_series <- list(
    ygr = ts(data$ygr[1:n_sample], start = 1),
    unemp = ts(data$unemployment[1:n_sample], start = 1),
    effr = ts(data$effr[1:n_sample], start = 1),
    infl = ts(data$infl[1:n_sample], start = 1),
    hp = ts(data$HPindex[1:n_sample], start = 1)
  )
  return(list(
    wealth = wealth_series,
    macro = macro_series,
    n_sample = n_sample,
    n_total = n_total
  ))
}

# CREATE STATIONARY VARIABLES THROUGH DIFFERENCING
create_stationary_series <- function(wealth_list, macro_list, n) {
  wealth_diff <- lapply(wealth_list, function(x) diff(x, differences = 1))
  macro_diff <- list(
    ygr_d = macro_list$ygr[2:n],        # growth rate already stationary
    unemp_diff = diff(macro_list$unemp, 1),
    effr_diff = diff(macro_list$effr, 1),
    infl_d = macro_list$infl[2:n],       # inflation already stationary
    hp_diff = diff(macro_list$hp, 1)
  )
  return(list(wealth_diff = wealth_diff, macro_diff = macro_diff))
}

# VISUALIZATION FUNCTIONS
plot_time_series <- function(ts_data, title, ylab, color = "#2E86AB") {
  time_vals <- as.yearqtr(time(ts_data))

  df <- data.frame(
    time = time_vals,
    value = as.numeric(ts_data)
  )

  ggplot(df, aes(x = .data$time, y = .data$value)) +
    geom_line(color = color, linewidth = 0.8) +
    labs(title = title, x = "Time", y = ylab) +
    scale_x_yearqtr(format = "%Y Q%q", n = 8) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

create_series_plots <- function(wealth, macro, output_dir = figures_dir) {
  # Wealth distribution plots
  wealth_plots <- list(
    plot_time_series(wealth$w1, "Wealth Share: Top 1%", "Share", "#A23B72"),
    plot_time_series(wealth$w9, "Wealth Share: Next 9%", "Share", "#F18F01"),
    plot_time_series(wealth$w40, "Wealth Share: Next 40%", "Share", "#C73E1D"),
    plot_time_series(wealth$w50, "Wealth Share: Bottom 50%", "Share", "#6A994E")
  )

  # Macroeconomic plots
  macro_plots <- list(
    plot_time_series(macro$ygr, "Real GDP per Capita Growth",
                     "Growth Rate (%)", "#2E86AB"),
    plot_time_series(macro$unemp, "Unemployment Rate",
                     "Rate (%)", "#D62828"),
    plot_time_series(macro$effr, "Effective Fed Funds Rate",
                     "Rate (%)", "#003049"),
    plot_time_series(macro$infl, "Inflation Rate (Annualized)",
                     "Rate (%)", "#F77F00"),
    plot_time_series(macro$hp, "Home Price Index", "Index", "#06A77D")
  )

  # Save combined plots
  ggsave(
    filename = file.path(output_dir, "wealth_distribution_series.png"),
    plot = do.call(grid.arrange, c(wealth_plots, list(ncol = 2))),
    width = 12, height = 10, dpi = 300
  )

  ggsave(
    filename = file.path(output_dir, "macro_series.png"),
    plot = do.call(grid.arrange, c(macro_plots, list(ncol = 2))),
    width = 12, height = 12, dpi = 300
  )

  return(list(wealth = wealth_plots, macro = macro_plots))
}


plot_acf_grid <- function(series_list, titles,
                          output_file = "acf_analysis.png") {
  plots <- mapply(function(series, title) {
    acf_data <- acf(series, plot = FALSE)
    df <- data.frame(
      lag = acf_data$lag,
      acf = acf_data$acf
    )

    ggplot(df, aes(x = lag, y = acf)) +
      geom_hline(yintercept = 0, color = "gray50") +
      geom_hline(yintercept =
                   c(-1.96 / sqrt(length(series)), 1.96 / sqrt(length(series))),
                 linetype = "dashed", color = "blue", alpha = 0.5) +
      geom_segment(aes(xend = lag, yend = 0),
                   color = "#2E86AB", linewidth = 1) +
      labs(title = title, x = "Lag", y = "ACF") +
      theme_minimal(base_size = 10) +
      theme(plot.title = element_text(size = 10, face = "bold"))
  }, series_list, titles, SIMPLIFY = FALSE)

  ggsave(
    filename = file.path(figures_dir, output_file),
    plot = do.call(grid.arrange, c(plots, ncol = 2)),
    width = 14, height = 10, dpi = 300
  )
}


plot_ccf_analysis <- function(wealth_diff, macro_var,
                              macro_name, output_file) {
  wealth_names <- c("Top 1%", "Next 9%", "Next 40%", "Bottom 50%")

  plots <- mapply(function(w, name) {
    ccf_data <- ccf(w, macro_var, plot = FALSE)
    df <- data.frame(
      lag = ccf_data$lag,
      ccf = ccf_data$acf
    )

    ggplot(df, aes(x = lag, y = ccf)) +
      geom_hline(yintercept = 0, color = "gray50") +
      geom_hline(yintercept =
                   c(-1.96 / sqrt(length(w)), 1.96 / sqrt(length(w))),
                 linetype = "dashed", color = "blue", alpha = 0.5) +
      geom_segment(aes(xend = lag, yend = 0), color = "#C73E1D", linewidth = 1) +
      labs(title = paste(name, "vs", macro_name), x = "Lag", y = "CCF") +
      theme_minimal(base_size = 10) +
      theme(plot.title = element_text(size = 10, face = "bold"))
  }, wealth_diff, wealth_names, SIMPLIFY = FALSE)

  ggsave(
    filename = file.path(figures_dir, output_file),
    plot = do.call(grid.arrange, c(plots, ncol = 2)),
    width = 10, height = 8, dpi = 300
  )
}


# SPECTRAL ANALYSIS
perform_spectral_analysis <- function(series_list, titles) {
  par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))

  results <- mapply(function(series, title) {
    spec <- spec.pgram(series, spans = c(5, 5), taper = 0, log = "no",
                       main = title, col = "#2E86AB", lwd = 2)
    return(spec)
  }, series_list, titles, SIMPLIFY = FALSE)

  par(mfrow = c(1, 1))
  return(results)
}



# VAR ESTIMATION AND MODEL SELECTION
estimate_var_models <- function(data_matrix, max_lag = 4) {
  models <- lapply(1:max_lag, function(p) {
    VAR(data_matrix, p = p, type = "const")
  })

  names(models) <- paste0("VAR", 1:max_lag)
  return(models)
}

compare_var_models <- function(models) {
  # extract information criteria
  aic_values <- sapply(models, AIC)
  bic_values <- sapply(models, BIC)

  comparison <- data.frame(
    Model = names(models),
    Lags = 1:4,
    AIC = aic_values,
    BIC = bic_values
  )

  # identify best models
  print("===== VAR Model Comparison =====")
  print(comparison)

  return(comparison)
}


# IRF PLOTS
plot_irf_by_impulse <- function(irf_results, impulse_vars,
                                response_vars, impulse_names,
                                response_names,
                                output_dir = figures_dir) {

  # extract IRF values and CI
  irf_matrix <- irf_results$irf
  lower_ci <- irf_results$Lower
  upper_ci <- irf_results$Upper
  n_ahead <- nrow(irf_results$irf[[1]]) -1
  periods <- 0:n_ahead

  # define wealth colors
  wealth_colors <- c("#1B4F72", "#2E86AB", "#48A9A6", "#6A994E")

  # Loop through each impulse variable
  for (imp_idx in seq_along(impulse_vars)) {
    imp_var <- impulse_vars[imp_idx]
    imp_name <- impulse_names[imp_idx]

    # create 2x2 plot for wealth responses
    png(file.path(output_dir, paste0("irf_", imp_var, "_shock.png")),
        width = 12, height = 10, units = "in", res = 300)

    par(mfrow = c(2, 2), mar = c(4, 4, 3, 2), oma = c(0, 0, 3, 0))

    # plot each response
    for (resp_idx in seq_along(response_vars)) {
      resp_var <- response_vars[resp_idx]
      resp_name <- response_names[resp_idx]

      # extract IRF values and CI for impulse/response pair
      irf_vals <- irf_results$irf[[imp_idx]][, resp_idx]
      ci_lower <- irf_results$Lower[[imp_idx]][, resp_idx]
      ci_upper <- irf_results$Upper[[imp_idx]][, resp_idx]

      y_range <- range(c(ci_lower, ci_upper, 0))

      # plot IRF
      plot(periods, irf_vals, type = "l", col = wealth_colors[resp_idx],
           lwd = 2.5, xlab = "Quarters After Shock", ylab = "Resposne",
           main = paste(resp_name, "Response"), cex.main = 1.2, font.main = 2,
           ylim = y_range)

      # add 95% CI shading
      polygon(c(periods, rev(periods)),
              c(ci_upper, rev(ci_lower)),
              col = adjustcolor(wealth_colors[resp_idx], alpha.f = 0.2),
              border = NA)

      # redraw IRF line
      lines(periods, irf_vals, col = wealth_colors[resp_idx], lwd = 2.5)

      # add zero line
      abline(h = 0, col = "gray50", lty = 2, lwd = 1)

      # add grid
      grid(col = "gray80", lty = "dotted")
    }

    # overall title
    mtext(paste("Response to", imp_name, "Shock"),
          outer = TRUE, cex = 1.5, font = 2)

    dev.off()
    cat(sprintf("Saved to irf_%s_shock.png\n", imp_var))
  }
}

plot_irf_stacked <- function(irf_results, impulse_vars, response_vars,
                             impulse_names, response_names,
                             output_dir = figures_dir) {

  irf_matrix <- irf_results$irf
  lower_ci <- irf_results$Lower
  upper_ci <- irf_results$Upper
  n_ahead <- nrow(irf_results$irf[[1]]) - 1
  periods <- 0:n_ahead

  wealth_colors <- c("#1B4F72", "#2E86AB", "#48A9A6", "#6A994E")

  for (imp_idx in seq_along(impulse_vars)) {
    imp_var <- impulse_vars[imp_idx]
    imp_name <- impulse_names[imp_idx]

    png(file.path(output_dir, paste0("irf_", imp_var, "_shock_stacked.png")),
        width = 14, height = 10, units = "in", res = 300)

    par(mfrow = c(4, 1), mar = c(3, 4, 2, 2), oma = c(2, 0, 3, 0))

    for (resp_idx in seq_along(response_vars)) {
      resp_var <- response_vars[resp_idx]
      resp_name <- response_names[resp_idx]

      irf_vals <- irf_results$irf[[imp_idx]][, resp_idx]
      ci_lower <- irf_results$Lower[[imp_idx]][, resp_idx]
      ci_upper <- irf_results$Upper[[imp_idx]][, resp_idx]

      # determine y range
      y_range <- range(c(ci_lower, ci_upper, 0))

      plot(periods, irf_vals, type = "l", col = wealth_colors[resp_idx],
           lwd = 2.5, xlab = "", ylab = resp_name,
           main = paste(resp_name, "Response"),
           cex.main = 1.1, font.main = 2, cex.lab = 1.1, font.lab = 2,
           ylim = y_range)

      # add 95% CI shading
      polygon(c(periods, rev(periods)),
              c(ci_upper, rev(ci_lower)),
              col = adjustcolor(wealth_colors[resp_idx], alpha.f = 0.2),
              border = NA)

      # redraw IRF line
      lines(periods, irf_vals, col = wealth_colors[resp_idx], lwd = 2.5)

      abline(h = 0, col = "gray50", lty = 2, lwd = 1)

      grid(col = "gray80", lty = "dotted")

      # only show x-label on bottom plot
      if (resp_idx == length(response_vars)) {
        mtext("Quarters After Shock", side = 1, line = 2, cex = 1, font = 2)
      }
    }

    mtext(paste("Response to", imp_name, "Shock"),
          outer = TRUE, cex = 1.5, font = 2, line = 1)

    dev.off()
    cat(sprintf("Saved to irf_%s_shock_stacked.png\n", imp_var))
  }
}


generate_irf_plots <- function(var_model, impulse_vars,
                               response_vars, impulse_names,
                               response_names, n_ahead,
                               ci, layout, output_dir = figures_dir) {

  irf_results <- irf(
    var_model,
    impulse = impulse_vars,
    response = response_vars,
    n.ahead = n_ahead,
    ci = ci,
    boot = TRUE,
    runs = 500
  )

  # generate plots based on layout preference
  if (layout == "separated" || layout == "all") {
    plot_irf_by_impulse(irf_results, impulse_vars, response_vars,
                        impulse_names, response_names)
  }

  if (layout == "stacked" || layout == "all") {
    plot_irf_stacked(irf_results, impulse_vars, response_vars,
                     impulse_names, response_names)
  }

  return(irf_results)
}




#----------------------
#   MAIN ANALYSIS
#----------------------

run_analysis <- function(data_path = data_path) {
  cat("\n=== Wealth Inequality and Macroeconomic Dynamics Analysis === \n\n")

  # 1. Load and prepare data
  cat("Loading data...\n")
  data_list <- load_and_prepare_data(data_path, covid_quarters_exclude)
  cat(sprintf("Sample size: %d quarters (excluding %d COVID quarters) \n\n",
              data_list$n_sample, covid_quarters_exclude))

  #2. Create stationary series
  cat("Creating stationary series...\n")
  stationary <- create_stationary_series(
    data_list$wealth,
    data_list$macro,
    data_list$n_sample
  )

  # 3. Visualize time series
  cat("Generating time series plots...\n")
  create_series_plots(data_list$wealth, data_list$macro)

  # 4. ACF analysis
  cat("Performing autocorrelation analysis...\n")
  wealth_titles <- c("Top 1%", "Next 9%", "Next 40%", "Bottom 50%")
  plot_acf_grid(stationary$wealth_diff, wealth_titles, "acf_wealth.png")

  macro_titles <- c("GDP Growth", "Unemployment",
                    "Fed Funds Rate", "Inflation", "Home Price Index")
  plot_acf_grid(stationary$macro_diff, macro_titles, "acf_macro.png")

  # 5. Cross-correlation analysis
  cat("Performing cross-correlation analysis...\n")
  plot_ccf_analysis(stationary$wealth_diff, stationary$macro_diff$ygr_d,
                    "GDP Growth", "ccf_wealth_gdp.png")
  plot_ccf_analysis(stationary$wealth_diff, stationary$macro_diff$unemp_diff,
                    "Unemployment", "ccf_wealth_unemp.png")
  plot_ccf_analysis(stationary$wealth_diff, stationary$macro_diff$effr_diff,
                    "Fed Funds Rate", "ccf_wealth_effr.png")
  plot_ccf_analysis(stationary$wealth_diff, stationary$macro_diff$infl_d,
                    "Inflation", "ccf_wealth_infl.png")
  plot_ccf_analysis(stationary$wealth_diff, stationary$macro_diff$hp_diff,
                    "Home Price Index", "ccf_wealth_hp.png")

  dev.off()

  # 6. Spectral analysis
  cat("Performing spectral analysis...\n")
  png(file.path(figures_dir, "spectral_wealth.png"), width = 10, height = 8,
      units = "in", res = 300)
  perform_spectral_analysis(stationary$wealth_diff, wealth_titles)
  dev.off()

  # 7. Cosntruct VAR data matrix
  Y_diff <- do.call(cbind, c(stationary$wealth_diff, stationary$macro_diff))
  colnames(Y_diff) <- c("w1_diff", "w9_diff", "w40_diff", "w50_diff",
                        "ygr_d", "unemp_diff", "effr_diff", "infl_d", "hp_diff")

  # 8. Estimate VAR models
  cat("\nEstimating VAR models...\n")
  var_models <- estimate_var_models(Y_diff, max_lag = 4)

  # 9. Model Selection
  cat("\nComparing models...\n")
  model_comparison <- compare_var_models(var_models)

  cat("\n=== Selected Model: VAR(1) ===\n")
  best_model <- var_models$VAR1
  print(summary(best_model))

  # 10. Impulse response functions
  cat("\nGenerating impulse response functions...\n")

  impulse_names <- c("GDP Growth", "Unemployment", "Fed Funds Rate",
                     "Inflation", "Home Price Index")
  response_names <- c("Top 1%", "Next 9%", "Next 40%", "Bottom 50%")

  irf_results <- generate_irf_plots(
    var_model = var_models$VAR1,
    impulse_vars = c("ygr_d", "unemp_diff", "effr_diff", "infl_d", "hp_diff"),
    response_vars = c("w1_diff", "w9_diff", "w40_diff", "w50_diff"),
    impulse_names = impulse_names,
    response_names = response_names,
    n_ahead = 8,
    ci = 0.60,
    layout = "stacked"
  )

  cat("\n=== Analysis Complete ===\n")
  cat(sprintf("Figures saved to: %s\n", figures_dir))

  graphics.off()

  return(list(
    data = data_list,
    stationary = stationary,
    var_models = var_models,
    best_model = best_model,
    irf = irf_results,
    comparison = model_comparison
  ))
}

if (interactive()) {
  results <- run_analysis("data/processed/TimeSeries_Data.csv")
}
