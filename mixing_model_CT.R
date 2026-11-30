##### mixing model #######


library(readxl)

library(tidyverse)
library(ggplot2)


####Import data 
lake <- read_excel("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/CT_hgiso_mm.xlsx")
## read endmembers
endmembers <- read_excel("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/endmember.xlsx")



# -----------------------------------
# Split endmember data
# -----------------------------------

guano <- endmembers %>%
  filter(endmember == "guano")

Hg2 <- endmembers %>%
  filter(endmember == "rainfall Hg")

soil <- endmembers %>%
  filter(endmember == "soil_moss")

# -----------------------------------
# Function to generate random source proportions
# -----------------------------------

random_props <- function(n) {
  
  p <- matrix(rexp(n * 3), ncol = 3)
  p <- p / rowSums(p)
  
  colnames(p) <- c("guano", "Hg2", "soil_moss")
  
  return(p)
}

# -----------------------------------
# Monte Carlo settings
# -----------------------------------

n_iter <- 100000

results <- data.frame()

# -----------------------------------
# Run model for each lake sample
# -----------------------------------

for(i in 1:nrow(lake)) {
  
  obs199 <- lake$Delta199Hg[i]
  obs200 <- lake$Delta200Hg[i]
  
  # Random source proportions
  props <- random_props(n_iter)
  
  # Randomly sample source isotope values
  g <- guano[sample(nrow(guano), n_iter, replace = TRUE), ]
  h <- Hg2[sample(nrow(Hg2), n_iter, replace = TRUE), ]
  s <- soil[sample(nrow(soil), n_iter, replace = TRUE), ]
  
  # Predict isotope compositions
  pred199 <-
    props[, "guano"]     * g$Delta199Hg +
    props[, "Hg2"]       * h$Delta199Hg +
    props[, "soil_moss"] * s$Delta199Hg
  
  pred200 <-
    props[, "guano"]     * g$Delta200Hg +
    props[, "Hg2"]       * h$Delta200Hg +
    props[, "soil_moss"] * s$Delta200Hg
  
  # Misfit
  error <-
    (pred199 - obs199)^2 +
    (pred200 - obs200)^2
  
  # Retain best 1% of solutions
  best <- props[error < quantile(error, 0.01), ]
  
  # Summarise source contributions
  out <- data.frame(
    Lake = lake$Lake[i],
    Depth = lake$Depth[i],
    AD = lake$AD[i],
    
    guano_lo  = quantile(best[, "guano"], 0.25),
    guano_med = median(best[, "guano"]),
    guano_hi  = quantile(best[, "guano"], 0.75),
    
    Hg2_lo  = quantile(best[, "Hg2"], 0.25),
    Hg2_med = median(best[, "Hg2"]),
    Hg2_hi  = quantile(best[, "Hg2"], 0.75),
    
    soil_lo  = quantile(best[, "soil_moss"], 0.25),
    soil_med = median(best[, "soil_moss"]),
    soil_hi  = quantile(best[, "soil_moss"], 0.75)
  )
  
  results <- bind_rows(results, out)
  
  cat("Finished sample", i, "of", nrow(lake), "\n")
}

# -----------------------------------
# View results
# -----------------------------------

results

# Save results
write.csv(results,
          "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/CT_Hg_mixing_results.csv",
          row.names = FALSE)

# -----------------------------------
# Example plot: Guano contribution through time
# -----------------------------------

p1<-ggplot(results,
       aes(AD, guano_med)) +
  geom_ribbon(
    aes(ymin = guano_lo,
        ymax = guano_hi),
    alpha = 0.3
  ) +
  geom_line() +
  theme_bw() +
  labs(
    y = "Estimated guano contribution",
    x = "Year AD"
  )
p1
ggsave(
  filename = "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/guanothroughtime_CT.pdf",
  plot = p1,
  width = 8,
  height = 5
)



p2<-ggplot() +
  geom_point(
    data = endmembers,
    aes(Delta199Hg,
        Delta200Hg,
        colour = endmember)
  ) +
  geom_path(
    data = lake,
    aes(Delta199Hg,
        Delta200Hg)
  ) +
  geom_point(
    data = lake,
    aes(Delta199Hg,
        Delta200Hg),
    size = 3
  ) +
  theme_bw()

p2
ggsave(
  filename = "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/D199D200_CT.pdf",
  plot = p2,
  width = 8,
  height = 5
)

####Plot

results2 <- results %>%
  mutate(period = ifelse(AD < 1850, "Pre-1850", "Post-1850"))

summary_period <- results2 %>%
  group_by(period) %>%
  summarise(
    guano = mean(guano_med),
    Hg2 = mean(Hg2_med),
    soil_moss = mean(soil_med)
  ) %>%
  pivot_longer(cols = -period,
               names_to = "source",
               values_to = "proportion")

summary_period$period <- factor(summary_period$period,
                                levels = c("Pre-1850", "Post-1850"))

p<-ggplot(summary_period,
       aes(x = period,
           y = proportion,
           fill = source)) +
  geom_bar(stat = "identity",
           position = "stack") +
  theme_bw() +
  labs(
    x = "",
    y = "Relative contribution",
    fill = "Source"
  )
p
ggsave(
  filename = "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/Hg_source_pre_post1850_CT.pdf",
  plot = p,
  width = 8,
  height = 5
)



############################### New model test ############################################################################################################

library(tidyverse)
library(readxl)

# Import data
lake <- read_excel(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/CT_hgiso_mm.xlsx"
)

endmembers <- read_excel(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/endmember.xlsx"
)

# Split endmembers
guano <- endmembers %>% filter(endmember == "guano")
Hg2   <- endmembers %>% filter(endmember == "rainfall Hg")
soil  <- endmembers %>% filter(endmember == "soil_moss")


# -----------------------------------
# Generate random source proportions
# -----------------------------------

random_props <- function(n, alpha = c(1, 1, 1)) {

  p <- matrix(
    rgamma(n * 3, shape = rep(alpha, each = n)),
    ncol = 3
  )

  p <- p / rowSums(p)

  colnames(p) <- c("guano", "Hg2", "soil_moss")

  return(p)
}


# -----------------------------------
# Mixing model function
# -----------------------------------

run_mixing_model <- function(
    lake,
    guano,
    Hg2,
    soil,
    n_iter = 100000,
    accept_frac = 0.01,
    alpha = c(1, 1, 1),
    scenario = "Baseline") {

  results <- list()

  for(i in seq_len(nrow(lake))) {

    obs199 <- lake$Delta199Hg[i]
    obs200 <- lake$Delta200Hg[i]

    if(any(!is.finite(c(obs199, obs200)))) next

    # Generate candidate source proportions
    props <- random_props(n_iter, alpha)

    # Resample endmember isotope values
    g <- guano[sample(nrow(guano), n_iter, replace = TRUE), ]
    h <- Hg2[sample(nrow(Hg2), n_iter, replace = TRUE), ]
    s <- soil[sample(nrow(soil), n_iter, replace = TRUE), ]

    # Predicted isotope values
    pred199 <-
      props[, "guano"] * g$Delta199Hg +
      props[, "Hg2"] * h$Delta199Hg +
      props[, "soil_moss"] * s$Delta199Hg

    pred200 <-
      props[, "guano"] * g$Delta200Hg +
      props[, "Hg2"] * h$Delta200Hg +
      props[, "soil_moss"] * s$Delta200Hg

    # Calculate misfit
    error <-
      (pred199 - obs199)^2 +
      (pred200 - obs200)^2

    # Retain best-fitting solutions
    cutoff <- quantile(error, accept_frac, na.rm = TRUE)

    best <- props[error <= cutoff, , drop = FALSE]

    # Summarise contributions
    out <- tibble(
      Scenario = scenario,
      Lake = lake$Lake[i],
      Depth = lake$Depth[i],
      AD = lake$AD[i],

      guano_lo = quantile(best[, "guano"], 0.25),
      guano_med = median(best[, "guano"]),
      guano_hi = quantile(best[, "guano"], 0.75),

      Hg2_lo = quantile(best[, "Hg2"], 0.25),
      Hg2_med = median(best[, "Hg2"]),
      Hg2_hi = quantile(best[, "Hg2"], 0.75),

      soil_lo = quantile(best[, "soil_moss"], 0.25),
      soil_med = median(best[, "soil_moss"]),
      soil_hi = quantile(best[, "soil_moss"], 0.75)
    )

    results[[i]] <- out

    cat("Finished", scenario, "- sample", i, "of", nrow(lake), "\n")
  }

  bind_rows(results)
}

#### sensitivity 

set.seed(123)

sensitivity_results <- bind_rows(
  
  # Baseline: current model
  run_mixing_model(
    lake, guano, Hg2, soil,
    accept_frac = 0.01,
    alpha = c(1, 1, 1),
    scenario = "Baseline"
  ),
  
  # Acceptance threshold sensitivity
  run_mixing_model(
    lake, guano, Hg2, soil,
    accept_frac = 0.005,
    alpha = c(1, 1, 1),
    scenario = "0.5% acceptance"
  ),
  
  run_mixing_model(
    lake, guano, Hg2, soil,
    accept_frac = 0.02,
    alpha = c(1, 1, 1),
    scenario = "2% acceptance"
  ),
  
  run_mixing_model(
    lake, guano, Hg2, soil,
    accept_frac = 0.05,
    alpha = c(1, 1, 1),
    scenario = "5% acceptance"
  ),
  
  # Prior sensitivity
  run_mixing_model(
    lake, guano, Hg2, soil,
    accept_frac = 0.01,
    alpha = c(0.5, 0.5, 0.5),
    scenario = "Extreme-proportion prior"
  ),
  
  run_mixing_model(
    lake, guano, Hg2, soil,
    accept_frac = 0.01,
    alpha = c(2, 2, 2),
    scenario = "Equal-proportion prior"
  )
)

write.csv(
  sensitivity_results,
  "CT_mixing_model_sensitivity.csv",
  row.names = FALSE
)


################### Vsiual compare 
# Convert results into long format
sensitivity_long <- sensitivity_results %>%
  select(
    Scenario, Lake, Depth, AD,
    guano_med, Hg2_med, soil_med
  ) %>%
  pivot_longer(
    cols = c(guano_med, Hg2_med, soil_med),
    names_to = "Source",
    values_to = "Contribution"
  ) %>%
  mutate(
    Source = recode(
      Source,
      guano_med = "Guano",
      Hg2_med = "Rainfall Hg(II)",
      soil_med = "Soil + moss"
    )
  )

# Plot sensitivity results
p_sensitivity <- ggplot(
  sensitivity_long,
  aes(x = AD, y = Contribution, colour = Scenario)
) +
  geom_line(alpha = 0.65) +
  facet_wrap(~Source, ncol = 1) +
  theme_bw() +
  labs(
    x = "Year AD",
    y = "Estimated source contribution",
    colour = "Model scenario"
  ) +
  theme(
    legend.position = "bottom"
  )

p_sensitivity

ggsave(
  filename = "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/p_sensitivity_CT.pdf",
  plot = p_sensitivity,
  width = 8,
  height = 5
)


# -----------------------------------
# Summarise sensitivity results
# -----------------------------------

period_sensitivity <- sensitivity_results %>%
  mutate(
    Period = ifelse(AD < 1850, "Pre-1850", "Post-1850")
  ) %>%
  group_by(Scenario, Period) %>%
  summarise(
    # Guano
    guano_mean = mean(guano_med, na.rm = TRUE),
    guano_lo = mean(guano_lo, na.rm = TRUE),
    guano_hi = mean(guano_hi, na.rm = TRUE),
    
    # Rainfall Hg(II)
    Hg2_mean = mean(Hg2_med, na.rm = TRUE),
    Hg2_lo = mean(Hg2_lo, na.rm = TRUE),
    Hg2_hi = mean(Hg2_hi, na.rm = TRUE),
    
    # Soil + moss
    soil_mean = mean(soil_med, na.rm = TRUE),
    soil_lo = mean(soil_lo, na.rm = TRUE),
    soil_hi = mean(soil_hi, na.rm = TRUE),
    
    .groups = "drop"
  )


# -----------------------------------
# Convert to long format
# -----------------------------------

period_sensitivity_long <- period_sensitivity %>%
  pivot_longer(
    cols = -c(Scenario, Period),
    names_to = c("Source", ".value"),
    names_pattern = "(guano|Hg2|soil)_(mean|lo|hi)"
  ) %>%
  mutate(
    Source = recode(
      Source,
      guano = "Guano",
      Hg2 = "Rainfall Hg(II)",
      soil = "Soil + moss"
    ),
    Period = factor(
      Period,
      levels = c("Post-1850", "Pre-1850")
    )
  )


# -----------------------------------
# Plot with uncertainty intervals
# -----------------------------------

p_sensitivity_2 <- ggplot(
  period_sensitivity_long,
  aes(
    x = Scenario,
    y = mean,
    fill = Period
  )
) +
  
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  
  geom_errorbar(
    aes(
      ymin = lo,
      ymax = hi
    ),
    position = position_dodge(width = 0.8),
    width = 0.2,
    linewidth = 0.5
  ) +
  
  facet_wrap(~Source, nrow = 1) +
  
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.25),
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  scale_fill_manual(
    values = c(
      "Post-1850" = "#FF4B55",
      "Pre-1850" = "#00B5B5"
    )
  ) +
  
  labs(
    x = "Model scenario",
    y = "Mean estimated contribution",
    fill = "Period"
  ) +
  
  theme_bw() +
  
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 9
    ),
    strip.background = element_rect(fill = "grey85"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_sensitivity_2

ggsave(
  filename = "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/period_sensitivity_CT.pdf",
  plot = p_sensitivity_2,
  width = 8,
  height = 5
)




##################################################################################### Updated two endember model 

library(tidyverse)
library(readxl)
library(gt)

# ============================================================
# 1. Split atmospheric endmember data
# ============================================================

Hg0 <- endmembers %>%
  filter(endmember == "gaesous Hg0") %>%
  filter(is.finite(Delta200Hg))

Hg2 <- endmembers %>%
  filter(endmember == "rainfall Hg") %>%
  filter(is.finite(Delta200Hg))


# ============================================================
# 2. Generate random source proportions
# ============================================================

# Two-source Dirichlet prior.
# alpha = c(1,1): uniform prior across the interval.
# alpha = c(0.5,0.5): favours extreme proportions.
# alpha = c(2,2): favours more equal proportions.

random_props_2 <- function(n, alpha = c(1, 1)) {
  
  p <- matrix(
    rgamma(n * 2, shape = rep(alpha, each = n)),
    ncol = 2
  )
  
  p <- p / rowSums(p)
  
  colnames(p) <- c("Hg0", "Hg2")
  
  p
}


# ============================================================
# 3. Two-endmember mass-balance function
# ============================================================

run_D200_model <- function(
    lake,
    Hg0,
    Hg2,
    n_iter = 100000,
    accept_frac = 0.01,
    alpha = c(1, 1),
    scenario = "Baseline") {
  
  results <- vector("list", nrow(lake))
  
  for (i in seq_len(nrow(lake))) {
    
    # Observed sediment isotope value
    obs200 <- lake$Delta200Hg[i]
    
    if (!is.finite(obs200)) next
    
    # --------------------------------------------------------
    # Generate candidate source proportions
    # --------------------------------------------------------
    
    props <- random_props_2(n_iter, alpha)
    
    # --------------------------------------------------------
    # Resample atmospheric endmember values
    # --------------------------------------------------------
    
    g <- Hg0$Delta200Hg[
      sample(nrow(Hg0), n_iter, replace = TRUE)
    ]
    
    h <- Hg2$Delta200Hg[
      sample(nrow(Hg2), n_iter, replace = TRUE)
    ]
    
    # --------------------------------------------------------
    # Predict sediment Delta200Hg
    # --------------------------------------------------------
    
    pred200 <-
      props[, "Hg0"] * g +
      props[, "Hg2"] * h
    
    # --------------------------------------------------------
    # Calculate misfit
    # --------------------------------------------------------
    
    error <- (pred200 - obs200)^2
    
    # Retain the best-fitting simulations
    cutoff <- quantile(
      error,
      probs = accept_frac,
      na.rm = TRUE
    )
    
    best <- props[
      error <= cutoff,
      ,
      drop = FALSE
    ]
    
    if (nrow(best) == 0) next
    
    # --------------------------------------------------------
    # Summarise accepted source proportions
    # --------------------------------------------------------
    
    results[[i]] <- tibble(
      
      Scenario = scenario,
      Lake = lake$Lake[i],
      Depth = lake$Depth[i],
      AD = lake$AD[i],
      
      Hg0_lo = quantile(best[, "Hg0"], 0.25),
      Hg0_med = median(best[, "Hg0"]),
      Hg0_hi = quantile(best[, "Hg0"], 0.75),
      
      Hg2_lo = quantile(best[, "Hg2"], 0.25),
      Hg2_med = median(best[, "Hg2"]),
      Hg2_hi = quantile(best[, "Hg2"], 0.75),
      
      n_accepted = nrow(best)
    )
    
    cat(
      "Finished", scenario,
      "- sample", i, "of", nrow(lake), "\n"
    )
  }
  
  bind_rows(results)
}


# ============================================================
# 4. Run acceptance threshold and prior sensitivity analyses
# ============================================================

set.seed(123)

sensitivity_D200 <- bind_rows(
  
  # ----------------------------------------------------------
  # Baseline model
  # ----------------------------------------------------------
  
  run_D200_model(
    combo_lakes, Hg0, Hg2,
    accept_frac = 0.01,
    alpha = c(1, 1),
    scenario = "Baseline"
  ),
  
  # ----------------------------------------------------------
  # Acceptance threshold sensitivity
  # ----------------------------------------------------------
  
  run_D200_model(
    combo_lakes, Hg0, Hg2,
    accept_frac = 0.005,
    alpha = c(1, 1),
    scenario = "0.5% acceptance"
  ),
  
  run_D200_model(
    combo_lakes, Hg0, Hg2,
    accept_frac = 0.02,
    alpha = c(1, 1),
    scenario = "2% acceptance"
  ),
  
  run_D200_model(
    combo_lakes, Hg0, Hg2,
    accept_frac = 0.05,
    alpha = c(1, 1),
    scenario = "5% acceptance"
  ),
  
  # ----------------------------------------------------------
  # Prior sensitivity
  # ----------------------------------------------------------
  
  run_D200_model(
    combo_lakes, Hg0, Hg2,
    accept_frac = 0.01,
    alpha = c(0.5, 0.5),
    scenario = "Extreme-proportion prior"
  ),
  
  run_D200_model(
    combo_lakes, Hg0, Hg2,
    accept_frac = 0.01,
    alpha = c(2, 2),
    scenario = "Equal-proportion prior"
  )
)


# ============================================================
# 5. Export sensitivity results
# ============================================================

write.csv(
  sensitivity_D200,
  "D200_mass_balance_sensitivity.csv",
  row.names = FALSE
)


# ============================================================
# 6. Baseline results
# ============================================================

results_D200 <- sensitivity_D200 %>%
  filter(Scenario == "Baseline")

results_D200



# ============================================================
# Overall summary: baseline model
# ============================================================

overall_summary_D200 <- results_D200 %>%
  
  summarise(
    
    `Atmospheric Hg(II)` = sprintf(
      "%.1f (%.1f–%.1f)",
      mean(Hg2_med, na.rm = TRUE) * 100,
      mean(Hg2_lo, na.rm = TRUE) * 100,
      mean(Hg2_hi, na.rm = TRUE) * 100
    ),
    
    `Gaseous Hg(0)` = sprintf(
      "%.1f (%.1f–%.1f)",
      mean(Hg0_med, na.rm = TRUE) * 100,
      mean(Hg0_lo, na.rm = TRUE) * 100,
      mean(Hg0_hi, na.rm = TRUE) * 100
    )
  )


overall_summary_D200


overall_sensitivity_D200 <- sensitivity_D200 %>%
  
  group_by(Scenario) %>%
  
  summarise(
    
    Hg0_mean = mean(Hg0_med, na.rm = TRUE) * 100,
    Hg0_sd = sd(Hg0_med, na.rm = TRUE) * 100,
    
    Hg2_mean = mean(Hg2_med, na.rm = TRUE) * 100,
    Hg2_sd = sd(Hg2_med, na.rm = TRUE) * 100,
    
    .groups = "drop"
  )


overall_sensitivity_D200

