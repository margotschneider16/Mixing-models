
library(readxl)

library(tidyverse)
library(ggplot2)
library(gt)
### read endmembers
endmembers <- read_excel("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/endmember.xlsx")

## import model outputs 
LK1<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/lk1_Hg_mixing_results.csv")
EM<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/EM_Hg_mixing_results.csv")
CT<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/CT_Hg_mixing_results.csv")
#GG<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/GG_Hg_mixing_results.csv")
DP2<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/DP2_Hg_mixing_results.csv")


####Merge 
combined<- bind_rows(LK1, EM, CT, DP2)

mix_summary_clean <- combined %>%
  
  # Define pre/post 1850
  mutate(
    Period = case_when(
      AD < 1850 ~ "Pre-1850",
      AD >= 1850 ~ "Post-1850",
      TRUE ~ NA_character_
    )
  ) %>%
  
  group_by(Lake, Period) %>%
  
  summarise(
    
    Guano = sprintf(
      "%.1f (%.1f–%.1f)",
      median(guano_med, na.rm = TRUE) * 100,
      median(guano_lo, na.rm = TRUE) * 100,
      median(guano_hi, na.rm = TRUE) * 100
    ),
    
    `Atmospheric Hg²⁺` = sprintf(
      "%.1f (%.1f–%.1f)",
      median(Hg2_med, na.rm = TRUE) * 100,
      median(Hg2_lo, na.rm = TRUE) * 100,
      median(Hg2_hi, na.rm = TRUE) * 100
    ),
    
    `Soil/moss` = sprintf(
      "%.1f (%.1f–%.1f)",
      median(soil_med, na.rm = TRUE) * 100,
      median(soil_lo, na.rm = TRUE) * 100,
      median(soil_hi, na.rm = TRUE) * 100
    ),
    
    .groups = "drop"
  ) %>%
  
  mutate(
    Lake = factor(
      Lake,
      levels = c("Lake_1", "Emerald", "Cumberland_Tarn", "Green_Gorge", "DP2")
    ),
    Period = factor(
      Period,
      levels = c("Pre-1850", "Post-1850")
    )
  ) %>%
  
  arrange(Lake, Period)


# Table


mix_summary_clean %>%
  gt(groupname_col = "Lake") %>%
  
  tab_header(
    title = md("**Estimated Hg source contributions**"),
    subtitle = "Median contribution (%) with interquartile ranges"
  ) %>%
  
  cols_label(
    Period = "Period",
    Guano = "Guano",
    `Atmospheric Hg²⁺` = "Atmospheric Hg²⁺",
    `Soil/moss` = "Soil/moss"
  ) %>%
  
  cols_align(
    align = "center",
    columns = c(Period, Guano, `Atmospheric Hg²⁺`, `Soil/moss`)
  ) %>%
  
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_row_groups()
  ) %>%
  
  tab_source_note(
    source_note = md(
      "**Note:** Values are median estimated source contributions, with the 2.5th–97.5th percentile credible interval in parentheses."
    )
  ) %>%
  
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(16),
    heading.subtitle.font.size = px(12),
    row_group.font.weight = "bold",
    column_labels.font.weight = "bold",
    table.border.top.style = "solid",
    table.border.bottom.style = "solid",
    data_row.padding = px(6)
  )


#### import lake data for a combo figure
lake_lk1<- read_excel("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/lk1_Hgiso_mm.xlsx")
lake_CT <- read_excel("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/CT_Hgiso_mm.xlsx")
lake_EM <- read_excel("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/EM_Hgiso_mm.xlsx")
#lake_GG <- read_excel("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/GG_Hgiso_mm.xlsx")
lake_DP2<- read_excel("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/DP2_Hgiso_mm.xlsx")

combo_lakes<-combined<- bind_rows(lake_lk1, lake_CT, lake_EM, lake_DP2)

library(ggplot2)
library(dplyr)
library(ggnewscale)

lake_iso <- combo_lakes %>%
  mutate(
    period = if_else(AD < 1850, "Pre-1850", "Post-1850")
  ) %>%
  arrange(Lake, AD)

lake_colors_2 <- c(
  "Emerald" = "#713e5a",
  "Lake_1" = "#FF8552",
  "Cumberland_Tarn" = "#63a375",
  "DP2" = "#ca6680",
  "Green_Gorge" = "#6C809A"
)

endmember_cols <- c(
  "soil_moss" = "#8FB339",
  "guano" = "pink",
  "rainfall Hg" = "#56B4E9"
)

p2 <- ggplot() +
  
  # Endmember confidence ellipses
  stat_ellipse(
    data = endmembers,
    aes(
      x = Delta199Hg,
      y = Delta200Hg,
      fill = endmember,
      colour = endmember
    ),
    type = "norm",
    level = 0.67,
    geom = "polygon",
    alpha = 0.15,
    linewidth = 0.3
  ) +
  
  scale_colour_manual(values = endmember_cols) +
  scale_fill_manual(values = endmember_cols) +
  
  # Start a separate colour scale for lake samples
  ggnewscale::new_scale_colour() +
  
  # Lake samples
  geom_point(
    data = lake_iso,
    aes(
      x = Delta199Hg,
      y = Delta200Hg,
      colour = Lake,
      alpha = period
    ),
    size = 3,
    shape = 17
  ) +
  
  scale_colour_manual(values = lake_colors_2) +
  
  scale_alpha_manual(
    values = c(
      "Pre-1850" = 0.65,
      "Post-1850" = 1
    )
  ) +
  
  labs(
    x = expression(Delta^{199}*Hg~("permille")),
    y = expression(Delta^{200}*Hg~("permille")),
    colour = "Lake",
    fill = "Endmember",
    alpha = "Period"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  )

p2

ggsave(
  filename = "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/endmembers_withlake.pdf",
  plot = p2,
  width = 8,
  height = 5
)


############ Combined mass balance ############################
library(dplyr)

######### With SD
# ============================================================
# Split atmospheric endmember data
# ============================================================

Hg0 <- endmembers %>%
  filter(endmember == "gaesous Hg0")

Hg2 <- endmembers %>%
  filter(endmember == "rainfall Hg")


# ============================================================
# Monte Carlo settings
# ============================================================

n_iter <- 100000

results_D200 <- data.frame()

combo_lakes <- combo_lakes %>%
  mutate(period = ifelse(AD < 1850, "Pre-1850", "Post-1850"))


# ============================================================
# Run model for every lake sample
# ============================================================

for(i in 1:nrow(combo_lakes)) {
  
  # Observed Delta200Hg
  obs200 <- combo_lakes$Delta200Hg[i]
  
  
  # ----------------------------------------------------------
  # Randomly sample Hg0 and Hg2+ endmember values
  # ----------------------------------------------------------
  
  Hg0_sample <- Hg0$Delta200Hg[
    sample(nrow(Hg0), n_iter, replace = TRUE)
  ]
  
  Hg2_sample <- Hg2$Delta200Hg[
    sample(nrow(Hg2), n_iter, replace = TRUE)
  ]
  
  
  # ----------------------------------------------------------
  # Mass balance
  #
  # obs = f_Hg0 * Hg0 + f_Hg2 * Hg2
  #
  # f_Hg2 = 1 - f_Hg0
  # ----------------------------------------------------------
  
  f_Hg0 <- (
    obs200 - Hg2_sample
  ) / (
    Hg0_sample - Hg2_sample
  )
  
  f_Hg2 <- 1 - f_Hg0
  
##
  
  valid <- (
    f_Hg0 >= 0 &
      f_Hg0 <= 1 &
      f_Hg2 >= 0 &
      f_Hg2 <= 1
  )
  
  f_Hg0 <- f_Hg0[valid]
  f_Hg2 <- f_Hg2[valid]
  
  
  # ----------------------------------------------------------
  # Summarise source contributions as mean ± SD
  # ----------------------------------------------------------
  
  out <- data.frame(
    
    Lake = combo_lakes$Lake[i],
    Depth = combo_lakes$Depth[i],
    AD = combo_lakes$AD[i],
    Period = combo_lakes$period[i],
    
    Hg0_mean = mean(f_Hg0, na.rm = TRUE),
    Hg0_sd = sd(f_Hg0, na.rm = TRUE),
    
    Hg2_mean = mean(f_Hg2, na.rm = TRUE),
    Hg2_sd = sd(f_Hg2, na.rm = TRUE)
  )
  
  
  # Add results
  results_D200 <- bind_rows(
    results_D200,
    out
  )
  
  
  cat(
    "Finished sample",
    i,
    "of",
    nrow(combo_lakes),
    "\n"
  )
}


# ============================================================
# View results
# ============================================================

results_D200

########## Summary table: mean ± SD

mix_summary_clean2 <- results_D200 %>%
  
  group_by(Lake) %>%
  
  summarise(
    
    `Atmospheric Hg²⁺` = sprintf(
      "%.1f ± %.1f",
      mean(Hg2_mean, na.rm = TRUE) * 100,
      mean(Hg2_sd, na.rm = TRUE) * 100
    ),
    
    `gaesous Hg0` = sprintf(
      "%.1f ± %.1f",
      mean(Hg0_mean, na.rm = TRUE) * 100,
      mean(Hg0_sd, na.rm = TRUE) * 100
    ),
    
    .groups = "drop"
  ) %>%
  
  mutate(
    Lake = factor(
      Lake,
      levels = c(
        "Lake_1",
        "Emerald",
        "Cumberland_Tarn",
        "Green_Gorge",
        "DP2"
      )
    )
  ) %>%
  
  arrange(Lake)


# Table
mix_summary_clean2 %>%
  gt(groupname_col = "Lake") %>%
  
  tab_header(
    title = md("**Estimated Hg source Δ200Hg**"),
    subtitle = "Mean contribution (%) ± SD"
  ) %>%
  
  cols_label(
    `Atmospheric Hg²⁺` = "Atmospheric Hg²⁺",
    `gaesous Hg0` = "gaseous Hg0"
  ) %>%
  
  cols_align(
    align = "center",
    columns = c(
      `gaesous Hg0`,
      `Atmospheric Hg²⁺`
    )
  ) %>%
  
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_row_groups()
  ) %>%
  
  tab_source_note(
    source_note = md(
      "**Note:** Values are mean estimated source contributions, with standard deviation (SD) shown in parentheses."
    )
  ) %>%
  
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(16),
    heading.subtitle.font.size = px(12),
    row_group.font.weight = "bold",
    column_labels.font.weight = "bold",
    table.border.top.style = "solid",
    table.border.bottom.style = "solid",
    data_row.padding = px(6)
  )


##### Overall average####
overall_summary <- results_D200 %>%
  summarise(
    
    `Atmospheric Hg²⁺` = sprintf(
      "%.1f ± %.1f",
      mean(Hg2_mean, na.rm = TRUE) * 100,
      sd(Hg2_mean, na.rm = TRUE) * 100
    ),
    
    `gaseous Hg0` = sprintf(
      "%.1f ± %.1f",
      mean(Hg0_mean, na.rm = TRUE) * 100,
      sd(Hg0_mean, na.rm = TRUE) * 100
    )
  )

overall_summary



mix_summary_clean2 <- results_D200 %>%
  
  group_by(Lake) %>%
  
  summarise(
    
    `Atmospheric Hg²⁺` = sprintf(
      "%.1f ± %.1f",
      mean(Hg2_mean, na.rm = TRUE) * 100,
      sd(Hg2_mean, na.rm = TRUE) * 100
    ),
    
    `gaseous Hg0` = sprintf(
      "%.1f ± %.1f",
      mean(Hg0_mean, na.rm = TRUE) * 100,
      sd(Hg0_mean, na.rm = TRUE) * 100
    ),
    
    .groups = "drop"
  ) %>%
  
  mutate(
    Lake = factor(
      Lake,
      levels = c(
        "Lake_1",
        "Emerald",
        "Cumberland_Tarn",
        "Green_Gorge",
        "DP2"
      )
    )
  ) %>%
  
  arrange(Lake)
mix_summary_clean2 


##############Pairwise comparison ####################################

endmember_data <- endmembers %>%
  mutate(
    Endmember = case_when(
      endmember %in% c("soil_moss") ~ "Catchment",
      endmember == "guano" ~ "Guano",
      endmember == "rainfall Hg" ~ "Atmospheric Hg2+",
      endmember == "gaseous Hg0" ~ "Hg0",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(endmember))

# Isotopes to compare
isotopes <- c(
  "Delta199Hg",
  "Delta200Hg"
)

# Endmember pairs
pairs <- list(
  c("Catchment", "Guano"),
  c("Catchment", "Atmospheric Hg2+"),
  c("Guano", "Atmospheric Hg2+")
)

# Colours for endmembers
endmember_cols <- c(
  "Catchment" = "#8FB339",
  "Guano" = "pink",
  "Atmospheric Hg2+" = "#56B4E9"
)

# Calculate density distributions and their overlap
density_data <- map_dfr(isotopes, function(iso) {
  
  map_dfr(pairs, function(pair) {
    
    x <- endmember_data %>%
      filter(Endmember == pair[1]) %>%
      pull(all_of(iso)) %>%
      na.omit()
    
    y <- endmember_data %>%
      filter(Endmember == pair[2]) %>%
      pull(all_of(iso)) %>%
      na.omit()
    
    if (length(x) < 3 || length(y) < 3 ||
        length(unique(x)) < 2 || length(unique(y)) < 2) {
      return(tibble())
    }
    
    # Shared bandwidth and density range
    pooled <- c(x, y)
    bw <- bw.nrd0(pooled)
    
    if (!is.finite(bw) || bw <= 0) return(tibble())
    
    lower <- min(pooled) - 4 * bw
    upper <- max(pooled) + 4 * bw
    
    dx <- density(
      x, bw = bw, from = lower, to = upper, n = 512
    )
    
    dy <- density(
      y, bw = bw, from = lower, to = upper, n = 512
    )
    
    tibble(
      Isotope = iso,
      Pair = paste(pair[1], "vs", pair[2]),
      Value = dx$x,
      Density_1 = dx$y,
      Density_2 = dy$y,
      Overlap = pmin(dx$y, dy$y),
      Endmember_1 = pair[1],
      Endmember_2 = pair[2]
    )
  })
})

# Convert distributions to long format for plotting
density_long <- density_data %>%
  select(
    Isotope, Pair, Value, Overlap,
    Endmember_1, Endmember_2,
    Density_1, Density_2
  ) %>%
  pivot_longer(
    cols = c(Density_1, Density_2),
    names_to = "Distribution",
    values_to = "Density"
  ) %>%
  mutate(
    Endmember = if_else(
      Distribution == "Density_1",
      Endmember_1,
      Endmember_2
    )
  )


# Plot
hg_overlap <- ggplot() +
  
  # Shaded area showing the overlap between distributions
  geom_area(
    data = density_data,
    aes(x = Value, y = Overlap),
    fill = "grey65",
    alpha = 0.7
  ) +
  
  # Individual endmember density distributions
  geom_line(
    data = density_long,
    aes(
      x = Value,
      y = Density,
      colour = Endmember
    ),
    linewidth = 1.1
  ) +
  
  facet_grid(
    Isotope ~ Pair,
    scales = "free"
  ) +
  
  scale_colour_manual(values = endmember_cols) +
  
  labs(
    x = "DeltaHg",
    y = "Density",
    colour = "Endmember"
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text = element_text(colour = "black"),
    panel.spacing = unit(1, "lines")
  )

hg_overlap

overlap_labels <- density_data %>%
  group_by(Isotope, Pair) %>%
  summarise(
    OVL = sum(
      (Overlap[-1] + Overlap[-n()]) / 2 * diff(Value)
    ),
    label_x = Value[which.max(Overlap)],
    label_y = max(Overlap) * 0.55,
    .groups = "drop"
  ) %>%
  mutate(
    overlap_percent = OVL * 100,
    label = paste0(round(overlap_percent, 1), "%")
  )



combo<- hg_overlap+ geom_label(
  data = overlap_labels,
  aes(
    x = label_x,
    y = label_y,
    label = label
  ),
  inherit.aes = FALSE,
  fill = "white",
  colour = "black",
  alpha = 0.9,
  size = 3.5,
  fontface = "bold",
  label.size = 0.2
) 
combo

ggsave(filename = "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/overlap.pdf",
plot = combo,
width = 8,
height = 5
)

library(patchwork)

combined_plot <- wrap_plots(p2, combo, ncol = 1)
combined_plot

ggsave(filename = "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/overlap_combined_suuporting.pdf",
       plot = combined_plot,
       width = 8,
       height = 10
)

############################################################# New mixing model combined ####################################################################################


library(readxl)

library(tidyverse)
library(ggplot2)
library(gt)
### read endmembers
endmembers <- read_excel("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/data/endmember.xlsx")

## import model outputs 
LK1<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/Mixing models/LK1_mixing_model_sensitivity.csv")
EM<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/Mixing models/EM_mixing_model_sensitivity.csv")
CT<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/Mixing models/CT_mixing_model_sensitivity.csv")
#GG<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/GG_Hg_mixing_results.csv")
DP2<-read_csv("~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/Mixing models/DP2_mixing_model_sensitivity.csv")


####Merge 
combined<- bind_rows(LK1, EM, CT, DP2)

mix_summary_clean <- combined %>% filter(Scenario == "Baseline") %>%
  
  # Define pre/post 1850
  mutate(
    Period = case_when(
      AD < 1850 ~ "Pre-1850",
      AD >= 1850 ~ "Post-1850",
      TRUE ~ NA_character_
    )
  ) %>%
  
  group_by(Lake, Period) %>%
  
  summarise(
    
    Guano = sprintf(
      "%.1f (%.1f–%.1f)",
      median(guano_med, na.rm = TRUE) * 100,
      median(guano_lo, na.rm = TRUE) * 100,
      median(guano_hi, na.rm = TRUE) * 100
    ),
    
    `Atmospheric Hg²⁺` = sprintf(
      "%.1f (%.1f–%.1f)",
      median(Hg2_med, na.rm = TRUE) * 100,
      median(Hg2_lo, na.rm = TRUE) * 100,
      median(Hg2_hi, na.rm = TRUE) * 100
    ),
    
    `Soil/moss` = sprintf(
      "%.1f (%.1f–%.1f)",
      median(soil_med, na.rm = TRUE) * 100,
      median(soil_lo, na.rm = TRUE) * 100,
      median(soil_hi, na.rm = TRUE) * 100
    ),
    
    .groups = "drop"
  ) %>%
  
  mutate(
    Lake = factor(
      Lake,
      levels = c("Lake_1", "Emerald", "Cumberland_Tarn", "Green_Gorge", "DP2")
    ),
    Period = factor(
      Period,
      levels = c("Pre-1850", "Post-1850")
    )
  ) %>%
  
  arrange(Lake, Period)


# Table


mix_summary_clean %>%
  gt(groupname_col = "Lake") %>%
  
  tab_header(
    title = md("**Estimated Hg source contributions**"),
    subtitle = "Median contribution (%) with interquartile ranges"
  ) %>%
  
  cols_label(
    Period = "Period",
    Guano = "Guano",
    `Atmospheric Hg²⁺` = "Atmospheric Hg²⁺",
    `Soil/moss` = "Soil/moss"
  ) %>%
  
  cols_align(
    align = "center",
    columns = c(Period, Guano, `Atmospheric Hg²⁺`, `Soil/moss`)
  ) %>%
  
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_row_groups()
  ) %>%
  
  tab_source_note(
    source_note = md(
      "**Note:** Values are median estimated source contributions, with the 2.5th–97.5th percentile credible interval in parentheses."
    )
  ) %>%
  
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(16),
    heading.subtitle.font.size = px(12),
    row_group.font.weight = "bold",
    column_labels.font.weight = "bold",
    table.border.top.style = "solid",
    table.border.bottom.style = "solid",
    data_row.padding = px(6)
  )


########## import and combined figure for a summporting information table of sensitivity analyses and priors ######################################################

library(magick)

fig_CT_sense <- image_read_pdf(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/p_sensitivity_CT.pdf",
  density = 600
)

fig_EM_sense <- image_read_pdf(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/p_sensitivity_EM.pdf",
  density = 600
)

fig_DP2_sense <- image_read_pdf(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/p_sensitivity_DP2.pdf",
  density = 600
)

fig_Lk1_sense <- image_read_pdf(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/p_sensitivity_lk1.pdf",
  density = 600
)


fig_CT_p <- image_read_pdf(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/period_sensitivity_CT.pdf",
  density = 600
)

fig_EM_p <- image_read_pdf(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/period_sensitivity_EM.pdf",
  density = 600
)

fig_Lk1_p <- image_read_pdf(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/period_sensitivity_lk1.pdf",
  density = 600
)

fig_DP2_p <- image_read_pdf(
  "~/Library/CloudStorage/OneDrive-AustralianNationalUniversity/GitHub/mixing_model/period_sensitivity_DP2.pdf",
  density = 600
)


# Resize figures to a consistent width
resize_fig <- function(img) {
  image_resize(img, "1800x")
}

# Acceptance sensitivity (left column)

# Acceptance threshold
fig_CT_sense_l <- add_lake_label(fig_CT_sense, "Cumberland Tarn")
fig_EM_sense_l <- add_lake_label(fig_EM_sense, "Emerald Lake")
fig_DP2_sense_l <- add_lake_label(fig_DP2_sense, "DP2")
fig_Lk1_sense_l <- add_lake_label(fig_Lk1_sense, "Lake 1")



# Prior sensitivity
fig_CT_p_l <- add_lake_label(fig_CT_p, "Cumberland Tarn")
fig_EM_p_l <- add_lake_label(fig_EM_p, "Emerald Lake")
fig_DP2_p_l <- add_lake_label(fig_DP2_p, "DP2")
fig_Lk1_p_l <- add_lake_label(fig_Lk1_p, "Lake 1")




acceptance <- image_append(
  c(
    resize_fig(fig_CT_sense),
    resize_fig(fig_EM_sense),
    resize_fig(fig_DP2_sense),
    resize_fig(fig_Lk1_sense)
  ),
  stack = TRUE
)

# Prior sensitivity (right column)
prior <- image_append(
  c(
    resize_fig(fig_CT_p),
    resize_fig(fig_EM_p),
    resize_fig(fig_DP2_p),
    resize_fig(fig_Lk1_p)
  ),
  stack = TRUE
)




# Combine columns horizontally
combined_sensitivity <- image_append(
  c(acceptance, prior),
  stack = FALSE
)

# Display
plot(combined_sensitivity)

# Save
image_write(
  combined_sensitivity,
  path = "combined_sensitivity.pdf",
  format = "pdf",
  density = 600
)


library(ggplot2)
library(magick)

# Create a lake-name heading using ggplot
make_label <- function(label, width = 1800, height = 120) {

  p <- ggplot() +
    annotate(
      "text",
      x = 0,
      y = 0,
      label = label,
      hjust = 0,
      fontface = "bold",
      size = 7
    ) +
    xlim(-0.1, 1) +
    ylim(-1, 1) +
    theme_void() +
    theme(
      plot.margin = margin(5, 20, 5, 40)
    )

  f <- tempfile(fileext = ".png")
  ggsave(f, p, width = width / 300, height = height / 300, dpi = 300)
  image_read(f)
}

# Add label above each figure
label_figure <- function(img, label) {
  img <- image_resize(img, "1800x")
  heading <- make_label(label)
  image_append(c(heading, img), stack = TRUE)
}

# Acceptance sensitivity
acceptance <- image_append(
  c(
    label_figure(fig_CT_sense, "Cumberland Tarn"),
    label_figure(fig_EM_sense, "Emerald Lake"),
    label_figure(fig_DP2_sense, "DP2"),
    label_figure(fig_Lk1_sense, "Lake 1")
  ),
  stack = TRUE
)

# Prior sensitivity
prior <- image_append(
  c(
    label_figure(fig_CT_p, "Cumberland Tarn"),
    label_figure(fig_EM_p, "Emerald Lake"),
    label_figure(fig_DP2_p, "DP2"),
    label_figure(fig_Lk1_p, "Lake 1")
  ),
  stack = TRUE
)

# Combine
combined_sensitivity <- image_append(
  c(acceptance, prior),
  stack = FALSE
)

plot(combined_sensitivity)

# Export PDF
image_write(
  combined_sensitivity,
  "combined_sensitivity.pdf",
  format = "pdf"
)

# Export PDF
image_write(
  combined_sensitivity,
  "combined_sensitivity.png",
  format = "png"
)





################################### Updated two endmeber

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


mix_summary_D200 <- results_D200 %>%
  
  group_by(Lake) %>%
  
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
    ),
    
    .groups = "drop"
  ) %>%
  
  mutate(
    Lake = factor(
      Lake,
      levels = c(
        "Lake_1",
        "Emerald",
        "Cumberland_Tarn",
        "Green_Gorge",
        "DP2"
      )
    )
  ) %>%
  
  arrange(Lake)


mix_summary_D200 %>%
  
  gt(groupname_col = "Lake") %>%
  
  tab_header(
    title = md("**Estimated atmospheric Hg source contributions**"),
    subtitle = "Mean sample-level median (%) with mean sample-level interquartile range"
  ) %>%
  
  cols_align(
    align = "center",
    columns = c(
      `Atmospheric Hg(II)`,
      `Gaseous Hg(0)`
    )
  ) %>%
  
  tab_source_note(
    source_note = md(
      "**Note:** Values show the mean of sample-level median source proportions across each lake. Parentheses show the mean sample-level 25th–75th percentile range from accepted Monte Carlo simulations. Sediment analytical uncertainty is not propagated."
    )
  )




## sensitivty

sensitivity_summary_D200 <- sensitivity_D200 %>%
  
  group_by(Lake, Scenario) %>%
  
  summarise(
    
    Hg0_mean = mean(Hg0_med, na.rm = TRUE) * 100,
    Hg0_sd = sd(Hg0_med, na.rm = TRUE) * 100,
    
    Hg2_mean = mean(Hg2_med, na.rm = TRUE) * 100,
    Hg2_sd = sd(Hg2_med, na.rm = TRUE) * 100,
    
    .groups = "drop"
  ) %>%
  
  arrange(Lake, Scenario)


sensitivity_summary_D200




# ============================================================
# Overall summary: baseline model (mean ± SD)
# ============================================================

overall_summary_D200 <- results_D200 %>%
  filter(Scenario == "Baseline") %>%
  summarise(
    `Atmospheric Hg(II)` = sprintf(
      "%.1f ± %.1f",
      mean(Hg2_med, na.rm = TRUE) * 100,
      sd(Hg2_med, na.rm = TRUE) * 100
    ),
    
    `Gaseous Hg(0)` = sprintf(
      "%.1f ± %.1f",
      mean(Hg0_med, na.rm = TRUE) * 100,
      sd(Hg0_med, na.rm = TRUE) * 100
    )
  )

overall_summary_D200

