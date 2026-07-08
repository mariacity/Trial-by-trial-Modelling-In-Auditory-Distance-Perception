library(lme4)
library(dplyr)
library(ggplot2)
library(ggeffects)
library(tidyverse)
library(tibble)



#DATA PREPARATION

data_n <- read.csv("/Users/friedrichdr.scherer/Desktop/Bachelor Thesis/distance_anchoring/analysis/distance_anchoring_data_Basti.csv")


#training blocks
df_centered <- data_n %>%
  filter(cond_id %in% c(1, 2)) %>%
  filter(block_id %in% c(1, 2, 4)) %>%
  mutate(
    
    #centering   
    #block_id = as.numeric(as.character(block_id)), #block_id as numeric variable
    block_id = as.factor(block_id),
    dist_cent = speaker_distance - 7, 
    resp_cent = response_distance - 7, 
    cond_id = as.factor(cond_id),
    sub_id = as.factor(sub_id)
  )

#calculating delta_distance, (previous error)

df_clean <- df_centered %>%
  group_by(sub_id, block_id) %>%
  arrange(sub_id, block_id, event_id) %>% 
  mutate(
    delta_distance = dist_cent - lag(dist_cent),
    previous_error = lag(signed_error)
  ) %>%
  
  
  filter(!is.na(delta_distance)) %>% 
  ungroup()



#generalisation data

df_block6 <- data_n %>%
  filter(cond_id %in% c(1,2)) %>%
  filter(block_id %in% c(6))




#calculating delta_distance, (previous error)

df_block6 <- df_block6 %>%
  group_by(sub_id) %>% 
  arrange(event_id, .by_group = TRUE) %>% 
  mutate(
    delta_distance = speaker_distance - lag(speaker_distance),
    previous_error = lag(signed_error)
  ) %>% 
  filter(!is.na(delta_distance)) %>% 
  ungroup()







#2. LINEAR MIXED-EFFECTS MODELS

#Training blocks
#basic model
model_cent <- lmer(resp_cent ~ dist_cent * cond_id * block_id
                   + (1 + dist_cent | sub_id), data = df_clean)


#model including delta_distance
model_cent_dd <- lmer(resp_cent ~ dist_cent * cond_id * block_id + delta_distance
                      + (1 + dist_cent | sub_id), data = df_clean)



#generalisation block
#basic model
model_cent6 <- lmer(response_distance ~ speaker_distance * cond_id + (1 + speaker_distance | sub_id), 
                    data = df_block6)

#model including delta_distance
model_cent6_dd <- lmer(response_distance ~ speaker_distance * cond_id + delta_distance + 
                         (1 + speaker_distance | sub_id), 
                       data = df_block6)


#CALCULATING MODEL RESIDUALS

#training blocks
#basic model
df_clean$resid_model_cent <- residuals(model_cent)

#model including delta_distance
df_clean$resid_model_cent_dd <- residuals(model_cent_dd)


#generalisation block
#basic model
df_block6$resid_model_cent6 <- residuals(model_cent6)

#model including delta_distance
df_block6$resid_model_cent6_dd <- residuals(model_cent6_dd)




#################################################################################
#PLOTS

#Raw Data
#Training Blocks


df_subject_means <- df_clean %>%
  filter(!is.na(speaker_distance) & !is.na(response_distance)) %>%
  group_by(sub_id, block_id, cond_id, speaker_distance) %>%
  summarise(
    mean_response_sub = mean(response_distance, na.rm = TRUE),
    .groups = "drop"
  )

df_grand_means <- df_subject_means %>%
  group_by(block_id, cond_id, speaker_distance) %>%
  summarise(
    mean_raw_response = mean(mean_response_sub, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    block_label = case_when(
      block_id == 1 ~ "Block 1: No View",
      block_id == 2 ~ "Block 2: Limited View",
      block_id == 4 ~ "Block 4: After Training",
      TRUE ~ paste("Block", block_id)
    ),
    cond_label = case_when(
      cond_id == 1 ~ "Group I. Close-Trained (3-7 m)",
      cond_id == 2 ~ "Group II. Far-Trained (7-11 m)"
    )
  )

ggplot(
  df_grand_means, 
  aes(
    x = speaker_distance, 
    y = mean_raw_response,   
    color = cond_label, 
    group = cond_label
  )
) +
  geom_point(size = 2.5) +   
  geom_line(linewidth = 1) +
  geom_abline(
    slope = 1, 
    intercept = 0, 
    linetype = "dashed", 
    color = "gray50"
  ) + 
  facet_wrap(~ block_label, nrow = 1) + 
  scale_color_manual(
    values = c(
      "Group I. Close-Trained (3-7 m)" = "#459", 
      "Group II. Far-Trained (7-11 m)" = "darkolivegreen3"
    )
  ) +
  # NEU: Achsenskalierung von 2 bis 12 in 2er-Schritten definieren
  scale_x_continuous(breaks = seq(3, 11, by = 1)) +
  scale_y_continuous(breaks = seq(3, 11, by = 1)) +
  # NEU: Grenzen festzurren und das 1:1 Seitenverhältnis erzwingen
  coord_fixed(ratio = 1, xlim = c(3, 11), ylim = c(3, 11)) +
  labs(
    x = "Speaker Distance (m)",
    y = "Mean Response Distance (m)",
    color = "Group",
    title = "Empirical Data Means per Speaker Distance"
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(color = "black", fill = "white", linewidth = 0.8),
    strip.text = element_text(face = "bold", size = 11)
  )


###############################################################################
#Raw Data
#Block 6

df_subject_means <- df_block6 %>%
  filter(!is.na(speaker_distance) & !is.na(response_distance)) %>%
  group_by(sub_id, block_id, cond_id, speaker_distance) %>%
  summarise(
    mean_response_sub = mean(response_distance, na.rm = TRUE),
    .groups = "drop"
  )

df_grand_means <- df_subject_means %>%
  group_by(block_id, cond_id, speaker_distance) %>%
  summarise(
    mean_raw_response = mean(mean_response_sub, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    block_label = case_when(
      block_id == 6 ~ "Block 6: Generalization",
      TRUE ~ paste("Block", block_id)
    ),
    cond_label = case_when(
      cond_id == 1 ~ "Group I. Close-Trained (3-7 m)",
      cond_id == 2 ~ "Group II. Far-Trained (7-11 m)"
    )
  )

ggplot(
  df_grand_means, 
  aes(
    x = speaker_distance, 
    y = mean_raw_response,   
    color = cond_label, 
    group = cond_label
  )
) +
  geom_point(size = 2.5) +   
  geom_line(linewidth = 1) +
  geom_abline(
    slope = 1, 
    intercept = 0, 
    linetype = "dashed", 
    color = "gray50"
  ) + 
  facet_wrap(~ block_label, nrow = 1) + 
  scale_color_manual(
    values = c(
      "Group I. Close-Trained (3-7 m)" = "#459", 
      "Group II. Far-Trained (7-11 m)" = "darkolivegreen3"
    )
  ) +
  scale_x_continuous(breaks = seq(2, 12, by = 1)) +
  scale_y_continuous(breaks = seq(2, 12, by = 1)) +
  coord_fixed(ratio = 1, xlim = c(2, 12), ylim = c(2, 12)) +
  labs(
    x = "Speaker Distance (m)",
    y = "Mean Response Distance (m)",
    color = "Group",
    title = "Empirical Data Means per Speaker Distance"
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(color = "black", fill = "white", linewidth = 0.8),
    strip.text = element_text(face = "bold", size = 11)
  )


################################################################################
#Raw Data Split by Stimulus Direction
#Training Blocks



df_delta_plot <- df_clean %>%
  mutate(
    previous_distance_group = case_when(
      delta_distance > 0 ~ "Away from listener",
      delta_distance < 0 ~ "Towards listener",
      TRUE ~ NA_character_
    ),
    cond_label = case_when(
      cond_id == 1 ~ "Group I.",
      cond_id == 2 ~ "Group II."
    ),
    plot_group = paste(cond_label, previous_distance_group, sep = " | ")
  ) %>%
  filter(!is.na(previous_distance_group))

ggplot(
  df_delta_plot,
  aes(
    x = speaker_distance,
    y = response_distance,
    color = plot_group,
    group = plot_group
  )
) +
  stat_summary(fun = mean, geom = "point", size = 2) +
  stat_summary(fun = mean, geom = "line", linewidth = 0.8) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.15) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "gray50"
  ) + 

  facet_wrap(
    ~ block_id, 
    labeller = labeller(block_id = c(
      "1" = "Block 1: No View",
      "2" = "Block 2: Limited View",
      "4" = "Block 4: After Training"
      # Falls du Block 3 auch hast, kannst du ihn einfach hier ergänzen, z.B.:
      # "3" = "Block 3: Training Phase" 
    ))
  ) +

  #facet_wrap(~ block_id, labeller = labeller(block_id = function(x) paste("Block", x))) +
  scale_color_manual(
    
    values = c(
      "Group I. | Away from listener"   = "#1D2E68", # Dunkles Blau
      "Group I. | Towards listener"  = "#6078C1", # Helleres Blau
      "Group II. | Away from listener"  = "#556B2F", # Dunkles Olivgrün
      "Group II. | Towards listener" = "#A2CD5A"  # Helleres Olivgrün
    )
  ) +
  theme_classic(base_size = 14) +
  scale_x_continuous(breaks = seq(3, 11, by = 1)) +
  scale_y_continuous(breaks = seq(2, 11, by = 1)) +
  coord_fixed(ratio = 1, xlim = c(3, 11), ylim = c(3, 11)) +
  labs(
    x = "Current Speaker Distance (m)",
    y = "Mean Response Distance (m)",
    color = "Group | Stimulus Direction",
    #title = "Responses grouped by stimulus direction"
  ) +
  theme(legend.position = "bottom")

################################################################################
#Raw Data Split by Stimulus Direction
#Block 6

df_delta_plot <- df_block6 %>%
  mutate(
    previous_distance_group = case_when(
      delta_distance > 0 ~ "Away from listener",
      delta_distance < 0 ~ "Towards listener",
      TRUE ~ NA_character_
    ),
    cond_label = case_when(
      cond_id == 1 ~ "Group I.",
      cond_id == 2 ~ "Group II."
    ),
    plot_group = paste(cond_label, previous_distance_group, sep = " | ")
  ) %>%
  filter(!is.na(previous_distance_group))

ggplot(
  df_delta_plot,
  aes(
    x = speaker_distance,
    y = response_distance,
    color = plot_group,
    group = plot_group
  )
) +
  stat_summary(fun = mean, geom = "point", size = 2) +
  stat_summary(fun = mean, geom = "line", linewidth = 0.8) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.15) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "gray50"
  ) + 
  # HIER WIEDER HINZUGEFÜGT: Aufteilung in zwei Facetten nach Gruppe
  facet_wrap(~ cond_label) + 
  scale_color_manual(
    values = c(
      "Group I. | Away from listener"   = "#1D2E68", # Dunkles Blau
      "Group I. | Towards listener"  = "#6078C1", # Helleres Blau
      "Group II. | Away from listener"  = "#556B2F", # Dunkles Olivgrün
      "Group II. | Towards listener" = "#A2CD5A"  # Helleres Olivgrün
    )
  ) +
  theme_classic(base_size = 14) +
  scale_x_continuous(breaks = seq(3, 11, by = 1)) +
  scale_y_continuous(breaks = seq(2, 11, by = 1)) +
  coord_fixed(ratio = 1, xlim = c(3, 11), ylim = c(3, 11)) +
  labs(
    x = "Current Speaker Distance (m)",
    y = "Mean Response Distance (m)",
    color = "Group | Stimulus Direction",
    #title = "Generalization (Block 6): Responses grouped by stimulus direction"
  ) +
  theme(legend.position = "right")


################################################################################
#Modelled Training Regression
pr_cent <- ggpredict(model_cent, terms = c("dist_cent [-4:4 by=0.1]", "cond_id", "block_id"))

pr_trimmed <- as.data.frame(pr_cent) %>%
  filter((group == "1" & x <= 0) | (group == "2" & x >= 0))

ggplot(pr_trimmed, aes(x = x, y = predicted, color = group)) +
  
  geom_ribbon(data = filter(pr_trimmed, group == "1"),
              aes(ymin = conf.low, ymax = conf.high), 
              fill = "#459", alpha = 0.15, color = NA) +

  geom_ribbon(data = filter(pr_trimmed, group == "2"),
              aes(ymin = conf.low, ymax = conf.high), 
              fill = "darkolivegreen3", alpha = 0.15, color = NA) +
  geom_line(linewidth = 1.2) +
  
  facet_wrap(~facet, labeller = as_labeller(c(
    "1" = "Block 1: No View",
    "2" = "Block 2: Limited View",
    "4" = "Block 4: After Training"
  ))) +

  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  
  scale_x_continuous(breaks = seq(-4, 4, by = 1), limits = c(-4.2, 4.2)) +
  scale_y_continuous(breaks = seq(-4, 4, by = 1), limits = c(-4.2, 4.2)) +
  coord_fixed() + 

  scale_color_manual(values = c("1" = "#459", "2" = "darkolivegreen3"), 
                     labels = c("1" = "Group I. Close-Trained (3-7 m)", "2" = "Group II. Far-Trained (7-11 m)")) +

  theme_classic(base_size = 14) +
  
  labs(
    #title = "Model-predicted Training Regression",
    title = " ",
    x = "Centered Speaker Distance (m)",
    y = "Predicted Centered Response Distance (m)",
    color = "Group"
  ) +
  theme(legend.position = "bottom")

################################################################################
#Predicted Effect of Delta_Distance

pr_delta_training <- ggpredict(
  model_cent_dd,
  terms = c("delta_distance [-4:4 by=0.5]", "cond_id")
)

df_pred <- as.data.frame(pr_delta_training)

y0_g1 <- df_pred$predicted[df_pred$x == 0 & df_pred$group == "1"]
y0_g2 <- df_pred$predicted[df_pred$x == 0 & df_pred$group == "2"]

x_left <- -4  
x_right <- 4  

y_left_g1 <- df_pred$predicted[df_pred$x == x_left & df_pred$group == "1"]
y_right_g1 <- df_pred$predicted[df_pred$x == x_right & df_pred$group == "1"]

y_left_g2 <- df_pred$predicted[df_pred$x == x_left & df_pred$group == "2"]
y_right_g2 <- df_pred$predicted[df_pred$x == x_right & df_pred$group == "2"]

# Pfeil-Design definieren (Dünner und spitzer durch angle = 15)
sharp_arrow <- arrow(length = unit(0.2, "cm"), type = "closed", angle = 15)


ggplot(df_pred, aes(x = x, y = predicted, color = group, group = group)) +
  geom_line(linewidth = 1.2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.15, color = NA, show.legend = FALSE) +

  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +

  geom_hline(yintercept = y0_g1, linetype = "dotted", color = "#459", linewidth = 0.8) +
  geom_hline(yintercept = y0_g2, linetype = "dotted", color = "darkolivegreen3", linewidth = 0.8) +

geom_segment(aes(x = x_left, xend = x_left, y = y0_g1, yend = y_left_g1), 
             color = "gray40", linewidth = 0.5, arrow = sharp_arrow) +
  
  geom_segment(aes(x = x_right, xend = x_right, y = y0_g1, yend = y_right_g1), 
               color = "gray40", linewidth = 0.5, arrow = sharp_arrow) +
  

  geom_segment(aes(x = x_left, xend = x_left, y = y0_g2, yend = y_left_g2), 
               color = "gray40", linewidth = 0.5, arrow = sharp_arrow) +
  
  geom_segment(aes(x = x_right, xend = x_right, y = y0_g2, yend = y_right_g2), 
               color = "gray40", linewidth = 0.5, arrow = sharp_arrow) +

annotate("text", x = -3.8, y = -0.6, label = "← Towards listener", 
         color = "gray4", size = 4.5, hjust = 0, fontface = "italic") +
  annotate("text", x = 3.8, y = -0.6, label = "Away from listener →", 
           color = "gray4", size = 4.5, hjust = 1, fontface = "italic") +
  
  #annotate("text", x = -2.3, y = 1.6, label = "Overestimation", 
  #color = "gray40", size = 4.5, hjust = 1, fontface = "italic") +
  #annotate("text", x = 3.8, y = 0.9, label = "Underestimation", 
  #color = "gray40", size = 4.5, hjust = 1, fontface = "italic") +
  
  scale_color_manual(values = c("1" = "#459", "2" = "darkolivegreen3"),
                     labels = c("1" = "Group I. Close-Trained (3-7 m)", "2" = "Group II. Far-Trained (7-11 m)")) +
  scale_fill_manual(values = c("1" = "#459", "2" = "darkolivegreen3"),
                    labels = c("1" = "Group I. Close-Trained (3-7 m)", "2" = "Group II. Far-Trained (7-11 m)")) +
  theme_classic(base_size = 14) +
  labs(
    x = "Current - Previous Distance (m)",
    y = "Predicted Centered Response Distance (m)",
    color = "Group",
    fill = "Group",
    title = " "
    #title = "Model-predicted effect of previous stimulus distance"
  ) +
  theme(legend.position = "bottom",
plot.title = element_blank()
)


################################################################################
#Box Plot Distribution of Individual Biases

mixed_model_for_plot <- lmer(
  response_distance ~ speaker_distance * cond_id * block_id + delta_distance + 
    (1 + speaker_distance | sub_id) + (0 + delta_distance | sub_id), 
  data = df_clean
)

df_individual_dd <- coef(mixed_model_for_plot)$sub_id %>%
  rownames_to_column(var = "sub_id") %>%
  select(sub_id, delta_distance)


df_subject_conditions <- df_clean %>%
  select(sub_id, cond_id) %>%
  distinct() %>% 
  mutate(cond_label = as.character(cond_id))


df_individual_dd <- df_individual_dd %>%
  left_join(df_subject_conditions, by = "sub_id")


ggplot(df_individual_dd, aes(x = "Subjects", y = delta_distance)) +

  geom_boxplot(width = 0.3, fill = "gray98", color = "gray30", outlier.shape = NA) +

  geom_jitter(aes(color = cond_label), width = 0.08, size = 3, alpha = 0.8) +

  geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +

  scale_color_manual(
    values = c("1" = "#459", "2" = "darkolivegreen3"), 
    labels = c("1" = "Group I. Close-Trained (3-7 m)", "2" = "Group II. Far-Trained (7-11 m)")
  ) +

  theme_classic(base_size = 14) +
  
  labs(
    #title = "Distribution of Individual Sequential Biases",
    title = " ",
    x = "",
    y = "Modelled Sequential Bias (m)",
    color = "Group" # Benennt die Legende sauber
  ) +
  theme(
    axis.ticks.x = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "bottom" # Setzt die Farblegende nach unten
  )
