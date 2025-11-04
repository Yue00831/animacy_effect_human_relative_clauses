```{r}
# =============================================
# FLEXIBLE GROUP SELECTION PLOTTING
# =============================================
# ==========================================================
# ✅ works for English / Chinese / Spanish, if needed, can be changed.
# ==========================================================

library(lme4)
library(emmeans)
library(ggplot2)
library(dplyr)
library(tidyr)
library(ggsignif)
library(scales)
library(purrr)

# 🧭 Step 0 — Choose which group(s) to plot
#selected_groups <- c("English")   # 🔁 Options: "English", "Chinese", "Spanish"
# selected_groups <- c("English", "Chinese")
selected_groups <- c("English", "Chinese", "Spanish")

# -------------------------------
# 1️⃣ Filter to selected groups
# -------------------------------
data_selected <- data_production_accurate %>%
  filter(group %in% selected_groups)

# Update counts and labels for *only* selected groups
n_per_group <- data_selected %>%
  distinct(Participant_ID, group) %>%
  count(group)

group_labels <- setNames(
  paste0("L1-", n_per_group$group, " (n=", n_per_group$n, ")"),
  n_per_group$group
)

# -------------------------------
# 2️⃣ Run GLMM + emmeans per selected group
# -------------------------------
get_emmeans_sig <- function(g) {
  dat <- subset(data_selected, group == g)
  
  m <- glmer(passive ~ condition + (1 | Participant_ID) + (1 | item), #if needed, change the model
             data = dat, family = binomial)
  
  em <- emmeans(m, pairwise ~ condition, type = "response")
  
  sig <- as.data.frame(em$contrasts) %>%
    mutate(group = g) %>%
    filter(p.value < 0.05) %>%
    separate(contrast, into = c("xmin", "xmax"), sep = " / ") %>%
    mutate(
      annotations = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01  ~ "**",
        p.value < 0.05  ~ "*"
      ),
      y_position = 1.05 + (row_number() - 1) * 0.05
    )
  sig
}

# -------------------------------
# 3️⃣ Collect significant pairs
# -------------------------------
sig_labels <- map_dfr(unique(data_selected$group), get_emmeans_sig) %>%
  filter(!is.na(annotations) & annotations != "")

# Ensure consistent factor order
data_selected$condition <- factor(
  data_selected$condition,
  levels = c("AA", "IA", "AI", "II")
)
sig_labels$xmin <- factor(sig_labels$xmin, levels = c("AA", "IA", "AI", "II"))
sig_labels$xmax <- factor(sig_labels$xmax, levels = c("AA", "IA", "AI", "II"))

# Define color palette
condition_colors <- c(
  "AA" = "#dd4c3b",
  "IA" = "#3311e1",
  "AI" = "#ada0f8",
  "II" = "#777777"
)

# -------------------------------
# 4️⃣ Plot — bracket-safe version
# -------------------------------

# Split sig_labels by group (so each facet uses its own sigs)
sig_by_group <- split(sig_labels, sig_labels$group)

# Base plot
p <- ggplot(data_selected, aes(x = condition, y = passive, fill = condition)) +
  stat_summary(fun = mean, geom = "bar", alpha = 0.9) +
  stat_summary(fun.data = mean_cl_boot, geom = "errorbar", width = 0.1) +
  stat_summary(fun = mean, geom = "text",
               aes(label = sprintf("%.2f%%", after_stat(y) * 100)),
               vjust = -0.5, size = 2.5) +
  scale_x_discrete(labels = c("AA", "IA", "AI", "II")) +
  scale_fill_manual(values = condition_colors) +
  scale_y_continuous(labels = percent_format(accuracy = 1),
                     limits = c(0, 1.25)) +
  facet_wrap(~ group, labeller = labeller(group = group_labels), strip.position = "top") +
  labs(
    title = "Passive ORC Proportion by Animacy and Group",
    x = "Animacy Configuration",
    y = "Proportion Passive (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(face = "bold", size = 12),
    legend.position = "none",
    panel.background = element_rect(fill = "gray95", color = NA),
    panel.grid.major = element_line(color = "gray85"),
    panel.grid.minor = element_line(color = "gray92"),
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5)
  )

# Add significance brackets per group
for (g in names(sig_by_group)) {
  this_sig <- sig_by_group[[g]] %>%
    filter(!is.na(annotations) & annotations != "")
  
  if (nrow(this_sig) > 0) {
    p <- p +
      geom_signif(
        data = this_sig,
        aes(annotations = annotations),
        xmin = this_sig$xmin,
        xmax = this_sig$xmax,
        y_position = this_sig$y_position,
        manual = TRUE,
        textsize = 0,
        tip_length = 0.01,
        inherit.aes = FALSE
      ) +
      geom_text(
        data = this_sig,
        aes(
          x = (as.numeric(factor(xmin, levels = c("AA","IA","AI","II"))) +
                 as.numeric(factor(xmax, levels = c("AA","IA","AI","II")))) / 2,
          y = y_position + 0.005,
          label = annotations
        ),
        size = 4, fontface = "bold",
        inherit.aes = FALSE
      )
  }
}

# Print final plot
p
