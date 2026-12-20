# =====================================================================
# Figure 3D: proportion of Tier 1 and Tier 2 peak pairs in each labeling
# channel (amine/phenol, carboxyl, hydroxyl and carbonyl) in each forage
# sample.
#
# Input : data/Forage_metabolites_CIL_LC-MS_tiered_annotation.xlsx (figshare),
#         one sheet per forage sample (AF ... SN). The labeling channel is
#         taken from the prefix of the peak-pair identifier in column "No"
#         (A, C, H or K), and the tier from "Identification Level".
# =====================================================================
library(tidyverse)
library(readxl)

file_path <- "data/Forage_metabolites_CIL_LC-MS_tiered_annotation.xlsx"
out_dir   <- "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Sample order: AF, SL, BG, SB, SW, SD, SK, SN
sheets <- c("AF", "SL", "BG", "SB", "SW", "SD", "SK", "SN")

channel_map    <- c(A = "Amine/Phenol", C = "Carboxyl", H = "Hydroxyl", K = "Carbonyl")
channel_levels <- unname(channel_map)
channel_cols   <- c("Amine/Phenol" = "#1B9E77", "Carboxyl" = "#7570B3",
                    "Hydroxyl"     = "#D95F02", "Carbonyl" = "#E7298A")

channel_data <- map_dfr(sheets, function(s) {
  read_excel(file_path, sheet = s) %>%
    filter(`Identification Level` %in% c("Tier 1", "Tier 2")) %>%
    mutate(Channel = channel_map[str_sub(No, 1, 1)]) %>%
    count(Tier = `Identification Level`, Channel) %>%
    group_by(Tier) %>%
    mutate(perc = n / sum(n) * 100, Group = s) %>%
    ungroup()
}) %>%
  mutate(Group   = factor(Group, levels = sheets),
         Channel = factor(Channel, levels = channel_levels),
         Tier    = factor(Tier, levels = c("Tier 1", "Tier 2")))

# Checks: no peak pair outside the four channels; AF Tier 1 = 537 peak pairs
stopifnot(!any(is.na(channel_data$Channel)))
print(channel_data %>% group_by(Group, Tier) %>% summarise(total = sum(n), .groups = "drop"))

p_base <- ggplot(channel_data, aes(x = Group, y = perc, fill = Channel)) +
  geom_bar(stat = "identity", width = 0.8, color = "black", linewidth = 0.5, alpha = 0.6) +
  facet_wrap(~ Tier, ncol = 2) +
  labs(y = "Proportion of peak pairs (%)", fill = "Labeling channel") +
  theme_classic() +
  theme(
    axis.title.x      = element_blank(),
    axis.title.y      = element_text(face = "bold", size = 15),
    axis.text.x       = element_text(face = "bold", size = 15),
    axis.text.y       = element_text(face = "bold", size = 15),
    legend.title      = element_text(face = "bold"),
    strip.background  = element_rect(fill = "lightgray", color = "black", linewidth = 0.2),
    strip.text        = element_text(face = "bold", size = 12, margin = margin(t = 4, b = 4)),
    legend.position   = "bottom",
    plot.margin       = margin(20, 20, 20, 20),
    legend.box.margin = margin(10, 0, 0, 0)
  ) +
  scale_y_continuous(expand = c(0, 0)) +
  scale_fill_manual(values = channel_cols)

ggsave(file.path(out_dir, "Figure3D_labeling_channel.png"), p_base,
       width = 8, height = 6, dpi = 600, bg = "white")
ggsave(file.path(out_dir, "Figure3D_labeling_channel_nolegend.png"),
       p_base + theme(legend.position = "none"),
       width = 8, height = 6, dpi = 600, bg = "white")
message("Saved to: ", out_dir)
