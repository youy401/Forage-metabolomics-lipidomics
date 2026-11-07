# =====================================================================
# Figure 3D: Relative abundance of chemical classes (labeling channels:
# amine/phenol, hydroxyl, carboxyl, carbonyl) of Tier 1 and Tier 2
# metabolites in each forage sample.
# Input : metabolite table with one sheet per forage sample (AF ... SN)
#         containing the columns "Tier" and "Class"
# Output: output/Figure3D_chemical_class.jpg
# =====================================================================
library(tidyverse)
library(readxl)

# ---- Input / output (relative to the working directory) ----
file_path <- "data/metabolites_by_sample.xlsx"
out_dir   <- "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

sheet_names <- c("AF", "SL", "BG", "SB", "SW", "SD", "SK", "SN")

# Proportion of each chemical class per sample and tier
get_tier_class_data <- function(tier) {
  map_dfr(sheet_names, function(sheet) {
    read_excel(file_path, sheet = sheet) %>%
      filter(Tier == tier) %>%
      count(Class) %>%
      mutate(perc = n / sum(n) * 100, Group = sheet, Tier = tier)
  })
}

all_class_data <- bind_rows(get_tier_class_data("Tier1"), get_tier_class_data("Tier2")) %>%
  mutate(Group = factor(Group, levels = sheet_names),
         Class = factor(Class, levels = c("Amine/Phenol", "Hydroxyl", "Carboxyl", "Carbonyl")),
         Tier  = factor(Tier,  levels = c("Tier1", "Tier2")))

p <- ggplot(all_class_data, aes(x = Group, y = perc, fill = Class)) +
  geom_bar(stat = "identity", width = 0.8, color = "black", linewidth = 0.5, alpha = 0.6) +
  facet_wrap(~ Tier, ncol = 2) +
  labs(y = "Metabolite number in %", fill = "Class") +
  theme_classic() +
  theme(axis.title.x     = element_blank(),
        axis.title.y     = element_text(face = "bold", size = 15),
        axis.text.x      = element_text(face = "bold", size = 15),
        axis.text.y      = element_text(face = "bold", size = 15),
        legend.title     = element_text(face = "bold"),
        strip.background = element_rect(fill = "lightgray", color = "black", linewidth = 0.2),
        strip.text       = element_text(face = "bold", size = 12, margin = margin(t = 4, b = 4)),
        legend.position  = "bottom",
        plot.margin      = margin(20, 20, 20, 20)) +
  scale_y_continuous(expand = c(0, 0)) +
  scale_fill_brewer(palette = "Dark2")

ggsave(file.path(out_dir, "Figure3D_chemical_class.jpg"), p,
       width = 8, height = 6, dpi = 600, bg = "white")
message("Saved to: ", out_dir)
