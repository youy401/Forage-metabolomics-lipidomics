# =====================================================================
# Figure 4D: Distribution of lipid subclasses (fatty acyls, glycerolipids,
# glycerophospholipids, sphingolipids, sterols, and others) of Tier 1 and
# Tier 2 lipids in each forage sample.
# Input : annotated lipid table (one sheet per forage sample, AF ... SN,
#         with the columns "Tier" and "Class") and a "Lipid_metadata"
#         sheet that maps each lipid class to its subclass
# Output: output/Figure4D_lipid_subclass.pdf / .jpg
# =====================================================================
library(tidyverse)
library(readxl)

# ---- Input / output (relative to the working directory) ----
file_path <- "data/lipids_by_sample_annotated.xlsx"
out_dir   <- "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

sheet_names    <- c("AF", "SL", "BG", "SB", "SW", "SD", "SK", "SN")
subclass_order <- c("Fatty acyls", "Glycerolipids", "Glycerophospholipids",
                    "Sphingolipids", "Sterols", "Others")
lipid_metadata <- read_excel(file_path, sheet = "Lipid_metadata")

# ---- Count lipid classes per sample and tier ----
get_tier_class_data <- function(tier) {
  map_dfr(sheet_names, function(sheet) {
    read_excel(file_path, sheet = sheet) %>%
      filter(Tier == tier) %>%
      count(Class) %>%
      mutate(Group = sheet, Tier = tier)
  })
}

subclass_summary <- bind_rows(get_tier_class_data("Tier1"), get_tier_class_data("Tier2")) %>%
  left_join(lipid_metadata, by = "Class") %>%
  group_by(Group, Tier, Subclass) %>%
  summarise(n = sum(n), .groups = "drop") %>%
  group_by(Group, Tier) %>%
  mutate(perc = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(Subclass = factor(Subclass, levels = subclass_order),
         Group    = factor(Group, levels = sheet_names),
         Tier     = factor(Tier, levels = c("Tier1", "Tier2")))

# ---- Stacked bar plot (relative abundance) ----
p <- ggplot(subclass_summary, aes(x = Group, y = perc, fill = Subclass)) +
  geom_bar(stat = "identity", width = 0.8, color = "black", linewidth = 0.5, alpha = 0.6) +
  facet_wrap(~ Tier, ncol = 2) +
  labs(y = "Relative Abundance (%)", fill = "Subclass") +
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
  guides(fill = guide_legend(ncol = 6)) +
  scale_y_continuous(expand = c(0, 0)) +
  scale_fill_brewer(palette = "Dark2")

ggsave(file.path(out_dir, "Figure4D_lipid_subclass.pdf"), p, width = 8, height = 6, bg = "white")
ggsave(file.path(out_dir, "Figure4D_lipid_subclass.jpg"), p, width = 8, height = 6, dpi = 600, bg = "white")
message("Saved to: ", out_dir)
