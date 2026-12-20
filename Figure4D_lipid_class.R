# =====================================================================
# Figure 4D: number of Tier 1 and Tier 2 lipids in each lipid class,
# with the eight forage samples pooled. Lipid classes are grouped into
# six categories based on the LIPID MAPS classification (prenol lipids,
# polyketides and saccharolipids grouped as Others).
#
# Input : data/Forage_lipids_LC-MSMS_tiered_annotation.xlsx (figshare),
#         one sheet per forage sample (AF ... SN) with the columns
#         "Tier", "Class", "Category" and "Detected". A lipid is counted
#         when it was detected in the sample (Detected = "Yes", i.e.
#         measured in at least two of the three technical replicates).
# =====================================================================
library(tidyverse)
library(readxl)

file_path <- "data/Forage_lipids_LC-MSMS_tiered_annotation.xlsx"
out_dir   <- "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

sheets         <- c("AF", "SL", "BG", "SB", "SW", "SD", "SK", "SN")
category_order <- c("Fatty acyls", "Glycerolipids", "Glycerophospholipids",
                    "Sphingolipids", "Sterols", "Others")

# na = "" keeps the class abbreviation "NA" (N-acyl amino acids) as text
class_data <- map_dfr(sheets, function(s) {
  read_excel(file_path, sheet = s, na = "") %>%
    filter(Tier %in% c("Tier 1", "Tier 2"), Detected == "Yes")
}) %>%
  count(Category, Class, Tier) %>%
  mutate(Category = factor(Category, levels = category_order),
         Tier     = factor(Tier, levels = c("Tier 1", "Tier 2")))

# Checks: every class has a category; totals per tier
stopifnot(!any(is.na(class_data$Category)))
print(class_data %>% group_by(Tier) %>% summarise(total = sum(n), .groups = "drop"))

p <- ggplot(class_data, aes(x = Class, y = n, fill = Tier)) +
  geom_bar(stat = "identity", position = "stack") +
  facet_grid(. ~ Category, scales = "free_x", space = "free_x") +
  labs(y = "Number of annotations", x = "Lipid class", fill = NULL) +
  theme_bw() +
  theme(
    axis.text.x      = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 10),
    axis.title       = element_text(size = 14, face = "bold"),
    strip.text       = element_text(face = "bold", size = 10),
    strip.background = element_rect(fill = "lightgray"),
    panel.spacing    = unit(0.5, "lines")
  ) +
  scale_fill_brewer(palette = "Dark2")

ggsave(file.path(out_dir, "Figure4D_lipid_class.png"), p,
       width = 12, height = 6, dpi = 600, bg = "white")
ggsave(file.path(out_dir, "Figure4D_lipid_class_nolegend.png"), p + guides(fill = "none"),
       width = 12, height = 6, dpi = 600, bg = "white")
message("Saved to: ", out_dir)
