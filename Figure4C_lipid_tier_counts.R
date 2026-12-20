# =====================================================================
# Figure 4C: Number of lipid features detected in each forage sample,
# categorized into Tier 1, Tier 2, and Tier 3.
# A lipid is considered detected when it was measured in at least two of
# the three technical replicates. Features with identical annotations
# (same Best Match, m/z error, and MS/MS score) are counted once.
# Input : data/Forage_lipids_LC-MSMS_tiered_annotation.xlsx (figshare), one sheet
#         per forage sample (AF ... SN; replicate columns <sample>_1 to <sample>_3)
# Output: output/Figure4C_lipid_tier_counts.png and tier summary table
# =====================================================================
library(tidyverse)
library(readxl)
library(writexl)
library(scales)
library(forcats)

# ---- Input / output (relative to the working directory) ----
file_path <- "data/Forage_lipids_LC-MSMS_tiered_annotation.xlsx"
out_dir   <- "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

sheets <- c("AF", "SL", "BG", "SB", "SW", "SD", "SK", "SN")

# ---- 1) Tier counts per sample ----
summary_list <- list()
for (sheet in sheets) {
  df <- read_excel(file_path, sheet = sheet, guess_max = 10000)
  sample_cols <- colnames(df)[grepl(paste0("^", sheet, "_\\d+$"), colnames(df))]
  df[sample_cols] <- lapply(df[sample_cols], as.numeric)

  # keep lipids measured in at least two of the three replicates
  detected <- df %>%
    mutate(na_count = apply(select(., all_of(sample_cols)), 1, function(x) sum(is.na(x)))) %>%
    filter(na_count < 2)

  # count features with identical annotations once
  df_unique <- detected %>%
    filter(!is.na(Tier)) %>%
    distinct(`Best Match`, `m/z error (ppm)`, `MS/MS score (Tiers 1 and 2)`, Tier, .keep_all = TRUE)

  summary_list[[sheet]] <- df_unique %>%
    count(Tier) %>%
    pivot_wider(names_from = Tier, values_from = n, values_fill = 0) %>%
    mutate(Sample = sheet) %>%
    relocate(Sample)
}

summary_df <- bind_rows(summary_list) %>%
  mutate(Sample = factor(Sample, levels = sheets)) %>%
  arrange(Sample) %>%
  mutate(Total = rowSums(select(., starts_with("Tier")), na.rm = TRUE))
print(summary_df)
write_xlsx(summary_df, file.path(out_dir, "Figure4C_lipid_tier_summary.xlsx"))

# ---- 2) Plot data ----
df <- summary_df %>%
  select(-Total) %>%
  pivot_longer(cols = starts_with("Tier"), names_to = "Class", values_to = "Value") %>%
  mutate(Class  = fct_rev(factor(Class, levels = c("Tier 1", "Tier 2", "Tier 3"))),
         Sample = factor(Sample, levels = sheets))
df_total <- df %>% group_by(Sample) %>% summarise(Total = sum(Value), .groups = "drop")

category_colors <- c("Tier 1" = "#9DD3C0", "Tier 2" = "#FFF9B1", "Tier 3" = "#F4A39B")
x_max <- max(df$Value, na.rm = TRUE)

# ---- 3) Bar plot ----
p <- ggplot(df, aes(x = Value, y = Class, fill = Class)) +
  geom_col(width = 0.72, color = "black", linewidth = 0.4) +
  geom_text(aes(x = Value + 0.02 * x_max, label = comma(Value)),
            color = "black", size = 5, hjust = 0, fontface = "bold") +
  geom_text(data = df_total,
            aes(x = Inf, y = Inf, label = paste0("Total ", comma(Total))),
            inherit.aes = FALSE, hjust = 1.1, vjust = 1.5, size = 6, fontface = "bold") +
  facet_wrap(~ Sample, ncol = 4) +
  scale_fill_manual(values = category_colors, guide = "none") +
  scale_x_continuous(breaks = seq(0, 12000, by = 4000), labels = comma,
                     limits = c(0, 12000), expand = expansion(mult = c(0, 0))) +
  labs(x = NULL, y = NULL) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_size = 12) +
  theme(plot.background  = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA),
        panel.grid       = element_blank(),
        panel.border     = element_rect(color = "grey50", fill = NA, linewidth = 0.6),
        axis.text.x      = element_text(color = "black", size = 12),
        axis.text.y      = element_text(color = "black", size = 11),
        strip.background = element_rect(fill = "grey85", color = "black", linewidth = 0.6),
        strip.text       = element_text(color = "black", face = "bold", size = 13),
        plot.margin      = margin(10, 30, 10, 10),
        panel.spacing.x  = unit(1.6, "lines"))

ggsave(file.path(out_dir, "Figure4C_lipid_tier_counts.png"), p,
       width = 12, height = 7.5, dpi = 300, bg = "white")
message("Saved to: ", out_dir)
